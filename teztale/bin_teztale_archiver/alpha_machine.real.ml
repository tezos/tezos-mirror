(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2023 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

module Block_services =
  Tezos_client_alpha.Protocol_client_context.Alpha_block_services

open Lwt_result_syntax
open Tezos_protocol_alpha
open Tezos_protocol_plugin_alpha

module Services : Protocol_machinery.PROTOCOL_SERVICES = struct
  let hash = Protocol.hash

  type wrap_full = Tezos_client_alpha.Protocol_client_context.wrap_full

  let wrap_full cctxt =
    new Tezos_client_alpha.Protocol_client_context.wrap_full cctxt

  let slot_to_int x =
    (* YES this is Fun.x ! *)
    Data_encoding.Binary.of_bytes_exn
      Data_encoding.uint16
      (Data_encoding.Binary.to_bytes_exn Protocol.Alpha_context.Slot.encoding x)

  let attesting_rights cctxt ~reference_level level =
    let*? level =
      Environment.wrap_tzresult
      @@ Protocol.Alpha_context.Raw_level.of_int32 level
    in
    let* answers =
      Plugin.RPC.Attestation_rights.get
        cctxt
        ~levels:[level]
        (cctxt#chain, `Level reference_level)
    in
    match answers with
    | answer :: _ ->
        return
          (List.map
             (fun Plugin.RPC.Attestation_rights.
                    {delegate; first_slot; attesting_power; _}
                ->
               Consensus_ops.
                 {
                   address =
                     (* FIXME-PA *)
                     Tezos_crypto.Signature.Of_V4.public_key_hash
                       (Protocol.Implicit_account_repr.Forbidden.to_pkh
                          delegate);
                   first_slot = slot_to_int first_slot;
                   power = attesting_power;
                 })
             answer.Plugin.RPC.Attestation_rights.delegates_rights)
    | [] -> return_nil

  type block_id = Protocol.Block_payload_hash.t

  module BlockIdMap = Map.Make (Protocol.Block_payload_hash)

  let extract_attestation
      (operation_content : Protocol.Alpha_context.packed_operation) =
    match operation_content with
    | {
     Protocol.Main.protocol_data =
       Protocol.Alpha_context.Operation_data
         {
           contents =
             Single
               (Attestation
                  {
                    consensus_content = {slot; level; round; block_payload_hash};
                    _;
                  });
           signature = _;
         };
     shell = _;
    } ->
        Some
          ( ( block_payload_hash,
              Protocol.Alpha_context.Raw_level.to_int32 level,
              Consensus_ops.Attestation,
              Some (Protocol.Alpha_context.Round.to_int32 round) ),
            slot_to_int slot )
    | {
     Protocol.Main.protocol_data =
       Protocol.Alpha_context.Operation_data
         {
           contents =
             Single (Preattestation {slot; level; round; block_payload_hash});
           signature = _;
         };
     shell = _;
    } ->
        Some
          ( ( block_payload_hash,
              Protocol.Alpha_context.Raw_level.to_int32 level,
              Consensus_ops.Preattestation,
              Some (Protocol.Alpha_context.Round.to_int32 round) ),
            slot_to_int slot )
    | _ -> None

  let consensus_operation_stream cctxt =
    let* ops_stream, stopper =
      Block_services.Mempool.monitor_operations
        cctxt
        ~chain:cctxt#chain
        ~validated:true
        ~refused:false
        ~branch_delayed:true
        ~branch_refused:true
        ~outdated:false
        ~validation_passes:[0]
        ()
    in
    let op_stream = Lwt_stream.flatten ops_stream in
    return
      ( Lwt_stream.filter_map
          (fun ((hash, op), errors) ->
            Option.map (fun x -> ((hash, x), errors)) (extract_attestation op))
          op_stream,
        stopper )

  let cycles_size =
    let ans = ref None in
    fun cctxt ref_block ->
      match !ans with
      | Some x -> return x
      | None ->
          let* constants =
            Plugin.Alpha_services.Constants.parametric cctxt ref_block
          in
          let out =
            constants
              .Protocol.Alpha_context.Constants.Parametric.blocks_per_cycle
          in
          ans := Some out ;
          return out

  let cycle_info (metadata : Block_services.block_metadata) cctxt ref_block =
    let* cycle_size = cycles_size cctxt ref_block in
    return
      Data.
        {
          cycle =
            Protocol.Alpha_context.Cycle.to_int32
              metadata.protocol_data.level_info.cycle;
          cycle_position = metadata.protocol_data.level_info.cycle_position;
          cycle_size;
        }

  let baker_and_cycle cctxt hash =
    let* metadata =
      Block_services.metadata
        ~chain:cctxt#chain
        ~block:(`Hash (hash, 0))
        cctxt
        ()
    in
    let* cycle_info =
      cycle_info metadata cctxt (cctxt#chain, `Hash (hash, 0))
    in
    return
      ( (* FIXME-PA *)
        Tezos_crypto.Signature.Of_V4.public_key_hash
          (Protocol.Implicit_account_repr.Forbidden.to_pkh
             metadata.protocol_data.baker.delegate),
        cycle_info )

  let baking_rights cctxt level round =
    let* baking_rights =
      Plugin.RPC.Baking_rights.get
        ?levels:None
        ~max_round:round
        ~all:true
        cctxt
        (cctxt#chain, `Level (Int32.pred level))
    in
    match
      List.rev_map
        (fun ({delegate; round; _} : RPC.Baking_rights.t) ->
          {
            Data.delegate =
              (* FIXME-PA *)
              Tezos_crypto.Signature.Of_V4.public_key_hash
                (Protocol.Implicit_account_repr.Forbidden.to_pkh delegate);
            round = Protocol.Alpha_context.Round.to_int32 round;
          })
        baking_rights
    with
    | [] -> fail_with_exn Not_found
    | hd :: _ as baking_rights ->
        assert (Int32.of_int round = hd.round) ;
        return (hd.delegate, baking_rights)

  let dal_shards_of cctxt level =
    let raw_level = Protocol.Alpha_context.Raw_level.of_int32_exn level in
    let* shard_assignments =
      Plugin.RPC.Dal.dal_shards
        cctxt
        (cctxt#chain, `Level level)
        ~level:raw_level
        ()
    in
    return
    @@ List.map
         (fun Plugin.RPC.Dal.S.{delegate; indexes} ->
           let delegate =
             Tezos_crypto.Signature.Of_V4.public_key_hash delegate
           in
           Data.Dal.{delegate; assigned_shard_indices = indexes})
         shard_assignments

  let raw_block_round shell_header =
    let wrap = Environment.wrap_tzresult in
    let open Result_syntax in
    let* round =
      wrap
      @@ Protocol.Alpha_context.Fitness.round_from_raw
           shell_header.Block_header.fitness
    in
    wrap @@ Protocol.Alpha_context.Round.to_int round

  let block_round (header : Block_header.t) =
    raw_block_round header.Block_header.shell

  let get_attestation_round protocol_data =
    match protocol_data with
    | Protocol.Alpha_context.Operation_data {contents; _} -> (
        match contents with
        | Single (Attestation {consensus_content = {round; _}; _}) ->
            Protocol.Alpha_context.Round.to_int32 round
        | Single
            (Attestations_aggregate
               {consensus_content = {round; _}; committee = _}) ->
            Protocol.Alpha_context.Round.to_int32 round
        | _ -> assert false)

  let get_preattestation_round protocol_data =
    match protocol_data with
    | Protocol.Alpha_context.Operation_data {contents; _} -> (
        match contents with
        | Single (Preattestation {round; _}) ->
            Protocol.Alpha_context.Round.to_int32 round
        | Single
            (Preattestations_aggregate
               {consensus_content = {round; _}; committee = _}) ->
            Protocol.Alpha_context.Round.to_int32 round
        | _ -> assert false)

  let get_consensus_round protocol_data = function
    | Consensus_ops.Preattestation -> get_preattestation_round protocol_data
    | Attestation -> get_attestation_round protocol_data

  let consensus_ops_from_aggregate acc hash protocol_data committee kind =
    List.fold_left
      (fun acc ((ck : Protocol.Alpha_context.Consensus_key.t), power) ->
        Consensus_ops.
          {
            op =
              {
                hash;
                round = Some (get_consensus_round protocol_data kind);
                kind;
              };
            delegate =
              (* FIXME-PA *)
              Tezos_crypto.Signature.Of_V4.public_key_hash
                (Protocol.Implicit_account_repr.Forbidden.to_pkh ck.delegate);
            power =
              Protocol.Alpha_context.Attesting_power.get_slots_from_result power;
            is_aggregated = true;
          }
        :: acc)
      acc
      committee

  let consensus_ops_info_of_block cctxt hash =
    let* ops =
      Block_services.Operations.operations_in_pass
        cctxt
        ~chain:cctxt#chain
        ~block:(`Hash (hash, 0))
        0
    in
    List.fold_left_es
      (fun acc Block_services.{hash; receipt; protocol_data; _} ->
        match receipt with
        | Receipt
            (Protocol.Apply_results.Operation_metadata
               {
                 contents =
                   Single_result
                     (Protocol.Apply_results.Preattestation_result
                        {delegate; consensus_power; _});
               }) ->
            return
            @@ Consensus_ops.
                 {
                   op =
                     {
                       hash;
                       round = Some (get_preattestation_round protocol_data);
                       kind = Consensus_ops.Preattestation;
                     };
                   delegate =
                     (* FIXME-PA *)
                     Tezos_crypto.Signature.Of_V4.public_key_hash
                       (Protocol.Implicit_account_repr.Forbidden.to_pkh
                          delegate);
                   power =
                     Protocol.Alpha_context.Attesting_power
                     .get_slots_from_result
                       consensus_power;
                   is_aggregated = false;
                 }
               :: acc
        | Receipt
            (Protocol.Apply_results.Operation_metadata
               {
                 contents =
                   Single_result
                     (Protocol.Apply_results.Attestation_result
                        {delegate; consensus_power; _});
               }) ->
            return
            @@ Consensus_ops.
                 {
                   op =
                     {
                       hash;
                       round = Some (get_attestation_round protocol_data);
                       kind = Consensus_ops.Attestation;
                     };
                   delegate =
                     (* FIXME-PA *)
                     Tezos_crypto.Signature.Of_V4.public_key_hash
                       (Protocol.Implicit_account_repr.Forbidden.to_pkh
                          delegate);
                   power =
                     Protocol.Alpha_context.Attesting_power
                     .get_slots_from_result
                       consensus_power;
                   is_aggregated = false;
                 }
               :: acc
        | Receipt
            (Protocol.Apply_results.Operation_metadata
               {
                 contents =
                   Single_result
                     (Protocol.Apply_results.Attestations_aggregate_result
                        {
                          committee;
                          total_consensus_power = _;
                          balance_updates = _;
                        });
               }) ->
            return
            @@ consensus_ops_from_aggregate
                 acc
                 hash
                 protocol_data
                 committee
                 Consensus_ops.Attestation
        | Receipt
            (Protocol.Apply_results.Operation_metadata
               {
                 contents =
                   Single_result
                     (Protocol.Apply_results.Preattestations_aggregate_result
                        {
                          committee;
                          total_consensus_power = _;
                          balance_updates = _;
                        });
               }) ->
            return
            @@ consensus_ops_from_aggregate
                 acc
                 hash
                 protocol_data
                 committee
                 Consensus_ops.Preattestation
        | _ -> return acc)
      []
      ops

  let get_block_info cctxt level =
    let* header =
      Block_services.header ~chain:cctxt#chain ~block:(`Level level) cctxt ()
    in
    let* metadata =
      Block_services.metadata ~chain:cctxt#chain ~block:(`Level level) cctxt ()
    in
    let*? round = raw_block_round header.shell in
    let* cycle_info = cycle_info metadata cctxt (cctxt#chain, `Level level) in
    return
      ( ( (* FIXME-PA *)
          Tezos_crypto.Signature.Of_V4.public_key_hash
            (Protocol.Implicit_account_repr.Forbidden.to_pkh
               metadata.protocol_data.baker.delegate),
          header.shell.timestamp,
          round,
          header.hash,
          Some header.shell.predecessor ),
        cycle_info )
end

module M = General_archiver.Define (Services)
