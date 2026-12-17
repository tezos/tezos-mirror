(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2023 Nomadic Labs, <contact@nomadic-labs.com>               *)
(* Copyright (c) 2023 Functori, <contact@functori.com>                       *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context
open Protocol_client_context
open Injector_common
open Injector_sigs
open Injector_server
open Injector_server_operation
module Block_cache =
  Aches_lwt.Lache.Make_result
    (Aches.Rache.Transfer (Aches.Rache.LRU) (Block_hash))

module Proto_client = struct
  open Tezos_micheline

  type operation = Injector_server_operation.t

  type state = Injector_server.state

  type unsigned_operation =
    Tezos_base.Operation.shell_header * packed_contents_list

  let max_operation_data_length = Constants.max_operation_data_length

  let manager_pass = Operation_repr.manager_pass

  let to_manager_operation : t -> packed_manager_operation = function
    | Transaction {amount; destination; parameters} ->
        let destination =
          Contract.of_b58check destination
          |> WithExceptions.Result.to_exn_f ~error:(fun _trace ->
                 Stdlib.failwith
                   "Injector_plugin.to_manager_operation: invalid destination")
        in
        let entrypoint, parameters =
          match parameters with
          | Some {entrypoint; value} ->
              let entrypoint =
                Entrypoint.of_string_lax entrypoint
                |> WithExceptions.Result.to_exn_f ~error:(fun _trace ->
                       Stdlib.failwith
                         "Injector_plugin.to_manager_operation: invalid \
                          entrypoint")
              in
              let expr =
                Michelson_v1_parser.parse_expression value
                |> Micheline_parser.no_parsing_error
                |> WithExceptions.Result.to_exn_f ~error:(fun _trace ->
                       Stdlib.failwith
                         "Injector_plugin.to_manager_operation: invalid \
                          parameters")
              in
              (entrypoint, Script.lazy_expr expr.expanded)
          | None -> (Entrypoint.default, Script.unit_parameter)
        in
        Manager
          (Transaction
             {
               amount = Tez.of_mutez_exn amount;
               destination;
               parameters;
               entrypoint;
             })

  let of_manager_operation : type kind. kind manager_operation -> t option =
    function
    | Transaction {amount; parameters; entrypoint; destination} ->
        Option.bind (Data_encoding.force_decode parameters) (fun parameters ->
            Some
              (Transaction
                 {
                   amount = Tez.to_mutez amount;
                   destination = Contract.to_b58check destination;
                   parameters =
                     Some
                       {
                         value =
                           Michelson_v1_printer.micheline_string_of_expression
                             ~zero_loc:true
                             parameters;
                         entrypoint = Entrypoint.to_string entrypoint;
                       };
                 }))
    | _ -> None

  let manager_operation_size (Manager operation) =
    let contents =
      Manager_operation
        {
          source = Implicit_account_repr.zero;
          operation;
          fee = Tez.zero;
          counter = Manager_counter.Internal_for_tests.of_int 0;
          gas_limit = Gas.Arith.zero;
          storage_limit = Z.zero;
        }
    in
    Data_encoding.Binary.length Operation.contents_encoding (Contents contents)

  let operation_size op = manager_operation_size (to_manager_operation op)

  (* The operation size overhead is an upper bound (in practice) of the overhead
     that will be added to a manager operation. To compute it we can use any
     manager operation (here a revelation), add an overhead with upper bounds as
     values (for the fees, limits, counters, etc.) and compare the encoded
     operations with respect to their size.
     NOTE: This information is only used to pre-select operations from the
     injector queue as a candidate batch. *)
  let operation_size_overhead =
    let dummy_operation =
      Reveal
        (Legacy_reveal
           {
             public_key =
               Signature.Public_key.of_b58check_exn
                 "edpkuBknW28nW72KG6RoHtYW7p12T6GKc7nAbwYX5m8Wd9sDVC9yav";
             proof = None;
           })
    in
    let dummy_contents =
      Manager_operation
        {
          source = Implicit_account_repr.zero;
          operation = dummy_operation;
          fee = Tez.of_mutez_exn 3_000_000L;
          counter = Manager_counter.Internal_for_tests.of_int 500_000;
          gas_limit = Gas.Arith.integral_of_int_exn 500_000;
          storage_limit = Z.of_int 500_000;
        }
    in
    let dummy_size =
      Data_encoding.Binary.length
        Operation.contents_encoding
        (Contents dummy_contents)
    in
    dummy_size - manager_operation_size (Manager dummy_operation)

  let manager_operation_result_status (type kind)
      (op_result : kind Apply_results.manager_operation_result) :
      operation_status =
    match op_result with
    | Applied _ -> Successful
    | Backtracked (_, None) -> Unsuccessful Backtracked
    | Skipped _ -> Unsuccessful Skipped
    | Backtracked (_, Some err)
    (* Backtracked because internal operation failed *)
    | Failed (_, err) ->
        Unsuccessful (Failed (Environment.wrap_tztrace err))

  let operation_result_status (type kind)
      (op_result : kind Apply_results.contents_result) : operation_status =
    match op_result with
    | Preattestation_result _ -> Successful
    | Attestation_result _ -> Successful
    | Attestations_aggregate_result _ -> Successful
    | Preattestations_aggregate_result _ -> Successful
    | Seed_nonce_revelation_result _ -> Successful
    | Vdf_revelation_result _ -> Successful
    | Double_consensus_operation_evidence_result _ -> Successful
    | Double_baking_evidence_result _ -> Successful
    | Dal_entrapment_evidence_result _ -> Successful
    | Activate_account_result _ -> Successful
    | Proposals_result -> Successful
    | Ballot_result -> Successful
    | Manager_operation_result {operation_result; _} ->
        manager_operation_result_status operation_result

  let operation_contents_status (type kind)
      (contents : kind Apply_results.contents_result_list) ~index :
      operation_status tzresult =
    let rec rec_status : type kind.
        int -> kind Apply_results.contents_result_list -> _ =
     fun n -> function
       | Apply_results.Single_result _ when n <> 0 ->
           error_with "No operation with index %d" index
       | Single_result result -> Ok (operation_result_status result)
       | Cons_result (result, _rest) when n = 0 ->
           Ok (operation_result_status result)
       | Cons_result (_result, rest) -> rec_status (n - 1) rest
    in
    rec_status index contents

  let operation_status_of_receipt (operation : Protocol.operation_receipt)
      ~index : operation_status tzresult =
    match (operation : _) with
    | No_operation_metadata ->
        error_with "Cannot find operation status because metadata is missing"
    | Operation_metadata {contents} -> operation_contents_status contents ~index

  (* TODO: https://gitlab.com/tezos/tezos/-/issues/6339 *)
  (* Don't make multiple calls to [operations_in_pass] RPC *)
  let get_block_operations =
    let ops_cache = Block_cache.create 32 in
    fun cctxt block_hash ->
      Block_cache.bind_or_put
        ops_cache
        block_hash
        (fun block_hash ->
          let open Lwt_result_syntax in
          let+ operations =
            Alpha_block_services.Operations.operations_in_pass
              cctxt
              ~chain:cctxt#chain
              ~block:(`Hash (block_hash, 0))
              ~metadata:`Always
              manager_pass
          in
          List.fold_left
            (fun acc (op : Alpha_block_services.operation) ->
              Operation_hash.Map.add op.hash op acc)
            Operation_hash.Map.empty
            operations)
        Lwt.return

  let operation_status (node_ctxt : state) block_hash operation_hash ~index =
    let open Lwt_result_syntax in
    let* operations = get_block_operations node_ctxt.cctxt block_hash in
    match Operation_hash.Map.find_opt operation_hash operations with
    | None -> return_none
    | Some operation -> (
        match operation.receipt with
        | Empty ->
            failwith "Cannot find operation status because metadata is empty"
        | Too_large ->
            failwith
              "Cannot find operation status because metadata is too large"
        | Receipt receipt ->
            let*? status = operation_status_of_receipt receipt ~index in
            return_some status)

  let dummy_sk_uri =
    WithExceptions.Result.get_ok ~loc:__LOC__
    @@ Tezos_signer_backends.Unencrypted.make_sk
    @@ Tezos_crypto.Signature.Secret_key.of_b58check_exn
         "edsk3UqeiQWXX7NFEY1wUs6J1t2ez5aQ3hEWdqX5Jr5edZiGLW8nZr"

  (* Whether [trace] says the operation would exceed the maximal size of an
     operation once signed (see [Injection.inject_manager_operation
     ~check_signed_size]). *)
  let signed_too_large trace =
    TzTrace.fold
      (fun too_large -> function
        | Injection.Signed_operation_too_large _ -> true | _ -> too_large)
      false
      trace

  (** [trace_exceeds_quota trace] returns [true] if [trace] contains a gas
      exhaustion error, for either the operation or the block quota. *)
  let trace_exceeds_quota trace =
    TzTrace.fold
      (fun exceeds -> function
        | Environment.Ecoproto_error
            (Gas.Block_quota_exceeded | Gas.Operation_quota_exceeded) ->
            true
        | _ -> exceeds)
      false
      trace

  let simulate_operations cctxt ~force ~source ~src_pk ~successor_level
      ~fee_parameter ?safety_guard operations =
    let open Lwt_result_syntax in
    let fee_parameter : Injection.fee_parameter =
      {
        minimal_fees = Tez.of_mutez_exn fee_parameter.minimal_fees.mutez;
        minimal_nanotez_per_byte = Some fee_parameter.minimal_nanotez_per_byte;
        minimal_nanotez_per_gas_unit =
          Some fee_parameter.minimal_nanotez_per_gas_unit;
        force_low_fee = fee_parameter.force_low_fee;
        fee_cap = Tez.of_mutez_exn fee_parameter.fee_cap.mutez;
        burn_cap = Tez.of_mutez_exn fee_parameter.burn_cap.mutez;
      }
    in
    let open Annotated_manager_operation in
    let annotated_operations =
      List.map
        (fun operation ->
          let (Manager operation) = to_manager_operation operation in
          Annotated_manager_operation
            (Injection.prepare_manager_operation
               ~fee:Limit.unknown
               ~gas_limit:Limit.unknown
               ~storage_limit:Limit.unknown
               operation))
        operations
    in
    let (Manager_list annot_op) =
      Annotated_manager_operation.manager_of_list annotated_operations
    in
    let cctxt =
      new Protocol_client_context.wrap_full (cctxt :> Client_context.full)
    in
    let safety_guard = Option.map Gas.Arith.integral_of_int_exn safety_guard in
    let*! simulation_result =
      let*? source_sig = Signature.Of_V_latest.get_public_key_hash source in
      let*? src_pk = Signature.Of_V_latest.get_public_key src_pk in
      let source = Implicit_account_repr.of_pkh source_sig in
      Injection.inject_manager_operation
        cctxt
        ~simulation:true (* Only simulation here *)
        ~check_signed_size:true
        ~force
        ~chain:cctxt#chain
        ~block:(`Head 0)
        ~source
        ~src_pk
        ~src_sk:dummy_sk_uri
          (* Use dummy secret key as it is not used by simulation *)
        ~successor_level
        ~fee:Limit.unknown
        ~gas_limit:Limit.unknown
        ~storage_limit:Limit.unknown
        ?safety_guard
        ~fee_parameter
        annot_op
    in
    match simulation_result with
    | Error trace when trace_exceeds_quota trace -> fail (`Exceeds_quotas trace)
    | Error trace when signed_too_large trace ->
        (* The batch would be too large once signed (by a large key of a
           stateful operator): split it. *)
        fail (`Exceeds_quotas trace)
    | Error trace -> fail (`TzError trace)
    | Ok (_oph, packed_op, _contents, results) -> (
        let nb_ops = List.length operations in
        let results = Apply_results.to_list (Contents_result_list results) in
        (* packed_op can have reveal operations added automatically. *)
        let start_index = List.length results - nb_ops in
        (* remove extra reveal operations *)
        let operations_statuses =
          List.fold_left_i
            (fun index_in_batch acc (Apply_results.Contents_result result) ->
              if index_in_batch < start_index then acc
              else
                {index_in_batch; status = operation_result_status result} :: acc)
            []
            results
          |> List.rev
        in
        let several_operations =
          match operations with _ :: _ :: _ -> true | _ -> false
        in
        let gas_exhausted_trace =
          (* In force mode with several operations, a simulation that succeeds
             globally can still contain operations which individually failed
             with gas exhaustion. Report the batch as exceeding quotas so that
             the caller splits it instead of discarding these operations. *)
          if force && several_operations then
            List.find_map
              (fun {status; _} ->
                match status with
                | Unsuccessful (Failed trace) when trace_exceeds_quota trace ->
                    Some trace
                | _ -> None)
              operations_statuses
          else None
        in
        match gas_exhausted_trace with
        | Some trace -> fail (`Exceeds_quotas trace)
        | None ->
            let unsigned_operation =
              let {
                shell;
                protocol_data = Operation_data {contents; signature = _};
              } =
                packed_op
              in
              (shell, Contents_list contents)
            in
            return {operations_statuses; unsigned_operation})

  (* The operations of a stateful account are signed by the [default] key
     of its keyring (named-key signature). *)
  let sign_operation cctxt src_sk (shell, Contents_list contents) =
    let open Lwt_result_syntax in
    let cctxt =
      new Protocol_client_context.wrap_full (cctxt :> Client_context.full)
    in
    let+ signature =
      Injection.sign_operation
        cctxt
        ~chain:cctxt#chain
        ~block:cctxt#block
        ~sign:(fun ~signer bytes ->
          (* The key of the keyring which must sign (after a rotation, not
             the key of the address of the operator): its secret key must be
             in the wallet. *)
          let* src_sk =
            match signer with
            | None -> return src_sk
            | Some pk -> Injection.wallet_secret_key cctxt pk
          in
          Client_keys.sign
            cctxt
            ~watermark:Signature.Generic_operation
            src_sk
            bytes)
        ~branch:shell.Tezos_base.Operation.branch
        contents
    in
    let op : packed_operation =
      {
        shell;
        protocol_data = Operation_data {contents; signature = Some signature};
      }
    in
    Data_encoding.Binary.to_bytes_exn Operation.encoding op

  let time_until_next_block {minimal_block_delay; delay_increment_per_round; _}
      (header : Tezos_base.Block_header.shell_header option) =
    let open Result_syntax in
    match header with
    | None -> minimal_block_delay |> Int64.to_int |> Ptime.Span.of_int_s
    | Some header ->
        let minimal_block_delay = Period.of_seconds_exn minimal_block_delay in
        let delay_increment_per_round =
          Period.of_seconds_exn delay_increment_per_round
        in
        let next_level_timestamp =
          let* durations =
            Round.Durations.create
              ~first_round_duration:minimal_block_delay
              ~delay_increment_per_round
          in
          let* predecessor_round = Fitness.round_from_raw header.fitness in
          Round.timestamp_of_round
            durations
            ~predecessor_timestamp:header.timestamp
            ~predecessor_round
            ~round:Round.zero
        in
        let next_level_timestamp =
          Result.value
            next_level_timestamp
            ~default:
              (WithExceptions.Result.get_ok
                 ~loc:__LOC__
                 Timestamp.(header.timestamp +? minimal_block_delay))
        in
        Ptime.diff
          (Time.System.of_protocol_exn next_level_timestamp)
          (Time.System.now ())

  let check_fee_parameters {fee_parameters; _} =
    let check_value purpose name compare to_string mempool_default value =
      if compare mempool_default value > 0 then
        error_with
          "Bad configuration fee_parameter.%s for %s. It must be at least %s \
           for operations of the injector to be propagated."
          name
          (Configuration.string_of_purpose purpose)
          (to_string mempool_default)
      else Ok ()
    in
    let check purpose
        {
          minimal_fees;
          minimal_nanotez_per_byte;
          minimal_nanotez_per_gas_unit;
          force_low_fee = _;
          fee_cap = _;
          burn_cap = _;
        } =
      let open Result_syntax in
      let+ () =
        check_value
          purpose
          "minimal_fees"
          Int64.compare
          Int64.to_string
          (Protocol.Alpha_context.Tez.to_mutez
             Plugin.Mempool.default_minimal_fees)
          minimal_fees.mutez
      and+ () =
        check_value
          purpose
          "minimal_nanotez_per_byte"
          Q.compare
          Q.to_string
          Plugin.Mempool.default_minimal_nanotez_per_byte
          minimal_nanotez_per_byte
      and+ () =
        check_value
          purpose
          "minimal_nanotez_per_gas_unit"
          Q.compare
          Q.to_string
          Plugin.Mempool.default_minimal_nanotez_per_gas_unit
          minimal_nanotez_per_gas_unit
      in
      ()
    in
    check Transaction fee_parameters

  let checks state = check_fee_parameters state

  let get_balance_mutez cctxt ?block pkh =
    let open Lwt_result_syntax in
    let block = match block with Some b -> `Hash (b, 0) | None -> `Head 0 in
    let cctxt =
      new Protocol_client_context.wrap_full (cctxt :> Client_context.full)
    in
    let*? pkh_sig = Signature.Of_V_latest.get_public_key_hash pkh in
    let pkh = Implicit_account_repr.of_pkh pkh_sig in
    let+ balance =
      Plugin.Alpha_services.Contract.balance
        cctxt
        (cctxt#chain, block)
        (Implicit pkh)
    in
    Protocol.Alpha_context.Tez.to_mutez balance

  (* A stateful operator signs with the [default] key of its keyring, which
     may have been rotated away from the key of its address. *)
  let operator_signing_keys (cctxt : #Client_context.full) pkh =
    let open Lwt_result_syntax in
    let cctxt =
      new Protocol_client_context.wrap_full (cctxt :> Client_context.full)
    in
    let*? pkh_v = Signature.Of_V_latest.get_public_key_hash pkh in
    let+ keys =
      Plugin.Alpha_services.Contract.authenticator_keys
        cctxt
        (cctxt#chain, `Head 0)
        (Protocol.Implicit_account_repr.of_pkh pkh_v)
    in
    match keys with
    | None -> []
    | Some keys -> (
        match
          List.assoc_opt
            ~equal:String.equal
            Protocol.Authenticator_repr.default_key_name
            keys
        with
        | None -> []
        | Some pk ->
            let active = Signature.Public_key.hash pk in
            if Signature.Public_key_hash.equal active pkh_v then []
            else Option.to_list (Signature.Of_V_latest.public_key_hash active))
end

let () = register_proto_client Protocol.hash (module Proto_client)
