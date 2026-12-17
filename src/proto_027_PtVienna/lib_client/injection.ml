(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2018-2022 Nomadic Labs <contact@nomadic-labs.com>           *)
(* Copyright (c) 2023 Marigold, <contact@marigold.dev>                       *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context
open Apply_results
open Apply_operation_result
open Apply_internal_results
open Protocol_client_context

let get_branch (rpc_config : #Protocol_client_context.full) ~chain
    ~(block : Block_services.block) branch =
  (* The default branch is set to HEAD~2, because with Tenderbake the
     same transaction may be included again in another block candidate
     at the same level, so the operation branch should not point to
     the current head. It's not a good idea if it points to the head's
     predecessor as well, as the predecessor hash may still change
     because of potential reorgs (only the predecessor payload is
     finalized, not the whole block). *)
  let open Lwt_result_syntax in
  let branch = Option.value ~default:0 branch in
  let* block =
    (* TODO export parameter *)
    match block with
    | `Head 0 ->
        (* Default client's block value: we branch to head's grandfather *)
        return (`Head (2 + branch))
    | `Head n -> return (`Head (n + branch))
    | `Hash (h, n) -> return (`Hash (h, n + branch))
    | `Alias (a, n) -> return (`Alias (a, n))
    | `Genesis -> return `Genesis
    | `Level i -> return (`Level i)
  in
  let* hash = Shell_services.Blocks.hash rpc_config ~chain ~block () in
  let* chain_id = Shell_services.Chain.chain_id rpc_config ~chain () in
  return (chain_id, hash)

type 'kind preapply_result =
  Operation_hash.t * 'kind operation * 'kind operation_metadata

type 'kind result_list =
  Operation_hash.t * 'kind contents_list * 'kind contents_result_list

type 'kind result = Operation_hash.t * 'kind contents * 'kind contents_result

let get_manager_operation_gas_and_fee (contents : packed_contents_list) =
  let l = Operation.to_list contents in
  List.fold_left
    (fun acc -> function
      | Contents (Manager_operation {fee; gas_limit; _}) -> (
          match acc with
          | Error _ as e -> e
          | Ok (total_fee, total_gas) -> (
              match Tez.(total_fee +? fee) with
              | Ok total_fee -> Ok (total_fee, Gas.Arith.add total_gas gas_limit)
              | Error _ as e -> e))
      | _ -> acc)
    (Ok (Tez.zero, Gas.Arith.zero))
    l

type fee_parameter = {
  minimal_fees : Tez.t;
  minimal_nanotez_per_byte : Q.t option;
  minimal_nanotez_per_gas_unit : Q.t option;
  force_low_fee : bool;
  fee_cap : Tez.t;
  burn_cap : Tez.t;
}

let fetch_mempool_config (rpc_ctxt : Tezos_rpc.Context.simple) ~chain =
  let open Lwt_syntax in
  let* result = Alpha_block_services.Mempool.get_filter rpc_ctxt ~chain () in
  match result with
  | Ok json -> (
      try
        return_some
          (Json_encoding.destruct
             ~ignore_extra_fields:true
             (Data_encoding.Json.convert Plugin.Mempool.config_encoding)
             json)
      with Json_encoding.Cannot_destruct _ -> return_none)
  | Error _ -> return_none

(** [resolve_fee_parameter_from_mempool cctxt ~chain fee_parameter] resolves
    [minimal_nanotez_per_byte] and [minimal_nanotez_per_gas_unit] based on
    the following priority:
    1. User-provided value via the corresponding CLI flag ([Some _])
    2. Value from the node's mempool filter RPC ([GET .../mempool/filter])
    3. Hardcoded default (1000 nanotez/byte, 100 nanotez/gas_unit)

    After this call, both fields are always [Some _].

    A warning is emitted when the RPC fails and the default is used. This
    is why [cctxt] is [#Protocol_client_context.full] rather than
    [#Tezos_rpc.Context.simple]. *)
let resolve_fee_parameter_from_mempool (cctxt : #Protocol_client_context.full)
    ~chain fee_parameter =
  let open Lwt_result_syntax in
  match
    ( fee_parameter.minimal_nanotez_per_byte,
      fee_parameter.minimal_nanotez_per_gas_unit )
  with
  | Some _, Some _ -> return fee_parameter
  | _ ->
      let*! fetched =
        fetch_mempool_config (cctxt :> Tezos_rpc.Context.simple) ~chain
      in
      let nanotez_per_byte =
        match fee_parameter.minimal_nanotez_per_byte with
        | Some v -> v
        | None ->
            Option.fold
              ~none:Plugin.Mempool.default_minimal_nanotez_per_byte
              ~some:Plugin.Mempool.get_minimal_nanotez_per_byte
              fetched
      in
      let nanotez_per_gas =
        match fee_parameter.minimal_nanotez_per_gas_unit with
        | Some v -> v
        | None ->
            Option.fold
              ~none:Plugin.Mempool.default_minimal_nanotez_per_gas_unit
              ~some:Plugin.Mempool.get_minimal_nanotez_per_gas_unit
              fetched
      in
      let*! () =
        match fetched with
        | Some _ -> Lwt.return_unit
        | None ->
            let defaulted =
              (if Option.is_none fee_parameter.minimal_nanotez_per_byte then
                 [
                   Format.asprintf
                     "%a nanotez/byte"
                     Q.pp_print
                     Plugin.Mempool.default_minimal_nanotez_per_byte;
                 ]
               else [])
              @
              if Option.is_none fee_parameter.minimal_nanotez_per_gas_unit then
                [
                  Format.asprintf
                    "%a nanotez/gas_unit"
                    Q.pp_print
                    Plugin.Mempool.default_minimal_nanotez_per_gas_unit;
                ]
              else []
            in
            cctxt#warning
              "Failed to fetch mempool filter configuration from the node's \
               RPC. Using defaults: %s."
              (String.concat ", " defaulted)
      in
      return
        {
          fee_parameter with
          minimal_nanotez_per_byte = Some nanotez_per_byte;
          minimal_nanotez_per_gas_unit = Some nanotez_per_gas;
        }

(* Rounding up (see Z.cdiv) *)
let z_mutez_of_q_nanotez (ntz : Q.t) =
  let q_mutez = Q.div ntz (Q.of_int 1000) in
  Z.cdiv q_mutez.Q.num q_mutez.Q.den

let check_fees : type t.
    #Protocol_client_context.full ->
    fee_parameter ->
    t contents_list ->
    int ->
    unit Lwt.t =
  let open Lwt_result_syntax in
  fun cctxt config op size ->
    match Contents_list op |> get_manager_operation_gas_and_fee with
    | Error _ -> assert false (* FIXME *)
    | Ok (fee, gas) ->
        if Tez.compare fee config.fee_cap > 0 then
          let*! () =
            cctxt#error
              "The proposed fee (%s%a) are higher than the configured fee cap \
               (%s%a).@\n\
              \ Use `--fee-cap %a` to emit this operation anyway."
              Operation_result.tez_sym
              Tez.pp
              fee
              Operation_result.tez_sym
              Tez.pp
              config.fee_cap
              Tez.pp
              fee
          in
          exit 1
        else
          let fees_in_nanotez =
            Q.mul (Q.of_int64 (Tez.to_mutez fee)) (Q.of_int 1000)
          in
          let minimal_fees_in_nanotez =
            Q.mul
              (Q.of_int64 (Tez.to_mutez config.minimal_fees))
              (Q.of_int 1000)
          in
          let minimal_fees_for_gas_in_nanotez =
            (* [Some] after [resolve_fee_parameter_from_mempool]; uses
               default if called before resolution. *)
            Q.mul
              (Option.value
                 ~default:Plugin.Mempool.default_minimal_nanotez_per_gas_unit
                 config.minimal_nanotez_per_gas_unit)
              (Q.of_bigint (Gas.Arith.integral_to_z gas))
          in
          let minimal_fees_for_size_in_nanotez =
            (* [Some] after [resolve_fee_parameter_from_mempool]; uses
               default if called before resolution. *)
            Q.mul
              (Option.value
                 ~default:Plugin.Mempool.default_minimal_nanotez_per_byte
                 config.minimal_nanotez_per_byte)
              (Q.of_int size)
          in
          let estimated_fees_in_nanotez =
            Q.add
              minimal_fees_in_nanotez
              (Q.add
                 minimal_fees_for_gas_in_nanotez
                 minimal_fees_for_size_in_nanotez)
          in
          let estimated_fees_in_mutez =
            z_mutez_of_q_nanotez estimated_fees_in_nanotez
          in
          let estimated_fees =
            match Tez.of_mutez (Z.to_int64 estimated_fees_in_mutez) with
            | None -> assert false
            | Some fee -> fee
          in
          if
            (not config.force_low_fee)
            && Q.compare fees_in_nanotez estimated_fees_in_nanotez < 0
          then
            let*! () =
              cctxt#error
                "The proposed fee (%s%a) are lower than the fee that baker \
                 expect by default (%s%a).@\n\
                \ Use `--force-low-fee` to emit this operation anyway."
                Operation_result.tez_sym
                Tez.pp
                fee
                Operation_result.tez_sym
                Tez.pp
                estimated_fees
            in
            exit 1
          else Lwt.return_unit

let print_for_verbose_signing ppf ~watermark ~bytes ~branch ~contents =
  let open Format in
  pp_open_vbox ppf 0 ;
  let item f =
    pp_open_hovbox ppf 4 ;
    pp_print_string ppf "  * " ;
    f ppf () ;
    pp_close_box ppf () ;
    pp_print_cut ppf ()
  in
  let hash_pp l =
    fprintf
      ppf
      "%s"
      (Tezos_crypto.Base58.raw_encode
         Tezos_crypto.Blake2B.(hash_bytes l |> to_string))
  in
  item (fun ppf () ->
      pp_print_text ppf "Branch: " ;
      Block_hash.pp ppf branch) ;
  item (fun ppf () ->
      fprintf
        ppf
        "Watermark: `%a` (0x%s)"
        Signature.pp_watermark
        watermark
        (Hex.of_bytes (Signature.bytes_of_watermark watermark) |> Hex.show)) ;
  item (fun ppf () ->
      pp_print_text ppf "Operation bytes: " ;
      TzString.fold_left (* We split the bytes into lines for display: *)
        (fun n c ->
          pp_print_char ppf c ;
          if
            n < 72
            (* is the email-body standard width, ideal for copy-pasting. *)
          then n + 1
          else (
            pp_print_space ppf () ;
            0))
        0
        (Hex.of_bytes bytes |> Hex.show)
      |> ignore) ;
  item (fun ppf () ->
      pp_print_text ppf "Blake 2B Hash (raw): " ;
      hash_pp [bytes]) ;
  item (fun ppf () ->
      pp_print_text
        ppf
        "Blake 2B Hash (ledger-style, with operation watermark): " ;
      hash_pp [Signature.bytes_of_watermark watermark; bytes]) ;
  let json =
    Data_encoding.Json.construct
      Operation.unsigned_encoding
      ({branch}, Contents_list contents)
  in
  item (fun ppf () ->
      pp_print_text ppf "JSON encoding: " ;
      Data_encoding.Json.pp ppf json) ;
  pp_close_box ppf ()

(* What a manager operation signs, after its watermark: its unsigned bytes,
   followed, for a named-key signature (with an authenticator hash), by the
   chain, the authenticator hash and the name of the key (see
   [Operation.for_auth_signed_suffix]). [key_name] only names a key of a
   keyring: without hash, it is ignored ([check_key_name] refuses it). *)
let signed_bytes_of_manager_operation ~chain_id ?authenticator_hash ?key_name
    bytes =
  match authenticator_hash with
  | None -> bytes
  | Some authenticator_hash ->
      Bytes.cat
        bytes
        (Operation.for_auth_signed_suffix
           ~chain_id
           ~authenticator_hash
           ~key_name:
             (Option.value
                key_name
                ~default:Authenticator_repr.default_key_name))

(* Encoding: [Signature_alone] for an implicit account which is not
   stateful (no authenticator hash); otherwise [For_auth], carrying the key
   name (default: [default]) and the authenticator hash. *)
let wrap_signature ?authenticator_hash ?key_name signature =
  match authenticator_hash with
  | None -> Signature_alone signature
  | Some authenticator_hash ->
      For_auth
        {
          authenticator_hash;
          key_name =
            Option.value key_name ~default:Authenticator_repr.default_key_name;
          signature;
        }

(* The signature of the operation [contents] of [branch] by [sign] (which
   signs bytes with the [Generic_operation] watermark): a named-key
   signature (by the key named [key_name], default [default]) carrying the
   authenticator hash if the source is a stateful account; as before
   stateful accounts otherwise. For daemons, which sign operations
   themselves. *)
let signing_key_of_keyring ?key_name source keys =
  let key_name =
    Option.value key_name ~default:Authenticator_repr.default_key_name
  in
  match List.assoc_opt ~equal:String.equal key_name keys with
  | Some pk -> Ok pk
  | None ->
      error_with
        "no key named %S in the keyring of %s"
        key_name
        (Implicit_account_repr.to_b58check source)

(* The authenticator hash which the operations of [source] carry and
   sign: [stored], the hash of its keyring read from the chain, or, for a
   tza account initialized by the batch, the hash of the keyring committed
   by the [Init_account] heading it, whose initial keyring is
   [init_account_storage], as the protocol stores it (without proofs). *)
let batch_authenticator_hash ~source ~stored ~init_account_storage =
  let open Result_syntax in
  match (stored, init_account_storage) with
  | Some _, _ -> return stored
  | None, Some initial_keyring when Implicit_account_repr.is_tza source ->
      let* expr =
        Environment.wrap_tzresult (Script_repr.force_decode initial_keyring)
      in
      let+ proven =
        Environment.wrap_tzresult
          (Authenticator.proven_keyring_of_initial_keyring expr)
      in
      (* The stored keyring has no proofs. *)
      let storage =
        Authenticator.keyring_storage_expr
          (Authenticator.keys_of_proven_keyring proven)
      in
      Some (Authenticator_repr.Hash.of_keyring ~storage)
  | None, (Some _ | None) -> return_none

let check_key_name ~source ~key_name ~authenticator_hash =
  match (key_name, authenticator_hash) with
  | Some _, None ->
      (* Not a stateful account, nor a tza account initialized by this
         batch: its operations are signed by the key of its address. An
         implicit account upgrades by a call to the upgrader, which that key
         signs too. *)
      error_with
        "Argument --key-name only applies to stateful accounts, and %a is not \
         one."
        Contract.pp
        (Contract.Implicit source)
  | (Some _ | None), _ -> Result_syntax.return_unit

let sign_operation (cctxt : #Protocol_client_context.rpc_context) ~chain ~block
    ?key_name ~sign ~branch (type kind) (contents : kind contents_list) =
  let open Lwt_result_syntax in
  let bytes =
    Data_encoding.Binary.to_bytes_exn
      Operation.unsigned_encoding
      ({branch}, Contents_list contents)
  in
  let source =
    match contents with
    | Single (Manager_operation {source; _})
    | Cons (Manager_operation {source; _}, _) ->
        Some source
    | Single _ -> None
  in
  (* An account which is not stateful signs as before stateful accounts,
     after a single read. A stateful account signs with the key of its
     keyring named [key_name] (default: [default]), which may have been
     rotated away from the key of its address: its authenticator hash and
     its keyring are then read from the same block. *)
  let* authenticator_hash, signer =
    match source with
    | None -> return (None, None)
    | Some source -> (
        let* authenticator_hash =
          Plugin.Alpha_services.Contract.authenticator_hash
            cctxt
            (chain, block)
            source
        in
        match authenticator_hash with
        | None -> return (None, None)
        | Some _ -> (
            let* block =
              let+ hash = Alpha_block_services.hash cctxt ~chain ~block () in
              `Hash (hash, 0)
            in
            let* authenticator_hash =
              Plugin.Alpha_services.Contract.authenticator_hash
                cctxt
                (chain, block)
                source
            in
            match authenticator_hash with
            | None ->
                (* Not stateful at the pinned block (a reorganization):
                   a plain signature. *)
                return (None, None)
            | Some _ ->
                let* keys =
                  Plugin.Alpha_services.Contract.authenticator_keys
                    cctxt
                    (chain, block)
                    source
                in
                let*? pk =
                  signing_key_of_keyring
                    ?key_name
                    source
                    (Option.value keys ~default:[])
                in
                return (authenticator_hash, Some pk)))
  in
  (* After the reads: an account found stateful at the head may not be at
     the pinned block (a reorganization), and is then signed for as a plain
     account, without key name. Daemons only sign manager operations, for
     accounts which are initialized. *)
  let*? () =
    match source with
    | None ->
        if Option.is_some key_name then
          error_with "Argument --key-name only applies to manager operations."
        else Result_syntax.return_unit
    | Some source
      when Implicit_account_repr.is_tza source
           && Option.is_none authenticator_hash ->
        (* Its keys are only known from the [Init_account] committing it,
           which daemons do not inject. *)
        error_with
          "%s is a tza account which is not initialized: it cannot sign yet."
          (Implicit_account_repr.to_b58check source)
    | Some source -> check_key_name ~source ~key_name ~authenticator_hash
  in
  let* bytes =
    match authenticator_hash with
    | None -> return bytes
    | Some _ ->
        let+ chain_id = Chain_services.chain_id cctxt ~chain () in
        signed_bytes_of_manager_operation
          ~chain_id
          ?authenticator_hash
          ?key_name
          bytes
  in
  let+ signature = sign ~signer bytes in
  wrap_signature ?authenticator_hash ?key_name signature

let preapply (type t) (cctxt : #Protocol_client_context.full) ~chain ~block
    ?(verbose_signing = false) ?fee_parameter ?branch ?src_sk ?key_name
    ?authenticator_hash (contents : t contents_list) =
  let open Lwt_result_syntax in
  let* chain_id, branch = get_branch cctxt ~chain ~block branch in
  let bytes =
    Data_encoding.Binary.to_bytes_exn
      Operation.unsigned_encoding
      ({branch}, Contents_list contents)
  in
  let* signature =
    match src_sk with
    | None -> return_none
    | Some src_sk ->
        let*! watermark =
          let open Lwt_syntax in
          match contents with
          | Single
              ( Preattestation _ | Attestation _ | Preattestations_aggregate _
              | Attestations_aggregate _ ) ->
              let* () =
                cctxt#error
                  "The client does not support the injection of consensus \
                   operations."
              in
              exit 1
          | Single
              ( Failing_noop _ | Activate_account _ | Seed_nonce_revelation _
              | Vdf_revelation _ | Double_consensus_operation_evidence _
              | Double_baking_evidence _ | Dal_entrapment_evidence _ ) ->
              (* These operations are not signed *)
              let* () =
                cctxt#error
                  "Internal client error at %s: unexpected src_sk provided for \
                   unsigned operation."
                  __LOC__
              in
              exit 1
          | Single (Proposals _ | Ballot _) ->
              (* Voting operations of a stateful delegate are signed like
                 its manager operations: a named-key signature carrying the
                 hash of its keyring. *)
              return Signature.Generic_operation
          | Single (Manager_operation _) | Cons (Manager_operation _, _) ->
              return Signature.Generic_operation
        in
        let signed_bytes =
          signed_bytes_of_manager_operation
            ~chain_id
            ?authenticator_hash
            ?key_name
            bytes
        in
        let*! () =
          if verbose_signing then
            cctxt#message
              "Pre-signature information (verbose signing):@.%t%!"
              (print_for_verbose_signing
                 ~watermark
                 ~bytes:signed_bytes
                 ~branch
                 ~contents)
          else Lwt.return_unit
        in
        let* signature =
          Client_keys.sign cctxt ~watermark src_sk signed_bytes
        in
        return_some (wrap_signature ?authenticator_hash ?key_name signature)
  in
  let op : _ Operation.t =
    {shell = {branch}; protocol_data = {contents; signature}}
  in
  let oph = Operation.hash op in
  let packed_op =
    {shell = {branch}; protocol_data = Operation_data {contents; signature}}
  in
  let size = Data_encoding.Binary.length Operation.encoding packed_op in
  let*! () =
    match fee_parameter with
    | Some fee_parameter -> check_fees cctxt fee_parameter contents size
    | None -> Lwt.return_unit
  in
  let* operations_opt =
    Protocol_client_context.Alpha_block_services.Helpers.Preapply.operations
      cctxt
      ~chain
      ~block
      [Operation.pack op]
  in
  match operations_opt with
  | [(Operation_data op', Operation_metadata result)] -> (
      match
        ( Operation.equal op {shell = {branch}; protocol_data = op'},
          Apply_results.kind_equal_list contents result.contents )
      with
      | Some Operation.Eq, Some Apply_results.Eq ->
          return ((oph, op, result) : t preapply_result)
      | _ -> failwith "Unexpected result")
  | _ -> failwith "Unexpected result"

(* The dummy signature of a simulation, of the form of the real one (as
   [preapply] wraps it, and as [may_patch_limits] sizes it): for a stateful
   account or a tza account initialized by the batch, a named-key signature
   carrying the hash of its keyring and the name of the key which will
   sign, which the protocol checks as on any validation and which
   determines the gas of the authorization; none otherwise, as before
   stateful accounts (including an implicit account which upgrades, whose
   operations its address key signs plainly). *)
let simulation_signature_of ~authenticator_hash ?key_name () =
  Option.map
    (fun authenticator_hash ->
      wrap_signature ~authenticator_hash ?key_name Signature.zero)
    authenticator_hash

let simulation_signature (type t) (cctxt : #Protocol_client_context.full) ~chain
    ~block ?key_name (contents : t contents_list) =
  let open Lwt_result_syntax in
  let source =
    match contents with
    | Single (Manager_operation {source; _})
    | Cons (Manager_operation {source; _}, _) ->
        Some source
    | Single (Proposals {source; _}) | Single (Ballot {source; _}) ->
        Some (Implicit_account_repr.of_pkh source)
    | Single _ -> None
  in
  let init_account_storage =
    match contents with
    | Single
        (Manager_operation {operation = Init_account {initial_keyring; _}; _})
    | Cons
        (Manager_operation {operation = Init_account {initial_keyring; _}; _}, _)
      ->
        Some initial_keyring
    | Single _ | Cons _ -> None
  in
  match source with
  | None -> return_none
  | Some source ->
      let* stored =
        Plugin.Alpha_services.Contract.authenticator_hash
          cctxt
          (chain, block)
          source
      in
      let*? authenticator_hash =
        batch_authenticator_hash ~source ~stored ~init_account_storage
      in
      return (simulation_signature_of ~authenticator_hash ?key_name ())

let simulate (type t) (cctxt : #Protocol_client_context.full) ~chain ~block
    ?(successor_level = false) ?branch ?key_name
    ?(latency = Plugin.RPC.default_operation_inclusion_latency)
    (contents : t contents_list) =
  let open Lwt_result_syntax in
  let* _chain_id, branch = get_branch cctxt ~chain ~block branch in
  let* signature =
    simulation_signature cctxt ~chain ~block ?key_name contents
  in
  let op : _ Operation.t =
    {shell = {branch}; protocol_data = {contents; signature}}
  in
  let oph = Operation.hash op in
  let* chain_id = Chain_services.chain_id cctxt ~chain () in
  let* operations_opt =
    Plugin.RPC.Scripts.simulate_operation
      cctxt
      (chain, block)
      ~successor_level
      ~op:(Operation.pack op)
      ~chain_id
      ~latency
  in
  match operations_opt with
  | Operation_data op', Operation_metadata result -> (
      match
        ( Operation.equal op {shell = {branch}; protocol_data = op'},
          Apply_results.kind_equal_list contents result.contents )
      with
      | Some Operation.Eq, Some Apply_results.Eq ->
          return ((oph, op, result) : t preapply_result)
      | _ -> failwith "Unexpected result")
  | _ -> failwith "Unexpected result"

let estimated_gas_single (type kind)
    (Manager_operation_result {operation_result; internal_operation_results; _} :
      kind Kind.manager contents_result) =
  let open Result_syntax in
  let consumed_gas (type kind) (result : kind manager_operation_result) =
    match result with
    | Applied res | Backtracked (res, _) -> (
        match res with
        | Transaction_result
            ( Transaction_to_contract_result {consumed_gas; _}
            | Transaction_to_sc_rollup_result {consumed_gas; _}
            | Transaction_to_zk_rollup_result {consumed_gas; _} )
        | Origination_result {consumed_gas; _}
        | Legacy_reveal_result {consumed_gas}
        | Init_account_result {consumed_gas; _}
        | Delegation_result {consumed_gas; _}
        | Register_global_constant_result {consumed_gas; _}
        | Set_deposits_limit_result {consumed_gas}
        | Update_consensus_key_result {consumed_gas; _}
        | Increase_paid_storage_result {consumed_gas; _}
        | Transfer_ticket_result {consumed_gas; _}
        | Dal_publish_commitment_result {consumed_gas; _}
        | Sc_rollup_originate_result {consumed_gas; _}
        | Sc_rollup_add_messages_result {consumed_gas; _}
        | Sc_rollup_cement_result {consumed_gas; _}
        | Sc_rollup_publish_result {consumed_gas; _}
        | Sc_rollup_refute_result {consumed_gas; _}
        | Sc_rollup_timeout_result {consumed_gas; _}
        | Sc_rollup_execute_outbox_message_result {consumed_gas; _}
        | Sc_rollup_recover_bond_result {consumed_gas; _} ->
            Ok consumed_gas
        | Zk_rollup_origination_result {consumed_gas; _} -> Ok consumed_gas
        | Zk_rollup_publish_result {consumed_gas; _} -> Ok consumed_gas
        | Zk_rollup_update_result {consumed_gas; _} -> Ok consumed_gas)
    | Skipped _ ->
        error_with "Cannot estimate gas of skipped operation"
        (* There must be another error for this to happen, and it should not
           surface (the force mode catches it). *)
    | Failed (_, errs) -> Error (Environment.wrap_tztrace errs)
  in
  let internal_consumed_gas (type kind)
      (result : kind internal_operation_result) =
    match result with
    | Applied res | Backtracked (res, _) -> (
        match res with
        | ITransaction_result
            ( Transaction_to_contract_result {consumed_gas; _}
            | Transaction_to_sc_rollup_result {consumed_gas; _}
            | Transaction_to_zk_rollup_result {consumed_gas; _} )
        | IOrigination_result {consumed_gas; _}
        | IDelegation_result {consumed_gas; _}
        | IEvent_result {consumed_gas} ->
            Ok consumed_gas)
    | Skipped _ ->
        Ok Gas.Arith.zero (* there must be another error for this to happen *)
    | Failed (_, errs) -> Error (Environment.wrap_tztrace errs)
  in
  let* gas = consumed_gas operation_result in
  List.fold_left_e
    (fun acc (Internal_operation_result (_, r)) ->
      let* gas = internal_consumed_gas r in
      Ok (Gas.Arith.add acc gas))
    gas
    internal_operation_results

let estimated_storage_single (type kind) ~origination_size
    (Manager_operation_result {operation_result; internal_operation_results; _} :
      kind Kind.manager contents_result) =
  let open Result_syntax in
  let storage_size_diff (type kind) (result : kind manager_operation_result) =
    match result with
    | Applied res | Backtracked (res, _) -> (
        match res with
        | Transaction_result
            (Transaction_to_contract_result
               {paid_storage_size_diff; allocated_destination_contract; _}) ->
            if allocated_destination_contract then
              Ok (Z.add paid_storage_size_diff origination_size)
            else Ok paid_storage_size_diff
        | Origination_result {paid_storage_size_diff; _} ->
            Ok (Z.add paid_storage_size_diff origination_size)
        | Register_global_constant_result {size_of_constant; _} ->
            Ok size_of_constant
        | Init_account_result {storage_size; _} -> Ok storage_size
        | Update_consensus_key_result _ -> Ok Z.zero
        | Sc_rollup_execute_outbox_message_result {paid_storage_size_diff; _}
        | Transfer_ticket_result {paid_storage_size_diff; _}
        | Zk_rollup_publish_result {paid_storage_size_diff; _}
        | Zk_rollup_update_result {paid_storage_size_diff; _}
        | Transaction_result
            (Transaction_to_zk_rollup_result {paid_storage_size_diff; _}) ->
            Ok paid_storage_size_diff
        | Sc_rollup_originate_result {size; _} -> Ok size
        | Zk_rollup_origination_result {storage_size; _} -> Ok storage_size
        | Transaction_result (Transaction_to_sc_rollup_result _)
        | Legacy_reveal_result _ | Delegation_result _
        | Set_deposits_limit_result _ | Increase_paid_storage_result _
        | Dal_publish_commitment_result _ | Sc_rollup_add_messages_result _
        (* The following Sc_rollup operations have zero storage cost because we
           consider them to be paid in the stake deposit.

           TODO: https://gitlab.com/tezos/tezos/-/issues/2686
           Document why this is safe.
        *)
        | Sc_rollup_cement_result _ | Sc_rollup_publish_result _
        | Sc_rollup_refute_result _ | Sc_rollup_timeout_result _
        | Sc_rollup_recover_bond_result _ ->
            Ok Z.zero)
    | Skipped _ ->
        error_with "Cannot estimate storage of skipped operation"
        (* There must be another error for this to happen, and it should not
           surface (the force mode catches it). *)
    | Failed (_, errs) -> Error (Environment.wrap_tztrace errs)
  in
  let internal_storage_size_diff (type kind)
      (result : kind internal_operation_result) =
    match result with
    | Applied res | Backtracked (res, _) -> (
        match res with
        | ITransaction_result
            (Transaction_to_contract_result
               {paid_storage_size_diff; allocated_destination_contract; _}) ->
            if allocated_destination_contract then
              Ok (Z.add paid_storage_size_diff origination_size)
            else Ok paid_storage_size_diff
        | IOrigination_result {paid_storage_size_diff; _} ->
            Ok (Z.add paid_storage_size_diff origination_size)
        | ITransaction_result
            (Transaction_to_zk_rollup_result {paid_storage_size_diff; _}) ->
            Ok paid_storage_size_diff
        | ITransaction_result (Transaction_to_sc_rollup_result _)
        | IDelegation_result _ | IEvent_result _ ->
            Ok Z.zero)
    | Skipped _ ->
        Ok Z.zero (* there must be another error for this to happen *)
    | Failed (_, errs) -> Error (Environment.wrap_tztrace errs)
  in
  let* storage = storage_size_diff operation_result in
  List.fold_left_e
    (fun acc (Internal_operation_result (_, r)) ->
      let* storage = internal_storage_size_diff r in
      Ok (Z.add acc storage))
    storage
    internal_operation_results

let estimated_storage ~origination_size res =
  let open Result_syntax in
  let rec estimated_storage : type kind. kind contents_result_list -> _ =
    function
    | Single_result (Manager_operation_result _ as res) ->
        estimated_storage_single ~origination_size res
    | Single_result _ -> Ok Z.zero
    | Cons_result (res, rest) ->
        let* storage1 = estimated_storage_single ~origination_size res in
        let* storage2 = estimated_storage rest in
        Ok (Z.add storage1 storage2)
  in
  let* diff = estimated_storage res in
  Ok (Z.max Z.zero diff)

let originated_contracts_single (type kind)
    (Manager_operation_result {operation_result; internal_operation_results; _} :
      kind Kind.manager contents_result) =
  let open Result_syntax in
  let originated_contracts (type kind) (result : kind manager_operation_result)
      =
    match result with
    | Applied res | Backtracked (res, _) -> (
        match res with
        | Transaction_result
            (Transaction_to_contract_result {originated_contracts; _})
        | Origination_result {originated_contracts; _} ->
            Ok originated_contracts
        | Transaction_result
            ( Transaction_to_sc_rollup_result _
            | Transaction_to_zk_rollup_result _ )
        | Register_global_constant_result _ | Legacy_reveal_result _
        | Init_account_result _ | Delegation_result _
        | Set_deposits_limit_result _ | Update_consensus_key_result _
        | Increase_paid_storage_result _ | Transfer_ticket_result _
        | Dal_publish_commitment_result _ | Sc_rollup_originate_result _
        | Sc_rollup_add_messages_result _ | Sc_rollup_cement_result _
        | Sc_rollup_publish_result _ | Sc_rollup_refute_result _
        | Sc_rollup_timeout_result _ | Sc_rollup_execute_outbox_message_result _
        | Sc_rollup_recover_bond_result _ | Zk_rollup_origination_result _
        | Zk_rollup_publish_result _ | Zk_rollup_update_result _ ->
            return_nil)
    | Skipped _ ->
        error_with "Cannot know originated contracts of skipped operation"
        (* There must be another error for this to happen, and it should not
           surface (the force mode catches it). *)
    | Failed (_, errs) -> Error (Environment.wrap_tztrace errs)
  in
  let internal_originated_contracts (type kind)
      (result : kind internal_operation_result) =
    match result with
    | Applied res | Backtracked (res, _) -> (
        match res with
        | ITransaction_result
            (Transaction_to_contract_result {originated_contracts; _})
        | IOrigination_result {originated_contracts; _} ->
            Ok originated_contracts
        | ITransaction_result
            ( Transaction_to_sc_rollup_result _
            | Transaction_to_zk_rollup_result _ )
        | IDelegation_result _ | IEvent_result _ ->
            return_nil)
    | Skipped _ ->
        return_nil (* there must be another error for this to happen *)
    | Failed (_, errs) -> Error (Environment.wrap_tztrace errs)
  in
  let* contracts = originated_contracts operation_result in
  let contracts = List.rev contracts in
  List.fold_left_e
    (fun acc (Internal_operation_result (_, r)) ->
      let* contracts = internal_originated_contracts r in
      Ok (List.rev_append contracts acc))
    contracts
    internal_operation_results

let rec originated_contracts : type kind. kind contents_result_list -> _ =
  let open Result_syntax in
  function
  | Single_result (Manager_operation_result _ as res) ->
      let* l = originated_contracts_single res in
      return @@ List.rev l
  | Single_result _ -> return_nil
  | Cons_result (res, rest) ->
      let* contracts1 = originated_contracts_single res in
      let* contracts2 = originated_contracts rest in
      Ok (List.rev_append contracts1 contracts2)

let estimated_storage_single ~force ~origination_size result =
  match estimated_storage_single ~origination_size result with
  | Error _ when force -> Ok Z.zero
  | res -> res

let estimated_storage ~force ~origination_size result =
  match estimated_storage ~origination_size result with
  | Error _ when force -> Ok Z.zero
  | res -> res

(* When --force is used, we don't want [originated_contracts] to fail as
   it would stop the client before the injection of the operation. *)
let originated_contracts ~force results =
  match originated_contracts results with
  | Error _ when force -> Result_syntax.return_nil
  | e -> e

let detect_script_failure : type kind. kind operation_metadata -> _ =
  let open Result_syntax in
  let rec detect_script_failure : type kind. kind contents_result_list -> _ =
    let detect_script_failure_single (type kind)
        (Manager_operation_result
           {operation_result; internal_operation_results; _} :
          kind Kind.manager contents_result) =
      let detect_script_failure (type kind)
          (result : (kind, _, _) operation_result) =
        match result with
        | Applied _ -> return_unit
        | Skipped _ -> assert false
        | Backtracked (_, None) ->
            (* there must be another error for this to happen *)
            return_unit
        | Backtracked (_, Some errs) ->
            record_trace
              (error_of_fmt "The transfer simulation failed.")
              (Error (Environment.wrap_tztrace errs))
        | Failed (_, errs) ->
            record_trace
              (error_of_fmt "The transfer simulation failed.")
              (Error (Environment.wrap_tztrace errs))
      in
      let* () = detect_script_failure operation_result in
      List.iter_e
        (fun (Internal_operation_result (_, r)) -> detect_script_failure r)
        internal_operation_results
    in
    function
    | Single_result (Manager_operation_result _ as res) ->
        detect_script_failure_single res
    | Single_result _ -> return_unit
    | Cons_result (res, rest) ->
        let* () = detect_script_failure_single res in
        detect_script_failure rest
  in
  fun {contents} -> detect_script_failure contents

let signature_size_of_algo : Signature.algo -> int = function
  | Ed25519 -> Signature.Ed25519.size
  | Secp256k1 -> Signature.Secp256k1.size
  | P256 -> Signature.P256.size
  | Bls ->
      (* BLS signatures in operations are encoded with 2 extra bytes: a [ff]
         prefix and a tag [03]. *)
      Signature.Bls.size + 2
  | Mldsa44 ->
      (* ML-DSA-44 signatures in operations are encoded with 2 extra bytes: a
         [ff] prefix and a tag [04]. *)
      Signature.Mldsa44.size + 2
  | Slhdsa ->
      (* SLH-DSA signatures in operations are encoded with 2 extra bytes: a
         [ff] prefix and a tag [05]. *)
      Signature.Slhdsa.size + 2
  | Bls48 ->
      (* BLS48-581 signatures in operations are encoded with 2 extra bytes: a
         [ff] prefix and a tag [0d]. *)
      Signature.Bls48.size + 2

(* Encoded size of the signature slot, by envelope shape. [Signature_alone]
   is the flat algo signature. A named key ([For_auth], with an
   authenticator hash) adds a trailing contents element: a [0xfe] tag, a
   case byte, the authenticator hash, the key name (one length byte), an
   option tag for the signature prefix and, for schemes with one, the prefix
   (a scheme tag and the bytes beyond the 64-byte suffix); then the 64-byte
   suffix. *)
let op_signature_size ?authenticator_hash ?for_auth_key_name signature_algo =
  match authenticator_hash with
  | None -> signature_size_of_algo signature_algo
  | Some _ ->
      let key_name =
        Option.value
          for_auth_key_name
          ~default:Authenticator_repr.default_key_name
      in
      let hash_size = Authenticator_repr.Hash.size in
      let signature_size =
        match signature_algo with
        | Ed25519 | Secp256k1 | P256 -> signature_size_of_algo signature_algo
        | Bls | Mldsa44 | Slhdsa | Bls48 ->
            (* Without the [0xff] tag of a plain prefixed signature: only
               its scheme tag. *)
            signature_size_of_algo signature_algo - 1
      in
      signature_size + 4 + String.length key_name + hash_size

let signed_operation_fits ~unsigned_length ~signature_size =
  Compare.Int.(
    unsigned_length + signature_size <= Constants.max_operation_data_length)

(* Every signing scheme. Extension point: a new scheme is added here. *)
let signature_algos : Signature.algo list =
  Signature.[Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48]

(* The largest signature of an operation which can fit in an operation: a
   named-key signature with an authenticator hash and the longest key name,
   by the scheme with the largest signatures among those whose signatures
   fit in an operation of the maximal size. *)
let max_op_signature_size =
  List.fold_left
    (fun largest algo ->
      let signature_size =
        op_signature_size
          ~authenticator_hash:(Bytes.make Authenticator_repr.Hash.size '\000')
          ~for_auth_key_name:
            (String.make Authenticator_repr.max_key_name_bytes ' ')
          algo
      in
      if signed_operation_fits ~unsigned_length:0 ~signature_size then
        max largest signature_size
      else largest)
    0
    signature_algos

let algo_of_public_key : Signature.public_key -> Signature.algo = function
  | Ed25519 _ -> Ed25519
  | Secp256k1 _ -> Secp256k1
  | P256 _ -> P256
  | Bls _ -> Bls
  | Mldsa44 _ -> Mldsa44
  | Slhdsa _ -> Slhdsa
  | Bls48 _ -> Bls48

(* The scheme of the key of the address [pkh]. Extension point: the hash of
   a key of a scheme with parameter sets does not tell its parameter set,
   read from the key: from [wallet_key ()], the key which signs (also before
   it is revealed), or else from [revealed_key ()]. *)
let address_key_algo ~wallet_key:_ ~revealed_key:_
    (pkh : Signature.public_key_hash) =
  let open Lwt_result_syntax in
  match pkh with
  | Ed25519 _ -> return_some Signature.Ed25519
  | Secp256k1 _ -> return_some Signature.Secp256k1
  | P256 _ -> return_some Signature.P256
  | Bls _ -> return_some Signature.Bls
  | Mldsa44 _ -> return_some Signature.Mldsa44
  | Slhdsa _ -> return_some Signature.Slhdsa
  | Bls48 _ -> return_some Signature.Bls48

let signature_reserve ?authenticator_hash ?for_auth_key_name algo =
  match algo with
  | None -> max_op_signature_size
  | Some algo ->
      min
        max_op_signature_size
        (op_signature_size ?authenticator_hash ?for_auth_key_name algo)

(* This value is used as a safety guard for gas limit. *)
let default_safety_guard = Gas.Arith.(integral_of_int_exn 100)

(* The entrypoints of the keyring of a stateful account, called on its
   address: the admin entrypoints of the keyring dispatched by [Apply] (its
   [is_admin_entrypoint]), to be kept in sync with them. *)
let keyring_entrypoints = ["set_keys"; "add_key"; "remove_key"]

(* Transfers to implicit accounts have an exactly-predictable gas cost, as
   do the staking pseudo-operations ([stake], [unstake], [finalize_unstake],
   [set_delegate_parameters]) on implicit accounts, so they need no safety
   guard. The entrypoints of the keyring of a stateful account, also called
   on its address, run the keyring, whose cost at application can exceed
   the simulation's: they keep the safety guard. *)
let default_safety_guard_of_operation (type kind)
    (operation : kind manager_operation) =
  match operation with
  | Transaction {destination = Implicit _; entrypoint; _} ->
      if
        List.mem
          ~equal:String.equal
          (Entrypoint.to_string entrypoint)
          keyring_entrypoints
      then default_safety_guard
      else Gas.Arith.zero
  | Reveal _ | Delegation _ | Set_deposits_limit _ | Increase_paid_storage _ ->
      Gas.Arith.zero
  | _ -> default_safety_guard

(*

   {2 High-level description of the automatic gas patching algorithm}

   When the user wants to inject a list of operations, some of which
   might have unspecified gas, fees or storage limit, the client
   performs a {e simulation} to estimate those limits and assign
   sensible values to them.

   The simulation works as follows:
   1. limits are assigned to dummy, high values to ensure that the operations
      can be simulated
      - 1.a) when a list of operations is partially specified, the algorithm
        allocates to each unspecified operation an equal portion of the
        maximum gas per block minus the gas consumed by the operations that
        do specify their limit
   2. the algorithm retrieves the effectively consumed gas and storage from the
      receipt
   3. the algorithm assigns slight over-approximations to the operation
   4. a default fee is computed and set

*)

let may_patch_limits (type kind) (cctxt : #Protocol_client_context.full)
    ~fee_parameter ~signature_algo ?authenticator_hash ?for_auth_key_name ~chain
    ~block ?successor_level ?branch ?(force = false) ?(simulation = false)
    ?safety_guard
    (annotated_contents : kind Annotated_manager_operation.annotated_list) :
    kind Kind.manager contents_list tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* () =
    Tezos_client_base.Client_confirmations.wait_for_bootstrapped cctxt
  in
  let* {
         parametric =
           {
             hard_gas_limit_per_operation;
             hard_gas_limit_per_block;
             hard_storage_limit_per_operation;
             origination_size;
             cost_per_byte;
             _;
           };
         _;
       } =
    Alpha_services.Constants.all cctxt (chain, block)
  in
  let user_gas_limit_needs_patching user_gas_limit =
    Limit.fold user_gas_limit ~unknown:true ~known:(fun user_gas_limit ->
        Gas.Arith.(
          user_gas_limit < zero || hard_gas_limit_per_operation < user_gas_limit))
  in
  let user_storage_limit_needs_patching user_storage_limit =
    Limit.fold
      user_storage_limit
      ~unknown:true
      ~known:(fun user_storage_limit ->
        Z.Compare.(
          user_storage_limit < Z.zero
          || hard_storage_limit_per_operation < user_storage_limit))
  in
  let gas_patching_stats (Annotated_manager_operation.Manager_info c)
      need_patching gas_consumed =
    if user_gas_limit_needs_patching c.gas_limit then
      (need_patching + 1, gas_consumed)
    else
      ( need_patching,
        Gas.Arith.add
          gas_consumed
          (Limit.value ~when_unknown:Gas.Arith.zero c.gas_limit) )
  in
  let rec gas_patching_stats_list : type kind.
      kind Annotated_manager_operation.annotated_list ->
      int ->
      Gas.Arith.integral ->
      int * Gas.Arith.integral =
   fun op need_patching gas_consumed ->
    match op with
    | Single_manager minfo ->
        gas_patching_stats minfo need_patching gas_consumed
    | Cons_manager (minfo, rest) ->
        let need_patching, gas_consumed =
          gas_patching_stats minfo need_patching gas_consumed
        in
        gas_patching_stats_list rest need_patching gas_consumed
  in
  let gas_limit_per_patched_op =
    let need_gas_patching, gas_consumed =
      gas_patching_stats_list annotated_contents 0 Gas.Arith.zero
    in
    if need_gas_patching = 0 then hard_gas_limit_per_operation
    else
      let remaining_gas = Gas.Arith.sub hard_gas_limit_per_block gas_consumed in
      let average_per_operation_gas =
        Gas.Arith.integral_exn
        @@ Z.div
             (Gas.Arith.integral_to_z remaining_gas)
             (Z.of_int need_gas_patching)
      in
      Gas.Arith.min hard_gas_limit_per_operation average_per_operation_gas
  in
  let may_need_patching_single : type kind.
      kind Annotated_manager_operation.t ->
      kind Annotated_manager_operation.t option =
   fun op ->
    match op with
    | Manager_info c ->
        let needs_patching =
          Limit.is_unknown c.fee
          || user_gas_limit_needs_patching c.gas_limit
          || user_storage_limit_needs_patching c.storage_limit
        in
        if not needs_patching then None
        else
          (* Set limits for simulation purposes *)
          let gas_limit =
            if user_gas_limit_needs_patching c.gas_limit then
              Limit.known gas_limit_per_patched_op
            else c.gas_limit
          in
          let storage_limit =
            if user_storage_limit_needs_patching c.storage_limit then
              Limit.known hard_storage_limit_per_operation
            else c.storage_limit
          in
          let fee = Limit.value ~when_unknown:Tez.zero c.fee in
          Some
            (Manager_info
               {c with gas_limit; storage_limit; fee = Limit.known fee})
  in
  let may_need_patching ops =
    let rec loop : type kind.
        kind Annotated_manager_operation.annotated_list ->
        kind Annotated_manager_operation.annotated_list option = function
      | Single_manager annotated_op ->
          Option.map (fun op -> Annotated_manager_operation.Single_manager op)
          @@ may_need_patching_single annotated_op
      | Cons_manager (annotated_op, rest) -> (
          let annotated_op_opt = may_need_patching_single annotated_op in
          let rest_opt = loop rest in
          match (annotated_op_opt, rest_opt) with
          | None, None -> None
          | _ ->
              let op = Option.value ~default:annotated_op annotated_op_opt in
              let rest = Option.value ~default:rest rest_opt in
              Some (Cons_manager (op, rest)))
    in
    loop ops
  in
  (*
    The recursion here handles the case where an increased fee might increase the
    size of the operation, and so require a recalculation of the gas costs.
    Rationale for termination:
    - the fee for size increases linearly with the size of the operation.
    - however, when the size of the operation increase to make space for an
      increased fee, the amount of new fee that can be added without increasing
      the size of the block again increases exponentially.
    - hence, there will eventually be a increase of size that will fit any new
      fee without having to increase the size of the operation again.
  *)
  let rec patch_fee : type kind. first:bool -> kind contents -> kind contents =
   fun ~first -> function
     | Manager_operation c as op -> (
         let size =
           if first then
             (WithExceptions.Option.get ~loc:__LOC__
             @@ Data_encoding.Binary.fixed_length
                  Tezos_base.Operation.shell_header_encoding)
             + Data_encoding.Binary.length
                 Operation.contents_encoding
                 (Contents op)
             + op_signature_size
                 ?authenticator_hash
                 ?for_auth_key_name
                 signature_algo
           else
             Data_encoding.Binary.length
               Operation.contents_encoding
               (Contents op)
         in
         let minimal_fees_in_nanotez =
           Q.mul
             (Q.of_int64 (Tez.to_mutez fee_parameter.minimal_fees))
             (Q.of_int 1000)
         in
         let minimal_fees_for_gas_in_nanotez =
           (* [Some] after [resolve_fee_parameter_from_mempool]; uses
              default if called before resolution. *)
           Q.mul
             (Option.value
                ~default:Plugin.Mempool.default_minimal_nanotez_per_gas_unit
                fee_parameter.minimal_nanotez_per_gas_unit)
             (Q.of_bigint @@ Gas.Arith.integral_to_z c.gas_limit)
         in
         let minimal_fees_for_size_in_nanotez =
           (* minimal_nanotez_per_byte is guaranteed to be [Some] after
              [resolve_fee_parameter_from_mempool]. *)
           Q.mul
             (Option.value
                ~default:Plugin.Mempool.default_minimal_nanotez_per_byte
                fee_parameter.minimal_nanotez_per_byte)
             (Q.of_int size)
         in
         let fees_in_nanotez =
           Q.add minimal_fees_in_nanotez
           @@ Q.add
                minimal_fees_for_gas_in_nanotez
                minimal_fees_for_size_in_nanotez
         in
         let fees_in_mutez = z_mutez_of_q_nanotez fees_in_nanotez in
         match Tez.of_mutez (Z.to_int64 fees_in_mutez) with
         | None -> assert false
         | Some fee ->
             if Tez.(fee <= c.fee) then op
             else patch_fee ~first (Manager_operation {c with fee}))
     | c -> c
  in
  let patch : type kind.
      first:bool ->
      kind Annotated_manager_operation.t * kind Kind.manager contents_result ->
      kind Kind.manager contents tzresult Lwt.t =
   fun ~first -> function
     | (Manager_info c as op), (Manager_operation_result _ as result) ->
         let* op =
           if user_gas_limit_needs_patching c.gas_limit then
             let*! gas = Lwt.return (estimated_gas_single result) in
             match gas with
             | Error _ when force ->
                 (* When doing a simulation, set gas to the maximum possible value
                   so as to not change the error. When force injecting a failing
                   operation, set gas to zero to not pay fees for this
                   operation. *)
                 let gas =
                   if simulation then gas_limit_per_patched_op
                   else Gas.Arith.zero
                 in
                 return
                   (Annotated_manager_operation.set_gas_limit
                      (Limit.known gas)
                      op)
             | Error _ as res -> Lwt.return res
             | Ok gas ->
                 if Gas.Arith.(gas = zero) then
                   let*! () = cctxt#message "Estimated gas: none" in
                   return
                     (Annotated_manager_operation.set_gas_limit
                        (Limit.known Gas.Arith.zero)
                        op)
                 else
                   let default_safety_guard =
                     default_safety_guard_of_operation c.operation
                   in
                   let safety_guard =
                     Option.value safety_guard ~default:default_safety_guard
                   in
                   let*! () =
                     cctxt#message
                       "Estimated gas: %a units (will add %a for safety)"
                       Gas.Arith.pp
                       gas
                       Gas.Arith.pp
                       safety_guard
                   in
                   let safe_gas = Gas.Arith.(add (ceil gas) safety_guard) in
                   let patched_gas =
                     Gas.Arith.min safe_gas hard_gas_limit_per_operation
                   in
                   return
                     (Annotated_manager_operation.set_gas_limit
                        (Limit.known patched_gas)
                        op)
           else return op
         in
         let* op =
           if user_storage_limit_needs_patching c.storage_limit then
             let*? storage =
               estimated_storage_single
                 ~origination_size:(Z.of_int origination_size)
                 ~force
                 result
             in
             if Z.equal storage Z.zero then
               let*! () = cctxt#message "Estimated storage: no bytes added" in
               return
                 (Annotated_manager_operation.set_storage_limit
                    (Limit.known Z.zero)
                    op)
             else
               let*! () =
                 cctxt#message
                   "Estimated storage: %s bytes added (will add 20 for safety)"
                   (Z.to_string storage)
               in
               let storage_limit =
                 Z.min
                   (Z.add storage (Z.of_int 20))
                   hard_storage_limit_per_operation
               in
               return
                 (Annotated_manager_operation.set_storage_limit
                    (Limit.known storage_limit)
                    op)
           else return op
         in
         if Limit.is_unknown c.fee then
           (* Setting a dummy fee is required for converting to manager op *)
           let op =
             Annotated_manager_operation.set_fee (Limit.known Tez.zero) op
           in
           let*? cm = Annotated_manager_operation.manager_from_annotated op in
           return (patch_fee ~first cm)
         else Lwt.return (Annotated_manager_operation.manager_from_annotated op)
  in
  let rec patch_list : type kind.
      bool ->
      kind Annotated_manager_operation.annotated_list ->
      kind Kind.manager contents_result_list ->
      kind Kind.manager contents_list tzresult Lwt.t =
   fun first annotated_list result_list ->
    match (annotated_list, result_list) with
    | Single_manager annotated, Single_result res ->
        let* op = patch ~first (annotated, res) in
        return (Single op)
    | Cons_manager (annotated, annotated_rest), Cons_result (res, res_rest) ->
        let* op = patch ~first (annotated, res) in
        let* rest = patch_list false annotated_rest res_rest in
        return (Cons (op, rest))
    | _ -> assert false
  in
  match may_need_patching annotated_contents with
  | Some annotated_for_simulation ->
      let*? contents_for_simulation =
        Annotated_manager_operation.manager_list_from_annotated
          annotated_for_simulation
      in
      let* _, _, result =
        simulate
          cctxt
          ~chain
          ~block
          ?successor_level
          ?branch
          ?key_name:for_auth_key_name
          contents_for_simulation
      in
      let* () =
        match detect_script_failure result with
        | Ok () -> return_unit
        | Error _ ->
            let*! () =
              cctxt#message
                "@[<v 2>This simulation failed:@,%a@]"
                Operation_result.pp_operation_result
                (contents_for_simulation, result.contents)
            in
            return_unit
      in
      let* () =
        let*? storage =
          estimated_storage
            ~origination_size:(Z.of_int origination_size)
            ~force
            result.contents
        in
        let*? burn =
          Environment.wrap_tzresult Tez.(cost_per_byte *? Z.to_int64 storage)
        in
        if Tez.(burn > fee_parameter.burn_cap) then
          let*! () =
            cctxt#error
              "The operation will burn %s%a which is higher than the \
               configured burn cap (%s%a).@\n\
              \ Use `--burn-cap %a` to emit this operation."
              Operation_result.tez_sym
              Tez.pp
              burn
              Operation_result.tez_sym
              Tez.pp
              fee_parameter.burn_cap
              Tez.pp
              burn
          in
          exit 1
        else return_unit
      in
      patch_list true annotated_contents result.contents
  | None ->
      Lwt.return
        (Annotated_manager_operation.manager_list_from_annotated
           annotated_contents)

let tenderbake_finality_confirmations = 1

let tenderbake_adjust_confirmations (cctxt : #Client_context.full) =
  let open Lwt_result_syntax in
  function
  | None -> Lwt.return_none
  | Some cli_confirmations ->
      if cli_confirmations > tenderbake_finality_confirmations then
        let*! () =
          cctxt#message
            "Tenderbake needs at most %d confirmations for finality (%d \
             given). Using %d confirmations."
            tenderbake_finality_confirmations
            cli_confirmations
            tenderbake_finality_confirmations
        in
        Lwt.return_some tenderbake_finality_confirmations
      else Lwt.return_some cli_confirmations

(* For Tenderbake we restrain the interval of confirmations to be [0,
   tenderbake_finality_confirmations]

   Any value greater than the tenderbake_finality_confirmations is treated as if it
   were tenderbake_finality_confirmations.
*)
let inject_operation_internal (type kind) cctxt ~chain ~block ?confirmations
    ?(dry_run = false) ?(simulation = false) ?(force = false) ?successor_level
    ?branch ?src_sk ?key_name ?authenticator_hash ?verbose_signing
    ?fee_parameter (contents : kind contents_list) =
  let open Lwt_result_syntax in
  let* _oph, op, result =
    if simulation then
      simulate cctxt ~chain ~block ?successor_level ?branch ?key_name contents
    else
      preapply
        cctxt
        ~chain
        ~block
        ?fee_parameter
        ?verbose_signing
        ?branch
        ?src_sk
        ?key_name
        ?authenticator_hash
        contents
  in
  let* () =
    match detect_script_failure result with
    | Ok () -> return_unit
    | Error _ as res ->
        let*! () =
          cctxt#message
            "@[<v 2>This simulation failed (force = %b):@,%a@]"
            force
            Operation_result.pp_operation_result
            (op.protocol_data.contents, result.contents)
        in
        if force then return_unit else Lwt.return res
  in
  let bytes =
    Data_encoding.Binary.to_bytes_exn Operation.encoding (Operation.pack op)
  in
  if dry_run || simulation then
    let oph = Operation_hash.hash_bytes [bytes] in
    let*! () =
      cctxt#message
        "@[<v 0>Operation: 0x%a@,Operation hash is '%a'@]"
        Hex.pp
        (Hex.of_bytes bytes)
        Operation_hash.pp
        oph
    in
    let*! () =
      cctxt#message
        "@[<v 2>Simulation result:@,%a@]"
        Operation_result.pp_operation_result
        (op.protocol_data.contents, result.contents)
    in
    return (oph, op, result.contents)
  else
    let* oph = Shell_services.Injection.operation cctxt ~chain bytes in
    let*! () = cctxt#message "Operation successfully injected in the node." in
    let*! () = cctxt#message "Operation hash is '%a'" Operation_hash.pp oph in
    (* Adjust user-provided confirmations with respect to Alpha protocol finality properties *)
    let*! confirmations = tenderbake_adjust_confirmations cctxt confirmations in
    let* result =
      match confirmations with
      | None ->
          let*! () =
            cctxt#message
              "@[<v 0>NOT waiting for the operation to be included.@,\
               Use command@,\
              \  octez-client wait for %a to be included --confirmations %d \
               --branch %a@,\
               and/or an external block explorer to make sure that it has been \
               included.@]"
              Operation_hash.pp
              oph
              tenderbake_finality_confirmations
              Block_hash.pp
              op.shell.branch
          in
          return result
      | Some confirmations -> (
          let*! () =
            cctxt#message "Waiting for the operation to be included..."
          in
          let* h, i, j =
            Client_confirmations.wait_for_operation_inclusion
              ~branch:op.shell.branch
              ~confirmations
              cctxt
              ~chain
              oph
          in
          let* op' =
            Alpha_block_services.Operations.operation
              cctxt
              ~chain
              ~block:(`Hash (h, 0))
              i
              j
          in
          match op'.receipt with
          | Empty -> failwith "Internal error: pruned metadata."
          | Too_large -> failwith "Internal error: too large metadata."
          | Receipt No_operation_metadata ->
              let*! () =
                cctxt#message
                  "The operation metadata was not stored because it was too \
                   big, thus the failure to display the receipt."
              in
              failwith "Internal error: unexpected receipt."
          | Receipt (Operation_metadata receipt) -> (
              match Apply_results.kind_equal_list contents receipt.contents with
              | Some Apply_results.Eq ->
                  return (receipt : kind operation_metadata)
              | None -> failwith "Internal error: unexpected receipt."))
    in
    let*! () =
      cctxt#message
        "@[<v 2>This sequence of operations was run:@,%a@]"
        Operation_result.pp_operation_result
        (op.protocol_data.contents, result.contents)
    in
    let*? contracts = originated_contracts result.contents ~force in
    let*! () =
      List.iter_s
        (fun c ->
          cctxt#message "New contract %a originated." Contract_hash.pp c)
        contracts
    in
    let*! () =
      match confirmations with
      | None -> Lwt.return_unit
      | Some number ->
          if number >= tenderbake_finality_confirmations then
            cctxt#message
              "The operation was included in a block %d blocks ago."
              number
          else
            cctxt#message
              "@[<v 0>The operation has only been included %d blocks ago.@,\
               We recommend to wait more.@,\
               Use command@,\
              \  octez-client wait for %a to be included --confirmations %d \
               --branch %a@,\
               and/or an external block explorer.@]"
              number
              Operation_hash.pp
              oph
              tenderbake_finality_confirmations
              Block_hash.pp
              op.shell.branch
    in
    return (oph, op, result.contents)

let inject_operation (type kind) cctxt ~chain ~block ?confirmations
    ?(dry_run = false) ?(simulation = false) ?successor_level ?branch ?src_sk
    ?key_name ?authenticator_hash ?verbose_signing ?fee_parameter
    (contents : kind contents_list) =
  let open Lwt_result_syntax in
  let* () =
    Tezos_client_base.Client_confirmations.wait_for_bootstrapped cctxt
  in
  let* oph, op, result =
    inject_operation_internal
      cctxt
      ~chain
      ~block
      ?confirmations
      ~dry_run
      ~simulation
      ?successor_level
      ?branch
      ?src_sk
      ?key_name
      ?authenticator_hash
      ?verbose_signing
      ?fee_parameter
      (contents : kind contents_list)
  in
  return (oph, op.protocol_data.contents, result)

let prepare_manager_operation ~fee ~gas_limit ~storage_limit operation =
  Annotated_manager_operation.Manager_info
    {source = None; fee; gas_limit; storage_limit; counter = None; operation}

let reveal_error_message =
  "Requested operation requires to perform a public key revelation beforehand.\n\
   This cannot be done automatically when a custom fee or storage limit is \
   given.\n\
   If you wish to use a custom fee or storage limit, please first perform the \
   reveal operation separately using the dedicated command.\n\
   Otherwise, please do not specify custom fee or storage parameters."

let reveal_error (cctxt : #Protocol_client_context.full) =
  cctxt#error "%s" reveal_error_message

(* This function first gets the pending operations in the prevalidator. Then,
   it filters those that have an applied status from the given src. *)
let pending_applied_operations_of_source (cctxt : #full) chain src :
    packed_contents_list list Lwt.t =
  (* TODO: https://gitlab.com/tezos/tezos/-/issues/2273
     Be able to get pending/validated operation of an implicit account.
  *)
  let open Lwt_result_syntax in
  let*! ops_opt =
    Alpha_block_services.Mempool.pending_operations cctxt ~chain ()
  in
  match ops_opt with
  | Error e ->
      let*! () =
        cctxt#error
          "Error while fetching pending operations: %a@."
          Error_monad.pp_print_trace
          e
      in
      exit 1
  | Ok ops ->
      Lwt.return
      @@ List.fold_left
           (fun acc (_oph, {protocol_data = Operation_data {contents; _}; _}) ->
             match contents with
             | Single (Manager_operation {source; _} as _op)
               when Implicit_account_repr.(source = src) ->
                 Contents_list contents :: acc
             | Cons (Manager_operation {source; _}, _rest) as _op
               when Implicit_account_repr.(source = src) ->
                 Contents_list contents :: acc
             | _ -> acc)
           []
           ops.Alpha_block_services.Mempool.validated

(* Given the gas and fee of an applied operation in the mempool, and the
   estimated gas of a new operation to inject, this function returns
   the amount of fee to put in the new operation to be able to replace
   the one already in the mempool *)
let compute_replacement_fees =
  let open Lwt_result_syntax in
  let q_fee_from_tez f = Tez.to_mutez f |> Z.of_int64 |> Q.of_bigint in
  let q_gas g = Gas.Arith.integral_to_z g |> Q.of_bigint in
  fun (cctxt : #full) old_op_fee old_op_gas new_op_gas ->
    (* convert quantities to rationals *)
    let old_op_fee = q_fee_from_tez old_op_fee in
    let old_op_gas = q_gas old_op_gas in
    let new_op_gas = q_gas new_op_gas in

    (* compute the fee / gas ratio of the old operation *)
    let old_op_ratio = Q.div old_op_fee old_op_gas in

    (* compute the equivalent (proportional) in fees of the new operation using
       the old operation's ratio *)
    let proportional_fee = Q.mul old_op_ratio new_op_gas in

    (* Fees cannot be smaller than estimated fees of the old or new op *)
    let max_fee = Q.max proportional_fee old_op_fee in

    (* TODO: https://gitlab.com/tezos/tezos/-/issues/2274
       Get the factor 1.05% from the plugin via an RPC *)
    let repl_q_fee = Q.mul max_fee (Q.make (Z.of_int 105) (Z.of_int 100)) in
    let repl_z_fee = Z.cdiv (Q.num repl_q_fee) (Q.den repl_q_fee) in
    try
      match Z.to_int64 repl_z_fee |> Tez.of_mutez with
      | Some replacement_fee -> Lwt.return replacement_fee
      | None ->
          let*! () =
            cctxt#error "Tez underflow while computing replacement fee@."
          in
          exit 1
    with Z.Overflow ->
      let*! () = cctxt#error "Tez overflow while computing replacement fee@." in
      exit 1

(* Given an operation to inject whose gas and fee are set, and the amount
   of fee the operation should pay to replace an existing applied operation
   in the mempool, this function computes the delta "replacement fee -
   operation's fee" and adds it to the operation. *)
let bump_manager_op_fee =
  (* Internal function to bump the fee of a manager operation by a delta *)
  let open Lwt_result_syntax in
  let bump_manager (cctxt : #full) delta = function
    | Manager_operation
        {source; fee; counter; operation; gas_limit; storage_limit} ->
        let* fee =
          match Tez.( +? ) fee delta with
          | Error _ ->
              let* () =
                cctxt#error "Tez overflow while computing replacement fee@."
              in
              exit 1
          | Ok new_fee -> return new_fee
        in
        return
        @@ Manager_operation
             {source; fee; counter; operation; gas_limit; storage_limit}
  in
  fun (type kind)
      (cctxt : #full)
      (contents : kind Kind.manager contents_list)
      new_fee
      replacement_fee
      ~user_fee
    ->
    (* We compute delta replacement_fee - new_fee *)
    match Tez.sub_opt replacement_fee new_fee with
    | None ->
        (* This can happen for instance if the user provided fee with
           command-line that are higher than the replacement threshold *)
        Lwt.return_ok contents
    | Some delta ->
        if Tez.equal delta Tez.zero then
          (* This can happen for instance if the user provided fee with
             command-line that are equal to the replacement threshold *)
          Lwt.return_ok contents
        else if Limit.is_unknown user_fee then
          match contents with
          | Single (Manager_operation _ as op) ->
              (* We add the delta to the op in case it's a Single *)
              let* op = bump_manager (cctxt : #full) delta op in
              Lwt.return_ok @@ Single op
          | Cons ((Manager_operation _ as op), rest) ->
              (* We add the delta to the first op in case it's a batch *)
              let* op = bump_manager (cctxt : #full) delta op in
              Lwt.return_ok @@ Cons (op, rest)
        else
          let* () =
            cctxt#error
              "The fee provided by the user is lower than the expected \
               replacement fee. Threshold is %a but got %a.@."
              Tez.pp
              replacement_fee
              Tez.pp
              new_fee
            (* New fee in this case correspond to provided user fee *)
          in
          exit 1

(* Bump the fee of the given operation whose fee have been computed by
   simulation, to be able to replace an existing applied operation in the
   mempool from the same source *)
let replace_operation (type kind) (cctxt : #full) chain source
    (contents : kind Kind.manager contents_list) ~user_fee :
    kind Kind.manager contents_list tzresult Lwt.t =
  let open Lwt_result_syntax in
  let exit_err ~is_new_op e =
    let* () =
      cctxt#error
        "Unexpected error while getting gas and fees of user's %s operation.@.\n\
         Error: %a@."
        (if is_new_op then "new" else "old")
        Error_monad.pp_print_trace
        (Environment.wrap_tztrace e)
    in
    exit 1
  in
  match Contents_list contents |> get_manager_operation_gas_and_fee with
  | Error e -> exit_err ~is_new_op:true e
  | Ok (new_op_fee, new_op_gas) -> (
      let*! contents_list =
        pending_applied_operations_of_source cctxt chain source
      in
      match contents_list with
      | [] ->
          let*! () =
            cctxt#error
              "Cannot replace! No validated manager operation found for %a in \
               mempool@."
              Implicit_account_repr.pp
              source
          in
          exit 1
      | _ :: _ :: _ as l ->
          let*! () =
            cctxt#error
              "More than one validated manager operation found for %a in \
               mempool. Found %d operations.@."
              Implicit_account_repr.pp
              source
              (List.length l)
          in
          exit 1
      | [old_contents] -> (
          get_manager_operation_gas_and_fee old_contents |> function
          | Error e -> exit_err ~is_new_op:false e
          | Ok (old_op_fee, old_op_gas) ->
              let*! delta =
                compute_replacement_fees cctxt old_op_fee old_op_gas new_op_gas
              in
              bump_manager_op_fee cctxt contents new_op_fee ~user_fee delta))

(* TODO: https://gitlab.com/tezos/tezos/-/issues/2276
   https://gitlab.com/tezos/tezos/-/issues/2276 *)
let may_replace_operation (type kind) (cctxt : #full) chain from
    ~replace_by_fees ~user_fee (contents : kind Kind.manager contents_list) :
    kind Kind.manager contents_list tzresult Lwt.t =
  if replace_by_fees then replace_operation cctxt chain from contents ~user_fee
  else (* No replace by fees requested *)
    Lwt.return_ok contents

let apply_specified_options counter op source fee gas_limit storage_limit =
  let open Result_syntax in
  let* op = Annotated_manager_operation.set_source source op in
  let* op = Annotated_manager_operation.set_counter counter op in
  let* op = Annotated_manager_operation.join_fee fee op in
  let* op = Annotated_manager_operation.join_gas_limit gas_limit op in
  Annotated_manager_operation.join_storage_limit storage_limit op

let rec build_contents : type kind.
    Manager_counter.t ->
    kind Annotated_manager_operation.annotated_list ->
    Implicit_account_repr.t ->
    Tez.t Limit.t ->
    Gas.Arith.integral Limit.t ->
    Z.t Limit.t ->
    kind Annotated_manager_operation.annotated_list tzresult =
  let open Result_syntax in
  fun counter op source fee gas_limit storage_limit ->
    match op with
    | Single_manager op ->
        let* op =
          apply_specified_options counter op source fee gas_limit storage_limit
        in
        return (Annotated_manager_operation.Single_manager op)
    | Cons_manager (op, rest) ->
        let* op =
          apply_specified_options counter op source fee gas_limit storage_limit
        in
        let* rest =
          build_contents
            (Manager_counter.succ counter)
            rest
            source
            fee
            gas_limit
            storage_limit
        in
        return (Annotated_manager_operation.Cons_manager (op, rest))

(* An account which is not stateful signs with the key of its address. The
   key given by the caller may have been read when the account was stateful
   (on another branch, before a reorganization): it is checked, so that the
   key of a keyring never signs plain bytes. *)
let check_address_key ~source pk =
  match Implicit_account_repr.to_pkh_opt source with
  | Some pkh
    when Signature.Public_key_hash.equal pkh (Signature.Public_key.hash pk) ->
      Result_syntax.return_unit
  | Some _ | None ->
      error_with
        "%a is not a stateful account, and the given key is not the key of its \
         address (the account may have changed in a reorganization): retry."
        Contract.pp
        (Contract.Implicit source)

let wallet_secret_key cctxt pk =
  let open Lwt_result_syntax in
  let* _alias, wallet_pk, sk =
    Client_keys.get_key cctxt (Signature.Public_key.hash pk)
  in
  if Signature.Public_key.equal wallet_pk pk then return sk
  else
    failwith
      "The wallet holds the key %a, instead of %a, for the hash of the latter: \
       refusing to sign with a stale wallet entry."
      Signature.Public_key.pp
      wallet_pk
      Signature.Public_key.pp
      pk

let wallet_public_key cctxt pkh =
  let open Lwt_result_syntax in
  let* _alias, pk = Client_keys.get_public_key cctxt pkh in
  if Signature.Public_key_hash.equal (Signature.Public_key.hash pk) pkh then
    return pk
  else
    failwith
      "The wallet holds the key %a for %a, which is not its key: a stale \
       wallet entry."
      Signature.Public_key.pp
      pk
      Signature.Public_key_hash.pp
      pkh

type error += Signed_operation_too_large of {size : int; max : int}

let () =
  register_error_kind
    `Permanent
    ~id:"injection.signed_operation_too_large"
    ~title:"Signed operation too large"
    ~description:
      "The operation would exceed the maximal size of an operation once signed."
    ~pp:(fun ppf (size, max) ->
      Format.fprintf
        ppf
        "The operation would be %d bytes long once signed, more than the \
         maximal size of an operation (%d bytes)."
        size
        max)
    Data_encoding.(obj2 (req "size" int31) (req "max" int31))
    (function
      | Signed_operation_too_large {size; max} -> Some (size, max) | _ -> None)
    (fun (size, max) -> Signed_operation_too_large {size; max})

let check_signed_operation_size ~unsigned_length ?authenticator_hash ?key_name
    algo =
  let open Result_syntax in
  let signature_size =
    op_signature_size ?authenticator_hash ?for_auth_key_name:key_name algo
  in
  if signed_operation_fits ~unsigned_length ~signature_size then return_unit
  else
    tzfail
      (Signed_operation_too_large
         {
           size = unsigned_length + signature_size;
           max = Constants.max_operation_data_length;
         })

let inject_manager_operation (cctxt : #full) ~chain ~block ?successor_level
    ?branch ?confirmations ?dry_run ?verbose_signing ?simulation
    ?(check_signed_size = false) ?force ?safety_guard ~source ?key_name ~src_pk
    ~src_sk ~fee ~gas_limit ~storage_limit ?counter ?(replace_by_fees = false)
    ~fee_parameter (type kind)
    (operations : kind Annotated_manager_operation.annotated_list) :
    (Operation_hash.t
    * packed_operation
    * kind Kind.manager contents_list
    * kind Kind.manager contents_result_list)
    tzresult
    Lwt.t =
  let open Lwt_result_syntax in
  let* fee_parameter =
    resolve_fee_parameter_from_mempool cctxt ~chain fee_parameter
  in
  let* counter =
    match counter with
    | None ->
        let* pcounter =
          Plugin.Alpha_services.Contract.counter cctxt (chain, block) source
        in
        let counter = Manager_counter.succ pcounter in
        return counter
    | Some counter -> return counter
  in
  (* Once the authenticator of the source was modified, its operations
     carry and sign the hash of the authenticator. For a stateful account,
     the hash and the keyring are read from the same block: a key rotation
     between two reads of a moving [block] (e.g. the head) would pair the
     hash of one keyring with a key of another. An account which is not
     stateful costs a single read, as before stateful accounts. *)
  let* authenticator_block, authenticator_hash =
    let* authenticator_hash =
      Plugin.Alpha_services.Contract.authenticator_hash
        cctxt
        (chain, block)
        source
    in
    match authenticator_hash with
    | None -> return (block, None)
    | Some _ ->
        let* authenticator_block =
          let+ hash = Alpha_block_services.hash cctxt ~chain ~block () in
          `Hash (hash, 0)
        in
        let+ authenticator_hash =
          Plugin.Alpha_services.Contract.authenticator_hash
            cctxt
            (chain, authenticator_block)
            source
        in
        (authenticator_block, authenticator_hash)
  in
  let init_account_storage =
    match operations with
    | Single_manager
        (Manager_info {operation = Init_account {initial_keyring; _}; _})
    | Cons_manager
        (Manager_info {operation = Init_account {initial_keyring; _}; _}, _) ->
        Some initial_keyring
    | Single_manager _ | Cons_manager _ -> None
  in
  let*? authenticator_hash =
    batch_authenticator_hash
      ~source
      ~stored:authenticator_hash
      ~init_account_storage
  in
  let* manager_key_opt =
    (* A stateful account (with an authenticator hash), or a tza account
       (committed by its [Init_account], supplied by the caller), must
       never have a [Reveal] prepended; its keyring may have no [default]
       key, hence no manager key. Short-circuit to the no-reveal path. *)
    if Implicit_account_repr.is_tza source || Option.is_some authenticator_hash
    then return_some ()
    else
      let+ mk =
        Plugin.Alpha_services.Contract.manager_key cctxt (chain, block) source
      in
      Option.map (fun (_ : Signature.public_key) -> ()) mk
  in
  (* Assumes that a Reveal operation only appears as the first of a batch *)
  let reveal_opt =
    match operations with
    | Single_manager (Manager_info {operation = Reveal reveal; _})
    | Cons_manager (Manager_info {operation = Reveal reveal; _}, _) ->
        Some reveal
    | _ -> None
  in
  let reveal_status =
    match (manager_key_opt, reveal_opt) with
    | Some _, Some _ ->
        (* The op claims to be revealing an already-revealed account.
           Deliberate choice: unlike earlier versions of the client, we do
           not refuse it locally ("The manager key was previously
           revealed"). The protocol rejects it, so the simulation surfaces
           the error; only [--force] (which skips simulation) can inject it,
           and that is the documented meaning of [--force]. A stateful
           account has no manager key to compare with, so a local check
           would need protocol knowledge the client should not duplicate. *)
        `Already_revealed
    | Some _, None -> `Already_revealed
    | None, Some _ -> `Reveal_included
    | None, None -> `Should_add_reveal
  in
  (* Signing key: an implicit account which is not stateful signs with its
     own key (supplied by the caller), with a plain signature. A stateful
     account signs with the key named [key_name] (default: [default]) of
     its on-chain keyring, looked up in the wallet by its hash, and carries
     the authenticator hash. *)
  (* A tza source has no wallet entry of its own — its signing
     keys are the keyring entries. Resolve the [key_name] (or the
     reserved [default]) entry's pk from the keyring — the on-chain one
     ([authenticator_keys] RPC) for an initialized account, or the one
     committed by the head [Init_account]'s own [initial_keyring] when
     the account is being created by this very operation — then find
     the corresponding secret key in the wallet by the pk's hash. *)
  let tza_signing_key () =
    let entry_name =
      Option.value key_name ~default:Authenticator_repr.default_key_name
    in
    let* keyring =
      let payload_keyring =
        Option.map
          (fun initial_keyring ->
            let open Result_syntax in
            let* expr =
              Environment.wrap_tzresult
                (Protocol.Script_repr.force_decode initial_keyring)
            in
            let* proven =
              Environment.wrap_tzresult
                (Protocol.Authenticator.proven_keyring_of_initial_keyring expr)
            in
            return (Protocol.Authenticator.keys_of_proven_keyring proven))
          init_account_storage
      in
      match payload_keyring with
      | Some keys -> Lwt.return keys
      | None -> (
          let* keys_opt =
            Plugin.Alpha_services.Contract.authenticator_keys
              cctxt
              (chain, authenticator_block)
              source
          in
          match keys_opt with
          | Some keys -> return keys
          | None ->
              failwith
                "tza account %s has no authenticator keyring on chain; commit \
                 it first with [init tza account]"
                (Implicit_account_repr.to_b58check source))
    in
    match List.assoc_opt ~equal:String.equal entry_name keyring with
    | None ->
        failwith
          "no key named %S in the keyring of %s"
          entry_name
          (Implicit_account_repr.to_b58check source)
    | Some pk ->
        let* sk = wallet_secret_key cctxt pk in
        return (pk, sk)
  in
  let*? () = check_key_name ~source ~key_name ~authenticator_hash in
  let* pk, sk =
    if Implicit_account_repr.is_tza source then tza_signing_key ()
    else
      match (reveal_status, key_name, authenticator_hash) with
      | `Should_add_reveal, _, _ | _, None, None ->
          (* Unrevealed account, or not stateful: the key of the
             source's address, supplied by the caller (it need not be in the
             wallet, e.g. for stresstests or simulations). *)
          let*? () = check_address_key ~source src_pk in
          return (src_pk, src_sk)
      | _ ->
          (* As for tza accounts: the key named [key_name] (default:
             [default]) of the on-chain keyring, which may have been
             rotated away from the key of the address. *)
          tza_signing_key ()
  in
  let signature_algo = algo_of_public_key pk in
  (* For daemons, which reserve 64 bytes for the signature when batching:
     the operation, once signed (by a large key, e.g. SLH-DSA), must fit in
     an operation. Without RPC: the signature is that of the signing key
     [pk], read above (for a stateful account, from its keyring). *)
  let check_signed_size (type kind) (contents : kind Kind.manager contents_list)
      =
    if check_signed_size then
      let unsigned_length =
        Data_encoding.Binary.length
          Operation.unsigned_encoding
          ( {Tezos_base.Operation.branch = Block_hash.zero},
            Contents_list contents )
      in
      Lwt.return
        (check_signed_operation_size
           ~unsigned_length
           ?authenticator_hash
           ?key_name
           signature_algo)
    else return_unit
  in
  match reveal_status with
  | `Should_add_reveal -> (
      let* () =
        if not (Limit.is_unknown fee && Limit.is_unknown storage_limit) then
          reveal_error cctxt
        else return_unit
      in
      let* () =
        match key_name with
        | None -> return_unit
        | Some _ ->
            failwith
              "Account %a is not revealed yet: its keyring does not exist, the \
               first operation must be signed by the key of its address \
               (without --key-name)."
              Contract.pp
              (Contract.Implicit source)
      in
      let* reveal =
        let* proof =
          match (pk : Signature.public_key) with
          | Bls _ ->
              let* proof = Client_keys.bls_prove_possession cctxt sk in
              return_some proof
          | _ -> return_none
        in
        return (Legacy_reveal {public_key = pk; proof})
      in
      let reveal =
        prepare_manager_operation
          ~fee:Limit.unknown
          ~gas_limit:Limit.unknown
          ~storage_limit:Limit.unknown
          (Reveal reveal)
      in
      let*? reveal = Annotated_manager_operation.set_source source reveal in
      let*? reveal = Annotated_manager_operation.set_counter counter reveal in
      let*? rest =
        build_contents
          (Manager_counter.succ counter)
          operations
          source
          fee
          gas_limit
          storage_limit
      in
      let contents = Annotated_manager_operation.Cons_manager (reveal, rest) in
      let* contents =
        let* contents =
          may_patch_limits
            cctxt
            ~fee_parameter
            ~signature_algo
            ?authenticator_hash
            ?for_auth_key_name:key_name
            ~chain
            ~block
            ?force
            ?simulation
            ?safety_guard
            ?successor_level
            ?branch
            contents
        in
        (may_replace_operation
           cctxt
           chain
           source
           ~replace_by_fees
           ~user_fee:fee)
          contents
      in
      let* () = check_signed_size contents in
      let* oph, op, result =
        inject_operation_internal
          cctxt
          ~chain
          ~block
          ?confirmations
          ?dry_run
          ?simulation
          ?force
          ~fee_parameter
          ?verbose_signing
          ?successor_level
          ?branch
          ~src_sk:sk
          ?key_name
          ?authenticator_hash
          contents
      in
      match pack_contents_list op.protocol_data.contents result with
      | Cons_and_result (_, _, rest) ->
          let second_op, second_result = unpack_contents_list rest in
          return (oph, Operation.pack op, second_op, second_result)
      | _ -> assert false)
  | `Already_revealed | `Reveal_included ->
      let*? contents =
        build_contents counter operations source fee gas_limit storage_limit
      in
      let* contents =
        let* contents =
          may_patch_limits
            cctxt
            ~fee_parameter
            ~signature_algo
            ?authenticator_hash
            ?for_auth_key_name:key_name
            ~chain
            ~block
            ?force
            ?simulation
            ?safety_guard
            ?successor_level
            ?branch
            contents
        in
        (may_replace_operation
           cctxt
           chain
           source
           ~replace_by_fees
           ~user_fee:fee)
          contents
      in
      let* () = check_signed_size contents in
      let* oph, op, result =
        inject_operation_internal
          cctxt
          ~chain
          ~block
          ?confirmations
          ?dry_run
          ?verbose_signing
          ?simulation
          ?force
          ~fee_parameter
          ?successor_level
          ?branch
          ~src_sk:sk
          ?key_name
          ?authenticator_hash
          contents
      in
      return (oph, Operation.pack op, op.protocol_data.contents, result)
