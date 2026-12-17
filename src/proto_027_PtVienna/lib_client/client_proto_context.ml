(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2024 TriliTech <contact@trili.tech>                         *)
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
open Protocol_client_context
open Tezos_micheline
open Client_proto_contracts
open Client_keys
module Alpha_services = Plugin.Alpha_services

let get_balance (rpc : #rpc_context) ~chain ~block contract =
  Alpha_services.Contract.balance rpc (chain, block) contract

let get_staked_balance (rpc : #rpc_context) ~chain ~block contract =
  Alpha_services.Contract.staked_balance rpc (chain, block) contract

let get_full_balance (rpc : #rpc_context) ~chain ~block contract =
  Alpha_services.Contract.full_balance rpc (chain, block) contract

let get_storage (rpc : #rpc_context) ~chain ~block ~unparsing_mode contract =
  Plugin.RPC.Contract.get_storage_normalized
    rpc
    (chain, block)
    ~unparsing_mode
    ~contract

let get_used_storage_space (rpc : #rpc_context) ~chain ~block contract =
  Plugin.RPC.Contract.get_used_storage_space rpc (chain, block) ~contract

let get_paid_storage_space (rpc : #rpc_context) ~chain ~block contract =
  Plugin.RPC.Contract.get_paid_storage_space rpc (chain, block) ~contract

let get_big_map_value (rpc : #rpc_context) ~chain ~block ~unparsing_mode id key
    =
  Plugin.RPC.Big_map.big_map_get_normalized
    rpc
    (chain, block)
    ~unparsing_mode
    id
    key

let get_contract_big_map_value (rpc : #rpc_context) ~chain ~block contract key =
  Alpha_services.Contract.contract_big_map_get_opt
    rpc
    (chain, block)
    contract
    key

let get_script (rpc : #rpc_context) ~chain ~block ~unparsing_mode
    ~normalize_types contract =
  Plugin.RPC.Contract.get_script_normalized
    rpc
    (chain, block)
    ~unparsing_mode
    ~normalize_types
    ~contract

let get_script_hash (rpc : #rpc_context) ~chain ~block contract =
  let open Lwt_result_syntax in
  let* script_opt =
    Alpha_services.Contract.script_opt rpc (chain, block) contract
  in
  Option.map_es
    (fun {Script.code; storage = _} ->
      let*? code = Environment.wrap_tzresult @@ Script_repr.force_decode code in
      let bytes = Data_encoding.Binary.to_bytes_exn Script.expr_encoding code in
      let hash = Script_expr_hash.hash_bytes [bytes] in
      return hash)
    script_opt

let get_contract_ticket_balance (rpc : #rpc_context) ~chain ~block contract key
    =
  Plugin.RPC.Contract.get_ticket_balance rpc (chain, block) contract key

let get_contract_all_ticket_balances (rpc : #rpc_context) ~chain ~block contract
    =
  Plugin.RPC.Contract.get_all_ticket_balances rpc (chain, block) contract

let ticket_balances_encoding = Plugin.RPC.Contract.ticket_balances_encoding

let get_frozen_deposits_limit (rpc : #rpc_context) ~chain ~block delegate =
  Alpha_services.Delegate.frozen_deposits_limit rpc (chain, block) delegate

let simulated_staked_amount (rpc : #rpc_context) ~chain ~block ~source ~amount =
  let open Lwt_result_syntax in
  let* delegate_opt =
    Alpha_services.Contract.delegate_opt
      rpc
      (chain, block)
      (Contract.Implicit source)
  in
  match delegate_opt with
  | None -> return_none
  | Some delegate ->
      if
        Implicit_account_repr.equal
          source
          (Implicit_account_repr.of_pkh delegate)
      then
        (* Self-stake: the delegate holds no pseudotokens. *)
        return_none
      else
        let* denominator =
          Alpha_services.Delegate.staking_denominator
            rpc
            (chain, block)
            delegate
        in
        let pseudotokens =
          Staking_pseudotoken.Internal_for_tests.to_z denominator
        in
        if Z.equal pseudotokens Z.zero then
          (* Uninitialized pool: the conversion rate is 1. *)
          return_some amount
        else
          let* staked_tez =
            Alpha_services.Delegate.total_delegated_stake
              rpc
              (chain, block)
              delegate
          in
          let staked_tez_mutez = Tez.to_mutez staked_tez in
          if Int64.equal staked_tez_mutez 0L then
            (* Fully-slashed pool: the stake operation would fail. *)
            return_none
          else
            let staked_tez_z = Z.of_int64 staked_tez_mutez in
            let amount_z = Z.of_int64 (Tez.to_mutez amount) in
            (* Mirror the protocol's [~rounding:`Down] on both conversions:
               [pseudotokens_of] then [tez_of] in [Staking_pseudotokens_storage]. *)
            let minted = Z.div (Z.mul pseudotokens amount_z) staked_tez_z in
            let credited = Z.div (Z.mul staked_tez_z minted) pseudotokens in
            return_some (Tez.of_mutez_exn (Z.to_int64 credited))

let get_pending_staking_parameters (cctxt : #full) ?chain ?block delegate =
  let chain = match chain with None -> cctxt#chain | Some chain -> chain in
  let block = match block with None -> cctxt#block | Some block -> block in
  Alpha_services.Delegate.pending_staking_parameters
    cctxt
    (chain, block)
    delegate

let get_active_staking_parameters (cctxt : #full) ?chain ?block delegate =
  let chain = match chain with None -> cctxt#chain | Some chain -> chain in
  let block = match block with None -> cctxt#block | Some block -> block in
  Alpha_services.Delegate.active_staking_parameters
    cctxt
    (chain, block)
    delegate

let get_latest_staking_parameters (cctxt : #full) ?chain ?block delegate =
  let chain = match chain with None -> cctxt#chain | Some chain -> chain in
  let block = match block with None -> cctxt#block | Some block -> block in
  let open Lwt_result_syntax in
  let* pending_parameters =
    get_pending_staking_parameters
      cctxt
      ~chain:cctxt#chain
      ~block:cctxt#block
      delegate
  in
  match pending_parameters with
  | [] -> get_active_staking_parameters cctxt ~chain ~block delegate
  | h :: t ->
      return @@ snd
      @@ List.fold_left
           (fun (last_cycle, last_param) (cycle, param) ->
             if Cycle.(last_cycle <= cycle) then (cycle, param)
             else (last_cycle, last_param))
           h
           t

let is_delegate (cctxt : #full) ?chain ?block pkh =
  let chain = match chain with None -> cctxt#chain | Some chain -> chain in
  let block = match block with None -> cctxt#block | Some block -> block in
  let open Lwt_result_syntax in
  let* delegate_opt =
    Plugin.Alpha_services.Contract.delegate_opt
      cctxt
      (chain, block)
      (Contract.Implicit pkh)
  in
  match delegate_opt with
  | Some address when Implicit_account_repr.(of_pkh address = pkh) ->
      return true
  | _ -> return false

let parse_expression arg =
  Lwt.return
    (Micheline_parser.no_parsing_error
       (Michelson_v1_parser.parse_expression arg))

let parse_arg_transfer arg =
  let open Lwt_result_syntax in
  match arg with
  | Some arg ->
      let* {expanded = arg; _} = parse_expression arg in
      return (Script.lazy_expr arg)
  | None -> return Script.unit_parameter

let build_transaction_operation ~amount ~parameters
    ?(entrypoint = Entrypoint.default) ?fee ?gas_limit ?storage_limit
    destination =
  let operation = Transaction {amount; parameters; destination; entrypoint} in
  Injection.prepare_manager_operation
    ~fee:(Limit.of_option fee)
    ~gas_limit:(Limit.of_option gas_limit)
    ~storage_limit:(Limit.of_option storage_limit)
    operation

let transfer_with_script (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?(force = false) ?branch ?successor_level
    ~source ?key_name ~src_pk ~src_sk ~destination
    ?(entrypoint = Entrypoint.default) ~parameters ~amount ?fee ?gas_limit
    ?safety_guard ?storage_limit ?counter ~fee_parameter ?replace_by_fees () =
  let open Lwt_result_syntax in
  let contents =
    build_transaction_operation
      ~amount
      ~parameters
      ~entrypoint
      ?fee
      ?gas_limit
      ?storage_limit
      destination
  in
  let contents = Annotated_manager_operation.Single_manager contents in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ~force
      ?safety_guard
      ?branch
      ?successor_level
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:(Limit.of_option gas_limit)
      ~storage_limit:(Limit.of_option storage_limit)
      ?counter
      ?replace_by_fees
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      contents
  in
  let*? contracts = Injection.originated_contracts ~force result in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return ((oph, op, result), contracts)

let transfer (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?(force = false) ?branch ?successor_level
    ~source ?key_name ~src_pk ~src_sk ~destination ?entrypoint ?arg ~amount ?fee
    ?gas_limit ?safety_guard ?storage_limit ?counter ~fee_parameter
    ?replace_by_fees () =
  let open Lwt_result_syntax in
  let* parameters = parse_arg_transfer arg in
  transfer_with_script
    (cctxt : #full)
    ~chain
    ~block
    ?confirmations
    ?dry_run
    ?verbose_signing
    ?simulation
    ~force
    ?branch
    ?successor_level
    ~source
    ?key_name
    ~src_pk
    ~src_sk
    ~destination
    ?entrypoint
    ~parameters
    ~amount
    ?fee
    ?gas_limit
    ?safety_guard
    ?storage_limit
    ?counter
    ~fee_parameter
    ?replace_by_fees
    ()

let build_reveal_operation cctxt ?fee ?gas_limit ?storage_limit ~src_sk
    public_key =
  let open Lwt_result_syntax in
  let+ proof =
    match (public_key : Signature.public_key) with
    | Bls _ ->
        let* proof = Client_keys.bls_prove_possession cctxt src_sk in
        return_some proof
    | _ -> return_none
  in
  let operation = Reveal (Legacy_reveal {public_key; proof}) in
  Injection.prepare_manager_operation
    ~fee:(Limit.of_option fee)
    ~gas_limit:(Limit.of_option gas_limit)
    ~storage_limit:(Limit.of_option storage_limit)
    operation

let reveal cctxt ~chain ~block ?confirmations ?dry_run ?verbose_signing ?branch
    ~source ~src_pk ~src_sk ?fee ~fee_parameter () =
  let open Lwt_result_syntax in
  let* contents =
    let+ operation_content =
      build_reveal_operation cctxt ?fee ~storage_limit:Z.zero ~src_sk src_pk
    in
    Annotated_manager_operation.Single_manager operation_content
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?branch
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ~src_pk
      ~src_sk
      ~fee_parameter
      contents
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let build_delegate_operation ?fee ?gas_limit ?storage_limit delegate_opt =
  let operation = Delegation delegate_opt in
  Injection.prepare_manager_operation
    ~fee:(Limit.of_option fee)
    ~gas_limit:(Limit.of_option gas_limit)
    ~storage_limit:(Limit.of_option storage_limit)
    operation

let delegate_contract cctxt ~chain ~block ?branch ?confirmations ?dry_run
    ?verbose_signing ?simulation ~source ?key_name ~src_pk ~src_sk ?fee
    ~fee_parameter ?amount delegate_opt =
  let open Lwt_result_syntax in
  let delegate_op =
    let op = build_delegate_operation ?fee delegate_opt in
    Annotated_manager_operation.Annotated_manager_operation op
  in
  let* stake_op =
    Option.map_es
      (fun amount ->
        let+ parameters = parse_arg_transfer None in
        let op =
          build_transaction_operation
            ?fee
            ~amount
            ~parameters
            ~entrypoint:Entrypoint.stake
            (Contract.Implicit source)
        in
        Annotated_manager_operation.Annotated_manager_operation op)
      amount
  in
  let ops = delegate_op :: List.filter_map Fun.id [stake_op] in
  let (Annotated_manager_operation.Manager_list contents) =
    Annotated_manager_operation.manager_of_list ops
  in
  let* oph, _, ops, results =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?branch
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      contents
  in
  let result = Apply_results.to_list (Contents_result_list results) in
  return (oph, Contents_list ops, result)

let contract_label cctxt (h : Contract.t) =
  let open Lwt_result_syntax in
  let contract_alias () =
    let* nm_opt = Raw_contract_alias.rev_find cctxt h in
    match nm_opt with
    | None -> return ""
    | Some nm -> return (" (known as " ^ nm ^ ")")
  in
  match h with
  | Implicit m -> (
      match Implicit_account_repr.to_pkh_opt m with
      | None ->
          (* A tza account has no key: its alias is a contract alias. *)
          contract_alias ()
      | Some pkh -> (
          let* nm_opt = Public_key_hash.rev_find cctxt pkh in
          match nm_opt with
          | None -> return ""
          | Some nm -> (
              let* contract_opt = Raw_contract_alias.find_opt cctxt nm in
              match contract_opt with
              | None -> return (" (known as " ^ nm ^ ")")
              | Some _ -> return (" (known as key:" ^ nm ^ ")"))))
  | Originated _ -> contract_alias ()

let list_contract_labels cctxt ~chain ~block =
  let open Lwt_result_syntax in
  let* contracts = Alpha_services.Contract.list cctxt (chain, block) in
  let* result =
    List.rev_map_es
      (fun h ->
        let* nm = contract_label cctxt h in
        let kind =
          match h with Implicit _ -> " (implicit)" | Originated _ -> ""
        in
        let h_b58 = Contract.to_b58check h in
        return (nm, h_b58, kind))
      contracts
  in
  return (List.rev result)

let message_added_contract (cctxt : #full) name =
  cctxt#message "Contract memorized as %s." name

let set_delegate cctxt ~chain ~block ?confirmations ?dry_run ?verbose_signing
    ?simulation ?fee ?amount contract ?key_name ~src_pk ~manager_sk
    ~fee_parameter opt_delegate =
  delegate_contract
    cctxt
    ~chain
    ~block
    ?confirmations
    ?dry_run
    ?verbose_signing
    ?simulation
    ?amount
    ~source:contract
    ?key_name
    ~src_pk
    ~src_sk:manager_sk
    ?fee
    ~fee_parameter
    opt_delegate

let key_proof cctxt ~purpose ~chain_id ~source ~public_key secret_key_uri =
  let subject : Client_keys.key_proof_subject =
    {
      purpose;
      chain_id;
      account = Implicit_account_repr.to_account_hash source;
      public_key;
    }
  in
  Client_keys.key_proof cctxt ~subject secret_key_uri
  |> trace
       (error_of_fmt
          "Could not obtain a key proof. For a remote signer, check that it \
           supports key_proof and that --allow-to-prove-possession is enabled.")

let consensus_key_proof cctxt ~chain ~delegate ~public_key secret_key_uri =
  let open Lwt_result_syntax in
  let* chain_id = Chain_services.chain_id cctxt ~chain () in
  key_proof
    cctxt
    ~purpose:Consensus
    ~chain_id
    ~source:delegate
    ~public_key
    secret_key_uri

let build_update_consensus_key cctxt ~chain ?fee ?gas_limit ?storage_limit
    ?pop_material ~kind ~source public_key =
  let open Lwt_result_syntax in
  let* proof =
    match pop_material with
    | None -> return_none
    | Some (Either.Left pop) -> return_some pop
    | Some (Either.Right secret_key_uri) ->
        let* proof =
          consensus_key_proof
            cctxt
            ~chain
            ~delegate:source
            ~public_key
            secret_key_uri
        in
        return_some proof
  in
  let operation = Update_consensus_key {public_key; proof; kind} in
  return
  @@ Injection.prepare_manager_operation
       ~fee:(Limit.of_option fee)
       ~gas_limit:(Limit.of_option gas_limit)
       ~storage_limit:(Limit.of_option storage_limit)
       operation

let register_as_delegate cctxt ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?fee ?delegate ?key_name ~manager_sk ~fee_parameter
    ?consensus_keys ?companion_keys ?amount src_pk =
  let open Lwt_result_syntax in
  (* The delegate is the account of [src_pk] unless given: the manager key
     of a stateful account may have been rotated away from its address. *)
  let src_pkh =
    Option.value delegate ~default:(Signature.Public_key.hash src_pk)
  in
  let source = Implicit_account_repr.of_pkh src_pkh in
  let delegate_op =
    let op = build_delegate_operation ?fee (Some src_pkh) in
    Annotated_manager_operation.Annotated_manager_operation op
  in
  let* consensus_op =
    Option.map_es
      (fun (public_key, pop_material) ->
        let+ op =
          build_update_consensus_key
            cctxt
            ~chain
            ~kind:Consensus
            ?fee
            ?pop_material
            ~source
            public_key
        in
        Annotated_manager_operation.Annotated_manager_operation op)
      consensus_keys
  in
  let* companion_op =
    Option.map_es
      (fun (public_key, pop_material) ->
        let+ op =
          build_update_consensus_key
            cctxt
            ~chain
            ~kind:Companion
            ?fee
            ?pop_material
            ~source
            public_key
        in
        Annotated_manager_operation.Annotated_manager_operation op)
      companion_keys
  in
  let* stake_op =
    Option.map_es
      (fun amount ->
        let+ parameters = parse_arg_transfer None in
        let op =
          build_transaction_operation
            ?fee
            ~amount
            ~parameters
            ~entrypoint:Entrypoint.stake
            (Contract.Implicit source)
        in
        Annotated_manager_operation.Annotated_manager_operation op)
      amount
  in
  let ops =
    delegate_op :: List.filter_map Fun.id [consensus_op; companion_op; stake_op]
  in
  let (Annotated_manager_operation.Manager_list contents) =
    Annotated_manager_operation.manager_of_list ops
  in
  let* oph, _, ops, results =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ~successor_level:true
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ?key_name
      ~src_pk
      ~src_sk:manager_sk
      ~fee_parameter
      contents
  in
  let result = Apply_results.to_list (Contents_result_list results) in
  return (oph, Contents_list ops, result)

let update_consensus_or_companion_key ~kind cctxt ~chain ~block ?confirmations
    ?dry_run ?verbose_signing ?simulation ?fee ?pop_material ?delegate ?key_name
    ~public_key ~manager_sk ~fee_parameter src_pk =
  let open Lwt_result_syntax in
  (* The delegate is the account of [src_pk] unless given: the manager key
     of a stateful delegate may have been rotated away from its address. *)
  let source =
    Implicit_account_repr.of_pkh
      (Option.value delegate ~default:(Signature.Public_key.hash src_pk))
  in
  let* operation =
    build_update_consensus_key
      cctxt
      ~chain
      ?fee
      ?pop_material
      ~kind
      ~source
      public_key
  in
  let operation = Annotated_manager_operation.Single_manager operation in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ~successor_level:true
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ?key_name
      ~src_pk
      ~src_sk:manager_sk
      ~fee_parameter
      operation
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let update_consensus_key cctxt =
  update_consensus_or_companion_key ~kind:Consensus cctxt

(* [pin_block cctxt ~chain ~block] is [block] resolved to its hash, and the
   offset of the branch of an operation built on it: as for [block], the
   grandfather of the head for the default [`Head 0] (see
   {!Injection.get_branch}). *)
let pin_block cctxt ~chain ~block =
  let open Lwt_result_syntax in
  let+ hash = Alpha_block_services.hash cctxt ~chain ~block () in
  (`Hash (hash, 0), match block with `Head 0 -> 2 | _ -> 0)

let update_companion_key cctxt =
  update_consensus_or_companion_key ~kind:Companion cctxt

(* Resolve the signing pk/sk the command layer must supply for an
   implicit source. A pkh-backed account signs with its own wallet
   entry (as before; a [--key-name] alias is re-resolved by
   [Injection]). A tza account has no wallet entry: its signer is the
   keyring entry named [key_name] (default: the reserved [default]
   one), resolved from the on-chain keyring and looked up in the
   wallet by the pk's hash — mirroring [Injection]'s own resolution. *)
let source_signing_key cctxt ~chain ~block ?key_name source =
  let open Lwt_result_syntax in
  let from_keyring () =
    let entry_name = Option.value key_name ~default:"default" in
    let* keys_opt =
      Plugin.Alpha_services.Contract.authenticator_keys
        cctxt
        (chain, block)
        source
    in
    match keys_opt with
    | None ->
        failwith
          "account %s has no authenticator keyring on chain (a tza account \
           must be committed first with [init tza account])"
          (Implicit_account_repr.to_b58check source)
    | Some keys -> (
        match List.assoc_opt ~equal:String.equal entry_name keys with
        | None ->
            failwith
              "no key named %S in the keyring of %s"
              entry_name
              (Implicit_account_repr.to_b58check source)
        | Some pk ->
            let* sk = Injection.wallet_secret_key cctxt pk in
            return (pk, sk))
  in
  match Implicit_account_repr.to_pkh_opt source with
  | None -> from_keyring ()
  | Some pkh -> (
      let* authenticator_hash =
        Plugin.Alpha_services.Contract.authenticator_hash
          cctxt
          (chain, block)
          source
      in
      match (key_name, authenticator_hash) with
      | None, None ->
          (* Not a stateful account: the key of the
             address. *)
          let* _pkh, pk, sk = Client_keys.get_key cctxt pkh in
          let*? () = Injection.check_address_key ~source pk in
          return (pk, sk)
      | Some _, None ->
          failwith
            "Argument --key-name only applies to stateful accounts, and %s is \
             not one."
            (Implicit_account_repr.to_b58check source)
      | _, Some _ -> from_keyring ())

let keyring_proof cctxt ~chain_id ~source ~name public_key =
  let open Lwt_result_syntax in
  let* sk =
    trace_eval
      (fun () ->
        error_of_fmt
          "Adding key %S (%a) requires a signer in the wallet to prove \
           possession."
          name
          Signature.Public_key.pp
          public_key)
      (Injection.wallet_secret_key cctxt public_key)
  in
  key_proof cctxt ~purpose:Keyring ~chain_id ~source ~public_key sk

(* A key entering the keyring: [Pair name (Pair key proof)], with [proof]
   its proof of possession (see {!keyring_proof}). *)
let keyring_entry_node (name, pk, proof) =
  let open Tezos_micheline.Micheline in
  let pair a b = Prim (0, Michelson_v1_primitives.D_Pair, [a; b], []) in
  pair
    (String (0, name))
    (pair
       (String (0, Signature.Public_key.to_b58check pk))
       (String (0, Signature.to_b58check proof)))

(* The rescue key of a keyring, checked before it proves its possession:
   an SLH-DSA key, which the protocol requires. *)
let check_rescue_key rescue_key =
  Environment.wrap_tzresult (Upgrader.check_rescue_key_scheme rescue_key)

(* Make the new tza account [source] a stateful account holding [keys]
   (which hold its rescue key): an [Init_account]. (An implicit account
   upgrades by calling the upgrader instead, see {!upgrade_account}.) *)
let init_account cctxt ~chain ~block ?confirmations ?dry_run ?verbose_signing
    ?simulation ?fee ~source ?key_name ~src_pk ~src_sk ~keys ~salt
    ~fee_parameter () =
  let open Lwt_result_syntax in
  let* block, branch = pin_block cctxt ~chain ~block in
  (* The keyring is checked as the protocol does, before the keys prove
     their possession. *)
  let*? (_ : Authenticator_repr.keys) =
    Environment.wrap_tzresult
      (Authenticator.keyring_of_initial_storage
         (Tza_account.initial_storage_expr ~keys))
  in
  let* chain_id = Chain_services.chain_id cctxt ~chain () in
  (* Each key of the keyring with its proof of possession. *)
  let* proven_keys =
    List.map_es
      (fun (name, public_key) ->
        let* proof = keyring_proof cctxt ~chain_id ~source ~name public_key in
        return (name, public_key, proof))
      keys
  in
  let operation =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:Limit.unknown
         ~storage_limit:Limit.unknown
         (Init_account
            {
              authenticator_code_hash = Tza_account.authenticator_code_hash;
              initial_keyring =
                Alpha_context.Script.lazy_expr
                  (Tza_account.initial_keyring_expr ~keys:proven_keys);
              salt;
            }))
  in
  let* oph, _, _, _ =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ~branch
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ~source
      ?key_name
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ~src_pk
      ~src_sk
      ~fee_parameter
      operation
  in
  return oph

(* Commit a counterfactual (tza) account: [keys] (with their rescue key)
   and [salt] determine its address ([Tza_account.derive]); the
   [Init_account] is signed by the [signing_key] entry of [keys]. The
   account must be pre-funded: fees come from its own balance. *)
let init_tza_account cctxt ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?(signing_key = "default") ~keys ~salt
    ~fee_parameter () =
  let open Lwt_result_syntax in
  let*? source = Tza_account.derive ~keys ~salt in
  let* signing_pk =
    match List.assoc_opt ~equal:String.equal signing_key keys with
    | Some pk -> return pk
    | None ->
        failwith
          "the signing key %S is not part of the committed keyring"
          signing_key
  in
  let src_pk = signing_pk in
  let* src_sk = Injection.wallet_secret_key cctxt signing_pk in
  let key_name =
    if String.equal signing_key "default" then None else Some signing_key
  in
  let+ oph =
    init_account
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?fee
      ~source
      ?key_name
      ~src_pk
      ~src_sk
      ~keys
      ~salt
      ~fee_parameter
      ()
  in
  (source, oph)

(* The parameter of the [%upgrade] entrypoint of the upgrader, in
   Michelson: the rescue public key, its proof of possession, and
   [acknowledgment], a Michelson signature literal. *)
let upgrader_parameter ~rescue_public_key ~rescue_proof ~acknowledgment =
  Format.sprintf
    "Pair %S (Pair %S %s)"
    (Signature.Public_key.to_b58check rescue_public_key)
    (Signature.to_b58check rescue_proof)
    acknowledgment

let acknowledgment_literal signature =
  Format.sprintf "%S" (Signature.to_b58check signature)

let upgrade_acknowledgment cctxt ~chain ~source ~rescue_key =
  let open Lwt_result_syntax in
  let*? () = check_rescue_key rescue_key in
  let* chain_id = Chain_services.chain_id cctxt ~chain () in
  return
    ( Upgrader.acknowledgment_statement ~chain_id source rescue_key,
      Upgrader.acknowledgment_bytes ~chain_id source rescue_key )

(* The call of the upgrader by the implicit account [source] to upgrade to
   a stateful account (holding its own key as [default]) with the rescue
   key [rescue_key]: the address of the upgrader and (if [sign_acknowledgment]
   can sign) the proof of possession of [rescue_key] and the acknowledgment, and
   the pinned block (see {!pin_block}) where it was checked. The key of
   [source] must be revealed when [require_revealed]. The acknowledgment is signed
   first: it fails first if the key of [source] cannot sign. *)
let prepare_upgrade cctxt ~chain ~block ~require_revealed ~source ~rescue_key
    ~sign_acknowledgment =
  let open Lwt_result_syntax in
  let*? () = check_rescue_key rescue_key in
  (* The reveal is checked at the block where the operation is
     simulated. *)
  let* ((block, _branch) as pinned) = pin_block cctxt ~chain ~block in
  let* () =
    match Implicit_account_repr.to_pkh_opt source with
    | Some _ -> return_unit
    | None -> failwith "a tza account is a stateful account already"
  in
  let* () =
    if require_revealed then
      let* manager_key =
        Plugin.Alpha_services.Contract.manager_key cctxt (chain, block) source
      in
      match manager_key with
      | Some _ -> return_unit
      | None ->
          failwith
            "the key of %s must be revealed before it upgrades to a stateful \
             account"
            (Implicit_account_repr.to_b58check source)
    else return_unit
  in
  let* upgrader =
    Plugin.Alpha_services.Contract.upgrader_contract_hash cctxt (chain, block)
  in
  let* chain_id = Chain_services.chain_id cctxt ~chain () in
  let* acknowledgment =
    sign_acknowledgment
      ~block
      (Upgrader.acknowledgment_bytes ~chain_id source rescue_key)
  in
  let* proof_and_acknowledgment =
    match acknowledgment with
    | None -> return_none
    | Some acknowledgment ->
        let+ proof =
          keyring_proof
            cctxt
            ~chain_id
            ~source
            ~name:Authenticator_repr.rescue_key_name
            rescue_key
        in
        Some (proof, acknowledgment)
  in
  return (upgrader, proof_and_acknowledgment, pinned)

let upgrade_parameter cctxt ~chain ~block ~source ~rescue_key
    ?acknowledgment_signature () =
  let open Lwt_result_syntax in
  (* The acknowledgment is given, or signed by the key of [source] if the wallet
     holds it (the key of its address, which the upgrader checks it
     against: the revealed key of an account which is not stateful). *)
  let sign_acknowledgment ~block bytes =
    match acknowledgment_signature with
    | Some signature ->
        (* A given acknowledgment is checked against the key of the address of
           [source] (revealed on chain, or else in the wallet) before the
           rescue key proves its possession: a signature of other bytes (e.g. of
           the statement without its [0x05] prefix) would fail on chain. *)
        let* pkh =
          match Implicit_account_repr.to_pkh_opt source with
          | Some pkh -> return pkh
          | None -> failwith "a tza account is a stateful account already"
        in
        let* revealed =
          Plugin.Alpha_services.Contract.manager_key cctxt (chain, block) source
        in
        let* pk =
          match revealed with
          | Some pk -> return pk
          | None -> (
              let*! key = Client_keys.get_public_key cctxt pkh in
              match key with
              | Ok (_, pk)
                when Signature.Public_key_hash.equal
                       (Signature.Public_key.hash pk)
                       pkh ->
                  return pk
              | Ok _ ->
                  failwith
                    "the key of %s in the wallet is not the key of its address"
                    (Implicit_account_repr.to_b58check source)
              | Error _ ->
                  failwith
                    "the key of %s is neither revealed nor known to the \
                     wallet: import it (import public key) to check the \
                     acknowledgment signature against it"
                    (Implicit_account_repr.to_b58check source))
        in
        if
          Signature.Public_key_hash.equal (Signature.Public_key.hash pk) pkh
          && Signature.check pk signature bytes
        then return_some signature
        else
          failwith
            "the acknowledgment signature is not a signature of the \
             acknowledgment statement (as packed bytes, see show upgrade \
             acknowledgment) by the key of %s"
            (Implicit_account_repr.to_b58check source)
    | None -> (
        match Implicit_account_repr.to_pkh_opt source with
        | None -> return_none
        | Some pkh -> (
            let*! key = Client_keys.get_key cctxt pkh in
            match key with
            | Error _ -> return_none
            | Ok (_, pk, sk) -> (
                (* The wallet entry of [pkh] may hold another key (e.g. an
                   alias re-pointed to [pkh] with its former keys): the
                   acknowledgment is only signed by the key of the address,
                   before the rescue key proves its possession for
                   [source]. *)
                match Injection.check_address_key ~source pk with
                | Error _ -> return_none
                | Ok () ->
                    let* signature = Client_keys.sign cctxt sk bytes in
                    if Signature.check pk signature bytes then
                      return_some signature
                    else
                      failwith
                        "the secret key of %s in the wallet does not match its \
                         public key"
                        (Implicit_account_repr.to_b58check source))))
  in
  let* upgrader, proof_and_acknowledgment, _pinned =
    prepare_upgrade
      cctxt
      ~chain
      ~block
      ~require_revealed:false
      ~source
      ~rescue_key
      ~sign_acknowledgment
  in
  return
    ( upgrader,
      Option.map
        (fun (rescue_proof, acknowledgment) ->
          upgrader_parameter
            ~rescue_public_key:rescue_key
            ~rescue_proof
            ~acknowledgment:(acknowledgment_literal acknowledgment))
        proof_and_acknowledgment )

(* Upgrade the implicit account [source] to a stateful account holding its own
   key, keeping its address: a call to the upgrader, as any wallet able to call
   a smart contract can make, with the acknowledgment of the account signed by
   its key. It is signed by its manager key, which must be revealed. *)
let upgrade_account cctxt ~chain ~block ?confirmations ?dry_run ?verbose_signing
    ?simulation ?fee ~source ~rescue_key ~fee_parameter () =
  let open Lwt_result_syntax in
  let* pkh =
    match Implicit_account_repr.to_pkh_opt source with
    | Some pkh -> return pkh
    | None -> failwith "a tza account is a stateful account already"
  in
  (* The key of the account signs the acknowledgment and the operation: resolved
     before the rescue key proves its possession for [source]. *)
  let* _pkh, src_pk, src_sk = Client_keys.get_key cctxt pkh in
  let*? () = Injection.check_address_key ~source src_pk in
  let sign_acknowledgment ~block:_ bytes =
    let* signature = Client_keys.sign cctxt src_sk bytes in
    (* The secret key of the wallet entry must be that of [src_pk]: the
       rescue key proves its possession for [source] after this. *)
    if Signature.check src_pk signature bytes then return_some signature
    else
      failwith
        "the secret key of %s in the wallet does not match its public key"
        (Implicit_account_repr.to_b58check source)
  in
  let* upgrader, proof_and_acknowledgment, (block, branch) =
    prepare_upgrade
      cctxt
      ~chain
      ~block
      ~require_revealed:true
      ~source
      ~rescue_key
      ~sign_acknowledgment
  in
  let* rescue_proof, acknowledgment =
    match proof_and_acknowledgment with
    | Some proof_and_acknowledgment -> return proof_and_acknowledgment
    | None -> failwith "the acknowledgment of the upgrade was not signed"
  in
  let* parameters =
    parse_arg_transfer
      (Some
         (upgrader_parameter
            ~rescue_public_key:rescue_key
            ~rescue_proof
            ~acknowledgment:(acknowledgment_literal acknowledgment)))
  in
  let* (oph, _op, _result), _originated =
    transfer_with_script
      cctxt
      ~chain
      ~block
      ~branch
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ~source
      ~src_pk
      ~src_sk
      ~destination:(Contract.Originated upgrader)
      ~entrypoint:(Entrypoint.of_string_strict_exn "upgrade")
      ~parameters
      ~amount:Tez.zero
      ?fee
      ~fee_parameter
      ()
  in
  return oph

let set_deposits_limit cctxt ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee contract ?key_name ~src_pk ~manager_sk
    ~fee_parameter limit_opt =
  let open Lwt_result_syntax in
  let operation = Set_deposits_limit limit_opt in
  let operation =
    Injection.prepare_manager_operation
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      operation
  in
  let operation = Annotated_manager_operation.Single_manager operation in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ~source:contract
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ?key_name
      ~src_pk
      ~src_sk:manager_sk
      ~fee_parameter
      operation
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let increase_paid_storage cctxt ~chain ~block ?force ?dry_run ?verbose_signing
    ?fee ?confirmations ?simulation ~source ~destination ?key_name ~src_pk
    ~manager_sk ~fee_parameter ~amount_in_bytes () =
  let open Lwt_result_syntax in
  let operation = Increase_paid_storage {amount_in_bytes; destination} in
  let operation =
    Injection.prepare_manager_operation
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      operation
  in
  let operation = Annotated_manager_operation.Single_manager operation in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?force
      ?dry_run
      ?verbose_signing
      ?simulation
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:Limit.unknown
      ~storage_limit:Limit.unknown
      ?key_name
      ~src_pk
      ~src_sk:manager_sk
      ~fee_parameter
      operation
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let save_contract ~force cctxt alias_name contract =
  let open Lwt_result_syntax in
  let* () = Raw_contract_alias.add ~force cctxt alias_name contract in
  let*! () = message_added_contract cctxt alias_name in
  return_unit

let build_origination_operation ?fee ?gas_limit ?storage_limit ~initial_storage
    ~code ~delegate ~balance () =
  (* With the change of making implicit accounts delegatable, the following
     3 arguments are being defaulted before they can be safely removed. *)
  let open Lwt_result_syntax in
  let result = Michelson_v1_parser.parse_expression initial_storage in
  let*? {Michelson_v1_parser.expanded = storage; _} =
    Micheline_parser.no_parsing_error result
  in
  let code = Script.lazy_expr code and storage = Script.lazy_expr storage in
  let origination =
    Origination {delegate; script = {code; storage}; credit = balance}
  in
  return
    (Injection.prepare_manager_operation
       ~fee:(Limit.of_option fee)
       ~gas_limit:(Limit.of_option gas_limit)
       ~storage_limit:(Limit.of_option storage_limit)
       origination)

let originate_contract (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?branch ?fee ?gas_limit ?safety_guard ?storage_limit
    ~delegate ~initial_storage ~balance ~source ?key_name ~src_pk ~src_sk ~code
    ~fee_parameter () =
  let open Lwt_result_syntax in
  let* origination =
    build_origination_operation
      ?fee
      ?gas_limit
      ?storage_limit
      ~initial_storage
      ~code
      ~delegate
      ~balance
      ()
  in
  let origination = Annotated_manager_operation.Single_manager origination in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?branch
      ~source
      ~fee:(Limit.of_option fee)
      ~gas_limit:(Limit.of_option gas_limit)
      ~storage_limit:(Limit.of_option storage_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      origination
  in
  let res =
    match Apply_results.pack_contents_list op result with
    | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
        (oph, op, result)
  in
  let*? contracts = Injection.originated_contracts ~force:false result in
  match contracts with
  | [contract] -> return (res, Contract.Originated contract)
  | contracts ->
      failwith
        "The origination introduced %d contracts instead of one."
        (List.length contracts)

let michelson_expression_of_string str =
  let open Result_syntax in
  let* {Michelson_v1_parser.expanded = v; _} =
    Michelson_v1_parser.parse_expression str
    |> Micheline_parser.no_parsing_error
  in
  return (Script.lazy_expr v)

let build_register_global_constant ?fee ?gas_limit ?storage_limit value =
  let open Result_syntax in
  let* value = michelson_expression_of_string value in
  let op = Register_global_constant {value} in
  return
    (Injection.prepare_manager_operation
       ~fee:(Limit.of_option fee)
       ~gas_limit:(Limit.of_option gas_limit)
       ~storage_limit:(Limit.of_option storage_limit)
       op)

let register_global_constant (cctxt : #full) ~chain ~block ?confirmations
    ?dry_run ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard
    ?storage_limit ?counter ~source ?key_name ~src_pk ~src_sk ~fee_parameter
    ~constant () =
  let open Lwt_result_syntax in
  let*? op =
    build_register_global_constant ?fee ?storage_limit ?gas_limit constant
  in
  let op = Annotated_manager_operation.Single_manager op in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

type activation_key = {
  pkh : Signature.Ed25519.Public_key_hash.t;
  amount : Tez.t;
  activation_code : Blinded_public_key_hash.activation_code;
  mnemonic : string list;
  password : string;
  email : string;
}

let raw_activation_key_encoding =
  let open Data_encoding in
  obj6
    (req "pkh" Signature.Ed25519.Public_key_hash.encoding)
    (req "amount" Tez.encoding)
    (req "activation_code" Blinded_public_key_hash.activation_code_encoding)
    (req "mnemonic" (list string))
    (req "password" string)
    (req "email" string)

let activation_key_encoding =
  (* Hack: allow compatibility with older encoding *)
  let open Data_encoding in
  conv
    (fun {pkh; amount; activation_code; mnemonic; password; email} ->
      (pkh, amount, activation_code, mnemonic, password, email))
    (fun (pkh, amount, activation_code, mnemonic, password, email) ->
      {pkh; amount; activation_code; mnemonic; password; email})
  @@ splitted
       ~binary:raw_activation_key_encoding
       ~json:
         (union
            [
              case
                ~title:"Activation"
                Json_only
                raw_activation_key_encoding
                (fun x -> Some x)
                (fun x -> x);
              case
                ~title:"Deprecated_activation"
                Json_only
                (obj6
                   (req "pkh" Signature.Ed25519.Public_key_hash.encoding)
                   (req "amount" Tez.encoding)
                   (req
                      "secret"
                      Blinded_public_key_hash.activation_code_encoding)
                   (req "mnemonic" (list string))
                   (req "password" string)
                   (req "email" string))
                (fun _ -> None)
                (fun x -> x);
            ])

type batch_transfer_operation = {
  destination : string;
  fee : string option;
  gas_limit : Gas.Arith.integral option;
  storage_limit : Z.t option;
  amount : string;
  arg : string option;
  entrypoint : Entrypoint.t option;
}

let batch_transfer_operation_encoding =
  let open Data_encoding in
  conv
    (fun {destination; fee; gas_limit; storage_limit; amount; arg; entrypoint}
       -> (destination, fee, gas_limit, storage_limit, amount, arg, entrypoint))
    (fun (destination, fee, gas_limit, storage_limit, amount, arg, entrypoint)
       -> {destination; fee; gas_limit; storage_limit; amount; arg; entrypoint})
    (obj7
       (req "destination" string)
       (opt "fee" string)
       (opt "gas-limit" Gas.Arith.n_integral_encoding)
       (opt "storage-limit" z)
       (req "amount" string)
       (opt "arg" string)
       (opt "entrypoint" Entrypoint.simple_encoding))

let read_key key =
  let open Lwt_result_syntax in
  match Bip39.of_words key.mnemonic with
  | None -> failwith ""
  | Some t ->
      (* TODO: unicode normalization (NFKD)... *)
      let passphrase =
        Bytes.(cat (of_string key.email) (of_string key.password))
      in
      let sk = Bip39.to_seed ~passphrase t in
      let sk = Bytes.sub sk 0 32 in
      let sk : Signature.Secret_key.t =
        Ed25519
          (Data_encoding.Binary.of_bytes_exn
             Signature.Ed25519.Secret_key.encoding
             sk)
      in
      let pk = Signature.Secret_key.to_public_key sk in
      let pkh = Signature.Public_key.hash pk in
      return (pkh, pk, sk)

let inject_activate_operation cctxt ~chain ~block ?confirmations ?dry_run alias
    pkh activation_code =
  let contents = Single (Activate_account {id = pkh; activation_code}) in
  let open Lwt_result_syntax in
  let* oph, op, result =
    Injection.inject_operation
      cctxt
      ?confirmations
      ?dry_run
      ~chain
      ~block
      contents
  in
  let* () =
    match confirmations with
    | None -> return_unit
    | Some _confirmations ->
        let* balance =
          Alpha_services.Contract.balance
            cctxt
            (chain, block)
            (Contract.Implicit
               (Protocol.Implicit_account_repr.of_pkh (Ed25519 pkh)))
        in
        let*! () =
          cctxt#message
            "Account %s (%a) activated with %s%a."
            alias
            Signature.Ed25519.Public_key_hash.pp
            pkh
            Operation_result.tez_sym
            Tez.pp
            balance
        in
        return_unit
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Activate_account _ as op), result) ->
      return (oph, op, result)

let activate_account (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?(encrypted = false) ?force key name =
  let open Lwt_result_syntax in
  let* pkh, pk, sk = read_key key in
  let* () =
    fail_unless
      (Signature.Public_key_hash.equal pkh (Ed25519 key.pkh))
      (error_of_fmt
         "@[<v 2>Inconsistent activation key:@ Computed pkh: %a@ Embedded pkh: \
          %a @]"
         Signature.Public_key_hash.pp
         pkh
         Signature.Ed25519.Public_key_hash.pp
         key.pkh)
  in
  let pk = Tezos_crypto.Signature.Of_V4.public_key pk in
  let sk = Tezos_crypto.Signature.Of_V4.secret_key sk in
  let*? pk_uri = Tezos_signer_backends.Unencrypted.make_pk pk in
  let* sk_uri =
    if encrypted then
      Tezos_signer_backends.Encrypted.prompt_twice_and_encrypt cctxt sk
    else
      let*? sk_uri = Tezos_signer_backends.Unencrypted.make_sk sk in
      return sk_uri
  in
  let* () = Client_keys.register_key cctxt ?force (pkh, pk_uri, sk_uri) name in
  inject_activate_operation
    cctxt
    ~chain
    ~block
    ?confirmations
    ?dry_run
    name
    key.pkh
    key.activation_code

let activate_existing_account (cctxt : #full) ~chain ~block ?confirmations
    ?dry_run alias activation_code =
  let open Lwt_result_syntax in
  let* keys_opt = Client_keys.alias_keys cctxt alias in
  match keys_opt with
  | Some (Ed25519 pkh, _, _) ->
      inject_activate_operation
        cctxt
        ~chain
        ~block
        ?confirmations
        ?dry_run
        alias
        pkh
        activation_code
  | Some _ -> failwith "Only Ed25519 accounts can be activated"
  | None -> failwith "Unknown account"

type period_info = {
  current_period_kind : Voting_period.kind;
  position : Int32.t;
  remaining : Int32.t;
  current_proposal : Protocol_hash.t option;
}

type ballots_info = {
  current_quorum : Int32.t;
  participation : Int32.t;
  supermajority : Int64.t;
  ballots : Vote.ballots;
}

let get_ballots_info (cctxt : #full) ~chain ~block =
  (* Get the next level, not the current *)
  let open Lwt_result_syntax in
  let cb = (chain, block) in
  let* ballots = Alpha_services.Voting.ballots cctxt cb in
  let* current_quorum = Alpha_services.Voting.current_quorum cctxt cb in
  let* max_participation = Alpha_services.Voting.total_voting_power cctxt cb in
  let all_votes = Int64.(add (add ballots.yay ballots.nay) ballots.pass) in
  let participation =
    Z.(
      to_int32
        (div
           (mul (of_int64 all_votes) (of_int 100_00))
           (of_int64 max_participation)))
  in
  let supermajority = Int64.(div (mul 8L (add ballots.yay ballots.nay)) 10L) in
  return {current_quorum; participation; supermajority; ballots}

let get_period_info ?(successor = false) (cctxt : #full) ~chain ~block =
  let open Lwt_result_syntax in
  let cb = (chain, block) in
  let* voting_period =
    if successor then Alpha_services.Voting.successor_period cctxt cb
    else Alpha_services.Voting.current_period cctxt cb
  in
  let* current_proposal = Alpha_services.Voting.current_proposal cctxt cb in
  return
    {
      current_period_kind = voting_period.voting_period.kind;
      position = voting_period.position;
      remaining = voting_period.remaining;
      current_proposal;
    }

let get_proposals (cctxt : #full) ~chain ~block =
  let cb = (chain, block) in
  Alpha_services.Voting.proposals cctxt cb

(* The form of the signature of a vote of [source]: plain for a delegate
   which is not stateful, and for an upgraded delegate whose [default] key
   is still the key of its address (when no key name is given), so that a
   baker signing with a Ledger keeps voting as before its upgrade; a
   named-key signature carrying the hash of its keyring otherwise. *)
let voting_signature_form cctxt ~chain ~block ?key_name source =
  let open Lwt_result_syntax in
  let* authenticator_hash =
    Plugin.Alpha_services.Contract.authenticator_hash
      cctxt
      (chain, block)
      source
  in
  match (authenticator_hash, key_name) with
  | None, None -> return (None, None)
  | Some _, None -> (
      let* keys =
        Plugin.Alpha_services.Contract.authenticator_keys
          cctxt
          (chain, block)
          source
      in
      let default =
        Option.bind keys (fun keys ->
            List.assoc_opt
              ~equal:String.equal
              Authenticator_repr.default_key_name
              keys)
      in
      match (default, Implicit_account_repr.to_pkh_opt source) with
      | Some pk, Some pkh
        when Signature.Public_key_hash.equal (Signature.Public_key.hash pk) pkh
        ->
          return (None, None)
      | _ ->
          return (authenticator_hash, Some Authenticator_repr.default_key_name))
  | _, Some key_name -> return (authenticator_hash, Some key_name)

let submit_proposals ?dry_run ?verbose_signing ?key_name (cctxt : #full) ~chain
    ~block ?confirmations ~src_sk source proposals =
  let open Lwt_result_syntax in
  let* {voting_period = {index; _}; _} =
    Alpha_services.Voting.successor_period cctxt (chain, block)
  in
  let contents = Single (Proposals {source; period = index; proposals}) in
  let* authenticator_hash, key_name =
    voting_signature_form
      cctxt
      ~chain
      ~block
      ?key_name
      (Implicit_account_repr.of_pkh source)
  in
  Injection.inject_operation
    cctxt
    ~chain
    ~block
    ?confirmations
    ?dry_run
    ~src_sk
    ?authenticator_hash
    ?key_name
    contents
    ?verbose_signing

let submit_ballot ?dry_run ?verbose_signing ?key_name (cctxt : #full) ~chain
    ~block ?confirmations ~src_sk source proposal ballot =
  (* The user must provide the proposal explicitly to make himself sure
     for what he is voting. *)
  let open Lwt_result_syntax in
  let* {voting_period = {index; _}; _} =
    Alpha_services.Voting.successor_period cctxt (chain, block)
  in
  let contents = Single (Ballot {source; period = index; proposal; ballot}) in
  let* authenticator_hash, key_name =
    voting_signature_form
      cctxt
      ~chain
      ~block
      ?key_name
      (Implicit_account_repr.of_pkh source)
  in
  Injection.inject_operation
    cctxt
    ~chain
    ~block
    ?confirmations
    ?dry_run
    ~src_sk
    ?authenticator_hash
    ?key_name
    contents
    ?verbose_signing

let pp_operation formatter (a : Alpha_block_services.operation) =
  match (a.receipt, a.protocol_data) with
  | Receipt (Apply_results.Operation_metadata omd), Operation_data od -> (
      match Apply_results.kind_equal_list od.contents omd.contents with
      | Some Apply_results.Eq ->
          Operation_result.pp_operation_result
            formatter
            (od.contents, omd.contents)
      | None -> Stdlib.failwith "Unexpected result.")
  | Empty, _ ->
      Stdlib.failwith
        "Pruned metadata: the operation receipt was removed accordingly to the \
         node's history mode."
  | Too_large, _ -> Stdlib.failwith "Too large metadata."
  | _ -> Stdlib.failwith "Unexpected result."

let get_operation_from_block (cctxt : #full) ~chain predecessors operation_hash
    =
  let open Lwt_result_syntax in
  let* block_opt =
    Client_confirmations.lookup_operation_in_previous_blocks
      cctxt
      ~chain
      ~predecessors
      operation_hash
  in
  match block_opt with
  | None -> return_none
  | Some (block, i, j) ->
      let*! () =
        cctxt#message
          "Operation found in block: %a (pass: %d, offset: %d)"
          Block_hash.pp
          block
          i
          j
      in
      let* op' =
        Protocol_client_context.Alpha_block_services.Operations.operation
          cctxt
          ~chain
          ~block:(`Hash (block, 0))
          i
          j
      in
      return_some op'

let display_receipt_for_operation (cctxt : #full) ~chain ?(predecessors = 10)
    operation_hash =
  let open Lwt_result_syntax in
  let* operation_opt =
    get_operation_from_block cctxt ~chain predecessors operation_hash
  in
  match operation_opt with
  | None -> failwith "Couldn't find operation"
  | Some op ->
      let*! () = cctxt#message "%a" pp_operation op in
      return_unit

let cached_contracts cctxt ~chain ~block =
  let cb = (chain, block) in
  Alpha_services.Cache.cached_contracts cctxt cb

let contract_rank cctxt ~chain ~block contract =
  let cb = (chain, block) in
  Alpha_services.Cache.contract_rank cctxt cb contract

let contract_cache_size cctxt ~chain ~block =
  let cb = (chain, block) in
  Alpha_services.Cache.contract_cache_size cctxt cb

let contract_cache_size_limit cctxt ~chain ~block =
  let cb = (chain, block) in
  Alpha_services.Cache.contract_cache_size_limit cctxt cb

let transfer_ticket (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ?key_name ~src_pk ~src_sk ~fee_parameter ~contents ~ty
    ~ticketer ~amount ~destination ~entrypoint () =
  let open Lwt_result_syntax in
  let* {expanded; _} = parse_expression contents in
  let contents = Script.lazy_expr expanded in
  let* {expanded; _} = parse_expression ty in
  let ty = Script.lazy_expr expanded in
  let operation :
      Kind.transfer_ticket Annotated_manager_operation.annotated_list =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Transfer_ticket
            {contents; ty; ticketer; amount; destination; entrypoint}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~successor_level:true
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      operation
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_originate (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ?whitelist ~source ~kind ~boot_sector ~parameters_ty ?key_name
    ~src_pk ~src_sk ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_originate {kind; boot_sector; parameters_ty; whitelist}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_add_messages (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~messages ?key_name ~src_pk ~src_sk ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_add_messages {messages}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_cement (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~rollup ?key_name ~src_pk ~src_sk ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_cement {rollup}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_publish (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~rollup ~commitment ?key_name ~src_pk ~src_sk
    ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_publish {rollup; commitment}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_execute_outbox_message (cctxt : #full) ~chain ~block
    ?confirmations ?dry_run ?verbose_signing ?simulation ?fee ?gas_limit
    ?safety_guard ?storage_limit ?counter ~source ~rollup ~cemented_commitment
    ~output_proof ?key_name ~src_pk ~src_sk ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_execute_outbox_message
            {rollup; cemented_commitment; output_proof}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_recover_bond (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ?key_name ~src_pk ~src_sk ~fee_parameter ~sc_rollup ~staker
    () =
  let open Lwt_result_syntax in
  let contents :
      Kind.sc_rollup_recover_bond Annotated_manager_operation.annotated_list =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_recover_bond {sc_rollup; staker}))
  in
  (* TODO/Fixme: https://gitlab.com/tezos/tezos/-/issues/2609
     Decide if we should enforce ~successor_level:true for simulation.
     See https://gitlab.com/tezos/tezos/-/merge_requests/5395#note_958326685 *)
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      contents
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_refute (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~rollup ~refutation ~opponent ?key_name ~src_pk ~src_sk
    ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_refute {rollup; refutation; opponent}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let sc_rollup_timeout (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~rollup ~alice ~bob ?key_name ~src_pk ~src_sk
    ~fee_parameter () =
  let open Lwt_result_syntax in
  let stakers = Sc_rollup.Game.Index.make alice bob in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Sc_rollup_timeout {rollup; stakers}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let get_smart_rollup_ticket_balance (rpc : #rpc_context) ~chain ~block contract
    key =
  Plugin.RPC.Sc_rollup.get_ticket_balance rpc (chain, block) contract key

let zk_rollup_originate (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~public_parameters ~circuits_info ~init_state ~nb_ops
    ?key_name ~src_pk ~src_sk ~fee_parameter () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Zk_rollup_origination
            {public_parameters; circuits_info; init_state; nb_ops}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let zk_rollup_publish (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~zk_rollup ~ops ?key_name ~src_pk ~src_sk ~fee_parameter ()
    =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Zk_rollup_publish {zk_rollup; ops}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let zk_rollup_update (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~zk_rollup ~update ?key_name ~src_pk ~src_sk ~fee_parameter
    () =
  let open Lwt_result_syntax in
  let op =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Zk_rollup_update {zk_rollup; update}))
  in
  let* oph, _, op, result =
    Injection.inject_manager_operation
      cctxt
      ~chain
      ~block
      ?confirmations
      ?dry_run
      ?verbose_signing
      ?simulation
      ?counter
      ~source
      ~fee:(Limit.of_option fee)
      ~storage_limit:(Limit.of_option storage_limit)
      ~gas_limit:(Limit.of_option gas_limit)
      ?safety_guard
      ?key_name
      ~src_pk
      ~src_sk
      ~fee_parameter
      op
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let dal_publish (cctxt : #full) ~chain ~block ?confirmations ?dry_run
    ?verbose_signing ?simulation ?fee ?gas_limit ?safety_guard ?storage_limit
    ?counter ~source ~slot_header ?key_name ~src_pk ~src_sk ~fee_parameter () =
  let open Lwt_result_syntax in
  let* oph, _, op, result =
    Annotated_manager_operation.Single_manager
      (Injection.prepare_manager_operation
         ~fee:(Limit.of_option fee)
         ~gas_limit:(Limit.of_option gas_limit)
         ~storage_limit:(Limit.of_option storage_limit)
         (Dal_publish_commitment slot_header))
    |> Injection.inject_manager_operation
         cctxt
         ~chain
         ~block
         ?confirmations
         ?dry_run
         ?verbose_signing
         ?simulation
         ?counter
         ~source
         ~fee:(Limit.of_option fee)
         ~storage_limit:(Limit.of_option storage_limit)
         ~gas_limit:(Limit.of_option gas_limit)
         ?safety_guard
         ?key_name
         ~src_pk
         ~src_sk
         ~fee_parameter
         ~successor_level:true
  in
  match Apply_results.pack_contents_list op result with
  | Apply_results.Single_and_result ((Manager_operation _ as op), result) ->
      return (oph, op, result)

let get_stez_contract_hash (rpc : #rpc_context) ~chain ~block =
  Alpha_services.Contract.stez_contract_hash rpc (chain, block)
