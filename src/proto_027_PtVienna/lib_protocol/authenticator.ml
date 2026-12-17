(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Alpha_context
include Authenticator_repr

let result_error = Result_syntax.tzfail

let gas_cost_for_bls_proof = Upgrader.bls_proof_cost

(* The binary encoding does not check the point of a tz7 key (it would
   cost about 0.65 ms per key, while the operation is parsed, before its
   source and fees are checked). A tz7 key is checked here, once the source
   is known to be enabled and the gas of the check is reserved. *)
let check_tz7_public_key remaining_gas (public_key : Signature.Public_key.t) =
  let open Result_syntax in
  match public_key with
  | Bls48 pk ->
      let* (_ : Gas.Arith.fp) =
        record_trace
          Validate_errors.Manager.Insufficient_gas_for_manager
          (Gas.consume_from
             (Gas.Arith.fp remaining_gas)
             Michelson_v1_gas.Cost_of.Typechecking.public_key_check_bls48)
      in
      error_unless
        (Bls48.check_public_key pk)
        (Validate_errors.Manager.Invalid_tz7_public_key public_key)
  | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ ->
      return_unit

(* Validate-time half of the BLS-proof check: reject [Missing] and
   [Unused] proofs (permanent, validate-time errors so the operation
   never enters the mempool) and reserve the gas budget the apply-time
   [pop_verify] will consume. The cryptographic verification itself is
   deferred to {!apply_bls_proof_for_manager_pk}, as for implicit
   accounts: an op carrying an invalid proof
   passes validation, may be included in a block, fails at apply, and
   leaves the baker the fees — the block remains valid. *)
let check_bls_proof_for_manager_pk remaining_gas source
    (public_key : Signature.Public_key.t) proof =
  let open Result_syntax in
  match (public_key, proof) with
  | Bls _bls_public_key, None ->
      tzfail
        (Validate_errors.Manager.Missing_bls_proof
           {kind = Manager_pk; source; public_key})
  | Bls bls_public_key, Some _proof ->
      let* (_ : Gas.Arith.fp) =
        record_trace
          Validate_errors.Manager.Insufficient_gas_for_manager
          (Gas.consume_from
             (Gas.Arith.fp remaining_gas)
             (gas_cost_for_bls_proof bls_public_key))
      in
      return_unit
  | ( (Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _),
      Some _proof ) ->
      result_error
        (Validate_errors.Manager.Unused_bls_proof
           {kind = Manager_pk; source; public_key})
  | (Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _), None ->
      return_unit

(* Apply-time half of the BLS-proof check: consume the gas reserved
   at validate and run [pop_verify] for real. A bad proof becomes
   [Incorrect_bls_proof], which fails the operation under
   [allow_manager_failure] semantics — fees are kept, the block is
   valid. *)
let apply_bls_proof_for_manager_pk ctxt (public_key : Signature.Public_key.t)
    proof =
  let open Lwt_result_syntax in
  match (public_key, proof) with
  | Bls bls_public_key, Some proof ->
      let*? ctxt = Gas.consume ctxt (gas_cost_for_bls_proof bls_public_key) in
      let* () =
        fail_unless
          (Signature.pop_verify bls_public_key (Bls.to_bytes proof))
          (Validate_errors.Manager.Incorrect_bls_proof
             {kind = Manager_pk; public_key; proof = Signature.Bls proof})
      in
      return ctxt
  | _, _ -> return ctxt

(* Reveal-validation error variants live in [Validate_errors.Manager]
   (registered with stable [validate.operation.*] ids) and the
   "manager-key already revealed" case reuses
   [Contract_manager_storage.Previously_revealed_key] (registered as
   [contract.previously_revealed_key]). The local module declares no
   error types of its own. *)

(* Admin entrypoints at an implicit address are protocol-gated to
   self-Transactions ([sender == destination]): the keyring has no owner
   to assert against. *)
type error +=
  | Admin_not_self_call of {
      source : Implicit_account_repr.t;
      destination : Implicit_account_repr.t;
    }

let () =
  let open Data_encoding in
  register_error_kind
    `Permanent
    ~id:"authenticator.admin_not_self_call"
    ~title:"Authenticator admin entrypoint requires a self-call"
    ~description:
      "The admin entrypoints (%set_keys, %add_key, %remove_key) of an implicit \
       account's authenticator can only be invoked by the account itself, via \
       a self-Transaction."
    ~pp:(fun ppf (source, destination) ->
      Format.fprintf
        ppf
        "Authenticator.Admin_not_self_call: source %a is not the destination \
         account %a"
        Implicit_account_repr.pp
        source
        Implicit_account_repr.pp
        destination)
    (obj2
       (req "source" Implicit_account_repr.encoding)
       (req "destination" Implicit_account_repr.encoding))
    (function
      | Admin_not_self_call {source; destination} -> Some (source, destination)
      | _ -> None)
    (fun (source, destination) -> Admin_not_self_call {source; destination})

(* The checks of keyrings are shared with the upgrader. *)
type error += Invalid_initial_storage = Upgrader.Invalid_initial_storage

let keyring_of_initial_storage = Upgrader.keyring_of_initial_storage

let proven_keyring_of_initial_keyring =
  Upgrader.proven_keyring_of_initial_keyring

let keys_of_proven_keyring = Upgrader.keys_of_proven_keyring

let keyring_storage_expr = Upgrader.keyring_storage_expr

(* Validation of a Reveal operation. As before stateful accounts, a
   duplicate reveal is rejected at application
   ([Previously_revealed_key]), not during validation. *)
let validate_reveal _ctxt remaining_gas address reveal =
  let open Lwt_result_syntax in
  match reveal with
  | Legacy_reveal {public_key; proof} ->
      (* [Reveal] targets pkh-backed sources only; tza accounts are
         created by an [Init_account]. *)
      let*? () =
        error_when
          (Implicit_account_repr.is_tza address)
          (Validate_errors.Manager.Reveal_with_tza_source {source = address})
      in
      let*? () = Contract_manager_storage.check_public_key public_key address in
      let*? () = check_tz7_public_key remaining_gas public_key in
      let*? () =
        check_bls_proof_for_manager_pk remaining_gas address public_key proof
      in
      return_unit

(* Reserve the cost of every verification before charging fees. *)
let check_init_account_proofs remaining_gas source proven =
  let open Result_syntax in
  let+ (_ : Gas.Arith.fp) =
    List.fold_left_e
      (fun remaining_gas (_, public_key, proof) ->
        let* () =
          error_unless
            (Operation.keyring_proof_has_key_scheme public_key proof)
            (Validate_errors.Manager.Invalid_keyring_proof {source; public_key})
        in
        record_trace
          Validate_errors.Manager.Insufficient_gas_for_manager
          (Gas.consume_from
             remaining_gas
             (Operation_costs.check_keyring_proof_cost ~source ~public_key)))
      remaining_gas
      proven
  in
  ()

let apply_init_account_proofs ctxt ~chain_id source proven =
  let open Result_syntax in
  List.fold_left_e
    (fun ctxt (_, public_key, proof) ->
      let* ctxt =
        Gas.consume
          ctxt
          (Operation_costs.check_keyring_proof_cost ~source ~public_key)
      in
      let+ () =
        error_unless
          (Operation.check_keyring_proof ~chain_id ~source ~public_key proof)
          (Validate_errors.Manager.Invalid_keyring_proof {source; public_key})
      in
      ctxt)
    ctxt
    proven

(* Validation of an [Init_account]: its source is a tza account (an
   implicit account upgrades by calling the upgrader, see {!Upgrader}),
   its [authenticator_code_hash] is the keyring's, its initial keyring a
   well-formed keyring in Optimized form, each key with its proof of
   possession (verified at application), the address of the source the
   hash of its commitment (to the storage of the keyring: its keys without
   their proofs), and the source is not stateful already. The signature of
   a new tza account is checked against the keyring it commits
   ([Authenticator_contract.authorization]). Decoding gas for
   [initial_keyring] was consumed by the caller. *)
let validate_init_account ctxt remaining_gas source ~authenticator_code_hash
    ~initial_keyring ~salt =
  let open Lwt_result_syntax in
  let*? () =
    error_unless
      (Implicit_account_repr.is_tza source)
      (Validate_errors.Manager.Init_account_requires_tza {source})
  in
  let*? () =
    error_unless
      (Script_expr_hash.equal
         authenticator_code_hash
         Authenticator_repr.keyring_code_hash)
      (Validate_errors.Manager.Init_account_unknown_authenticator_code_hash
         {authenticator_code_hash})
  in
  let*? keyring_expr = Script_repr.force_decode initial_keyring in
  let*? proven = proven_keyring_of_initial_keyring keyring_expr in
  let*? () = check_init_account_proofs remaining_gas source proven in
  (* The address commits to the storage of the keyring: the proofs sign
     the address, and so are not part of it. *)
  let storage_bytes =
    Data_encoding.Binary.to_bytes_exn
      Script_repr.expr_encoding
      (keyring_storage_expr (keys_of_proven_keyring proven))
  in
  let expected =
    Implicit_account_repr.hash_tza
      [Script_expr_hash.to_bytes authenticator_code_hash; storage_bytes; salt]
  in
  let*? () =
    error_unless
      (Implicit_account_repr.equal expected source)
      (Validate_errors.Manager.Init_account_address_mismatch {source; expected})
  in
  let* installed =
    Internal_for_authenticator_contract.is_installed ctxt source
  in
  fail_when
    installed
    (Validate_errors.Manager.Init_account_already_initialized {source})

let apply_reveal ~ctxt ~ctxt_before_op address reveal =
  let open Lwt_result_syntax in
  let open Apply_results in
  match reveal with
  | Legacy_reveal {public_key; proof} ->
      let source_contract = Contract.Implicit address in
      (* Re-check allocation: fees may have emptied the source between
         validate and apply. *)
      let* () = Contract.must_be_allocated ctxt source_contract in
      (* Cryptographic BLS proof verification (gas was reserved at
         validate). *)
      let* ctxt = apply_bls_proof_for_manager_pk ctxt public_key proof in
      (* The consistency of the key with the address was checked at
         validation. *)
      let* ctxt =
        Contract.reveal_manager_key
          ~check_consistency:false
          ctxt
          address
          public_key
      in
      return
        ( ctxt,
          Legacy_reveal_result
            {consumed_gas = Gas.consumed ~since:ctxt_before_op ~until:ctxt},
          [] )

(* The checks of an [Init_account] decode the keys and the proofs of its
   initial keyring (at most [max_keys]), and serialize and hash the storage
   of the keyring: charged a bound, during validation and application. *)
let init_account_checks_cost = Upgrader.keyring_checks_cost

(* Application of an [Init_account]: install the keyring at the address of
   its (tza) source. The checks ran during validation, and run again in
   [Upgrader.install_keyring], with the allocation of the source (fees may
   have emptied it, as in [apply_reveal]); the proofs of possession of its
   keys are verified. The storage writes are carbonated, charged to the
   operation. *)
let apply_init_account ~chain_id ~ctxt ~ctxt_before_op source ~initial_keyring =
  let open Lwt_result_syntax in
  let open Apply_results in
  let* ctxt, storage_size =
    Upgrader.install_keyring
      ctxt
      source
      ~initial_keyring
      ~check_keys:(fun ctxt proven ->
        apply_init_account_proofs ctxt ~chain_id source proven)
  in
  return
    ( ctxt,
      Init_account_result
        {
          (* The storage burn is debited by the generic
             storage-fees step in [Apply], which appends its
             balance updates to this list. *)
          balance_updates = [];
          consumed_gas = Gas.consumed ~since:ctxt_before_op ~until:ctxt;
          storage_size;
        },
      [] )
