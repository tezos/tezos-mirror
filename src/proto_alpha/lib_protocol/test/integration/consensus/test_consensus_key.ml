(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2022 Nomadic Labs <contact@nomadic-labs.com>                *)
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

(** Testing
    -------
    Component:  Protocol (delegate_storage)
    Invocation: dune exec src/proto_alpha/lib_protocol/test/integration/consensus/main.exe \
                  -- --file test_consensus_key.ml
    Subject:    consensus keys of delegates
 *)

open Protocol
open Alpha_context

let constants =
  {
    Default_parameters.constants_test with
    issuance_weights =
      {
        Default_parameters.constants_test.issuance_weights with
        base_total_issued_per_minute = Tez.zero;
      };
    consensus_threshold_size = 0;
    origination_size = 0;
  }

let update_consensus_key blk delegate public_key =
  let open Lwt_result_syntax in
  let nb_delay_cycles = constants.consensus_rights_delay + 1 in
  let* update_ck =
    Op.update_consensus_key (B blk) (Contract.Implicit delegate) public_key
  in
  let* blk' = Block.bake ~operation:update_ck blk in
  Block.bake_until_n_cycle_end nb_delay_cycles blk'

let transfer_tokens blk source destination amount =
  let open Lwt_result_syntax in
  let* transfer_op =
    Op.transaction
      (B blk)
      (Contract.Implicit source)
      (Contract.Implicit destination)
      amount
  in
  Block.bake ~operation:transfer_op blk

let test_tz4_consensus_key () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let account1_pkh = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Bls () in
  let delegate = account1_pkh in
  let consensus_pk = consensus_account.pk in
  let consensus_pkh = consensus_account.pkh in
  let* blk' =
    (* FIXME-PA *)
    transfer_tokens
      genesis
      account1_pkh
      (Implicit_account_repr.Forbidden.of_pkh consensus_pkh)
      Tez.one_mutez
  in
  let* operation =
    Op.update_consensus_key (B blk') (Contract.Implicit delegate) consensus_pk
  in
  let* inc = Incremental.begin_construction blk' in

  let expect_failure =
    Error_helpers.expect_missing_bls_proof
      ~loc:__LOC__
      ~kind_pk:Consensus_pk
      ~pk:consensus_pk (* FIXME-PA *)
      ~source_pkh:(Implicit_account_repr.Forbidden.to_pkh delegate)
  in
  let* (_i : Incremental.t) =
    Incremental.validate_operation ~expect_failure inc operation
  in
  let proof_signer = Account.new_account ~algo:Bls () in
  let* operation_with_incorrect_proof =
    Op.update_consensus_key (* FIXME-PA *)
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh proof_signer.pkh))
      (B blk')
      (Contract.Implicit delegate)
      consensus_pk
  in
  let expect_apply_failure =
    Error_helpers.expect_incorrect_bls_proof
      ~loc:__LOC__
      ~kind_pk:Consensus_pk
      ~pk:consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure
      inc
      operation_with_incorrect_proof
  in
  (* update_consensus_key with incorrect ciphersuite *)
  let proof_incorrect_ciphersuite =
    match (consensus_account.sk, consensus_account.pk) with
    | Bls sk, Bls pk ->
        let signature =
          Signature.Bls.sign sk (Bls12_381_signature.MinPk.pk_to_bytes pk)
        in
        Some (Signature.of_bls signature)
    | _ -> None
  in
  let* operation_with_incorrect_ciphersuite =
    Op.update_consensus_key
      ~forge_proof:proof_incorrect_ciphersuite
      (B blk')
      (Contract.Implicit delegate)
      consensus_pk
  in
  let expect_apply_failure =
    Error_helpers.expect_incorrect_bls_proof
      ~loc:__LOC__
      ~kind_pk:Consensus_pk
      ~pk:consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure
      inc
      operation_with_incorrect_ciphersuite
  in

  (* update_consensus_key with correct proof *)
  let* operation_with_correct_proof =
    Op.update_consensus_key (* FIXME-PA *)
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh consensus_account.pkh))
      (B blk')
      (Contract.Implicit delegate)
      consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.add_operation inc operation_with_correct_proof
  in
  return_unit

let test_tz5_consensus_key () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let account1_pkh = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Mldsa44 () in
  let delegate = account1_pkh in
  let consensus_pk = consensus_account.pk in
  let* operation =
    Op.update_consensus_key
      (B genesis)
      (Contract.Implicit delegate)
      consensus_pk
  in
  let tz5_pk = match consensus_pk with Mldsa44 pk -> pk | _ -> assert false in
  let expect_failure = function
    | [
        Environment.Ecoproto_error
          (Delegate_consensus_key.Invalid_consensus_key_update_tz5 (pk, kind));
      ]
      when Signature.Mldsa44.Public_key.(pk = tz5_pk) && kind = Consensus ->
        return_unit
    | err ->
        failwith
          "Error trace:@,\
          \ %a does not match the \
           [Delegate_consensus_key.Invalid_consensus_key_update_tz5] error"
          Error_monad.pp_print_trace
          err
  in
  let* inc = Incremental.begin_construction genesis in
  let* (_i : Incremental.t) =
    Incremental.validate_operation ~expect_failure inc operation
  in
  return_unit

let test_consensus_key_with_unused_proof () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let account1_pkh = Context.Contract.pkh contract in
  let consensus_account = Account.new_account () in
  let delegate = account1_pkh in
  let consensus_pk = consensus_account.pk in
  let consensus_pkh = consensus_account.pkh in
  let* blk' =
    (* FIXME-PA *)
    transfer_tokens
      genesis
      account1_pkh
      (Implicit_account_repr.Forbidden.of_pkh consensus_pkh)
      Tez.one_mutez
  in
  let proof_signer = Account.new_account ~algo:Bls () in
  let* operation =
    Op.update_consensus_key (* FIXME-PA *)
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh proof_signer.pkh))
      (B blk')
      (Contract.Implicit delegate)
      consensus_pk
  in
  let* inc = Incremental.begin_construction blk' in
  let expect_failure =
    Error_helpers.expect_unused_bls_proof ~loc:__LOC__ ~kind_pk:Consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.validate_operation ~expect_failure inc operation
  in
  return_unit

let test_attestation_with_consensus_key () =
  let open Lwt_result_wrap_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let account1_pkh = Context.Contract.pkh contract in
  let consensus_account = Account.new_account () in
  let delegate = account1_pkh in
  let consensus_pk = consensus_account.pk in
  let consensus_pkh = consensus_account.pkh in
  let* blk' =
    (* FIXME-PA *)
    transfer_tokens
      genesis
      account1_pkh
      (Implicit_account_repr.Forbidden.of_pkh consensus_pkh)
      Tez.one_mutez
  in
  let* b_pre = update_consensus_key blk' delegate consensus_pk in
  let* b = Block.bake b_pre in
  (* There is only one delegate, so its minimal slot is zero. *)
  let*?@ slot = Slot.of_int 0 in
  let* attestation =
    (* FIXME-PA *)
    Op.attestation
      ~attesting_slot:
        {
          slot;
          consensus_pkh = Implicit_account_repr.Forbidden.to_pkh account1_pkh;
        }
      b
  in
  let*! res = Block.bake ~operation:attestation b in
  let* () =
    Assert.proto_error ~loc:__LOC__ res (function
      | Operation.Invalid_signature -> true
      | _ -> false)
  in
  let* attestation = Op.attestation ~attesting_slot:{slot; consensus_pkh} b in
  let* (_good_block : Block.t) = Block.bake ~operation:attestation b in
  return_unit

(* BLS48-581 (tz7) consensus keys. *)

let expect_forbidden_tz7_consensus_key ~loc errs =
  Assert.expect_error ~loc errs (function
    | [Delegate_consensus_key.Invalid_consensus_key_update_tz7 (_, Consensus)]
      ->
        true
    | _ -> false)

let test_tz7_consensus_key () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Bls48 () in
  let consensus_pk = consensus_account.pk in
  let* inc = Incremental.begin_construction genesis in
  (* Without a proof of possession *)
  let* operation =
    Op.update_consensus_key
      (B genesis)
      (Contract.Implicit delegate)
      consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (Error_helpers.expect_missing_bls_proof
           ~loc:__LOC__
           ~kind_pk:Consensus_pk
           ~pk:consensus_pk
           ~source_pkh:(Implicit_account_repr.Forbidden.to_pkh delegate))
      inc
      operation
  in
  (* With a tz7 proof made by another key *)
  let proof_signer = Account.new_account ~algo:Bls48 () in
  let* operation =
    Op.update_consensus_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh proof_signer.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:
        (Error_helpers.expect_incorrect_bls_proof
           ~loc:__LOC__
           ~kind_pk:Consensus_pk
           ~pk:consensus_pk)
      inc
      operation
  in
  (* With a tz4 proof: the proof must be of the scheme of the key *)
  let tz4_signer = Account.new_account ~algo:Bls () in
  let* operation =
    Op.update_consensus_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh tz4_signer.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      consensus_pk
  in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (Error_helpers.expect_incorrect_bls_proof
           ~loc:__LOC__
           ~kind_pk:Consensus_pk
           ~pk:consensus_pk)
      inc
      operation
  in
  (* With a correct proof *)
  let* operation =
    Op.update_consensus_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh consensus_account.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      consensus_pk
  in
  let* (_i : Incremental.t) = Incremental.add_operation inc operation in
  return_unit

(* A tz4 key with a tz7 proof is refused too. *)
let test_tz4_consensus_key_with_tz7_proof () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Bls () in
  let tz7_signer = Account.new_account ~algo:Bls48 () in
  let* operation =
    Op.update_consensus_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh tz7_signer.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      consensus_account.pk
  in
  let* inc = Incremental.begin_construction genesis in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (Error_helpers.expect_incorrect_bls_proof
           ~loc:__LOC__
           ~kind_pk:Consensus_pk
           ~pk:consensus_account.pk)
      inc
      operation
  in
  return_unit

(* Without [tz7_consensus_key_enable], tz7 consensus keys are
   refused. *)
let test_tz7_consensus_key_flag_off () =
  let open Lwt_result_syntax in
  let* genesis, contract =
    Context.init_with_constants1
      {constants with tz7_consensus_key_enable = false}
  in
  let delegate = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Bls48 () in
  let* operation =
    Op.update_consensus_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh consensus_account.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      consensus_account.pk
  in
  let* inc = Incremental.begin_construction genesis in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(expect_forbidden_tz7_consensus_key ~loc:__LOC__)
      inc
      operation
  in
  return_unit

(* A tz7 key cannot be the key of a delegate (an account), only its
   consensus key: a tz7 delegate is refused at bootstrap. *)
let test_tz7_delegate_refused_at_bootstrap () =
  let open Lwt_result_syntax in
  let tz7_account = Account.new_account ~algo:Bls48 () in
  let*? others = Account.generate_accounts 2 in
  let*! res =
    Block.genesis (Account.make_bootstrap_accounts (tz7_account :: others))
  in
  Assert.error ~loc:__LOC__ res (function
    | Environment.Ecoproto_error
        (Delegate_storage.Contract.Tz7_cannot_be_a_delegate _) ->
        true
    | _ -> false)

(* A delegate whose consensus key becomes a tz7 key attests with it, in an
   aggregate. Its unaggregated attestations are valid in the mempool only. *)
let test_attestation_with_tz7_consensus_key () =
  let open Lwt_result_wrap_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Bls48 () in
  let* update =
    Op.update_consensus_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh consensus_account.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      consensus_account.pk
  in
  let* b = Block.bake ~operation:update genesis in
  let* b =
    Block.bake_until_n_cycle_end (constants.consensus_rights_delay + 1) b
  in
  let* b = Block.bake b in
  let* attester = Context.get_attester (B b) in
  let* () =
    Assert.equal_pkh
      ~loc:__LOC__
      (Implicit_account_repr.Forbidden.of_pkh attester.consensus_key)
      (Implicit_account_repr.Forbidden.of_pkh consensus_account.pkh)
  in
  (* There is only one delegate, so its minimal slot is zero. *)
  let*?@ slot = Slot.of_int 0 in
  let attesting_slot = {Op.slot; consensus_pkh = consensus_account.pkh} in
  let* attestation = Op.attestation ~attesting_slot b in
  let* inc = Incremental.begin_construction ~mempool_mode:true b in
  let* inc = Incremental.add_operation inc attestation in
  let* (_ : Block.t) = Incremental.finalize_block inc in
  let*! res = Block.bake ~operation:attestation b in
  let* () =
    Assert.proto_error
      ~loc:__LOC__
      res
      (Error_helpers.unaggregated_eligible_attestation
         ~kind:Validate_errors.Consensus.Attestation)
  in
  let* aggregate = Op.attestations_aggregate ~scheme:Tz7 b in
  let* (_good_block : Block.t) = Block.bake ~operation:aggregate b in
  return_unit

(* BLS48-581 (tz7) companion keys. *)

let test_tz7_companion_key () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let companion = Account.new_account ~algo:Bls48 () in
  let* inc = Incremental.begin_construction genesis in
  let* operation =
    Op.update_companion_key
      (B genesis)
      (Contract.Implicit delegate)
      companion.pk
  in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (Error_helpers.expect_missing_bls_proof
           ~loc:__LOC__
           ~kind_pk:Companion_pk
           ~pk:companion.pk
           ~source_pkh:(Implicit_account_repr.Forbidden.to_pkh delegate))
      inc
      operation
  in
  let* operation =
    Op.update_companion_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh companion.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      companion.pk
  in
  let* (_i : Incremental.t) = Incremental.add_operation inc operation in
  return_unit

let test_tz7_companion_key_flag_off () =
  let open Lwt_result_syntax in
  let* genesis, contract =
    Context.init_with_constants1
      {constants with tz7_consensus_key_enable = false}
  in
  let delegate = Context.Contract.pkh contract in
  let companion = Account.new_account ~algo:Bls48 () in
  let* operation =
    Op.update_companion_key
      ~proof_signer:
        (Contract.Implicit
           (Implicit_account_repr.Forbidden.of_pkh companion.pkh))
      (B genesis)
      (Contract.Implicit delegate)
      companion.pk
  in
  let* inc = Incremental.begin_construction genesis in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(fun errs ->
        Assert.expect_error ~loc:__LOC__ errs (function
          | [
              Delegate_consensus_key.Invalid_consensus_key_update_tz7
                (_, Companion);
            ] ->
              true
          | _ -> false))
      inc
      operation
  in
  return_unit

let tests =
  Tztest.
    [
      tztest "tz4 consensus key" `Quick test_tz4_consensus_key;
      tztest "tz5 consensus key" `Quick test_tz5_consensus_key;
      tztest
        "consensus key update with unused proof"
        `Quick
        test_consensus_key_with_unused_proof;
      tztest "attestation with ck" `Quick test_attestation_with_consensus_key;
      tztest "tz7 consensus key" `Quick test_tz7_consensus_key;
      tztest
        "tz4 consensus key with a tz7 proof"
        `Quick
        test_tz4_consensus_key_with_tz7_proof;
      tztest
        "tz7 consensus key refused when the flag is off"
        `Quick
        test_tz7_consensus_key_flag_off;
      tztest
        "tz7 delegate refused at bootstrap"
        `Quick
        test_tz7_delegate_refused_at_bootstrap;
      tztest
        "attestation with tz7 ck"
        `Quick
        test_attestation_with_tz7_consensus_key;
      tztest "tz7 companion key" `Quick test_tz7_companion_key;
      tztest
        "tz7 companion key refused when the flag is off"
        `Quick
        test_tz7_companion_key_flag_off;
    ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("consensus key", tests)]
  |> Lwt_main.run
