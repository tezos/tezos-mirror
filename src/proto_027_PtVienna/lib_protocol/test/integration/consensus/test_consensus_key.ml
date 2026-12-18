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
    Invocation: dune exec src/proto_027_PtVienna/lib_protocol/test/integration/consensus/main.exe \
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
    Op.update_consensus_key (B blk) (Contract.of_pkh delegate) public_key
  in
  let* blk' = Block.bake ~operation:update_ck blk in
  Block.bake_until_n_cycle_end nb_delay_cycles blk'

let transfer_tokens blk source destination amount =
  let open Lwt_result_syntax in
  let* transfer_op =
    Op.transaction
      (B blk)
      (Contract.of_pkh source)
      (Contract.of_pkh destination)
      amount
  in
  Block.bake ~operation:transfer_op blk

let test_tz5_consensus_key () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let account1_pkh = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo:Mldsa44 () in
  let delegate = account1_pkh in
  let consensus_pk = consensus_account.pk in
  let* operation =
    Op.update_consensus_key (B genesis) (Contract.of_pkh delegate) consensus_pk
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

let contract_of_pkh pkh = Contract.Implicit (Implicit_account_repr.of_pkh pkh)

let non_bls_algos : (string * Signature.algo) list =
  [("tz1", Ed25519); ("tz2", Secp256k1); ("tz3", P256)]

let all_algos : (string * Signature.algo) list = ("tz4", Bls) :: non_bls_algos

(* A context where [mallory], a registered delegate, tries to set the key of
   [alice], a funded account that is not a delegate yet, as its consensus or
   companion key. [other_delegate] is another registered delegate. *)
type squat_setup = {
  algo : Signature.algo;
  blk : Block.t;
  mallory : Implicit_account_repr.t;
  other_delegate : Implicit_account_repr.t;
  alice : Account.t;
}

let init_squat algo =
  let open Lwt_result_syntax in
  let* genesis, (contract1, contract2) =
    Context.init_with_constants2 constants
  in
  let mallory = Implicit_account_repr.of_pkh (Context.Contract.pkh contract1) in
  let other_delegate =
    Implicit_account_repr.of_pkh (Context.Contract.pkh contract2)
  in
  let alice = Account.new_account ~algo () in
  let* blk =
    match (algo : Signature.algo) with
    | Bls48 ->
        (* A tz7 consensus key needs no funded tz7 account. The two
           protocol flags are independent. *)
        return genesis
    | Ed25519 | Secp256k1 | P256 | Bls | Mldsa44 | Slhdsa ->
        let* operation =
          Op.transaction
            (B genesis)
            (Contract.Implicit mallory)
            (contract_of_pkh alice.pkh)
            (Tez.of_mutez_exn 1_000_000_000L)
        in
        Block.bake ~operation genesis
  in
  return {algo; blk; mallory; other_delegate; alice}

let update_key ~kind =
  match (kind : Operation_repr.consensus_key_kind) with
  | Consensus -> Op.update_consensus_key
  | Companion -> Op.update_companion_key

(* [squat ~kind setup proof] is the operation by which [mallory] sets the key
   of [alice] as its key of the given [kind], with the proof [proof]. *)
let squat ~kind {blk; mallory; alice; _} proof =
  update_key
    ~kind
    ~forge_proof:proof
    (B blk)
    (Contract.Implicit mallory)
    alice.pk

let expect_missing_proof ~loc ~kind {mallory; alice; _} =
  Error_helpers.expect_missing_consensus_key_proof
    ~loc
    ~kind_pk:(Operation_repr.consensus_to_public_key_kind kind)
    ~pk:alice.pk
    ~source:mallory

let expect_incorrect_proof ~loc ~kind {mallory; alice; _} =
  Error_helpers.expect_incorrect_consensus_key_proof
    ~loc
    ~kind_pk:(Operation_repr.consensus_to_public_key_kind kind)
    ~pk:alice.pk
    ~source:mallory

let bls_keys (account : Account.t) =
  match (account.sk, account.pk) with
  | Bls sk, Bls pk -> (sk, pk)
  | _ -> Stdlib.failwith "expected a BLS key"

(* The message that [mallory] must prove for the key of [alice]. *)
let squat_message {mallory; alice; _} =
  Operation.consensus_key_proof_message
    ~chain_id:Chain_id.zero
    ~delegate:mallory
    ~public_key:alice.pk

(* Proofs of possession that [mallory] could obtain without the secret key of
   [alice] for this delegate and this chain, each with a description. *)
let wrong_proofs (algo : Signature.algo) :
    (string * (squat_setup -> Signature.t)) list =
  [
    ( "made for another delegate",
      fun {other_delegate; alice; _} ->
        Op.consensus_key_proof ~delegate:other_delegate alice.sk alice.pk );
    ( "made for another chain",
      fun {blk; mallory; alice; _} ->
        let other_chain_id = Chain_id.of_block_hash blk.hash in
        assert (not (Chain_id.equal other_chain_id Chain_id.zero)) ;
        Op.consensus_key_proof
          ~chain_id:other_chain_id
          ~delegate:mallory
          alice.sk
          alice.pk );
    ( "made for another key",
      fun {mallory; alice; _} ->
        Op.consensus_key_proof
          ~delegate:mallory
          alice.sk
          (Account.new_account ~algo ()).pk );
    ( "made by another account",
      fun {mallory; alice; _} ->
        Op.consensus_key_proof
          ~delegate:mallory
          (Account.new_account ~algo ()).sk
          alice.pk );
  ]
  @
  match algo with
  | Bls ->
      [
        ( "over the public key alone, as published by a Reveal",
          fun {alice; _} ->
            Signature.of_bls
              (Signature.Bls.of_bytes_exn
                 (Signature.Bls.pop_prove (fst (bls_keys alice)))) );
        ( "that is a BLS signature of the message",
          fun setup ->
            Signature.of_bls
              (Signature.Bls.sign
                 (fst (bls_keys setup.alice))
                 (squat_message setup)) );
        ( "that is a BLS signature of the public key",
          fun {alice; _} ->
            let sk, pk = bls_keys alice in
            Signature.of_bls
              (Signature.Bls.sign sk (Bls12_381_signature.MinPk.pk_to_bytes pk))
        );
      ]
  | Bls48 ->
      [
        ( "over the public key alone",
          fun {alice; _} ->
            match alice.sk with
            | Bls48 sk ->
                Signature.of_bls48
                  (Signature.Bls48.of_bytes_exn (Signature.Bls48.pop_prove sk))
            | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ ->
                assert false );
      ]
  | Ed25519 | Secp256k1 | P256 | Mldsa44 | Slhdsa ->
      [
        ( "signed with the generic operation watermark",
          fun setup ->
            Signature.sign
              ~watermark:Generic_operation
              setup.alice.sk
              (squat_message setup) );
      ]

(* Proofs that cannot be valid for a key of this scheme whatever the message:
   they are refused by the validation, before fees are paid. *)
let wrong_scheme_proofs (algo : Signature.algo) :
    (string * (squat_setup -> Signature.t)) list =
  let bls_proofs other =
    [
      ( "that is a proof of the other BLS scheme",
        fun {mallory; alice; _} ->
          Op.consensus_key_proof
            ~delegate:mallory
            (Account.new_account ~algo:other ()).sk
            alice.pk );
      ( "that is a signature of another scheme",
        fun {mallory; alice; _} ->
          Op.consensus_key_proof
            ~delegate:mallory
            (Account.new_account ~algo:Ed25519 ()).sk
            alice.pk );
      ( "that is 64 bytes, as decoded from a signature of another scheme",
        fun _ -> Signature.Unknown (Bytes.make 64 '\x00') );
    ]
  in
  match algo with
  | Bls -> bls_proofs Bls48
  | Bls48 -> bls_proofs Bls
  | Ed25519 | Secp256k1 | P256 | Mldsa44 | Slhdsa ->
      [
        ( "that is an ML-DSA signature",
          fun {mallory; alice; _} ->
            Op.consensus_key_proof
              ~delegate:mallory
              (Account.new_account ~algo:Mldsa44 ()).sk
              alice.pk );
        ( "that is a BLS proof of possession",
          fun {mallory; alice; _} ->
            Op.consensus_key_proof
              ~delegate:mallory
              (Account.new_account ~algo:Bls ()).sk
              alice.pk );
      ]

(** A delegate cannot set the key of another account as its consensus key
    (or companion key, for a BLS key) without a proof of possession. *)
let test_missing_proof_is_refused ~kind algo () =
  let open Lwt_result_syntax in
  let* setup = init_squat algo in
  let* inc = Incremental.begin_construction setup.blk in
  let* operation = squat ~kind setup None in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(expect_missing_proof ~loc:__LOC__ ~kind setup)
      inc
      operation
  in
  return_unit

(** Nor with a proof that it could obtain without the secret key of that
    account for this delegate and this chain (see [wrong_proofs]). *)
let test_wrong_proof_is_refused ~kind algo make_proof () =
  let open Lwt_result_syntax in
  let* setup = init_squat algo in
  let* inc = Incremental.begin_construction setup.blk in
  let* operation = squat ~kind setup (Some (make_proof setup)) in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(expect_incorrect_proof ~loc:__LOC__ ~kind setup)
      inc
      operation
  in
  return_unit

(** A proof of another scheme than the key is refused by the validation. *)
let test_wrong_scheme_proof_is_refused ~kind algo make_proof () =
  let open Lwt_result_syntax in
  let* setup = init_squat algo in
  let* inc = Incremental.begin_construction setup.blk in
  let* operation = squat ~kind setup (Some (make_proof setup)) in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(expect_incorrect_proof ~loc:__LOC__ ~kind setup)
      inc
      operation
  in
  return_unit

(** The proof made by the owner of the key for this delegate and this chain
    is accepted. *)
let test_correct_proof_is_accepted ~kind algo () =
  let open Lwt_result_syntax in
  let* setup = init_squat algo in
  let* inc = Incremental.begin_construction setup.blk in
  let* operation =
    update_key
      ~kind
      (B setup.blk)
      (Contract.Implicit setup.mallory)
      setup.alice.pk
  in
  let* (_ : Incremental.t) = Incremental.add_operation inc operation in
  return_unit

(** A stateful delegate's current manager authorizes the operation, while
    the proposed consensus key consents to the delegate's stable address. *)
let test_stateful_consensus_key_update () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let source = Implicit_account_repr.of_pkh delegate in
  let* blk, manager = Stateful_slashing_helpers.rotate_to_mldsa blk delegate in
  let candidate = Account.new_account ~algo:Ed25519 () in
  let operation_for blk proof_delegate =
    let proof =
      Op.consensus_key_proof ~delegate:proof_delegate candidate.sk candidate.pk
    in
    Stateful_slashing_helpers.operation
      (B blk)
      ~source
      ~sk:manager.sk
      (Update_consensus_key
         {kind = Consensus; public_key = candidate.pk; proof = Some proof})
  in
  let* misplaced =
    operation_for blk (Implicit_account_repr.of_pkh manager.pkh)
  in
  let* inc = Incremental.begin_construction blk in
  let* inc =
    Incremental.add_operation
      ~expect_apply_failure:
        (Error_helpers.expect_incorrect_consensus_key_proof
           ~loc:__LOC__
           ~kind_pk:(Operation_repr.consensus_to_public_key_kind Consensus)
           ~pk:candidate.pk
           ~source)
      inc
      misplaced
  in
  let* blk = Incremental.finalize_block inc in
  let* before = Context.Delegate.consensus_key (B blk) delegate in
  let* () = Assert.is_true ~loc:__LOC__ (List.is_empty before.pendings) in
  let* operation = operation_for blk source in
  let* blk = Block.bake ~operation blk in
  let* info = Context.Delegate.consensus_key (B blk) delegate in
  let* () =
    Assert.equal_pkh ~loc:__LOC__ info.active.consensus_key_pkh delegate
  in
  match info.pendings with
  | [(_, key)] ->
      Assert.equal_pkh ~loc:__LOC__ key.consensus_key_pkh candidate.pkh
  | _ -> failwith "expected a single pending consensus key update"

(* [register_and_check_key blk alice] registers [alice] as a delegate and
   checks that its consensus key is its own key. *)
let register_and_check_key blk (alice : Account.t) =
  let open Lwt_result_syntax in
  let* operation =
    Op.delegation
      ~force_reveal:true
      (B blk)
      (contract_of_pkh alice.pkh)
      (Some alice.pkh)
  in
  let* blk = Block.bake ~operation blk in
  let* info = Context.Delegate.consensus_key (B blk) alice.pkh in
  let* () =
    Assert.equal_pkh ~loc:__LOC__ info.active.consensus_key_pkh alice.pkh
  in
  return blk

(** The squat of a key through a pending update: the update of [mallory]
    would become active only after the activation delay, but would mark the
    key as used at once. It is refused, so that no key is pending for
    [mallory], and [alice] registers as a delegate with her key within the
    activation delay. *)
let test_pending_squat_is_refused algo () =
  let open Lwt_result_syntax in
  let* setup = init_squat algo in
  let* inc = Incremental.begin_construction setup.blk in
  let proof =
    Op.consensus_key_proof
      ~delegate:setup.other_delegate
      setup.alice.sk
      setup.alice.pk
  in
  let* operation = squat ~kind:Consensus setup (Some proof) in
  let* inc =
    Incremental.add_operation
      ~expect_apply_failure:
        (expect_incorrect_proof ~loc:__LOC__ ~kind:Consensus setup)
      inc
      operation
  in
  let* blk = Incremental.finalize_block inc in
  let* delegate =
    match Implicit_account_repr.to_pkh_opt setup.mallory with
    | Some pkh -> return pkh
    | None -> failwith "Expected a delegate with a public key hash"
  in
  let* info = Context.Delegate.consensus_key (B blk) delegate in
  let* () = Assert.is_true ~loc:__LOC__ (List.is_empty info.pendings) in
  let* (_ : Block.t) = register_and_check_key blk setup.alice in
  return_unit

(** The proof of possession that an account publishes in the [Reveal] of its
    tz4 key is over the public key alone. Another delegate cannot replay it
    to set this key as its consensus or companion key, and the owner of the
    key can then register as a delegate with it. *)
let test_tz4_reveal_proof_replay_is_refused ~kind () =
  let open Lwt_result_syntax in
  let* setup = init_squat Bls in
  let reveal_proof =
    match Op.create_proof setup.alice.sk with
    | Some proof -> proof
    | None -> Stdlib.failwith "expected a BLS key"
  in
  let* operation =
    Op.revelation ~forge_proof:(Some reveal_proof) (B setup.blk) setup.alice.pk
  in
  let* blk = Block.bake ~operation setup.blk in
  let setup = {setup with blk} in
  let* operation = squat ~kind setup (Some (Signature.of_bls reveal_proof)) in
  let* inc = Incremental.begin_construction blk in
  let* inc =
    Incremental.add_operation
      ~expect_apply_failure:(expect_incorrect_proof ~loc:__LOC__ ~kind setup)
      inc
      operation
  in
  let* blk = Incremental.finalize_block inc in
  let* (_ : Block.t) = register_and_check_key blk setup.alice in
  return_unit

(** The initial consensus key of a delegate is its manager key, whose
    possession is proven by the signature of the registration and, for a
    tz4 key, by the proof of its [Reveal]. Registering with the key of
    another account as consensus key takes an [Update_consensus_key] in the
    same batch, which is refused without a proof for this delegate: the
    whole batch fails, and both accounts then register with their own keys. *)
let test_registration_with_another_key_is_refused algo () =
  let open Lwt_result_syntax in
  let* setup = init_squat algo in
  let eve = Account.new_account ~algo:Ed25519 () in
  let eve_contract = contract_of_pkh eve.pkh in
  let eve_delegate = Implicit_account_repr.of_pkh eve.pkh in
  let* blk =
    let* operation =
      Op.transaction
        (B setup.blk)
        (Contract.Implicit setup.mallory)
        eve_contract
        (Tez.of_mutez_exn 1_000_000_000L)
    in
    let* blk = Block.bake ~operation setup.blk in
    let* operation = Op.revelation (B blk) eve.pk in
    Block.bake ~operation blk
  in
  let* delegation = Op.delegation (B blk) eve_contract (Some eve.pkh) in
  let* squat =
    Op.update_consensus_key
      ~forge_proof:
        (Some
           (Op.consensus_key_proof
              ~delegate:setup.other_delegate
              setup.alice.sk
              setup.alice.pk))
      (B blk)
      eve_contract
      setup.alice.pk
  in
  let* operation =
    Op.batch_operations
      ~recompute_counters:true
      ~source:eve_contract
      (B blk)
      [delegation; squat]
  in
  let* inc = Incremental.begin_construction blk in
  let* inc =
    Incremental.add_operation
      ~expect_apply_failure:
        (expect_incorrect_proof
           ~loc:__LOC__
           ~kind:Consensus
           {setup with mallory = eve_delegate})
      inc
      operation
  in
  let* blk = Incremental.finalize_block inc in
  (* The delegation of the failed batch is not applied either. *)
  let* eve_delegate_after =
    Context.Contract.delegate_opt (B blk) eve_contract
  in
  let* () =
    Assert.is_none
      ~loc:__LOC__
      ~pp:Signature.Public_key_hash.pp
      eve_delegate_after
  in
  let* blk = register_and_check_key blk eve in
  let* (_ : Block.t) = register_and_check_key blk setup.alice in
  return_unit

(** A delegate whose consensus key is another key needs a proof of
    possession to switch back to its own manager key too: no proof is
    refused at validation, a proof for another delegate at application, and
    its own proof is accepted. *)
let test_switching_back_to_the_manager_key_needs_a_proof algo () =
  let open Lwt_result_syntax in
  let* {blk; other_delegate; alice; _} = init_squat algo in
  let* blk = register_and_check_key blk alice in
  let delegate = Implicit_account_repr.of_pkh alice.pkh in
  let consensus_account = Account.new_account () in
  let* blk = update_consensus_key blk alice.pkh consensus_account.pk in
  let* info = Context.Delegate.consensus_key (B blk) alice.pkh in
  let* () =
    Assert.equal_pkh
      ~loc:__LOC__
      info.active.consensus_key_pkh
      consensus_account.pkh
  in
  let switch_back ?forge_proof () =
    Op.update_consensus_key
      ?forge_proof
      (B blk)
      (contract_of_pkh alice.pkh)
      alice.pk
  in
  let* inc = Incremental.begin_construction blk in
  let* operation = switch_back ~forge_proof:None () in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (Error_helpers.expect_missing_consensus_key_proof
           ~loc:__LOC__
           ~kind_pk:Consensus_pk
           ~pk:alice.pk
           ~source:delegate)
      inc
      operation
  in
  let* operation =
    switch_back
      ~forge_proof:
        (Some
           (Op.consensus_key_proof ~delegate:other_delegate alice.sk alice.pk))
      ()
  in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:
        (Error_helpers.expect_incorrect_consensus_key_proof
           ~loc:__LOC__
           ~kind_pk:Consensus_pk
           ~pk:alice.pk
           ~source:delegate)
      inc
      operation
  in
  let* operation = switch_back () in
  let* (_ : Incremental.t) = Incremental.add_operation inc operation in
  return_unit

(* The gas that [operation], an [Update_consensus_key] of [delegate] to
   [public_key] with a proof, needs: the manager operation, the check of
   its signature and the check of the proof. *)
let gas_of_update ~delegate ~public_key (operation : packed_operation) =
  let {shell; protocol_data = Operation_data protocol_data} = operation in
  let signature_check =
    Operation_costs.check_signature_cost
      (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key_hash delegate)
      {shell; protocol_data}
  in
  let proof_check =
    Operation_costs.check_consensus_key_proof_cost
      ~delegate:(Implicit_account_repr.of_pkh delegate)
      ~public_key
  in
  Gas.fp_of_milligas_int
    (Saturation_repr.to_int
       Gas.(
         Michelson_v1_gas.Cost_of.manager_operation +@ signature_check
         +@ proof_check))

(* [gas_units n] is [n] units of gas, as a gas limit. *)
let gas_units n = Op.Custom_gas (Gas.Arith.integral_exn n)

(** The validation of the operation reserves the gas needed to check the
    proof of possession at application. This is a bound with slack, not the
    exact threshold: the needed gas is computed on an operation with a [High]
    gas limit, whose encoding, and so the cost of its signature, differs
    slightly from that of the operations tested. An operation with a gas limit
    one unit under the floor of the needed gas is refused at validation, and
    one with a limit one unit over its ceiling is accepted. *)
let test_gas_of_proof_is_reserved algo () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let account = Account.new_account ~algo () in
  let* operation =
    Op.update_consensus_key ~gas_limit:High (B genesis) contract account.pk
  in
  let needed = gas_of_update ~delegate ~public_key:account.pk operation in
  let floor = Gas.Arith.(integral_to_z (floor needed)) in
  let ceil = Gas.Arith.(integral_to_z (ceil needed)) in
  let* inc = Incremental.begin_construction genesis in
  let* operation =
    Op.update_consensus_key
      ~gas_limit:(gas_units (Z.pred floor))
      (B genesis)
      contract
      account.pk
  in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | [
            Environment.Ecoproto_error
              Validate_errors.Manager.Insufficient_gas_for_manager;
            Environment.Ecoproto_error Raw_context.Operation_quota_exceeded;
          ] ->
            return_unit
        | errs ->
            failwith
              "Expected the gas of the proof check to be missing, got:@ %a"
              pp_print_trace
              errs)
      inc
      operation
  in
  let* operation =
    Op.update_consensus_key
      ~gas_limit:(gas_units (Z.succ ceil))
      (B genesis)
      contract
      account.pk
  in
  let* (_ : Incremental.t) = Incremental.validate_operation inc operation in
  return_unit

(** The application of the operation consumes the gas that the cost model
    gives for it: the manager operation, the check of its signature and the
    check of the proof of possession, as computed by the same cost functions
    as in the protocol. This detects a charge that is missing or added, not a
    change of the cost model itself. *)
let test_gas_of_proof_is_consumed algo () =
  let open Lwt_result_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let delegate = Context.Contract.pkh contract in
  let account = Account.new_account ~algo () in
  let* operation =
    Op.update_consensus_key ~gas_limit:High (B genesis) contract account.pk
  in
  let* inc = Incremental.begin_construction genesis in
  let* _inc, metadata = Incremental.add_operation_with_metadata inc operation in
  let* consumed_gas =
    match metadata with
    | Operation_metadata
        {
          contents =
            Single_result
              (Manager_operation_result
                 {
                   operation_result =
                     Applied (Update_consensus_key_result {consumed_gas; _});
                   _;
                 });
        } ->
        return consumed_gas
    | _ -> failwith "Expected an applied Update_consensus_key"
  in
  let expected = gas_of_update ~delegate ~public_key:account.pk operation in
  Assert.equal
    ~loc:__LOC__
    Gas.Arith.equal
    "Consumed gas"
    Gas.Arith.pp
    consumed_gas
    expected

(** A delegate sets a consensus key of the given scheme with a proof of
    possession. After the activation delay, it attests with this key. *)
let test_attestation_with_consensus_key algo () =
  let open Lwt_result_wrap_syntax in
  let* genesis, contract = Context.init_with_constants1 constants in
  let account1_pkh = Context.Contract.pkh contract in
  let consensus_account = Account.new_account ~algo () in
  let delegate = account1_pkh in
  let consensus_pk = consensus_account.pk in
  let consensus_pkh = consensus_account.pkh in
  let* blk' =
    transfer_tokens genesis account1_pkh consensus_pkh Tez.one_mutez
  in
  let* b_pre = update_consensus_key blk' delegate consensus_pk in
  let* b = Block.bake b_pre in
  (* There is only one delegate, so its minimal slot is zero. *)
  let*?@ slot = Slot.of_int 0 in
  let* attestation =
    Op.attestation ~attesting_slot:{slot; consensus_pkh = account1_pkh} b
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
    | [
        Signature_policy.Forbidden_signature_scheme
          {scheme = Bls48; role = Consensus_key};
      ] ->
        true
    | _ -> false)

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
      ~proof_signer:(Contract.of_pkh consensus_account.pkh)
      (B genesis)
      (Contract.of_pkh delegate)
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
      ~proof_signer:(Contract.of_pkh consensus_account.pkh)
      (B genesis)
      (Contract.of_pkh delegate)
      consensus_account.pk
  in
  let* b = Block.bake ~operation:update genesis in
  let* b =
    Block.bake_until_n_cycle_end (constants.consensus_rights_delay + 1) b
  in
  let* b = Block.bake b in
  let* attester = Context.get_attester (B b) in
  let* () =
    Assert.equal_pkh ~loc:__LOC__ attester.consensus_key consensus_account.pkh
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
      ~proof_signer:(Contract.of_pkh companion.pkh)
      (B genesis)
      (Contract.of_pkh delegate)
      companion.pk
  in
  let* inc = Incremental.begin_construction genesis in
  let* (_i : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(fun errs ->
        Assert.expect_error ~loc:__LOC__ errs (function
          | [
              Signature_policy.Forbidden_signature_scheme
                {scheme = Bls48; role = Companion_key};
            ] ->
              true
          | _ -> false))
      inc
      operation
  in
  return_unit

(* The tests of the proof of possession of a key of the given [kind] and
   scheme: a missing proof, each of [wrong_proofs] and [wrong_scheme_proofs],
   and the correct proof. *)
let proof_tests ~kind (name, algo) =
  let key =
    Format.sprintf
      "%s %s key"
      name
      (match (kind : Operation_repr.consensus_key_kind) with
      | Consensus -> "consensus"
      | Companion -> "companion")
  in
  Tztest.tztest
    (Format.sprintf "missing proof of a %s is refused" key)
    `Quick
    (test_missing_proof_is_refused ~kind algo)
  :: Tztest.tztest
       (Format.sprintf "correct proof of a %s is accepted" key)
       `Quick
       (test_correct_proof_is_accepted ~kind algo)
  :: List.map
       (fun (descr, make_proof) ->
         Tztest.tztest
           (Format.sprintf "proof of a %s %s is refused" key descr)
           `Quick
           (test_wrong_proof_is_refused ~kind algo make_proof))
       (wrong_proofs algo)
  @ List.map
      (fun (descr, make_proof) ->
        Tztest.tztest
          (Format.sprintf "proof of a %s %s is refused by validation" key descr)
          `Quick
          (test_wrong_scheme_proof_is_refused ~kind algo make_proof))
      (wrong_scheme_proofs algo)

let tests =
  Tztest.
    [
      tztest
        "replay of the proof of a tz4 Reveal as consensus key is refused"
        `Quick
        (test_tz4_reveal_proof_replay_is_refused ~kind:Consensus);
      tztest
        "replay of the proof of a tz4 Reveal as companion key is refused"
        `Quick
        (test_tz4_reveal_proof_replay_is_refused ~kind:Companion);
      tztest
        "stateful delegate consensus proof binds its address after manager \
         rotation"
        `Quick
        test_stateful_consensus_key_update;
      tztest "tz5 consensus key" `Quick test_tz5_consensus_key;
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
      tztest
        "tz7 companion key refused when the flag is off"
        `Quick
        test_tz7_companion_key_flag_off;
    ]
  @ List.concat_map
      (fun (name, algo) ->
        Tztest.
          [
            tztest
              (Format.sprintf "pending squat of a %s key is refused" name)
              `Quick
              (test_pending_squat_is_refused algo);
            tztest
              (Format.sprintf
                 "registration with another %s key is refused"
                 name)
              `Quick
              (test_registration_with_another_key_is_refused algo);
            tztest
              (Format.sprintf
                 "switching back to a %s manager key needs a proof"
                 name)
              `Quick
              (test_switching_back_to_the_manager_key_needs_a_proof algo);
            tztest
              (Format.sprintf
                 "gas of the proof of a %s key is reserved (bound with slack)"
                 name)
              `Quick
              (test_gas_of_proof_is_reserved algo);
            tztest
              (Format.sprintf
                 "gas of the proof of a %s key is consumed (follows the cost \
                  model)"
                 name)
              `Quick
              (test_gas_of_proof_is_consumed algo);
          ])
      all_algos
  @ List.map
      (fun (name, algo) ->
        Tztest.tztest
          (Format.sprintf "attestation with a %s consensus key" name)
          `Quick
          (test_attestation_with_consensus_key algo))
      (* The attestations of a tz4 key are aggregated, see
         [test_all_bakers_attest.ml]. *)
      non_bls_algos
  @ proof_tests ~kind:Companion ("tz4", Bls)
  @ proof_tests ~kind:Companion ("tz7", Bls48)
  @ proof_tests ~kind:Consensus ("tz7", Bls48)
  @ List.concat_map (proof_tests ~kind:Consensus) all_algos

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("consensus key", tests)]
  |> Lwt_main.run
