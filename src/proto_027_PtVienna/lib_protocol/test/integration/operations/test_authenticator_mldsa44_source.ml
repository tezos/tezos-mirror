(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Stateful accounts — ML-DSA-44 keys
    Invocation:   dune exec src/proto_027_PtVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_authenticator_mldsa44_source.ml
    Subject:      ML-DSA-44 keys cannot be implicit accounts (tz5), but can
                  be keys of a keyring: an account upgraded with an
                  ML-DSA-44 default key emits operations signed by it.
*)

open Protocol
open Alpha_context

(* A transfer to a tz5 address is rejected: no key could ever manage it. *)
let test_no_tz5_account () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let tz5 = Account.new_account ~algo:Mldsa44 () in
  let tz5_contract = Contract.Implicit (Implicit_account_repr.of_pkh tz5.pkh) in
  let* op = Op.transaction (B blk) bootstrap tz5_contract Tez.one in
  let*! res = Block.bake ~operation:op blk in
  match res with
  | Error trace -> Error_helpers.expect_tz5_account_disabled ~loc:__LOC__ trace
  | Ok _ -> failwith "a tz5 account should not be created"

let test_mldsa44_keyring_key () =
  let open Lwt_result_syntax in
  let* blk, (account, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let mldsa = Account.new_account ~algo:Mldsa44 () in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[(Authenticator_repr.default_key_name, mldsa.pk)]
      blk
      account
  in
  let* counter_before = Context.Contract.counter (B blk) account in
  let* contents =
    Op.manager_operation
      ~source:account
      (B blk)
      (Transaction
         {
           amount = Tez.one_mutez;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  let* op = Op.sign (B blk) mldsa.sk (Context.branch (B blk)) contents in
  let* blk = Block.bake ~operation:op blk in
  let* counter_after = Context.Contract.counter (B blk) account in
  Assert.equal
    ~loc:__LOC__
    Manager_counter.( = )
    "Expected counter to advance by exactly one"
    Manager_counter.pp
    counter_after
    (Manager_counter.succ counter_before)

let tests =
  [
    Tztest.tztest "no tz5 implicit account" `Quick test_no_tz5_account;
    Tztest.tztest
      "an ML-DSA-44 keyring key signs operations"
      `Quick
      test_mldsa44_keyring_key;
  ]

let () =
  Alcotest_lwt.run
    ~__FILE__
    Protocol.name
    [("stateful accounts with ML-DSA-44 keys", tests)]
  |> Lwt_main.run
