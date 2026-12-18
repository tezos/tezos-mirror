(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Contexts the cases run in. Protocol-specific, unlike [Plugin_bench]. *)

open Alpha_context

(** An account pays this much in fees: enough for the fee, fee/gas and
    fee/size minimums of the default mempool configuration. *)
let fee = Tez.one

(** Unwrap a test helper result, failing the test with its trace. *)
let get ~__LOC__ promise =
  Lwt.bind promise (function
    | Ok x -> Lwt.return x
    | Error trace -> Test.fail ~__LOC__ "%a" pp_print_trace trace)

(** An environment on [block], restoring the accounts known now. *)
let make_env name block : Plugin_bench.env =
  let accounts =
    List.of_seq
      (Signature.Public_key_hash.Table.to_seq_values Account.known_accounts)
  in
  let restore () =
    Signature.Public_key_hash.Table.clear Account.known_accounts ;
    List.iter Account.add_account accounts
  in
  {name; block; restore}

let constants =
  {
    Context.default_test_constants with
    consensus_threshold_size = 0;
    sc_rollup =
      {Context.default_test_constants.sc_rollup with arith_pvm_enable = true};
  }

(** Three accounts, an arith rollup, an originated contract. *)
type base = {
  env : Plugin_bench.env;
  a : Contract.t;
  b : Contract.t;
  c : Contract.t;
  rollup : Sc_rollup.t;
  contract : Contract_hash.t;
}

let pkh = Account.pkh_of_contract_exn

let base () =
  let open Lwt_result_syntax in
  let* block, accounts = Context.init_with_constants_n constants 3 in
  match accounts with
  | [a; b; c] ->
      let* rollup_op, rollup =
        Sc_rollup_helpers.origination_op
          (B block)
          b
          Sc_rollup.Kind.Example_arith
      in
      let* contract_op, contract =
        Op.contract_origination_hash ~script:Op.dummy_script (B block) a
      in
      let* block = Block.bake ~operations:[rollup_op; contract_op] block in
      return {env = make_env "base" block; a; b; c; rollup; contract}
  | _ -> failwith "three accounts expected"

(** A block in which a refutation game of an arith rollup is open, as built by
    the existing test [test_relabelled_inbox_proof.ml]. *)
type game = {
  env : Plugin_bench.env;
  rollup : Sc_rollup.t;
  player : Contract.t;
  opponent : public_key_hash;
}

let game () =
  let open Lwt_result_syntax in
  let* block, rollup, player, opponent =
    Test_relabelled_inbox_proof.game_block ()
  in
  return
    {
      env = make_env "game" block;
      rollup;
      player = Contract.Implicit player;
      opponent;
    }

(* A block in which an arith rollup exists (as the existing test
   [test_ill_formed_pvm_proof.ml] builds it). *)
let arith_rollup_block () =
  let open Lwt_result_syntax in
  let* block, originator = Context.init_with_constants1 constants in
  let* origination, rollup =
    Sc_rollup_helpers.origination_op
      (B block)
      originator
      Sc_rollup.Kind.Example_arith
  in
  let* block = Block.bake ~operation:origination block in
  return (block, rollup)

(** A block with an arith rollup and one account (the baker, which signs), as
    built by the existing test [test_ill_formed_pvm_proof.ml]. *)
type single = {
  env : Plugin_bench.env;
  rollup : Sc_rollup.t;
  source : Contract.t;
}

let single () =
  let open Lwt_result_syntax in
  let* block, rollup = arith_rollup_block () in
  let* bakers = Context.get_bakers (B block) in
  match bakers with
  | baker :: _ ->
      return
        {
          env = make_env "arith_rollup" block;
          rollup;
          source = Contract.Implicit baker;
        }
  | [] -> failwith "no baker"
