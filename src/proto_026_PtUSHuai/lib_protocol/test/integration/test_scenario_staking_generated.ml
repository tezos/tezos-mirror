(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Staking
    Invocation:   dune exec src/proto_026_PstUDtAn/lib_protocol/test/integration/main.exe \
                   -- --file test_scenario_staking_generated.ml
    Subject:      Generated sequences of staking actions.

                  Each test runs a random sequence of stake, unstake,
                  finalize, change of delegate, double baking with
                  denunciation, and waiting. The sequence is drawn from a
                  fixed seed, given in the test title. The default checks of
                  the scenario framework run after every block. They compare
                  the balances with the model, and they check Invariants 3
                  and 4 of [Staking_pseudotokens_storage]. An action that the
                  protocol rejects with an expected error is rolled back and
                  the sequence continues.
*)

open Adaptive_issuance_helpers
open State_account
open Tez_helpers.Ez_tez
open Scenario

(** Whether [errs] is a rejection that the test expects. It is one of:
    - a protocol error, if the trace has none of the errors that the
      analysis of [Staking_pseudotokens_storage] shows cannot happen;
    - [Block.No_slots_found_for], when a double baking picks a delegate with
      no baking slot.
    Any other trace comes from the test itself, for example from a failed
    balance check, and is not a rejection. *)
let is_expected_rejection errs =
  let protocol_errors =
    List.filter_map
      (function Environment.Ecoproto_error e -> Some e | _ -> None)
      errs
  in
  let unreachable =
    List.exists
      (function
        | Protocol.Misc.Unreachable_error _
        | Protocol.Tez_repr.Invalid_divisor _ ->
            true
        | _ -> false)
      protocol_errors
  in
  let no_slots =
    List.exists
      (function Block.No_slots_found_for _ -> true | _ -> false)
      errs
  in
  (not unreachable) && (no_slots || not (List.is_empty protocol_errors))

let delegates = ["d1"; "d2"]

let stakers = ["s1"; "s2"; "s3"]

(** The scenario baker. It never misbehaves, has no staker, and holds most
    of the stake, so that the chain progresses whatever happens to
    [delegates]. *)
let baker = "baker"

type action =
  | Stake of string * tez_quantity
  | Unstake of string * tez_quantity
  | Finalize of string
  | Change_delegate of string * string
  | Double_bake of string
  | Next_block
  | Wait_cycles of int

let pp_action fmt = function
  | Stake (s, q) -> Format.fprintf fmt "stake %s %a" s tez_quantity_pp q
  | Unstake (s, q) -> Format.fprintf fmt "unstake %s %a" s tez_quantity_pp q
  | Finalize s -> Format.fprintf fmt "finalize %s" s
  | Change_delegate (s, d) -> Format.fprintf fmt "set_delegate %s %s" s d
  | Double_bake d -> Format.fprintf fmt "double_bake %s" d
  | Next_block -> Format.fprintf fmt "next_block"
  | Wait_cycles n -> Format.fprintf fmt "wait %d cycles" n

let gen_action rng =
  let pick l =
    List.nth l (Random.State.int rng (List.length l))
    |> WithExceptions.Option.get ~loc:__LOC__
  in
  let amount () =
    pick
      [
        Half;
        All;
        All_but_one;
        Amount Tez.one_mutez;
        Amount (Tez.of_mutez (Random.State.int64 rng 1_000_000_000L));
      ]
  in
  match Random.State.int rng 20 with
  | 0 | 1 | 2 | 3 | 4 -> Stake (pick (stakers @ delegates), amount ())
  | 5 | 6 | 7 | 8 -> Unstake (pick (stakers @ delegates), amount ())
  | 9 | 10 -> Finalize (pick (stakers @ delegates))
  | 11 | 12 | 13 -> Change_delegate (pick stakers, pick delegates)
  | 14 -> Double_bake (pick delegates)
  | 15 | 16 -> Next_block
  | _ -> Wait_cycles (1 + Random.State.int rng 3)

let scenario_of_action = function
  | Stake (s, q) -> stake s q
  | Unstake (s, q) -> unstake s q
  | Finalize s -> finalize_unstake s
  | Change_delegate (s, d) -> set_delegate s (Some d)
  | Double_bake d -> double_bake d --> make_denunciations ()
  | Next_block -> next_block
  | Wait_cycles n -> wait_n_cycles n

(** Runs [actions] in sequence. If the protocol rejects an action other than
    [Next_block] and [Wait_cycles] with an expected error (see
    [is_expected_rejection]), rolls back to the state before it and goes on.
    Fails on any other error. *)
let run_actions actions : (t, t) scenarios =
  exec (fun input ->
      let open Lwt_result_syntax in
      let run_action (input, n_rejected) action =
        let*! output =
          match unfold_scenarios (scenario_of_action action) with
          | [(sc, _, _)] -> run_scenario sc input
          | _ -> Stdlib.invalid_arg "run_actions: branching scenario"
        in
        match (action, output) with
        | _, Ok output -> return (output, n_rejected)
        | (Next_block | Wait_cycles _), Error errs -> fail errs
        | _, Error errs when is_expected_rejection errs ->
            Log.info
              "Action rejected, rolled back: %a"
              Error_monad.pp_print_trace
              errs ;
            return (input, n_rejected + 1)
        | _, Error errs -> fail errs
      in
      let* output, n_rejected =
        List.fold_left_es run_action (input, 0) actions
      in
      Log.info "%d of %d actions rolled back" n_rejected (List.length actions) ;
      return output)

let init =
  let params =
    {
      limit_of_staking_over_baking = Q.of_int 5;
      edge_of_baking_over_staking = Q.(1 // 2);
    }
  in
  let add_staker name delegate =
    add_account_with_funds
      name
      ~funder:baker
      (Amount (Tez.of_mutez 1_000_000_000_000L))
    --> set_delegate name (Some delegate)
  in
  init_constants ~reward_per_block:1_000_000L ()
  --> begin_test
        ~force_attest_all:true
        ~rng_state:(Random.State.make [|0|])
        ~bootstrap_info_list:[make baker ~balance:40_000_000_000_000L]
        delegates
  --> set_baker baker
  --> List.fold_left
        (fun acc d -> acc --> set_delegate_params d params)
        Empty
        delegates
  --> add_staker "s1" "d1" --> add_staker "s2" "d1" --> add_staker "s3" "d2"
  --> wait_delegate_parameters_activation

let n_actions = 40

let range n =
  List.init ~when_negative_length:() n Fun.id
  |> WithExceptions.Result.get_ok ~loc:__LOC__

let random_run seed =
  let rng = Random.State.make [|seed|] in
  let actions = List.map (fun _ -> gen_action rng) (range n_actions) in
  Tag (Format.sprintf "seed %d" seed)
  --> log
        "Actions: %a"
        (Format.pp_print_list
           ~pp_sep:(fun fmt () -> Format.fprintf fmt "; ")
           pp_action)
        actions
  --> run_actions actions --> wait_n_cycles 2

let n_seeds = 10

let generated_runs =
  let runs =
    match List.map random_run (range n_seeds) with
    | [] -> Empty
    | run :: runs -> List.fold_left ( |+ ) run runs
  in
  init --> runs

let tests =
  tests_of_scenarios [("Test generated staking sequences", generated_runs)]

let () =
  register_tests
    ~__FILE__
    ~tags:["protocol"; "scenario"; "stake"; "generated"]
    tests
