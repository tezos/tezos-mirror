(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2024 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Adaptive Issuance, Slashing with Stakers
    Invocation:   dune exec src/proto_026_PtUSHuai/lib_protocol/test/integration/main.exe \
                   -- --file test_scenario_slashing_stakers.ml
    Subject:      Test slashing scenarios in the protocol with stakers.
*)

open Adaptive_issuance_helpers
open State_account
open Tez_helpers.Ez_tez
open Scenario

let fs = Format.asprintf

let slashed_staker_1 = "staker1"

let slashed_staker_2 = "staker2"

let never_slashed_staker = "staker3"

let first_slashed_delegate = "delegate"

let second_slashed_delegate = "bootstrap1"

let never_slashed_delegate1 = "bootstrap2"

let never_slashed_delegate2 = "bootstrap3"

(** Setup starting state for test with
   - 4 delegates
   - potentialy three stakers (2 delegating to first_slashed_delegate and 1 to
     never_slashed_delegate1 respectively)
   - alternative parameters for first_slashed_delegate and
     never_slashed_delegate1
*)
let init_with_stakers () =
  let init_params l e =
    {limit_of_staking_over_baking = l; edge_of_baking_over_staking = e}
  in
  (* Same edge for both delegates to avoid test branches explosion *)
  let set_delegate_params dlgt1 dlgt2 =
    (Tag "edge 1"
     --> set_delegate_params dlgt1 (init_params Q.one Q.one)
     --> set_delegate_params dlgt2 (init_params Q.one Q.one)
    |+ Tag "edge 1/3"
       --> set_delegate_params dlgt1 (init_params Q.one Q.(1 // 3))
       --> set_delegate_params dlgt2 (init_params Q.one Q.(1 // 3)))
    --> wait_n_cycles 4
  in
  let add_staker name delegate amount staked_amount =
    add_account_with_funds name ~funder:delegate (Amount (Tez.of_mutez amount))
    --> set_delegate name (Some delegate)
    --> stake name staked_amount
  in
  let add_stakers =
    Tag "with stakers"
    --> add_staker
          slashed_staker_1
          first_slashed_delegate
          1_000_000_000_000L
          Half
    --> add_staker slashed_staker_2 first_slashed_delegate 3_333_333L Half
    --> add_staker
          never_slashed_staker
          never_slashed_delegate1
          1_000_000_000L
          Half
    |+ Empty
  in
  init_constants ()
  --> begin_test
        ~force_attest_all:true
        [
          first_slashed_delegate;
          second_slashed_delegate;
          never_slashed_delegate1;
          never_slashed_delegate2;
        ]
  --> set_delegate_params first_slashed_delegate never_slashed_delegate1
  --> add_stakers

(** Starts with four delegates, misbhehaves with one, denounce it, and
  potentially do it again with another delegate.
  Alternative scenarios include:
  - all three misbehaviors
  - delegates with/without stakers to observe sharing of slashing and rewards,
  - denunciations be made in the same cycle, in the next or too late
  - several staking parameters
 *)
let test_simple_slash =
  let any_slash delegate =
    Tag "double baking" --> double_bake delegate
    |+ Tag "double attesting"
       --> double_attest
             ~other_bakers:(never_slashed_delegate1, never_slashed_delegate2)
             delegate
    |+ Tag "double preattesting"
       --> double_preattest
             ~other_bakers:(never_slashed_delegate1, never_slashed_delegate2)
             delegate
  in
  init_with_stakers ()
  --> any_slash first_slashed_delegate
  --> log "make denunciations"
  --> snapshot_balances "before slash" [first_slashed_delegate]
  --> (Tag "denouncer with maybe staker" --> set_baker never_slashed_delegate1
       (* ensure denunciation is included by never_slashed_delegate1 *)
      |+ Tag "denouncer without staker" --> set_baker never_slashed_delegate2)
  --> ((Tag "denounce same cycle" --> make_denunciations () --> next_cycle
        (* delegate can be forbidden in this case, so we exclude it from list of potential bakers *)
        --> exclude_bakers [first_slashed_delegate]
       |+ Tag "denounce next cycle" --> next_cycle --> make_denunciations ()
          (* delegate can be forbidden in this case, so we set another baker *)
          --> exclude_bakers [first_slashed_delegate])
       --> next_block
       -->
       (* only exclude "delegate" *)
       exclude_bakers [first_slashed_delegate]
       --> (Empty
           |+ Tag "another slash"
              --> any_slash second_slashed_delegate
              --> make_denunciations ()
              (* bootstrap1 can be forbidden in this case, so we exclude it from list of potential bakers *)
              --> exclude_bakers
                    [first_slashed_delegate; second_slashed_delegate])
       (* Whether the denunciation was in the same cycle or the next
          cycle, we are in the next cycle after the misbehavior, so
          the slashing has not been applied yet. *)
       --> check_snapshot_balances "before slash"
       --> exec_unit (check_pending_slashings ~loc:__LOC__)
       --> next_cycle
       (* The slashing has been applied. *)
       --> check_snapshot_balances
             ~f:
               (assert_balance_evolution
                  ~loc:__LOC__
                  ~for_accounts:[first_slashed_delegate]
                  ~part:`staked
                  Q.lt)
             "before slash"
       --> exec_unit (check_pending_slashings ~loc:__LOC__)
       --> next_cycle
      |+ Tag "denounce too late" --> next_cycle --> next_cycle
         --> assert_failure
               ~expected_error:(fun (_block, state) errs ->
                 Error_helpers.expect_outdated_denunciation_state
                   ~loc:__LOC__
                   ~state
                   errs)
               (make_denunciations ())
         --> check_snapshot_balances "before slash")

let test_stake_with_slashed_unstake_requests =
  (* The baker unstakes a third of its stake: it keeps way more than the
     minimal frozen stake required to bake. Its staker unstakes
     everything. *)
  let unstake_both =
    unstake "baker" (Amount (Tez.of_mutez 100_000_000_000L))
    --> unstake "staker" All
  in
  let denounce = set_baker "denouncer" --> make_denunciations () in
  init_constants ~blocks_per_cycle:8l ()
  --> begin_test ["baker"; "denouncer"; "faucet"]
  --> set_delegate_params
        "baker"
        {
          limit_of_staking_over_baking = Q.one;
          edge_of_baking_over_staking = Q.one;
        }
  --> add_account_with_funds
        "staker"
        ~funder:"faucet"
        (Amount (Tez.of_mutez 400_000_000_000L))
  --> set_delegate "staker" (Some "baker")
  --> wait_delegate_parameters_activation
  (* The baker stakes on top of its initial 200_000ꜩ stake, then the
     staker stakes towards the baker. *)
  --> stake "baker" (Amount (Tez.of_mutez 100_000_000_000L))
  --> stake "staker" (Amount (Tez.of_mutez 200_000_000_000L))
  --> check_balance_field "baker" `Staked (Tez.of_mutez 300_000_000_000L)
  --> check_balance_field "staker" `Staked (Tez.of_mutez 200_000_000_000L)
  (* Wait until both stakes are taken into account in the rights of the
     misbehaviour below, hence in the amount that gets slashed. *)
  --> wait_n_cycles_f (fun (_, state) ->
          state.State.constants.consensus_rights_delay + 1)
  --> double_bake "baker"
  --> (Tag "denounce in the misbehaviour cycle" --> unstake_both --> denounce
      |+ Tag "denounce in the next cycle" --> next_cycle --> unstake_both
         --> denounce
      (* The unstake requests are created in the cycle after the
         misbehaviour, which is also denounced in its own cycle: the restake
         below then happens in the last cycle in which the protocol refuses
         stake from unstake for that misbehaviour. *)
      |+ Tag "denounce in the misbehaviour cycle, unstake in the next cycle"
         --> denounce --> next_cycle --> unstake_both)
  (* Wait until the cycle right before the unstake requests become
     finalizable. Meanwhile, the double baking has been slashed: 5% of the
     500_000ꜩ that were staked when the rights of the misbehaviour were
     computed, taken from the stake the baker has left, and 5% of each of
     the two unstake requests. *)
  --> wait_n_cycles_f (fun (_, state) -> State.unstake_wait state - 1)
  --> check_balance_field "baker" `Staked (Tez.of_mutez 175_000_000_000L)
  --> check_balance_field "staker" `Staked Tez.zero
  --> check_balance_field "baker" `Unstaked_finalizable Tez.zero
  --> check_balance_field
        "baker"
        `Unstaked_frozen_total
        (Tez.of_mutez 95_000_000_000L)
  --> check_balance_field
        "staker"
        `Unstaked_frozen_total
        (Tez.of_mutez 190_000_000_000L)
  --> check_balance_field "baker" `Liquid (Tez.of_mutez 3_700_000_000_000L)
  --> snapshot_balances "before restaking" ["baker"]
  --> stake "baker" (Amount (Tez.of_mutez 40_000_000_000L))
  (* The unstake requests of the baker have been slashed, so it cannot
     stake from them: they are left untouched, and the stake is taken from
     the liquid balance instead. *)
  --> check_snapshot_balances
        ~f:
          (assert_balance_evolution
             ~loc:__LOC__
             ~for_accounts:["baker"]
             ~part:`unstaked_frozen
             Q.equal)
        "before restaking"
  --> check_balance_field "baker" `Liquid (Tez.of_mutez 3_660_000_000_000L)
  (* Both unstake requests are now finalizable. *)
  --> next_cycle
  --> check_balance_field
        "baker"
        `Unstaked_finalizable
        (Tez.of_mutez 95_000_000_000L)
  --> check_balance_field
        "staker"
        `Unstaked_finalizable
        (Tez.of_mutez 190_000_000_000L)
  --> finalize_unstake "baker" --> finalize_unstake "staker"
  --> check_balance_field "baker" `Unstaked_finalizable Tez.zero
  --> check_balance_field "staker" `Unstaked_finalizable Tez.zero
  --> check_balance_field "baker" `Liquid (Tez.of_mutez 3_755_000_000_000L)
  --> check_balance_field "staker" `Liquid (Tez.of_mutez 390_000_000_000L)
  --> next_cycle

let tests =
  tests_of_scenarios
  @@ [
       ("Test simple slashing", test_simple_slash);
       ( "Test stake with slashed unstake requests",
         test_stake_with_slashed_unstake_requests );
     ]

let () =
  register_tests
    ~__FILE__
    ~tags:["protocol"; "scenario"; "slashing"; "stakers"]
    tests
