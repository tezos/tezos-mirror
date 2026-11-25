(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Baker, state transitions
    Invocation:   dune exec src/proto_026_PstUDtAn/lib_delegate/test/main.exe \
                   -- --file test_late_attestation_lock.ml
    Subject:      An attestation whose signature completes outside the
                  Awaiting_preattestations phase is injected only if the baker
                  is locked on its payload at its round.

                  Scenario: a baker locked at round [r0] reproposes the
                  locked payload at round [r1] and its (L, r1) attestation is
                  signed after the end of round [r1]. The attestation matches
                  the latest proposal and the attestable payload, but must not
                  be injected without a lock at [r1].
*)

open Protocol
open Alpha_context

let proto_tag =
  String.lowercase_ascii Protocol.name
  |> String.map (function '-' -> '_' | x -> x)

let round_exn i =
  match Round.of_int i with Ok r -> r | Error _ -> assert false

let r0 = round_exn 0

let r1 = round_exn 2

let payload_hash = Block_payload_hash.hash_string ["locked payload"]

let other_payload_hash = Block_payload_hash.hash_string ["other payload"]

(* The baker state at the end of the scenario: the latest proposal is the
   [r1] reproposal of the payload locked at [r0], the round [r1] has ended, and
   the baker is in [phase] with lock [locked_round]. *)
let make_state (env : Mockup_simulator.baker_test_env) ~phase ~locked_round =
  let open Lwt_result_syntax in
  let genesis = env.genesis_block_info in
  let level = genesis.shell.level in
  let* delegate_infos =
    Baking_state.compute_delegate_infos
      env.cctxt
      ~level
      ~chain:`Main
      env.delegates
  in
  let proposal_at round : Baking_state_types.proposal =
    {block = {genesis with round; payload_hash}; predecessor = genesis}
  in
  let level_state : Baking_state.level_state =
    {
      current_level = level;
      latest_proposal = proposal_at r1;
      is_latest_proposal_applied = true;
      locked_round;
      attestable_payload =
        Some
          {
            proposal = proposal_at r0;
            prequorum =
              {
                level;
                round = r0;
                block_payload_hash = payload_hash;
                preattestations = [];
              };
          };
      elected_block = None;
      delegate_infos;
      next_level_delegate_infos = delegate_infos;
      next_level_latest_forge_request = None;
    }
  in
  let round_state : Baking_state.round_state =
    {
      current_round = Round.succ r1;
      current_phase = phase;
      delayed_quorum = None;
      early_attestations = [];
      awaiting_unlocking_pqc = false;
    }
  in
  return
    Baking_state.
      {
        global_state = env.global_state;
        automaton_state = env.automaton_state;
        level_state;
        round_state;
      }

(* The victim's signed (L, r1) attestation for the reproposed payload. *)
let make_signed_attestation (env : Mockup_simulator.baker_test_env) =
  let genesis = env.genesis_block_info in
  let delegate =
    match env.delegates with
    | key :: _ ->
        Baking_state_types.Internal_for_tests.make_delegate_from_key key
    | [] -> assert false
  in
  let consensus_content =
    {
      slot = Slot.zero;
      level = Raw_level.of_int32_exn genesis.shell.level;
      round = r1;
      block_payload_hash = payload_hash;
    }
  in
  let signed_operation =
    Operation.pack
      {
        shell = {branch = genesis.hash};
        protocol_data =
          {
            contents =
              Single (Attestation {consensus_content; dal_content = None});
            signature = None;
          };
      }
  in
  Baking_state.
    {
      unsigned_consensus_vote =
        {
          vote_kind = Attestation;
          vote_consensus_content = consensus_content;
          delegate;
          dal_info = None;
        };
      signed_operation;
    }

let pp_phase fmt (phase : Baking_state.phase) =
  Format.pp_print_string
    fmt
    (match phase with
    | Idle -> "Idle"
    | Awaiting_preattestations -> "Awaiting_preattestations"
    | Awaiting_attestations -> "Awaiting_attestations"
    | Awaiting_application -> "Awaiting_application")

let pp_locked_round fmt = function
  | None -> Format.pp_print_string fmt "no lock"
  | Some
      ({round; payload_hash = locked_payload_hash} : Baking_state.locked_round)
    ->
      Format.fprintf
        fmt
        "locked at round %a on %s payload"
        Round.pp
        round
        (if Block_payload_hash.(locked_payload_hash = payload_hash) then "its"
         else "another")

let check_late_attestation env ~phase ~locked_round ~expect_injection =
  let open Lwt_result_syntax in
  let* state = make_state env ~phase ~locked_round in
  let signed_attestation = make_signed_attestation env in
  let*! _state, action =
    State_transitions.step
      state
      (New_forge_event (Attestation_ready signed_attestation))
  in
  let injected =
    match action with
    | Baking_actions.Inject_attestations _ -> true
    | Do_nothing -> false
    | action ->
        Test.fail
          ~__LOC__
          "Unexpected action %a"
          Baking_actions.pp_action
          action
  in
  if injected <> expect_injection then
    Test.fail
      ~__LOC__
      "In phase %a, %a: the late attestation was %s"
      pp_phase
      phase
      pp_locked_round
      locked_round
      (if injected then "injected" else "discarded") ;
  return_unit

let test_late_attestation_lock () =
  let open Lwt_result_syntax in
  let* env = Mockup_simulator.create_baker_test_env ~num_delegates:1 () in
  List.iter_es
    (fun phase ->
      List.iter_es
        (fun (locked_round, expect_injection) ->
          check_late_attestation env ~phase ~locked_round ~expect_injection)
        [
          (None, false);
          (Some {Baking_state.round = r0; payload_hash}, false);
          (Some {round = r1; payload_hash = other_payload_hash}, false);
          (Some {round = r1; payload_hash}, true);
        ])
    [Idle; Awaiting_attestations; Awaiting_application]

let () =
  Test.register
    ~__FILE__
    ~title:
      (Protocol.name
     ^ ": late attestation injected only when locked at its round")
    ~tags:[proto_tag; "baker"; "state_transitions"; "attestation"; "lock"]
  @@ fun () ->
  let open Lwt_syntax in
  (* Log the baker's events, such as the reason for discarding an attestation,
     in the test output. *)
  let* () = Tezt_sink.activate () in
  let* result = test_late_attestation_lock () in
  match result with
  | Ok () -> unit
  | Error errs -> Test.fail ~__LOC__ "%a" Error_monad.pp_print_trace errs
