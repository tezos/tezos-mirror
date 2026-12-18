(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** F1: honest operations of every kind the plugin filters or treats
    specifically, accepted at every stage (invariant I1). *)

open Alpha_context

let case ?(declared_gap = []) ~label (env : Plugin_bench.env) operation =
  {
    Plugin_bench.label;
    family = "F1";
    honest = true;
    env;
    operation;
    expected = Plugin_bench.accept_everywhere;
    declared_gap;
  }

(* [run_operation] does not support consensus operations by design
   (RPC.ml, [run_operation_service]). *)
let consensus_gap =
  [
    ( Plugin_bench.Passes_simulation,
      "run_operation/simulate_operation refuse consensus operations by design"
    );
  ]

let entrypoint_op (b : Bench_env.base) entrypoint amount =
  Op.transaction ~fee:Bench_env.fee ~entrypoint (B b.env.block) b.a b.a amount

let manager_cases (b : Bench_env.base) =
  let open Lwt_result_syntax in
  b.env.restore () ;
  let ctxt = Context.B b.env.block in
  let fee = Bench_env.fee in
  let* transfer = Op.transaction ~fee ctxt b.a b.b Tez.one in
  let* delegation = Op.delegation ~fee ctxt b.a (Some (Bench_env.pkh b.b)) in
  let* origination, _ =
    Op.contract_origination ~fee ~script:Op.dummy_script ctxt b.a
  in
  let* stake = entrypoint_op b Entrypoint.stake Tez.one in
  let* unstake = entrypoint_op b Entrypoint.unstake Tez.one in
  let* finalize = entrypoint_op b Entrypoint.finalize_unstake Tez.zero in
  let* deposits = Op.set_deposits_limit ~fee ctxt b.a (Some Tez.one) in
  let* paid_storage =
    Op.increase_paid_storage
      ~fee
      ctxt
      ~source:b.a
      ~destination:b.contract
      (Z.of_int 1)
  in
  let env = b.env in
  return
    [
      case ~label:"transfer" env transfer;
      case ~label:"delegation" env delegation;
      case ~label:"origination" env origination;
      case ~label:"stake" env stake;
      case ~label:"unstake" env unstake;
      case ~label:"finalize_unstake" env finalize;
      case ~label:"set_deposits_limit" env deposits;
      case ~label:"increase_paid_storage" env paid_storage;
    ]

let consensus_cases (b : Bench_env.base) =
  let open Lwt_result_syntax in
  b.env.restore () ;
  let* attestation = Op.attestation b.env.block in
  let* preattestation = Op.preattestation b.env.block in
  let declared_gap = consensus_gap in
  return
    [
      case ~declared_gap ~label:"attestation" b.env attestation;
      case ~declared_gap ~label:"preattestation" b.env preattestation;
    ]

let dal_cases (b : Bench_env.base) =
  let open Lwt_result_syntax in
  b.env.restore () ;
  let publication =
    Dal.Operations.Publish_commitment.
      {
        slot_index = Dal.Slot_index.zero;
        commitment = Dal.Slot.Commitment.zero;
        commitment_proof = Dal.Slot.Commitment_proof.zero;
      }
  in
  let* op =
    Op.dal_publish_commitment ~fee:Bench_env.fee (B b.env.block) b.a publication
  in
  return [case ~label:"dal_publish_commitment" b.env op]

(* A one-tick commitment of the genesis commitment of the rollup. *)
let commitment (b : Bench_env.base) =
  let open Lwt_result_syntax in
  let* genesis = Context.Sc_rollup.genesis_info (B b.env.block) b.rollup in
  let* constants = Context.get_constants (B b.env.block) in
  let period = constants.parametric.sc_rollup.commitment_period_in_blocks in
  let number_of_ticks =
    match Sc_rollup.Number_of_ticks.of_value 1L with
    | Some n -> n
    | None -> Stdlib.failwith "one tick"
  in
  return
    Sc_rollup.Commitment.
      {
        predecessor = genesis.commitment_hash;
        inbox_level = Raw_level.add genesis.level period;
        number_of_ticks;
        compressed_state =
          Sc_rollup.State_hash.context_hash_to_state_hash
            (Context_hash.hash_string ["honest"]);
      }

let rollup_cases (b : Bench_env.base) =
  let open Lwt_result_syntax in
  b.env.restore () ;
  let ctxt = Context.B b.env.block in
  let fee = Bench_env.fee in
  let* origination, _ =
    Sc_rollup_helpers.origination_op ~fee ctxt b.a Sc_rollup.Kind.Example_arith
  in
  let* add_messages =
    Op.sc_rollup_add_messages ~fee ctxt b.a ["c4c4"; "1 2 +"]
  in
  let* commitment = commitment b in
  let* publish = Op.sc_rollup_publish ~fee ctxt b.a b.rollup commitment in
  let* cement = Op.sc_rollup_cement ~fee ctxt b.a b.rollup in
  let* recover =
    Op.sc_rollup_recover_bond ~fee ctxt b.a b.rollup (Bench_env.pkh b.a)
  in
  let env = b.env in
  return
    [
      case ~label:"sc_rollup_origination" env origination;
      case ~label:"sc_rollup_add_messages" env add_messages;
      case ~label:"sc_rollup_publish" env publish;
      case ~label:"sc_rollup_cement" env cement;
      case ~label:"sc_rollup_recover_bond" env recover;
    ]

(* A refutation game: the Start move, a Dissection move and a Proof move
   backed by the honest inbox proof of the existing relabelled-inbox test,
   with its index proof in the same batch. *)
let game_cases (g : Bench_env.game) =
  let open Lwt_result_syntax in
  g.env.restore () ;
  let ctxt = Context.B g.env.block in
  let fee = Bench_env.fee in
  let refute refutation =
    Op.sc_rollup_refute ~fee ctxt g.player g.rollup g.opponent refutation
  in
  let state n =
    Some
      (Sc_rollup.State_hash.context_hash_to_state_hash
         (Context_hash.hash_string [n]))
  in
  let chunk n tick =
    {
      Sc_rollup.Dissection_chunk.state_hash = state n;
      tick = Sc_rollup_helpers.tick_of_int_exn tick;
    }
  in
  let* dissection =
    refute
      (Sc_rollup.Game.Move
         {
           choice = Sc_rollup.Tick.initial;
           step = Dissection [chunk "a" 0; chunk "b" 1; chunk "c" 2];
         })
  in
  let*! inclusion, payloads_proof, index_proof =
    Bench_env.get ~__LOC__ (Test_relabelled_inbox_proof.honest_parts ())
  in
  let*! pvm_step =
    Bench_env.get ~__LOC__ (Test_relabelled_inbox_proof.arith_pvm_step ())
  in
  let proof =
    Sc_rollup.Inbox.Internal_for_tests.make_proof inclusion payloads_proof
  in
  let* proof_move =
    refute
      (Sc_rollup.Game.Move
         {
           choice = Sc_rollup.Tick.initial;
           step =
             Proof
               {
                 pvm_step;
                 input_proof =
                   Some
                     (Inbox_proof
                        {
                          level = Test_relabelled_inbox_proof.level;
                          message_counter =
                            Test_relabelled_inbox_proof.message_counter;
                          proof = Sc_rollup.Inbox.to_serialized_proof proof;
                        });
               };
         })
  in
  let* index = Op.sc_rollup_add_messages ~fee ctxt g.player index_proof in
  let* batch =
    Op.batch_operations
      ~recompute_counters:true
      ~source:g.player
      ctxt
      [index; proof_move]
  in
  return
    [
      case ~label:"sc_rollup_refute_dissection" g.env dissection;
      case ~label:"sc_rollup_refute_proof_with_index_proof_batch" g.env batch;
    ]

let start_case () =
  let open Lwt_result_syntax in
  let* block, rollup, player, opponent, start =
    Test_relabelled_inbox_proof.startable_game_block ()
  in
  let* op =
    Op.sc_rollup_refute
      ~fee:Bench_env.fee
      (B block)
      player
      rollup
      opponent
      start
  in
  return
    [
      case
        ~label:"sc_rollup_refute_start"
        (Bench_env.make_env "startable_game" block)
        op;
    ]

let cases () =
  let open Lwt_syntax in
  let* base = Bench_env.get ~__LOC__ (Bench_env.base ()) in
  let* game = Bench_env.get ~__LOC__ (Bench_env.game ()) in
  let* groups =
    Lwt_list.map_s
      (fun f -> Bench_env.get ~__LOC__ (f ()))
      [
        (fun () -> manager_cases base);
        (fun () -> consensus_cases base);
        (fun () -> dal_cases base);
        (fun () -> rollup_cases base);
        (fun () -> game_cases game);
        start_case;
      ]
  in
  return (List.concat groups)
