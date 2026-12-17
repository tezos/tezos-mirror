(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** F4: refutation Proof moves of a real WASM game whose honest PVM proof has
    one node replaced by the blinded node carrying its true hash, nothing else.
    The game, the honest input step and the blindings are those of
    [test_blinded_proof_replay.ml]. Each proof is first classified by the
    oracle (replay of the tick on its real input under the blinded-read
    detector): a proof whose tick reads the blinded node must be rejected by
    every stage that has the check; any other must be accepted. *)

open Alpha_context
module T = Test_blinded_proof_replay

(* The rejection of the blinded-read check is the protocol error of
   [Proof.valid]. *)
let blinded_read = "smart_rollup_proof_check"

let expected ~read stage =
  match (read, stage) with
  | true, (Plugin_bench.Propagated | Passes_simulation | Included_in_block) ->
      Plugin_bench.Reject blinded_read
  | true, (Injectable | Passes_preapply_operations) | false, _ ->
      Plugin_bench.Accept

let manager ~source operation =
  Manager_operation
    {
      source;
      fee = Bench_env.fee;
      counter = Manager_counter.Internal_for_tests.of_int 1;
      operation;
      gas_limit = Gas.Arith.integral_of_int_exn 100_000;
      storage_limit = Z.zero;
    }

let refute ~rollup ~source ~opponent ~input_proof pvm_step =
  manager
    ~source
    (Sc_rollup_refute
       {
         rollup;
         opponent;
         refutation =
           Sc_rollup.Game.Move
             {
               choice = Sc_rollup.Tick.initial;
               step = Proof {pvm_step; input_proof};
             };
       })

let pack contents : packed_operation =
  Operation.pack
    {
      shell = {branch = Block_hash.zero};
      protocol_data = {contents; signature = None};
    }

(* What the cases of one game share. *)
type game = {
  env : Plugin_bench.env;
  rollup : Sc_rollup.t;
  source : public_key_hash;
  opponent : public_key_hash;
}

(* The operation of a PVM proof: with the index proof of its inbox proof in the
   same batch, or alone when the tick takes no input. *)
type tick = {
  input : Sc_rollup.input option;
  operation : Sc_rollup.Proof.serialized -> packed_operation;
}

let input_tick game ~level ~input ~inclusion ~payloads_proof ~index_proof =
  let proof =
    Sc_rollup.Inbox.Internal_for_tests.make_proof inclusion payloads_proof
  in
  let input_proof =
    Some
      (Sc_rollup.Proof.Inbox_proof
         {
           level;
           message_counter = Z.zero;
           proof = Sc_rollup.Inbox.to_serialized_proof proof;
         })
  in
  let index =
    manager
      ~source:game.source
      (Sc_rollup_add_messages {messages = index_proof})
  in
  {
    input = Some input;
    operation =
      (fun pvm_step ->
        pack
          (Cons
             ( index,
               Single
                 (refute
                    ~rollup:game.rollup
                    ~source:game.source
                    ~opponent:game.opponent
                    ~input_proof
                    pvm_step) )));
  }

let computation_tick game =
  {
    input = None;
    operation =
      (fun pvm_step ->
        pack
          (Single
             (refute
                ~rollup:game.rollup
                ~source:game.source
                ~opponent:game.opponent
                ~input_proof:None
                pvm_step)));
  }

(* The kernel [echo.wasm] of [lib_protocol/test/integration/wasm_kernel/], 408
   bytes, which reads and writes durable storage while it computes. *)
let echo_kernel =
  Data_encoding.Json.destruct
    Data_encoding.(string' Hex)
    (`String
       (String.concat
          ""
          [
            "0061736d0100000001280760037f7f7f017f60027f7f017f60057f7f7f7f7f017f6001";
            "7f0060017f017f60027f7f0060000002610311736d6172745f726f6c6c75705f636f72";
            "650a726561645f696e707574000011736d6172745f726f6c6c75705f636f72650c7772";
            "6974655f6f7574707574000111736d6172745f726f6c6c75705f636f72650b73746f72";
            "655f77726974650002030504030405060503010001071402036d656d02000a6b65726e";
            "656c5f72756e00060aa401042a01027f41fa002f0100210120002f0100210220012002";
            "47044041e4004112410041e400410010021a0b0b0800200041c4006b0b5001057f41fe";
            "002d0000210341fc002f0100210220002d0000210420002f0100210520011004210620";
            "042003460440200041016a200141016b10011a0520052002460440200041076a200610";
            "011a0b0b0b1d01017f41dc0141840241901c100021004184022000100541840210030b";
            "0b38050041e4000b122f6b65726e656c2f656e762f7265626f6f740041f8000b020001";
            "0041fa000b0200020041fc000b0200000041fe000b0101";
          ]))

(* The honest proof of every tick of the echo kernel on a few inbox messages,
   with the input of the tick, if any. These ticks are not played in the game:
   the replay of the plugin checks a proof against the snapshot of the game for
   its input only, and these ticks take none. *)
let kernel_ticks () =
  let open Lwt_result_wrap_syntax in
  let level = Raw_level.(succ root) in
  let is_reveal_enabled = Sc_rollup_helpers.is_reveal_enabled_default in
  let context = T.Wasm.make_empty_context () in
  let inputs =
    [
      Sc_rollup_helpers.make_sol ~inbox_level:level;
      Sc_rollup_helpers.make_external_input
        ~inbox_level:level
        ~message_counter:(Z.of_int 1)
        "hello";
      Sc_rollup_helpers.make_eol
        ~inbox_level:level
        ~message_counter:(Z.of_int 2);
    ]
  in
  let*! state = T.Wasm.initial_state ~empty:(T.Wasm.make_empty_state ()) in
  let*! state = T.Wasm.install_boot_sector state echo_kernel in
  let rec loop remaining state inputs acc =
    let*! request = T.Wasm.is_input_state ~is_reveal_enabled state in
    let next =
      match (request, inputs) with
      | Sc_rollup.No_input_required, _ -> Some (None, inputs)
      | (Initial | First_after _), input :: rest -> Some (Some input, rest)
      | (Initial | First_after _), [] | Needs_reveal _, _ -> None
    in
    match next with
    | Some (input, inputs) when remaining > 0 ->
        let*@ proof =
          T.Wasm.produce_proof context ~is_reveal_enabled input state
        in
        let*! state =
          match input with
          | Some input -> T.Wasm.set_input input state
          | None -> T.Wasm.eval state
        in
        loop (remaining - 1) state inputs ((input, proof) :: acc)
    | Some _ | None -> return (List.rev acc)
  in
  loop 400 state inputs []

(* [count] computation ticks (no input), spread over the execution. *)
let computation_proofs ~count =
  let open Lwt_result_syntax in
  let* ticks = kernel_ticks () in
  let computing =
    List.filter_map
      (function None, proof -> Some proof | Some _, _ -> None)
      ticks
  in
  let step = max 1 (List.length computing / count) in
  return
    (List.filteri (fun i _ -> i mod step = 0) computing
    |> List.filteri (fun i _ -> i < count))

(* The check of blinded reads is called by block validation only: neither the
   mempool filter ([Mempool.pre_filter]) nor the simulation
   ([RPC.run_operation_service]) call it. Declared here so that the bench is
   green on this base; emptying it makes the bench demand the check there. *)
let mitigation_gap =
  [
    ( Plugin_bench.Propagated,
      "blinded-read check not placed on the mempool filter" );
    ( Plugin_bench.Passes_simulation,
      "blinded-read check not placed on the simulation RPCs" );
  ]

let case ~label ~honest ~read game operation =
  {
    Plugin_bench.label;
    family = "F4";
    honest;
    env = game.env;
    operation;
    expected = expected ~read;
    declared_gap = (if read then mitigation_gap else []);
  }

(* The honest proof, then its blindings, classified by the oracle. *)
let tick_cases game ~name tick honest_proof =
  let open Lwt_syntax in
  let honest_op = tick.operation (T.serialize honest_proof) in
  let* blinded = T.blindings honest_proof in
  let* classified =
    Lwt_list.map_s
      (fun proof ->
        let pvm_step = T.serialize proof in
        let+ read = T.reads_blinded_node ~input:tick.input pvm_step in
        (read, pvm_step))
      blinded
  in
  let pick read = List.filter (fun (r, _) -> Bool.equal r read) classified in
  let cases read =
    List.mapi
      (fun i (_, pvm_step) ->
        case
          ~label:
            (Printf.sprintf
               "%s_%s_%03d"
               name
               (if read then "read" else "unread")
               i)
          ~honest:false
          ~read
          game
          (tick.operation pvm_step))
      (pick read)
  in
  Log.report
    "F4 %s: %d blindings, %d read by the tick"
    name
    (List.length blinded)
    (List.length (List.filter fst classified)) ;
  return
    (case ~label:(name ^ "_honest") ~honest:true ~read:false game honest_op
    :: (cases true @ cases false))

let cases () =
  let open Lwt_syntax in
  let* ( block,
         rollup,
         source,
         opponent,
         origination_level,
         chain_inbox,
         snapshot_inbox,
         levels ) =
    Bench_env.get ~__LOC__ (T.game_block ())
  in
  let game =
    {env = Bench_env.make_env "wasm_game" block; rollup; source; opponent}
  in
  let* node_inbox =
    Bench_env.get ~__LOC__ (T.node_inbox_of ~chain_inbox levels)
  in
  let snapshot = Sc_rollup.Inbox.take_snapshot snapshot_inbox in
  let* level, input, honest, inclusion, payloads_proof, node_inbox =
    Bench_env.get
      ~__LOC__
      (T.honest_second_step ~origination_level ~node_inbox ~snapshot)
  in
  let* index_proof =
    Bench_env.get ~__LOC__ (T.index_proof_messages ~node_inbox payloads_proof)
  in
  let* input_step =
    tick_cases
      game
      ~name:"wasm_input_step"
      (input_tick game ~level ~input ~inclusion ~payloads_proof ~index_proof)
      honest
  in
  let* computing = Bench_env.get ~__LOC__ (computation_proofs ~count:6) in
  let* computation_steps =
    Lwt_list.mapi_s
      (fun i proof ->
        tick_cases
          game
          ~name:(Printf.sprintf "wasm_computation_step_%d" i)
          (computation_tick game)
          proof)
      computing
  in
  return (input_step @ List.concat computation_steps)

(* The F4 table by stage from the TSV rows of the bench: proofs whose tick
   reads the blinded node (expected rejection) and those it does not. *)
let table rows =
  let fields row = String.split_on_char '\t' row in
  let cell row =
    match fields row with
    | ["F4"; _; stage; expected; verdict; _] ->
        let read =
          String.length expected >= 6 && String.sub expected 0 6 = "reject"
        in
        let rejected =
          String.length verdict >= 15
          && String.sub verdict 0 15 = "rejected(plugin"
        in
        Some (stage, read, rejected)
    | _ -> None
  in
  let cells = List.filter_map cell rows in
  let count stage read rejected =
    List.length (List.filter (fun c -> c = (stage, read, rejected)) cells)
  in
  List.map
    (fun stage ->
      let name = Plugin_bench.stage_name stage in
      Printf.sprintf
        "  F4 %s: read+rejected %d, read+not rejected %d, unread+accepted %d, \
         unread+rejected %d"
        name
        (count name true true)
        (count name true false)
        (count name false false)
        (count name false true))
    Plugin_bench.[Included_in_block]
