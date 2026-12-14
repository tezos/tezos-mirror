(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>              *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Smart rollup node library
    Invocation: dune exec src/lib_smart_rollup_node/test/main.exe \
                -- -f src/lib_smart_rollup_node/test/test_loser_mode.ml
    Subject:    Canary unit tests to make sure the loser mode fails on the
                requested tick
*)

let with_loser_mode (node_ctxt : _ Node_context.t) loser_mode =
  match Loser_mode.make loser_mode with
  | None -> Assert.fail_msg "Invalid loser mode %S" loser_mode
  | Some loser_mode ->
      {node_ctxt with config = {node_ctxt.config with loser_mode}}

(* The PVM state and the inbox messages before the evaluation of [block]. *)
let block_start (module Plugin : Protocol_plugin_sig.S) node_ctxt
    (block : Sc_rollup_block.t) =
  let open Lwt_result_syntax in
  let predecessor =
    Layer1.
      {hash = block.header.predecessor; level = Int32.pred block.header.level}
  in
  let* ctxt = Node_context.checkout_context node_ctxt predecessor.hash in
  let* state =
    Interpreter.state_of_head (module Plugin) node_ctxt ctxt predecessor
  in
  let* inbox = Node_context.get_inbox node_ctxt block.header.inbox_hash in
  let* messages =
    Node_context.get_messages node_ctxt block.header.inbox_witness
  in
  return (state, (inbox, messages))

(* The state hash after [ticks] ticks of [block], as in a refutation game. *)
let replay (module Plugin : Protocol_plugin_sig.S) node_ctxt block ~ticks =
  let open Lwt_result_syntax in
  let* state, inbox_messages = block_start (module Plugin) node_ctxt block in
  let+ result =
    Plugin.Pvm.Fueled.Accounted.eval_block_inbox
      ~fuel:(Fuel.Accounted.of_ticks ticks)
      node_ctxt
      inbox_messages
      state
  in
  result.state_info.state_hash

(* The state hash after [block], as in the processing of a new head. *)
let live (module Plugin : Protocol_plugin_sig.S) node_ctxt block =
  let open Lwt_result_syntax in
  let* state, inbox_messages = block_start (module Plugin) node_ctxt block in
  let+ result =
    Plugin.Pvm.Fueled.Free.eval_block_inbox
      ~fuel:(Fuel.Free.of_ticks 0L)
      node_ctxt
      inbox_messages
      state
  in
  result.state_info.state_hash

let loser_mode_test ~boot_block ~messages ~message_index ~message_tick node_ctxt
    ~genesis:_ =
  let open Lwt_result_syntax in
  let*? plugin =
    Protocol_plugins.proto_plugin_for_protocol
      (Reference.get node_ctxt.Node_context.current_protocol).hash
  in
  (* The PVM boots in the first block. *)
  let* () =
    if boot_block then return_unit
    else
      let* _ = Helpers.append_l2_block node_ctxt messages in
      return_unit
  in
  let* block = Helpers.append_l2_block node_ctxt messages in
  let message_tick = message_tick block in
  let loser =
    with_loser_mode
      node_ctxt
      (Format.sprintf "%ld %d %d" block.header.level message_index message_tick)
  in
  (* Each message before [message_index] takes one tick. *)
  let failing_tick = Int64.of_int (message_index + message_tick) in
  let* honest_before = replay plugin node_ctxt block ~ticks:failing_tick in
  let* loser_before = replay plugin loser block ~ticks:failing_tick in
  Helpers.Assert.State_hash.equal
    ~loc:__LOC__
    ~msg:"same_state_before_failing_tick"
    honest_before
    loser_before ;
  let after = Int64.succ failing_tick in
  let* honest_after = replay plugin node_ctxt block ~ticks:after in
  let* loser_after = replay plugin loser block ~ticks:after in
  Helpers.Assert.State_hash.unequal
    ~loc:__LOC__
    ~msg:"other_state_after_failing_tick"
    honest_after
    loser_after ;
  (* The failure takes one tick. *)
  let* loser_live = live plugin loser block in
  let* loser_short = replay plugin loser block ~ticks:block.num_ticks in
  Helpers.Assert.State_hash.unequal
    ~loc:__LOC__
    ~msg:"failure_takes_a_tick"
    loser_live
    loser_short ;
  let* loser_end =
    replay plugin loser block ~ticks:(Int64.succ block.num_ticks)
  in
  Helpers.Assert.State_hash.equal
    ~loc:__LOC__
    ~msg:"same_failure_in_live_evaluation"
    loser_live
    loser_end ;
  return_unit

(* Message 2 is the first external message. *)
let arith_case tick =
  ( Format.sprintf "tick %d" tick,
    Kind.Example_arith,
    ["\0011 2 + 3 +"],
    2,
    fun _ -> tick )

(* Message 3 is the end of level. *)
let wasm_case name (tick : Sc_rollup_block.t -> int) =
  (name, Kind.Wasm_2_0_0, ["\001"], 3, tick)

(* The kernel run is the second half of the level. *)
let wasm_kernel_run_tick tick (block : Sc_rollup_block.t) =
  (Int64.to_int block.num_ticks / 2) - 3 + tick

let cases =
  List.map arith_case [1; 2; 5]
  @ [
      wasm_case "padding" (fun _ -> 10);
      wasm_case "decoding" (wasm_kernel_run_tick 2);
    ]

(* The arith PVM reveals the metadata at tick 1 of its first message. *)
let boot_block_cases =
  [("reveal", Kind.Example_arith, ["\0011 2 +"], 0, fun _ -> 1)]

(* The loser mode of these plugins does not fail on the requested tick. *)
let skipped_protocols =
  [
    "Proxford";
    "PtParisB";
    "PsParisC";
    "PsQuebec";
    "PsRiotum";
    "PtSeouLo";
    "PtTALLiN";
  ]

let is_skipped proto =
  let proto = Protocol_hash.to_b58check proto in
  List.exists (fun prefix -> String.starts_with ~prefix proto) skipped_protocols

let tests =
  let protocols =
    List.filter
      (fun proto -> not (is_skipped proto))
      (Protocol_plugins.registered_protocols ())
  in
  let tests ~boot_block cases =
    List.concat_map
      (fun proto ->
        List.map
          (fun (name, kind, messages, message_index, message_tick) ->
            Helpers.alcotest
              ~name
              `Quick
              kind
              proto
              (loser_mode_test
                 ~boot_block
                 ~messages
                 ~message_index
                 ~message_tick))
          cases)
      protocols
  in
  tests ~boot_block:false cases @ tests ~boot_block:true boot_block_cases

let () =
  Alcotest_lwt.run ~__FILE__ "lib_smart_rollup_node" [("loser_mode", tests)]
  |> Lwt_main.run
