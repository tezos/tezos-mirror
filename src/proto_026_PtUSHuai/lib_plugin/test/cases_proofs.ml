(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** F3: smart rollup PVM proofs produced by the real prover (arith and WASM),
    wrapped in real [Sc_rollup_refute] Proof moves and outbox executions.
    The plugin must accept them at every stage (I1). The game is not played:
    the bench stops at the verdict of the plugin. *)

open Alpha_context

(* Honest steps of a PVM: the proof of every tick of a short execution, as the
   prover produces it. *)
module Honest_steps (P : sig
  include Sc_rollup.PVM.S

  val make_empty_context : unit -> context

  val make_empty_state : unit -> state
end) =
struct
  let is_reveal_enabled = Sc_rollup_helpers.is_reveal_enabled_default

  (* The input answering the request of [state], if one is needed and left. *)
  let next_input state messages =
    let open Lwt_syntax in
    let+ request = P.is_input_state ~is_reveal_enabled state in
    match (request, messages) with
    | Sc_rollup.No_input_required, _ -> `Step (None, messages)
    | (Initial | First_after _), (counter, message) :: messages ->
        let input =
          Sc_rollup_helpers.make_external_input
            ~message_counter:(Z.of_int counter)
            message
        in
        `Step (Some input, messages)
    | Needs_reveal Reveal_metadata, _ ->
        let metadata =
          Sc_rollup.Metadata.
            {
              address = Sc_rollup.Address.zero;
              origination_level = Raw_level.root;
            }
        in
        `Step (Some Sc_rollup.(Reveal (Metadata metadata)), messages)
    | (Initial | First_after _), [] | Needs_reveal _, _ -> `Stop

  (* The serialized proofs of the first [ticks] steps from [state]. *)
  let rec steps context ticks state messages acc =
    let open Lwt_result_wrap_syntax in
    let*! next =
      if ticks = 0 then Lwt.return `Stop else next_input state messages
    in
    match next with
    | `Stop -> return (List.rev acc)
    | `Step (input, messages) ->
        let*@ proof = P.produce_proof context ~is_reveal_enabled input state in
        let*?@ pvm_step =
          Sc_rollup.Proof.serialize_pvm_step ~pvm:(module P) proof
        in
        let*! state =
          match input with
          | Some input -> P.set_input input state
          | None -> P.eval state
        in
        steps context (ticks - 1) state messages (pvm_step :: acc)

  let honest_steps ~ticks messages =
    let open Lwt_syntax in
    let* state = P.initial_state ~empty:(P.make_empty_state ()) in
    let* state = P.install_boot_sector state "" in
    steps
      (P.make_empty_context ())
      ticks
      state
      (List.mapi (fun i message -> (i, message)) messages)
      []
end

let arith_messages = ["c4c4"; "1 2 + 3 *"; "10 x = x x * y ="; "tz1 x y +"]

module Honest_arith_steps = Honest_steps (Sc_rollup_helpers.Arith_pvm)
module Honest_wasm_steps = Honest_steps (Sc_rollup_helpers.Wasm_pvm)

let of_hex hex =
  Data_encoding.Json.destruct Data_encoding.(string' Hex) (`String hex)

let zero_hash = String.concat "" (Stdlib.List.init 32 (fun _ -> "00"))

(* An outbox level 0, message index 0, empty [Atomic_transaction_batch]. *)
let output = of_hex (String.concat "" ["00000000"; "00"; "00"; "00000000"])

let case ~label (env : Plugin_bench.env) operation =
  {
    Plugin_bench.label;
    family = "F3";
    honest = true;
    env;
    operation;
    expected = Plugin_bench.accept_everywhere;
    declared_gap = [];
  }

let refute_op (s : Bench_env.single) pvm_step =
  Op.sc_rollup_refute
    ~fee:Bench_env.fee
    (B s.env.block)
    s.source
    s.rollup
    (Bench_env.pkh s.source)
    (Sc_rollup.Game.Move
       {
         choice = Sc_rollup.Tick.initial;
         step = Proof {pvm_step; input_proof = None};
       })

let outbox_op (s : Bench_env.single) output_proof =
  Op.sc_rollup_execute_outbox_message
    ~fee:Bench_env.fee
    (B s.env.block)
    s.source
    s.rollup
    Sc_rollup.Commitment.Hash.zero
    ~output_proof

(* The first [n] elements. *)
let take n steps = List.filteri (fun i _ -> i < n) steps

let step_cases (s : Bench_env.single) name steps =
  Lwt_list.mapi_s
    (fun i pvm_step ->
      let open Lwt_syntax in
      let+ op = Bench_env.get ~__LOC__ (refute_op s pvm_step) in
      case ~label:(Printf.sprintf "%s_refute_step_%03d" name i) s.env op)
    steps

let output_cases (s : Bench_env.single) name ~infix steps =
  Lwt_list.mapi_s
    (fun i (pvm_step : Sc_rollup.Proof.serialized) ->
      let open Lwt_syntax in
      let output_proof =
        String.concat "" [(pvm_step :> string); infix; output]
      in
      let+ op = Bench_env.get ~__LOC__ (outbox_op s output_proof) in
      case ~label:(Printf.sprintf "%s_outbox_%03d" name i) s.env op)
    (take 5 steps)

let cases () =
  let open Lwt_syntax in
  let* s = Bench_env.get ~__LOC__ (Bench_env.single ()) in
  let* arith =
    Bench_env.get
      ~__LOC__
      (Honest_arith_steps.honest_steps ~ticks:200 arith_messages)
  in
  let* wasm =
    Bench_env.get
      ~__LOC__
      (Honest_wasm_steps.honest_steps
         ~ticks:40
         (Stdlib.List.init 12 (fun i -> Printf.sprintf "%02x" i)))
  in
  let* arith_steps = step_cases s "arith" arith in
  let* wasm_steps = step_cases s "wasm" wasm in
  let* arith_outputs = output_cases s "arith" ~infix:(of_hex zero_hash) arith in
  let* wasm_outputs = output_cases s "wasm" ~infix:"" wasm in
  return (arith_steps @ wasm_steps @ arith_outputs @ wasm_outputs)
