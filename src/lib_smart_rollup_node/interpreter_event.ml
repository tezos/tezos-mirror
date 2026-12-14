(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2022 TriliTech <contact@trili.tech>                         *)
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

module Simple = struct
  include Internal_event.Simple

  let section = ["smart_rollup_node"; "interpreter"]

  let transitioned_pvm =
    declare_4
      ~section
      ~name:"smart_rollup_node_interpreter_transitioned_pvm"
      ~msg:
        "Transitioned PVM at inbox level {inbox_level} to {state_hash} at tick \
         {ticks} with {num_messages} messages"
      ~level:Info
      ("inbox_level", Data_encoding.int32)
      ("state_hash", State_hash.encoding)
      ("ticks", Data_encoding.z)
      ("num_messages", Data_encoding.int31)

  let intended_failure =
    declare_4
      ~section
      ~name:"smart_rollup_node_interpreter_intended_failure"
      ~msg:
        "Intended failure at level {level} for message indexed {message_index} \
         and at the tick {message_tick} of message processing (internal = \
         {internal})"
      ~level:Notice
      ("level", Data_encoding.int31)
      ("message_index", Data_encoding.int31)
      ("message_tick", Data_encoding.int64)
      ("internal", Data_encoding.bool)

  let unreached_failure =
    declare_3
      ~section
      ~name:"smart_rollup_node_interpreter_unreached_failure"
      ~msg:
        "No intended failure at level {level} for message indexed \
         {message_index}: the message processing ends before tick \
         {message_tick}"
      ~level:Warning
      ("level", Data_encoding.int31)
      ("message_index", Data_encoding.int31)
      ("message_tick", Data_encoding.int64)

  let missing_pre_image =
    declare_1
      ~section
      ~name:"smart_rollup_node_interpreter_missing_pre_image"
      ~msg:"The pre-image {hash} is missing locally"
      ~level:Info
      ("hash", Data_encoding.string)
      ~pp1:Format.pp_print_string

  let fetched_incorrect_pre_image =
    declare_2
      ~section
      ~name:"smart_rollup_node_interpreter_fetched_incorrect_pre_image"
      ~msg:
        "Fetched pre-image for {content_hash} instead of {expected_hash} from \
         pre-image-service"
      ~level:Error
      ("expected_hash", Data_encoding.string)
      ("content_hash", Data_encoding.string)
      ~pp1:Format.pp_print_string
      ~pp2:Format.pp_print_string

  let patching_genesis_state =
    declare_1
      ~section
      ~name:"smart_rollup_node_interpreter_patching_genesis_pvm_state"
      ~msg:"Patching genesis PVM state: {patch}"
      ~level:Warning
      ("patch", Pvm_patches.unsafe_patch_encoding)
      ~pp1:Pvm_patches.pp_unsafe_patch

  let fast_exec_wasm_trap =
    declare_1
      ~section
      ~name:"smart_rollup_node_interpreter_fast_exec_wasm_trap"
      ~msg:"Fast execution returned the WASM trap {trap}"
      ~level:Warning
      ("trap", Data_encoding.string)
      ~pp1:Format.pp_print_string

  let fast_exec_panic =
    declare_1
      ~section
      ~name:"smart_rollup_node_interpreter_fast_exec_panic"
      ~msg:"Fast execution panicked with {exception}"
      ~level:Error
      ("exception", Data_encoding.string)
      ~pp1:Format.pp_print_string

  let refutation_cache_hit =
    declare_2
      ~section
      ~name:"smart_rollup_node_interpreter_refutation_cache_hit"
      ~msg:"Refutation cache hit for tick {tick} ({source})"
      ~level:Debug
      ("tick", Data_encoding.z)
      ("source", Data_encoding.string)
      ~pp2:Format.pp_print_string

  let refutation_cache_miss =
    declare_1
      ~section
      ~name:"smart_rollup_node_interpreter_refutation_cache_miss"
      ~msg:"Refutation cache miss for tick {tick}, computing"
      ~level:Debug
      ("tick", Data_encoding.z)

  let refutation_run_to_tick =
    declare_3
      ~section
      ~name:"smart_rollup_node_interpreter_refutation_run_to_tick"
      ~msg:
        "Refutation: running PVM from tick {start_tick} to {end_tick} \
         ({distance} ticks)"
      ~level:Debug
      ("start_tick", Data_encoding.z)
      ("end_tick", Data_encoding.z)
      ("distance", Data_encoding.int64)

  let refutation_start_state =
    declare_3
      ~section
      ~name:"smart_rollup_node_interpreter_refutation_start_state"
      ~msg:
        "Refutation: fetching start state for level {level} (predecessor: \
         {predecessor}, initial_tick: {initial_tick})"
      ~level:Debug
      ("level", Data_encoding.int32)
      ~pp2:Block_hash.pp_short
      ("predecessor", Block_hash.encoding)
      ("initial_tick", Data_encoding.z)

  let refutation_state_of_tick =
    declare_2
      ~section
      ~name:"smart_rollup_node_interpreter_refutation_state_of_tick"
      ~msg:"Refutation: state_of_tick at level {level} for tick {tick}"
      ~level:Info
      ("level", Data_encoding.int32)
      ("tick", Data_encoding.z)

  let refutation_riscv_advance =
    declare_2
      ~section
      ~name:"smart_rollup_node_interpreter_refutation_riscv_advance"
      ~msg:"Refutation: RISC-V advancing from level {from_level} to {to_level}"
      ~level:Debug
      ("from_level", Data_encoding.int32)
      ("to_level", Data_encoding.int32)

  let eval_etherlink_block =
    let ns_in_a_day = Int64.(mul 1_000_000_000L (of_int (24 * 3600))) in
    let ns_to_span ns =
      let d = Int64.div ns ns_in_a_day in
      let ns = Int64.sub ns (Int64.mul d ns_in_a_day) in
      let ps = Int64.mul ns 1000L in
      Ptime.Span.of_d_ps (Int64.to_int d, ps)
      |> Option.value ~default:(Ptime.Span.of_int_s (-1))
    in
    let span_to_ns span =
      let d, ps = Ptime.Span.to_d_ps span in
      Int64.mul (Int64.of_int d) ns_in_a_day |> Int64.add (Int64.div ps 1000L)
    in
    let time_encoding =
      Data_encoding.conv ns_to_span span_to_ns Time.System.Span.encoding
    in
    declare_2
      ~section
      ~name:"smart_rollup_node_interpreter_eval_etherlink_block"
      ~msg:"Evaluated Etherlink block {block_number} in {time}"
      ~level:Info
      ("block_number", Data_encoding.int31)
      ("time", time_encoding)
      ~pp2:(fun fmt ns -> Time.System.Span.pp_hum fmt (ns_to_span ns))
end

(** [transition_pvm inbox_level hash tick n] emits the event that a PVM
   transition is leading to the state of the given [hash] by
   processing [n] messages at [tick]. *)
let transitioned_pvm inbox_level hash tick num_messages =
  Simple.(emit transitioned_pvm (inbox_level, hash, tick, num_messages))

(** [intended_failure level message_index message_tick internal] emits
   the event that an intended failure has been injected at some given
   [level], during the processing of a given [message_index] and at
   tick [message_tick] during this message processing. [internal] is
   [true] if the failure is injected in a PVM internal
   step. [internal] is [false] if the failure is injected in the input
   to the PVM. *)
let intended_failure ~level ~message_index ~message_tick ~internal =
  Simple.(emit intended_failure (level, message_index, message_tick, internal))

(** [unreached_failure ~level ~message_index ~message_tick] emits the event
    that the processing of the message ends before tick [message_tick]. *)
let unreached_failure ~level ~message_index ~message_tick =
  Simple.(emit unreached_failure (level, message_index, message_tick))

let missing_pre_image ~hash = Simple.(emit missing_pre_image) hash

let fetched_incorrect_pre_image ~expected_hash ~content_hash =
  Simple.(emit fetched_incorrect_pre_image) (expected_hash, content_hash)

let patching_genesis_state patch = Simple.(emit patching_genesis_state) patch

let fast_exec_panic exn = Simple.(emit fast_exec_panic) (Printexc.to_string exn)

let fast_exec_wasm_trap = Simple.(emit fast_exec_wasm_trap)

let refutation_cache_hit ~tick ~source =
  Simple.(emit refutation_cache_hit) (tick, source)

let refutation_cache_miss ~tick = Simple.(emit refutation_cache_miss) tick

let refutation_run_to_tick ~start_tick ~end_tick ~distance =
  Simple.(emit refutation_run_to_tick) (start_tick, end_tick, distance)

let refutation_start_state ~level ~predecessor ~initial_tick =
  Simple.(emit refutation_start_state) (level, predecessor, initial_tick)

let refutation_state_of_tick ~level ~tick =
  Simple.(emit refutation_state_of_tick) (level, tick)

let refutation_riscv_advance ~from_level ~to_level =
  Simple.(emit refutation_riscv_advance) (from_level, to_level)

let eval_etherlink_block block_number time_ns =
  Simple.(emit eval_etherlink_block) (block_number, time_ns)
