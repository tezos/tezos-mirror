(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Functori, <contact@functori.com>                       *)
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

open Injector_sigs

type state = {
  cctxt : Client_context.full;
  fee_parameters : Configuration.fee_parameters;
  minimal_block_delay : int64;
  delay_increment_per_round : int64;
  max_batch_length : int option;
}

let registry = Prometheus.CollectorRegistry.create ()

(* The number of messages of the first part of a batch of [n] messages
   which the injector splits. *)
let split_point n = n / 2

module Parameters :
  PARAMETERS
    with type state = state
     and type Tag.t = Operation_kind.t
     and type Operation.t = L1_operation.t = struct
  type nonrec state = state

  let events_section = ["smart_rollup_node"]

  module Tag : TAG with type t = Operation_kind.t = struct
    type t = Operation_kind.t

    let compare = Stdlib.compare

    let equal = Stdlib.( = )

    let hash = Hashtbl.hash

    let string_of_tag = Operation_kind.to_string

    let pp ppf t = Format.pp_print_string ppf (string_of_tag t)

    let encoding : t Data_encoding.t = Operation_kind.encoding
  end

  module Operation = struct
    include L1_operation

    let tag : t -> Tag.t = function
      | Add_messages _ -> Add_messages
      | Cement _ -> Cement
      | Publish _ -> Publish
      | Timeout _ -> Timeout
      | Refute _ -> Refute
      | Recover_bond _ -> Recover
      | Execute_outbox_message _ -> Execute_outbox_message
      | Publish_dal_commitment _ -> Publish_dal_commitment

    let compare op1 op2 = Operation_kind.compare_priority (tag op1) (tag op2)
  end

  (* TODO: https://gitlab.com/tezos/tezos/-/issues/3459
     Very coarse approximation for the number of operation we
     expect for each block *)
  let table_estimated_size : Tag.t -> int = function
    | Publish -> 1
    | Add_messages -> 100
    | Cement -> 1
    | Timeout -> 1
    | Refute -> 1
    | Recover -> 1
    | Execute_outbox_message -> 1
    | Publish_dal_commitment -> 1

  let operation_tag = Operation.tag

  let fee_parameter {fee_parameters; _} operation =
    let operation_kind = operation_tag operation in
    Operation_kind.Map.find operation_kind fee_parameters
    |> Option.value
         ~default:(Configuration.default_fee_parameter operation_kind)

  let safety_guard = function
    | Operation.Publish _ ->
        (* Covers one conflicting commitment included first (up to 698 gas). *)
        Some 750
    | Timeout _ | Refute _ ->
        (* We increase safety of refutation game operations by precaution. *)
        Some 300
    | Add_messages _ | Cement _ | Recover_bond _ | Execute_outbox_message _ ->
        None
    | Publish_dal_commitment _ -> None

  let max_batch_length state = state.max_batch_length

  (* A batch of L2 messages which no longer fits alone in an L1 operation is
     split in two halves, in order (see {!split_point}). *)
  let split_operation (op : Operation.t) =
    match op with
    | Add_messages {messages} -> (
        let n = List.length messages in
        if n < 2 then None
        else
          match List.split_n (split_point n) messages with
          | first, second ->
              Some
                ( Operation.Add_messages {messages = first},
                  Operation.Add_messages {messages = second} ))
    | _ -> None

  let persist_operation (op : Operation.t) =
    match op with
    | Cement _ | Publish _
    (* Cement and Publish commitments don't need to be persisted as they are
       requeued by the node automatically. *)
    | Refute _ | Timeout _
    (* Refutation game operations don't need to be persisted as they are
       requeued by the node automatically depending on the state of the game on
       L1 on startup. *)
      ->
        false
    | Add_messages _ | Recover_bond _ | Execute_outbox_message _
    | Publish_dal_commitment _ ->
        true

  let retry_unsuccessful_operation _state (op : Operation.t) ?reason status =
    let open Lwt_syntax in
    match status with
    | Backtracked | Other_branch ->
        (* Always retry backtracked operations, or operations that
           are on another branch because of a reorg:

           - Messages posted to an inbox should be re-emitted (i.e. re-queued)
             in case of a fork.

           - Timeout should be re-submitted as the timeout may be reached as well
             on the other branch.

           - Refutation should be re-submitted in case of fork.
             TODO: https://gitlab.com/tezos/tezos/-/issues/3459
             maybe check if game exists on other branch as well.
        *)
        return Retry
    | Skipped -> (
        match (op, reason) with
        | Cement _, Some (Operation.Cement _, _) ->
            (* Cementations following a failed cement are bound to fail *)
            return Forget
        | _ -> return Retry)
    | Failed error -> (
        (* TODO: https://gitlab.com/tezos/tezos/-/issues/4071
           Think about which operations should be retried and when. *)
        match op with
        | Cement _ | Publish _ | Execute_outbox_message _ ->
            (* These operations can be forgotten to free up the
               injector as they are requeued by the node automatically. *)
            return Forget
        | Refute _ | Timeout _ | Add_messages _ | Recover_bond _
        | Publish_dal_commitment _ -> (
            match classify_trace error with
            | Permanent | Outdated -> return Forget
            | Branch | Temporary -> return Retry))
    | Never_included ->
        (* Forget operations that are never included *)
        return Forget

  let metrics_registry = registry
end

include Injector_functor.Make (Parameters)

let rec message_part ?(split_parts = split_parts) l1_id ~position ~length =
  match split_parts l1_id with
  | None -> (l1_id, position, length)
  | Some (first, second) ->
      let first_length = split_point length in
      if position < first_length then
        message_part ~split_parts first ~position ~length:first_length
      else
        message_part
          ~split_parts
          second
          ~position:(position - first_length)
          ~length:(length - first_length)

let check_and_add_pending_operation (mode : Configuration.mode) ?order
    (operation : L1_operation.t) =
  let open Lwt_result_syntax in
  if Configuration.(can_inject mode (Parameters.operation_tag operation)) then
    let* hash = add_pending_operation ?order operation in
    return (Some hash)
  else return None
