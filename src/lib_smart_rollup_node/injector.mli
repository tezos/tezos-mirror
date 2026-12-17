(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Nomadic Labs, <contact@nomadic-labs.com>               *)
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

type state = {
  cctxt : Client_context.full;
  fee_parameters : Configuration.fee_parameters;
  minimal_block_delay : int64;
  delay_increment_per_round : int64;
  max_batch_length : int option;
}

val registry : Prometheus.CollectorRegistry.t

include
  Injector_sigs.S
    with type state := state
     and type tag := Operation_kind.t
     and type operation := L1_operation.t

(** Checks if an operation can be added as a pending operation in the specified
    mode. If allowed, adds it to the pending operation. Returns [None] when the
    operation is not allowed in the mode. *)
val check_and_add_pending_operation :
  Configuration.mode ->
  ?order:Z.t ->
  L1_operation.t ->
  Inj_operation.id option tzresult Lwt.t

(** [split_point n] is the number of messages of the first part of a batch
    of [n] messages which the injector splits. *)
val split_point : int -> int

(** [message_part l1_id ~position ~length] is [(l1_id', position',
    length')], where [l1_id'] is the L1 operation which carries the message
    at [position] in the batch of [length] messages of the operation
    [l1_id], [position'] its position in [l1_id'] and [length'] the number
    of messages of [l1_id']: [l1_id] itself if the injector did not split
    it, or its part (or the part of its part, etc.) which carries the
    message. The message is found by its position, not its contents: a
    batch may carry the same message twice. [split_parts] is
    {!split_parts} by default. *)
val message_part :
  ?split_parts:
    (Inj_operation.id -> (Inj_operation.id * Inj_operation.id) option) ->
  Inj_operation.id ->
  position:int ->
  length:int ->
  Inj_operation.id * int * int
