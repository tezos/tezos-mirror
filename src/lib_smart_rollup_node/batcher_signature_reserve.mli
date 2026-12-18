(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** The room the batcher keeps in its batches for the signatures of the
    batching operators, beyond the 64 bytes the protocol batch size reserves
    (e.g. for stateful accounts with large keys).

    It is read from the L1 node in the background, so that batching does not
    wait. At launch and after a protocol change, the room is the largest one
    of the protocol until it is read; after a failed (or timed out) read, the
    last room is kept and read again at the next head. The room is read
    again at every head, as it follows the current keys of the operators,
    which may be rotated at any time. A single read runs at a time; it is
    started when the room is unknown or a head came since the last read
    started (after a head which came during a read, another read starts
    at the next head), and its result is dropped if the protocol
    changed meanwhile. *)

type t

(** [create ~max] is an unknown room, [max] until it is read. *)
val create : max:int -> t

(** The room to keep in the batches. *)
val extra : t -> int

(** Whether the room must be read again (at launch, after a protocol change
    or a failed read). *)
val needs_refresh : t -> bool

(** [reset t ~max]: the protocol changed, its largest room is [max]. A read
    in flight is for the previous protocol: its result is dropped. *)
val reset : t -> max:int -> unit

(** A new head. *)
val new_head : t -> unit

(** [start t] is [Some token] if a read should start now (no read is in
    flight, and the room is unknown or a head came since the last read
    started); the read is then in flight until {!finish} is called with
    [token]. *)
val start : t -> int option

(** [finish t token result] ends the read [token]: if the protocol did not
    change since it started, an [Ok room] is the room, and an [Error ()]
    leaves it unknown (read again at the next head). *)
val finish : t -> int -> (int, unit) result -> unit

(** [refresh t ~timeout ~read ~on_success ~on_failure] starts [read] in the
    background if a read should start now (see {!start}), and ends it with
    {!finish}: the room it returns, given to [on_success], or a failure,
    given to [on_failure], if it fails, raises an exception, or does not end
    within [timeout] seconds (it is then canceled). A read which ends after a
    protocol change (see {!reset}) is given to neither. The exceptions of
    [on_success] and [on_failure] are ignored. Fatal exceptions
    ([Out_of_memory], [Stack_overflow]) are not caught: they reach
    [Lwt.async_exception_hook]. *)
val refresh :
  t ->
  timeout:float ->
  read:(unit -> int tzresult Lwt.t) ->
  on_success:(int -> unit Lwt.t) ->
  on_failure:(tztrace -> unit Lwt.t) ->
  unit
