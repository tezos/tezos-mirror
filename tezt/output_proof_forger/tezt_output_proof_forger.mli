(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** [forge ~kernel ~message] is a WASM output proof claiming [message] at
    outbox level 2, index 0, that verifies against the genesis commitment of a
    rollup booted with [kernel], although [kernel] never emitted [message]. *)
val forge : kernel:string -> message:string -> string Lwt.t
