(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** The tests which do not call {!Stateful_switch.maybe_switch_to_stateful},
    each with the reason. A test is listed here only for a failure observed
    when its accounts are switched, with the message of the failure. The call
    site of an excluded test carries a comment pointing here. *)

type exclusion = {
  file : string;  (** The file of the test, in [tezt/tests]. *)
  title : string;  (** The title of the test, without the protocol prefix. *)
  reason : string;
}

let all : exclusion list = []
