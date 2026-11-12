(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** [Class_group_vdf.Vdf_self_contained], whose [verify] rejects forms with
    a zero [a] coefficient before calling the library.

    The library divides by [a] while decoding a form, before it checks that
    [a] is positive, and the division by zero kills the process with
    SIGFPE. Such a form is never valid, so [verify] raises the exception
    the library raises for any form it cannot decode. *)
include
  module type of Class_group_vdf.Vdf_self_contained
    with type discriminant = Class_group_vdf.Vdf_self_contained.discriminant
     and type challenge = Class_group_vdf.Vdf_self_contained.challenge
     and type result = Class_group_vdf.Vdf_self_contained.result
     and type proof = Class_group_vdf.Vdf_self_contained.proof
