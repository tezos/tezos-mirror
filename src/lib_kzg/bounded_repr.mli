(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Drop-in replacements for [Repr.string] and [Repr.bytes] whose binary
    decoders check the length prefix against the remaining input before
    allocating.

    The stock decoders allocate the advertised length first, so a short input
    with a huge length prefix raises [Out_of_memory], which escapes both
    [Repr.of_bin_string] and [Data_encoding]'s decoders. These ones raise
    [Invalid_argument] instead.

    Only the boxed binary decoder is overridden, that is, the one used when the
    value is nested in a larger type. The encoder, the size function, and the
    unboxed codec (used when the value is the top-level type) come from
    [Repr.string] and [Repr.bytes]. Hence the binary format is unchanged. *)

val string : string Repr.t

val bytes : bytes Repr.t
