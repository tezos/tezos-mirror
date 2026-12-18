(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Tezos - ML-DSA-44 cryptography *)

include S.SIGNATURE with type watermark = Bytes.t

include S.RAW_DATA with type t := t

(** [with_bytes s f] is [f b], where [b] is the buffer of [s] (of {!size}
    bytes), not a copy: for comparisons of large signatures without
    allocation. [f] must only read [b], and not retain it. *)
val with_bytes : t -> (Bytes.t -> 'a) -> 'a
