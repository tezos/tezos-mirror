(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Tezos - SLH-DSA-SHA2-128s (FIPS 205) cryptography (post-quantum,
    stateless hash-based signatures). *)

include S.SIGNATURE with type watermark := bytes

(** The size of a signature, in bytes (7856). *)
val size : int
