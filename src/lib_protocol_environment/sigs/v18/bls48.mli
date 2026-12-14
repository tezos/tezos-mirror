(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Tezos - BLS48-581 cryptography ([tz7] accounts).

    The signatures of a same message aggregate into one signature, and the
    public keys into one public key, as for {!Bls}. A BLS48-581 signature
    never aggregates with a BLS12-381 one. *)

include S.AGGREGATE_SIGNATURE with type watermark := bytes

(** Public keys are decoded lazily by the binary encoding, which only checks
    their length; the functions which use a key check it. [check_public_key
    pk] is [true] iff [pk] is the canonical encoding of a point of G1, in the
    subgroup: it checks a key which enters a state without being used. *)
val check_public_key : Public_key.t -> bool
