(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2022-2026 Nomadic Labs <contact@nomadic-labs.com> *)
(*                                                                           *)
(*****************************************************************************)

(** Tezos - BLS48-581 cryptography (tz7).

    Same MinPk arrangement as {!Bls}: public keys in G1, signatures in G2. Over
    a degree-48 extension a public key is 73 bytes and a signature 584 bytes,
    against 48 and 96 for BLS12-381.

    Secret keys are 65 bytes. The cryptography is [Bls48_581_signature], on
    MIRACL Core. *)

include
  S.AGGREGATE_SIGNATURE
    with type Public_key.t = Bls48_581_signature.MinPk.pk
     and type Secret_key.t = Bls48_581_signature.sk
     and type t = Bls48_581_signature.MinPk.signature
     and type watermark = Bytes.t

include
  S.THRESHOLD_SIGNATURE
    with type Public_key.t = Public_key.t
     and type Secret_key.t = Secret_key.t
     and type t = t
     and type watermark = watermark

include S.RAW_DATA with type t := t

(** Signatures are decoded lazily: [of_bytes_opt], [of_b58check_opt] and the
    encodings only check that they are 584 bytes long. Whether these bytes
    are the canonical encoding of a point of G2 is checked where a signature
    is used: [check], [check_aug], [aggregate_check] and [pop_verify] reject
    one which is not, and so do the aggregations (all but the subgroup check
    with [~subgroup_check:false]). A signature is its bytes: equality and
    encoding are those of its bytes, so there is one encoding per value. *)

(** Public keys are decoded lazily by the binary encoding, which only checks
    that they are 73 bytes long. [Public_key.of_bytes_opt],
    [Public_key.of_bytes_without_validation], [Public_key.of_b58check_opt]
    and the JSON encoding check them fully. Functions which use a key check it
    ([check], [check_aug], [pop_verify], the aggregations); a key which
    enters a state without being used, such as a revealed key, is checked
    with [check_public_key]. *)

(** [check_public_key pk] is [true] iff [pk] is the canonical encoding of a
    point of G1, in the subgroup. *)
val check_public_key : Public_key.t -> bool

(** The primitives of BLS48-581, on compressed point encodings. *)
module Primitive = Bls48_581_signature.Primitive

val sign_aug : ?watermark:watermark -> Secret_key.t -> watermark -> t

val check_aug : ?watermark:watermark -> Public_key.t -> t -> watermark -> bool

(** [pop_prove ?msg sk] is a proof of possession of [sk] over the raw bytes
    [msg], by default over the public key of [sk]. A caller binds the proof
    to a context by putting the context in [msg]. *)
val pop_prove : ?msg:Bytes.t -> Secret_key.t -> Bytes.t

(** [pop_verify pk ?msg proof] checks that [proof] is a proof of possession
    of the secret key of [pk] over [msg], by default over [pk] (see
    {!pop_prove}). *)
val pop_verify : Public_key.t -> ?msg:Bytes.t -> Bytes.t -> bool
