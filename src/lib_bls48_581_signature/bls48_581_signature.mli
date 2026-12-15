(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** BLS signatures over the BLS48-581 pairing-friendly curve (256-bit security
    level), backed by MIRACL Core.

    The interface mirrors {!Bls12_381_signature}, restricted to the [MinPk]
    arrangement Octez uses: public keys in G1 (73 bytes), signatures in G2
    (584 bytes). The schemes ([Basic], [Aug], [Pop]) and the operations
    (KeyGen, CoreSign, CoreVerify, CoreAggregateVerify, PopProve, PopVerify,
    FastAggregateVerify) are those of
    {{:https://datatracker.ietf.org/doc/html/draft-irtf-cfrg-bls-signature-05}
    the CFRG BLS signature draft}.

    No standard ciphersuite exists for BLS48-581. The one implemented here is
    described in the README of this library: point encodings, hash to G2,
    domain separation tags and KeyGen parameters. It has not been externally
    reviewed yet. *)

(** Type of the secret keys: scalars modulo the 518-bit group order r. *)
type sk

(** The size of a serialized value [sk]: 65 bytes. *)
val sk_size_in_bytes : int

(** [sk_of_bytes_exn bs] deserializes the little-endian integer [bs] into a
    secret key. [bs] may be shorter than {!sk_size_in_bytes}, in which case it
    is padded on the right with zeroes.
    @raise Invalid_argument if [bs] is longer than {!sk_size_in_bytes} or does
    not encode an integer smaller than r. *)
val sk_of_bytes_exn : Bytes.t -> sk

(** Same as {!sk_of_bytes_exn} with an option instead of an exception. *)
val sk_of_bytes_opt : Bytes.t -> sk option

(** [sk_to_bytes sk] is the little-endian representation of [sk], on
    {!sk_size_in_bytes} bytes. *)
val sk_to_bytes : sk -> Bytes.t

(** [generate_sk ?key_info ikm] derives a secret key with KeyGen. [ikm] must
    be at least 32 bytes long and [key_info] at most 512 bytes long, otherwise
    [Invalid_argument] is raised. [key_info] defaults to the empty sequence. *)
val generate_sk : ?key_info:Bytes.t -> Bytes.t -> sk

(** [share_secret_key [s_0; ...; s_{m-1}] ~n] shares the secret key [s_0]
    between [n] participants so that any [m] of them can sign together. The
    other coefficients must be random secrets. Participant identifiers are
    [1] to [n].
    @raise Invalid_argument unless [1 < m <= n]. *)
val share_secret_key : sk list -> n:int -> (int * sk) list

module MinPk : sig
  (** Type of the public keys. *)
  type pk

  (** 73 bytes. *)
  val pk_size_in_bytes : int

  (** 584 bytes. *)
  val signature_size_in_bytes : int

  (** Build a value of type {!pk} without any check. Verification functions
      check that public keys are valid points of G1. *)
  val unsafe_pk_of_bytes : Bytes.t -> pk

  (** Build a value of type {!pk}, checking that the bytes are the canonical
      compressed encoding of a point of G1.
      @raise Invalid_argument otherwise. *)
  val pk_of_bytes_exn : Bytes.t -> pk

  (** Same as {!pk_of_bytes_exn} with an option instead of an exception. *)
  val pk_of_bytes_opt : Bytes.t -> pk option

  (** The compressed encoding of the public key. *)
  val pk_to_bytes : pk -> Bytes.t

  val derive_pk : sk -> pk

  type signature

  (** Build a value of type {!signature} without any check. Verification
      functions check that signatures are valid points of G2. *)
  val unsafe_signature_of_bytes : Bytes.t -> signature

  (** Build a value of type {!signature}, checking that the bytes are the
      canonical compressed encoding of a point of G2.
      @raise Invalid_argument otherwise. *)
  val signature_of_bytes_exn : Bytes.t -> signature

  (** Same as {!signature_of_bytes_exn} with an option instead of an
      exception. *)
  val signature_of_bytes_opt : Bytes.t -> signature option

  (** The compressed encoding of the signature. *)
  val signature_to_bytes : signature -> Bytes.t

  (** [aggregate_signature_opt signatures] is the sum of [signatures], or
      [None] if one of them is not a valid encoding (or, when [subgroup_check]
      is set, the default, not in G2). *)
  val aggregate_signature_opt :
    ?subgroup_check:bool -> signature list -> signature option

  (** [aggregate_signature_weighted_opt [(w_1, s_1); ...]] is the sum of the
      [w_i * s_i]. Weights are taken modulo r. *)
  val aggregate_signature_weighted_opt :
    ?subgroup_check:bool -> (Z.t * signature) list -> signature option

  (** [threshold_signature_opt [(id_1, s_1); ...]] reconstructs the signature
      of the shared key from the partial signatures [s_i] of participants
      [id_i] (Lagrange interpolation at 0). [None] if fewer than two
      signatures are given, if identifiers are not distinct and positive, or
      if a signature is invalid. *)
  val threshold_signature_opt : (int * signature) list -> signature option

  (** [aggregate_public_key_opt pks] is the sum of [pks], or [None] if one of
      them is not a valid encoding (or, when [subgroup_check] is set, not in
      G1). *)
  val aggregate_public_key_opt : ?subgroup_check:bool -> pk list -> pk option

  (** [aggregate_public_key_weighted_opt [(w_1, pk_1); ...]] is the sum of the
      [w_i * pk_i]. Weights are taken modulo r. *)
  val aggregate_public_key_weighted_opt :
    ?subgroup_check:bool -> (Z.t * pk) list -> pk option

  (** Basic scheme: messages of an aggregate must be distinct. *)
  module Basic : sig
    val sign : sk -> Bytes.t -> signature

    val verify : pk -> Bytes.t -> signature -> bool

    (** @raise Invalid_argument if the messages are not distinct. *)
    val aggregate_verify : (pk * Bytes.t) list -> signature -> bool
  end

  (** Message augmentation: the public key is prepended to the message. *)
  module Aug : sig
    val sign : sk -> Bytes.t -> signature

    val verify : pk -> Bytes.t -> signature -> bool

    val aggregate_verify : (pk * Bytes.t) list -> signature -> bool
  end

  (** Proof of possession. *)
  module Pop : sig
    type proof = Bytes.t

    val sign : sk -> Bytes.t -> signature

    val verify : pk -> Bytes.t -> signature -> bool

    (** [pop_prove ?msg sk] signs [msg], by default the bytes of the public
        key of [sk], with the proof-of-possession tag. [msg] is used as raw
        bytes: a caller binds the proof to a context by putting the context
        in [msg].

        A [msg] given by the caller {b must contain the encoding of the
        public key}, in addition to the context. Proofs over messages which
        do not depend on the key allow rogue keys: if every proof is over the
        same [m], the public proof [s_v] of a victim key [pk_v] gives
        [a * H(m) - s_v], a valid proof for [a * G1 - pk_v], whose secret key
        nobody knows. *)
    val pop_prove : ?msg:Bytes.t -> sk -> proof

    (** [pop_verify pk ?msg proof] checks that [proof] is a proof of
        possession of the secret key of [pk] over [msg], by default over the
        bytes of [pk]. As for {!pop_prove}, a [msg] given by the caller must
        contain the encoding of [pk]. *)
    val pop_verify : pk -> ?msg:Bytes.t -> proof -> bool

    (** FastAggregateVerify: all public keys signed the same message, and
        each comes with its proof of possession. *)
    val aggregate_verify : (pk * proof) list -> Bytes.t -> signature -> bool
  end
end

(** Lower-level operations, on compressed point encodings. *)
module Primitive : sig
  (** The order r of G1, G2 and GT. *)
  val order : Z.t

  val g1_size_in_bytes : int

  val g2_size_in_bytes : int

  (** Compressed generators of G1 and G2. *)
  val g1_generator : Bytes.t

  val g2_generator : Bytes.t

  (** The compressed encoding of the identity of G1 and G2. *)
  val g1_zero : Bytes.t

  val g2_zero : Bytes.t

  (** [g1_check ?subgroup_check b] is [true] iff [b] is the canonical
      encoding of a point of the curve, in G1 when [subgroup_check] (the
      default) is set. *)
  val g1_check : ?subgroup_check:bool -> Bytes.t -> bool

  val g2_check : ?subgroup_check:bool -> Bytes.t -> bool

  (** [hash_to_g2 ~dst msg] hashes [msg] to G2 with domain separation tag
      [dst]. *)
  val hash_to_g2 : dst:Bytes.t -> Bytes.t -> Bytes.t

  (** [pairing_check [(p_1, q_1); ...]] is [true] iff all points are valid and
      the product of the [e(p_i, q_i)] is 1. *)
  val pairing_check : (Bytes.t * Bytes.t) list -> bool

  (** [g1_mul p z] and [g2_mul q z] multiply a point by [z] modulo r. [None]
      if the point is not a valid encoding of a point of the subgroup. *)
  val g1_mul : Bytes.t -> Z.t -> Bytes.t option

  val g2_mul : Bytes.t -> Z.t -> Bytes.t option

  val g1_add : Bytes.t -> Bytes.t -> Bytes.t option

  val g2_add : Bytes.t -> Bytes.t -> Bytes.t option
end

module Internal_for_tests : sig
  (** The group order as MIRACL defines it, to check {!Primitive.order}. *)
  val miracl_order : unit -> Z.t

  (** [expand_message_xmd ~dst msg len] is expand_message_xmd of RFC 9380
      with SHA-512, as used by {!Primitive.hash_to_g2}.
      @raise Invalid_argument unless [0 < len <= 255 * 64]. *)
  val expand_message_xmd : dst:Bytes.t -> Bytes.t -> int -> Bytes.t

  (** The number of messages whose hash to G2 the library keeps. *)
  val hash_cache_capacity : int

  (** The number of messages whose hash to G2 the library keeps now. *)
  val hash_cache_length : unit -> int

  (** Forgets the hashes to G2 the library keeps. *)
  val clear_hash_cache : unit -> unit

  (** Whether the library keeps the hash to G2 of the message [msg], under
      any tag. *)
  val hash_cache_mem : Bytes.t -> bool
end
