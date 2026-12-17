(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2020 Metastate AG <hello@metastate.dev>                     *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

(** {1 Prefixed Base58Check encodings} *)

module Prefix : sig
  val block_hash : string

  val operation_hash : string

  val operation_list_hash : string

  val operation_list_list_hash : string

  val protocol_hash : string

  val context_hash : string

  val block_metadata_hash : string

  val operation_metadata_hash : string

  val operation_metadata_list_hash : string

  val operation_metadata_list_list_hash : string

  val ed25519_public_key_hash : string

  val secp256k1_public_key_hash : string

  val p256_public_key_hash : string

  val bls12_381_public_key_hash : string

  val mldsa44_public_key_hash : string

  val tza_account_hash : string

  val smart_rollup_address : string

  val smart_rollup_commitment : string

  val smart_rollup_state : string

  val smart_rollup_inbox : string

  val smart_rollup_merkelized_payload : string

  val cryptobox_public_key_hash : string

  val ed25519_seed : string

  val ed25519_public_key : string

  val ed25519_secret_key : string

  val ed25519_signature : string

  val secp256k1_public_key : string

  val secp256k1_secret_key : string

  val secp256k1_signature : string

  val p256_public_key : string

  val p256_secret_key : string

  val p256_signature : string

  val ed25519_encrypted_seed : string

  val secp256k1_encrypted_secret_key : string

  val p256_encrypted_secret_key : string

  val bls12_381_encrypted_secret_key : string

  val secp256k1_encrypted_scalar : string

  val generic_signature : string

  val generic_aggregate_signature : string

  val chain_id : string

  val secp256k1_element : string

  val secp256k1_scalar : string

  val sapling_spending_key : string

  val sapling_address : string

  val bls12_381_signature : string

  val bls12_381_public_key : string

  val bls12_381_secret_key : string

  val mldsa44_secret_key : string

  val mldsa44_public_key : string

  val mldsa44_encrypted_secret_key : string

  val mldsa44_signature : string

  (* BLS48-581 *)

  val bls48_581_public_key_hash : string

  val bls48_581_public_key : string

  val bls48_581_secret_key : string

  val bls48_581_encrypted_secret_key : string

  val bls48_581_signature : string

  val slhdsa_public_key_hash : string

  val slhdsa_public_key : string

  val slhdsa_secret_key : string

  val slhdsa_encrypted_secret_key : string

  val slhdsa_signature : string

  val slot_header : string
end

(** An extensible sum-type for decoded data: one case per known
    "prefix". See for instance [Hash.Block_hash.Hash] or
    [Environment.Ed25519.Public_key_hash]. *)
type data = ..

(** Abstract representation of registered encodings. The type parameter
    is the type of the encoded data, for instance [Hash.Block_hash.t]. *)
type 'a encoding = private {
  prefix : string;
  length : int;
  encoded_prefix : string;
  encoded_length : int;
  to_raw : 'a -> string;
  of_raw : string -> 'a option;
  wrap : 'a -> data;
  multipart : multipart option;
}

(** See {!register_multipart_encoding}. *)
and multipart = private {
  chunk_sizes : int list;
  chunk_max_encoded_lengths : int list;
}

(** Register a new encoding. The [to_raw] and [of_raw] are the ad-hoc
    serialisation/deserialisation for the data. The [wrap] should wrap
    the deserialised value into the extensible sum-type [data] (see
    the generic function [decode]).

    The registered [of_raw] returns [None], without calling the provided
    one, on a raw payload whose length is not [length]: decoding a
    checksum-valid string with the right prefix but a payload of the wrong
    length fails instead of raising.

    @raise Invalid_argument if the encoded prefix of the new encoding is a
    prefix of, or is prefixed by, the encoded prefix of an encoding already
    registered (multipart encodings included) with the same encoded length.
    Registering the same raw [prefix] again with the same raw [length] is
    not ambiguous and is accepted, even for another type. The check runs at
    registration, hence when the module that registers the encoding is
    loaded. *)
val register_encoding :
  prefix:string ->
  length:int ->
  to_raw:('a -> string) ->
  of_raw:(string -> 'a option) ->
  wrap:('a -> data) ->
  'a encoding

(** [register_multipart_encoding ~prefix ~chunk_length ...] is like
    {!register_encoding} for values too long to be Base58Check-encoded in
    one piece: [prefix ^ to_raw v], followed by its 4-byte Base58Check
    checksum, is split into chunks of [chunk_length] bytes (the last one
    possibly shorter), each chunk is Base58Check-encoded separately (with its
    own checksum), and the chunks are joined with ['.']. Only the first chunk
    carries [prefix], whose version bytes must be computed for a payload of
    [chunk_length - String.length prefix] bytes, so that the text starts with
    the expected human-readable prefix.

    The checksum of a chunk does not cover its position: the checksum of the
    whole value is what rejects chunks which are swapped or come from the text
    of another value.

    Decoding is linear in the total length. Multipart encodings are only
    decoded by {!simple_decode}: they are not part of the generic {!decode}
    and do not count towards {!max_encoded_size}. For a multipart encoding,
    [encoded_prefix] is the prefix of the first chunk and [encoded_length]
    an upper bound on the length of the text.

    @raise Invalid_argument if the value does not span several chunks, if
    the first chunk does not extend past [prefix], if a chunk is too long to
    be Base58Check-encoded, or if the prefix is ambiguous, as for
    {!register_encoding}, with that of an encoding of the same encoded
    length (of the first chunk, or of the text). Registering the same raw
    [prefix] again with the same raw [length] and [chunk_length] is not
    ambiguous and is accepted. *)
val register_multipart_encoding :
  prefix:string ->
  chunk_length:int ->
  length:int ->
  to_raw:('a -> string) ->
  of_raw:(string -> 'a option) ->
  wrap:('a -> data) ->
  'a encoding

(** Checks that an encoding has a certain prefix and length. *)
val check_encoded_prefix : 'a encoding -> string -> int -> unit

(** [max_encoded_size ()] is the length of the longest Base58Check
    encoding currently registered. Note that the result depends on the
    set of encodings registered at the time of the call. *)
val max_encoded_size : unit -> int

module Alphabet : sig
  type t

  val bitcoin : t

  val ripple : t

  val flickr : t

  val make : string -> t

  val all_in_alphabet : ?ignore_case:bool -> t -> string -> bool

  val pp : Format.formatter -> t -> unit
end

(** Encoder for a given kind of data. *)
val simple_encode : ?alphabet:Alphabet.t -> 'a encoding -> 'a -> string

(** Decoder for a given kind of data. It returns [None] when
    the decoded data does not start with the expected prefix.

    Inputs longer than the [encoding]'s own [encoded_length] — which a
    valid input for that specific encoding can never exceed — are rejected
    before decoding. *)
val simple_decode : ?alphabet:Alphabet.t -> 'a encoding -> string -> 'a option

(** Generic decoder. It returns [None] when the decoded data does
    not start with a registered prefix.

    Inputs are bounded to {!max_encoded_size}, the longest currently
    registered encoding — which no valid decode of any registered type can
    ever exceed — and, independently, to {!encoded_max_length}. Inputs longer
    than these bounds are rejected before decoding. *)
val decode : ?alphabet:Alphabet.t -> string -> data option

(** {2 Completion of partial Base58Check value} *)

(** Register a (global) resolver for a previously
    registered kind of data.

    @raise Invalid_argument for a multipart encoding, which cannot be
    completed. *)
val register_resolver : 'a encoding -> (string -> 'a list Lwt.t) -> unit

(** Try to complete a prefix of a Base58Check encoded data, by using
    the previously registered resolver associated to this kind of
    data. Note that a prefix of [n] characters of a Base58-encoded
    value provides at least [n/2] bytes of a prefix of the original value. *)
val complete : ?alphabet:Alphabet.t -> string -> string list Lwt.t

(** {1 Low-level: distinct registering function for economic protocol} *)

(** See [src/environment/v1/base58.mli] for an inlined
    documentation. *)
module Make (C : sig
  type context
end) : sig
  (** As the top-level {!register_encoding}, [Invalid_argument] included:
      the prefix is checked against the encodings of this instance, and
      those registered at the top level before it was created. *)
  val register_encoding :
    prefix:string ->
    length:int ->
    to_raw:('a -> string) ->
    of_raw:(string -> 'a option) ->
    wrap:('a -> data) ->
    'a encoding

  (** Same bound behavior as the top-level {!Base58.decode}, but tightened
      to this instance's own {!max_encoded_size} rather than the top-level
      one's. *)
  val decode : ?alphabet:Alphabet.t -> string -> data option

  (** [max_encoded_size ()] is the length of the longest Base58Check
      encoding currently registered in this instance. Note that the
      result depends on the set of encodings registered at the time of
      the call. *)
  val max_encoded_size : unit -> int

  val register_resolver :
    'a encoding -> (C.context -> string -> 'a list Lwt.t) -> unit

  val complete :
    ?alphabet:Alphabet.t -> C.context -> string -> string list Lwt.t
end

module Internal_for_tests : sig
  (** [iter_encodings f] calls [f ~prefix ~length ~encoded_length] once for
      every currently-registered encoding, in unspecified order. Note that
      the set of encodings iterated over depends on what is registered at
      the time of the call (and so, transitively, on which modules happen
      to be linked into the calling binary). *)
  val iter_encodings :
    (prefix:string -> length:int -> encoded_length:int -> unit) -> unit
end

(** {2 Low-level Base58Check encodings} *)

(** Base58Check-encoding/decoding functions (with error detections). *)
val safe_encode : ?alphabet:Alphabet.t -> string -> string

(** Inputs longer than {!encoded_max_length} are rejected before decoding. *)
val safe_decode : ?alphabet:Alphabet.t -> string -> string option

(** Base58-encoding/decoding functions (without error detections). *)
val raw_encode : ?alphabet:Alphabet.t -> string -> string

(** Inputs longer than {!encoded_max_length} are rejected before decoding,
    without attempting to decode them. *)
val raw_decode : ?alphabet:Alphabet.t -> string -> string option

(** Upper bound on the length of an input accepted by the decoders by
    default, and on the encoded length of any encoding that
    {!register_encoding} accepts. *)
val encoded_max_length : int

(**/**)

val partial_decode : ?alphabet:Alphabet.t -> string -> int -> string option

val make_encoded_prefix : string -> int -> string * int

val prefix : 'a encoding -> string
