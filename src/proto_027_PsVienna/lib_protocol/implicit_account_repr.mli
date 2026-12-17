(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2026 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Protocol-side representation of an implicit account identifier.

    A thin wrapper that re-exports {!Account_hash} and adds the storage
    {!Index}. Kept abstract so the protocol manipulates account ids without
    depending on their underlying encoding. *)

type t

include Compare.S with type t := t

val to_b58check : t -> string

val of_b58check : string -> t tzresult

val of_b58check_opt : string -> t option

val of_b58data : Base58.data -> t option

val pp : Format.formatter -> t -> unit

val pp_short : Format.formatter -> t -> unit

(** {2 Serializers} *)

val encoding : t Data_encoding.t

(** A value [zero] for type {!t}. *)
val zero : t

val is_tz5 : t -> bool

(** [is_tz7 pkh] is [true] if [pkh] is the hash of a BLS48-581 public
    key. *)
val is_tz7 : t -> bool

(** [is_tza h] is [true] iff [h] identifies a tza (counterfactual)
    account rather than a tz1..tz5, tz7 (public-key-hash-backed) one. *)
val is_tza : t -> bool

(** [to_pkh_opt h] is the underlying public key hash for tz1..tz5, tz7
    accounts and [None] for tza accounts. The blessed class dispatcher
    for code paths that genuinely behave differently on the two classes
    (e.g. Michelson's [IS_IMPLICIT_ACCOUNT], whose [key_hash] result
    type cannot represent a tza account); prefer it over
    {!Forbidden.to_pkh} wherever a [None] case makes sense. *)
val to_pkh_opt : t -> Signature.Public_key_hash.t option

(** [hash_tza bytes_list] is the account id of the tza account whose
    authentication-policy commitment is the concatenation of
    [bytes_list]: a 20-byte Blake2b digest, as for tz1..tz5, tz7 public key
    hashes. The protocol passes
    [[keyring_code_hash; initial_storage_bytes; salt]]. *)
val hash_tza : bytes list -> t

type error += Account_hash_invalid_notation of string (* `Permanent *)

module Map : sig
  include Map.S with type key := t

  val encoding : 'a Data_encoding.t -> 'a t Data_encoding.t
end

module Set : sig
  include Set.S with type elt := t

  val encoding : t Data_encoding.t
end

(** [to_account_hash account] is [account] as an environment account
    hash, which the shell shares: the plugins identify the sources of
    operations by account hash. *)
val to_account_hash : t -> Account_hash.t

(** [of_pkh pkh] is the implicit account whose manager key hashes to [pkh].
    Total: every public key hash is an account hash. *)
val of_pkh : Signature.Public_key_hash.t -> t

(* Usage of the functions in the [Forbidden] module SHOULD be avoided.
   If it seems unavoidable, their use MUST be indicated with a
   comment starting with "FIXME-PA" *)
(* FIXME-PA: remove all occurences of this module *)
module Forbidden : sig
  (** [to_pkh h] is the public key hash of [h]. Raises [Invalid_argument]
      for a tza account. The protocol does not use it: it uses
      {!to_pkh_opt}, or [Signature_policy.key_hash_of_account] for the
      roles of accounts which need a key hash. Off-protocol code (the
      baker, the DAL and rollup nodes, the client) uses it where
      [Signature_policy] refuses tza accounts. *)
  val to_pkh : t -> Signature.Public_key_hash.t

  (** [of_pkh pkh] is the account of the public key hash [pkh]. Total. *)

  val of_pkh : Signature.Public_key_hash.t -> t
end

val rpc_arg : t RPC_arg.arg

module Index : Storage_description.INDEX with type t = t
