(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Which signature schemes may play which role.

    This is the single place where the protocol decides whether a key of a
    given signature scheme may be used in a given role. Deprecating a scheme
    (for instance after a cryptanalytic break) should only require changing
    {!allowed}. Using a key of an allowed scheme in Michelson
    ([CHECK_SIGNATURE], [key] values) is always possible and is not a role. *)

type scheme = Ed25519 | Secp256k1 | P256 | Bls | Mldsa44 | Slhdsa | Bls48

type role =
  | Implicit_account
      (** The key's hash is the address of an implicit account, which the
          key manages (reveal, source of manager operations, destination
          of transfers). *)
  | Delegate  (** The key's implicit account is registered as a delegate. *)
  | Consensus_key  (** Consensus key of a delegate. *)
  | Companion_key  (** Companion key of a delegate. *)

val scheme_of_public_key : Signature.Public_key.t -> scheme

val scheme_of_public_key_hash : Signature.Public_key_hash.t -> scheme

val equal_scheme : scheme -> scheme -> bool

val scheme_name : scheme -> string

val role_name : role -> string

(** [allowed scheme role] is [true] iff keys of [scheme]
    may play [role].

    - ML-DSA-44 keys may only be used as stateful-account keys
      and in Michelson: no implicit account (tz5), delegate, consensus or
      companion key.
    - SLH-DSA keys likewise: no implicit account (tz6), delegate,
      consensus or companion key.
    - Companion keys must be BLS keys.
    - BLS48-581 keys ([tz7]) may be implicit accounts (gated by the
      [tz7_account_enable] constant, outside this policy), never delegates,
      and consensus and companion keys only when [allow_bls48_consensus_key]
      is [true] (the [tz7_consensus_key_enable] constant). *)
val allowed : ?allow_bls48_consensus_key:bool -> scheme -> role -> bool

type error += Forbidden_signature_scheme of {scheme : scheme; role : role}

(** {2 Roles of accounts}

    Which accounts may play which role, whatever the scheme of their keys.

    The roles which need a signing key (delegates, consensus keys, voters,
    smart rollup stakers and refutation players, L1 destinations of zk
    rollup operations, whitelisted stakers) are typed
    [Signature.Public_key_hash.t]: a tza account (the address of an
    authentication policy, not the hash of a key) cannot be named there,
    and an operation or a message naming one fails to decode.

    The roles below are played by the account which sources an operation
    or holds tokens, so they are typed [Implicit_account_repr.t] and
    checked here, the single place where the protocol decides whether a
    tza account may play them. The restrictions are those of the first
    version of tza accounts: lifting one is meant to be a change of
    {!account_allowed}, plus the work its role needs:

    - [Smart_rollup_account]: refutation games name accounts by public
      key hashes, and the source of a commitment or a refutation is a
      staker. The other smart rollup operations name no source: a tza
      account adds messages to the inbox, sends a message to a smart
      rollup through a contract (it is then the [source] of the inbox
      message), cements a commitment, recovers the bond of a staker,
      times a game out and executes an outbox message.
    - [Dal_publisher]: the publishers of attested slots are listed, by
      public key hash, in the inbox of smart rollups.
    - [Zk_rollup_account]: zk rollup operations are only sent by
      pkh-backed accounts.
    - [Clst_holder]: [%finalize_redeem] names its beneficiary by a
      [key_hash].

    Off-protocol callers of [Implicit_account_repr.Forbidden.to_pkh]
    rely on these restrictions too. *)

type account_role =
  | Smart_rollup_account
      (** The account originates a smart rollup, publishes a commitment or
          plays a refutation game. *)
  | Dal_publisher  (** The account publishes a DAL commitment. *)
  | Zk_rollup_account  (** The account sends a zk rollup operation. *)
  | Clst_holder  (** The account holds CLST tokens. *)

val account_role_name : account_role -> string

(** [account_allowed account role] is [true] iff [account] may play
    [role]. Today: iff [account] is not a tza account. *)
val account_allowed : Implicit_account_repr.t -> account_role -> bool

type error +=
  | Forbidden_tza_account of {
      account : Implicit_account_repr.t;
      role : account_role;
    }

(** [check_account account role] fails with [Forbidden_tza_account]
    unless {!account_allowed}[ account role]. *)
val check_account : Implicit_account_repr.t -> account_role -> unit tzresult

(** [key_hash_of_account account role] is the public key hash of
    [account], which plays [role]. It fails with [Forbidden_tza_account]
    unless {!account_allowed}[ account role] and [account] is the hash of
    a key. Never raises. *)
val key_hash_of_account :
  Implicit_account_repr.t ->
  account_role ->
  Signature.Public_key_hash.t tzresult
