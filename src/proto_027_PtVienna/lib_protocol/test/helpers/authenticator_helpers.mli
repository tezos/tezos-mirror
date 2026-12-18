(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context

(** Test helpers for inspecting an account's authenticator keyring.

    The authenticator's Michelson storage is a sequence of entries
    [Pair "name" pk], with [pk] as bytes (Optimized form); this helper
    returns the keyring as a typed list so callers compare
    {!Signature.Public_key.t} values directly. *)

(** [read_keyring ctxt contract] returns the [(name, pk)] entries
    enrolled in [contract]'s authenticator keyring.

    Order matches the Michelson storage layout: the [Seq] is iterated in
    its on-chain order, so [List.assoc] picks the first entry under a
    given name if duplicates exist.

    Fails with a test-grade [failwith] if:
    - [contract] is not an implicit account;
    - no authenticator is installed at the address;
    - the stored Michelson value cannot be decoded under either the
      Readable or the Optimized form expected by the KeyRing template. *)
val read_keyring :
  Context.t ->
  Contract.t ->
  (string * Signature.Public_key.t) list tzresult Lwt.t

(** [keyring_storage keys] is the (Optimized) storage of a keyring holding
    [keys]. *)
val keyring_storage : (string * Signature.public_key) list -> Script.expr

(** Sign a keyring proof for [source] on the test chain by default. *)
val keyring_proof :
  ?chain_id:Chain_id.t ->
  source:Implicit_account_repr.t ->
  Account.t ->
  Signature.t

val proof_of_possession :
  source:Implicit_account_repr.t ->
  Signature.public_key ->
  Signature.t tzresult Lwt.t

(** [proof_michelson proof] is [proof] as a Michelson [signature]
    literal: ["sig..."]. *)
val proof_michelson : Signature.t -> string

(** [proof_of_key pk] is [proof_michelson] of [proof_of_possession pk]. *)
val proof_of_key :
  source:Implicit_account_repr.t ->
  Signature.public_key ->
  string tzresult Lwt.t

(** [keyring_entry_parameter (name, pk, proof)] is the argument of
    [%add_key]: [Pair name (Pair pk proof)], in Optimized form. *)
val keyring_entry_parameter :
  string * Signature.public_key * Signature.t -> Script.expr

(** [keyring_parameter entries] is the argument of [%set_keys], in
    Optimized form. *)
val keyring_parameter :
  (string * Signature.public_key * Signature.t) list -> Script.expr

(** [proven_keys keys] are [keys] with their proofs
    ({!proof_of_possession}). *)
val proven_keys :
  source:Implicit_account_repr.t ->
  (string * Signature.public_key) list ->
  (string * Signature.public_key * Signature.t) list tzresult Lwt.t

(** [rescue_account ?seed ()] is an SLH-DSA account, in the table of
    accounts: the same one for every call without [seed]. *)
val rescue_account : ?seed:bytes -> unit -> Account.t

(** [rescue_key ()] is the key of [rescue_account ()]. *)
val rescue_key : unit -> Signature.public_key

(** [with_rescue_key ?rescue_key keys] is [keys] with an entry
    [rescue_key] for [rescue_key] (by default {!rescue_key}) at the end,
    unless [keys] already have one. *)
val with_rescue_key :
  ?rescue_key:Signature.public_key ->
  (string * Signature.public_key) list ->
  (string * Signature.public_key) list

(** [initial_keyring_of_storage storage proofs] is the [initial_keyring]
    of an [Init_account] committing the keyring storage [storage]: each
    [Pair name key] entry of [storage] with the corresponding proof of
    [proofs] (a placeholder beyond them), as [Pair name (Pair key proof)],
    the Optimized form of the argument of [%set_keys]. A [storage] which is
    not a sequence of pairs is left as it is. *)
val initial_keyring_of_storage : Script.expr -> Signature.t list -> Script.expr

(** [init_account_operation ?proofs ~source storage ~salt] is the
    [Init_account] of [source] committing the keyring storage [storage]
    with [salt]: its [initial_keyring] is {!initial_keyring_of_storage} of
    [storage] and [proofs], by default the proofs of possession of the keys
    of [storage] for [source] ({!proven_keys}). *)
val init_account_operation :
  ?proofs:Signature.t list ->
  source:Implicit_account_repr.t ->
  Script.expr ->
  salt:bytes ->
  Kind.init_account manager_operation tzresult Lwt.t

(** [init_account_contents ?salt ?initial_storage ?initial_keyring ?proofs ctxt ~source
    ~keys] is the unsigned [Init_account] making the tza account [source] a
    stateful account holding [keys] (or [initial_storage], if given), with
    [salt] (empty by default) and [proofs] (by default, the proofs of
    possession of the keys of the keyring it commits, {!proven_keys}).
    [initial_keyring] overrides both the storage and the proofs. *)
val init_account_contents :
  ?salt:bytes ->
  ?initial_storage:Script.expr ->
  ?initial_keyring:Script.expr ->
  ?proofs:Signature.t list ->
  ?storage_limit:Z.t ->
  Context.t ->
  source:Implicit_account_repr.t ->
  keys:(string * Signature.public_key) list ->
  packed_contents_list tzresult Lwt.t

(** The address of the upgrader. *)
val upgrader_hash : Context.t -> Contract_hash.t tzresult Lwt.t

(** [acknowledgment ?chain_id sk rescue_key account] is the acknowledgment of [account]
    to its upgrade with the rescue key [rescue_key]: the signature by [sk]
    of {!Upgrader.acknowledgment_bytes}. *)
val acknowledgment :
  ?chain_id:Chain_id.t ->
  Signature.secret_key ->
  Signature.public_key ->
  Implicit_account_repr.t ->
  Signature.t

(** [upgrade_parameter ?chain_id ?rescue_public_key ?rescue_proof ?acknowledgment
    ~sk rescue_account account] is the parameter of the [%upgrade]
    entrypoint of the upgrader with which [account] upgrades with the
    rescue key of [rescue_account], its proof of possession
    ({!keyring_proof}), and its acknowledgment signed by [sk] (see {!acknowledgment}).
    The optional arguments override the rescue key, its proof, and the
    acknowledgment. *)
val upgrade_parameter :
  ?chain_id:Chain_id.t ->
  ?rescue_public_key:Signature.public_key ->
  ?rescue_proof:Signature.t ->
  ?acknowledgment:Signature.t ->
  sk:Signature.secret_key ->
  Account.t ->
  Implicit_account_repr.t ->
  Script.expr

(** [upgrade_operation ... ctxt contract] is the call to the upgrader (a
    transaction of [amount], 0 by default, to its [entrypoint], ["upgrade"]
    by default) with which the implicit account [contract] upgrades to a
    stateful account holding its key, with the rescue key of [rescue_key]
    ({!rescue_account} by default) and its acknowledgment, or with [parameter] if
    given. [force_reveal] prepends the reveal of the key of [contract], as
    {!Op.transaction}. *)
val upgrade_operation :
  ?force_reveal:bool ->
  ?rescue_key:Account.t ->
  ?rescue_public_key:Signature.public_key ->
  ?rescue_proof:Signature.t ->
  ?acknowledgment:Signature.t ->
  ?amount:Tez.t ->
  ?entrypoint:string ->
  ?fee:Tez.t ->
  ?gas_limit:Op.gas_limit ->
  ?storage_limit:Z.t ->
  ?parameter:Script.expr ->
  Context.t ->
  Contract.t ->
  packed_operation tzresult Lwt.t

(** [set_keys ?fee ?key_name ~keys blk contract] sets the keyring of the
    stateful account [contract] to [keys] (a self-call to [%set_keys],
    with fee [fee], and a named-key signature by [key_name], by default
    [default], with the key of the account), and bakes it. Unless [keys]
    have an entry [rescue_key], the rescue key of the keyring is kept at
    the end. *)
val set_keys :
  ?fee:Tez.t ->
  ?key_name:string ->
  keys:(string * Signature.public_key) list ->
  Block.t ->
  Contract.t ->
  Block.t tzresult Lwt.t

(** [upgrade ?keys ?rescue_key blk contract] upgrades the implicit
    account [contract] to a stateful account by calling the upgrader (its
    keyring then holds its key as ["default"] and the rescue key of
    [rescue_key]), and bakes the operation; with [keys], it then sets its
    keyring to [keys] ({!set_keys}) in a following block. *)
val upgrade :
  ?keys:(string * Signature.public_key) list ->
  ?rescue_key:Account.t ->
  Block.t ->
  Contract.t ->
  Block.t tzresult Lwt.t

(** [sig_check_cost ctxt source op] is the gas which the application of
    the manager operation [op] of [source] charges for the check of its
    signature: {!Authenticator_contract.authorization} by the authenticator
    which {!Validate.manager_authenticator} determines, as its validation
    and its application do. *)
val sig_check_cost :
  context ->
  Implicit_account_repr.t ->
  'kind Kind.manager operation ->
  Gas.cost Environment.Error_monad.tzresult Lwt.t
