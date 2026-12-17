(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** Authorization of the manager operations of an account.

    A stateful account (a tza account, or an implicit account upgraded by
    the upgrader) has a keyring, a native contract
    ({!Script_native_repr.Keyring}) whose storage is a list of named keys:
    its operations are signed by one of them, named by the signature (the
    key [default] for a bare signature), and carry the hash of the keyring.
    The other implicit accounts are authorized by their manager key, as
    before stateful accounts. *)

open Alpha_context

type error +=
  | Authenticator_hash_mismatch of {
      source : Implicit_account_repr.t;
      expected : Authenticator_repr.Hash.t option;
      provided : Authenticator_repr.Hash.t option;
    }

type error +=
  | Tza_account_not_initialized of Implicit_account_repr.t
  | Unknown_key_name of {key_name : string}
  | Rescue_key_cannot_sign

(** A keyring: its [hash], which the named-key signatures of the account
    carry, its named [keys], and [access_cost], the gas of its access,
    charged with the signature check (see {!authorization}). *)
type keyring = private {
  hash : Authenticator_repr.Hash.t;
  keys : (string * Signature.public_key) list;
  access_cost : Gas.cost;
}

(** How the operations of an account are authenticated, determined once
    per batch: by the manager key of an implicit account which is not
    stateful, as before stateful accounts, or by a keyring. *)
type authenticator = private
  | Manager_key of Signature.public_key
  | Keyring of keyring

(** [stored_keyring ctxt ~gas_limit source] is the keyring of [source] if it
    is stateful, read within [gas_limit]. The gas of the read is measured,
    and is part of the [access_cost] of the keyring, charged by
    {!authorization}: the same call on the same context charges the same
    gas, at validation and at application alike. With [gas_limit = None]
    (voting operations, which consume no gas), the read is unlimited and
    its gas is not measured. *)
val stored_keyring :
  context ->
  gas_limit:Gas.Arith.integral option ->
  Implicit_account_repr.t ->
  authenticator option tzresult Lwt.t

(** [committed_keyring ctxt ~initial_keyring ~gas_limit] is the keyring
    committed by an [Init_account] of [initial_keyring] and of gas limit
    [gas_limit], with the hash it will be stored with. Fails with the errors
    of the validation of the [Init_account] if it cannot pay for the
    decoding of its keyring and the checks of its keys, which are made
    first. The [access_cost] of the keyring is the computation of its
    hash. *)
val committed_keyring :
  context ->
  initial_keyring:Script.lazy_expr ->
  gas_limit:Gas.Arith.integral ->
  authenticator tzresult

(** [manager_key public_key] is the authenticator of an implicit account
    which is not stateful, whose manager key is [public_key]. Its lookups
    cost what they cost before stateful accounts: a fixed work per batch,
    covered by the base cost of manager operations. *)
val manager_key : Signature.public_key -> authenticator

(** Whether the authenticator is a keyring: the account is stateful, or
    becomes stateful by the [Init_account] heading its batch. *)
val is_stateful : authenticator -> bool

(** [signing_key source authenticator op] is the key which signs the
    operation [op] of [source], of any kind (manager or voting), by the
    authentication rule of accounts: a named-key signature carries the hash
    of the keyring and is by the key it names; a plain signature is by the
    manager key of an account which is not stateful, or by the key [default]
    of a keyring while it is the key of the address of [source] (an implicit
    account upgraded in place which did not rotate its default key: its
    plain signatures are valid against any of its keyrings, so that wallets
    which do not know stateful accounts keep working). Fails with
    [Authenticator_hash_mismatch] ([Branch]), [Unknown_key_name],
    [Rescue_key_cannot_sign] (the key named [rescue_key] never signs), or
    [Missing_signature] if [op] is unsigned and [authenticator] is a
    keyring. It must be checked even when the signature check of [op] is
    skipped: the key is then fixed by [op] and the authenticator it was
    signed against, and a signature which does not verify is a permanent
    error. *)
val signing_key :
  Implicit_account_repr.t ->
  authenticator ->
  _ operation ->
  Signature.public_key tzresult

(** How a manager operation is authorized: by the key [key] which signed
    it, at the [cost] of checking the signature and, for a keyring (except
    on its legacy path, see {!authorization}), of accessing it. A
    simulation carries a dummy signature of the form of the real one (for
    a stateful account, a named-key signature with the hash of its keyring
    and the name of the key which will sign), and is charged the gas of
    this key. *)
type authorization = private {key : Signature.public_key; cost : Gas.cost}

(** [authorization source authenticator op] is how the manager operation
    [op] of [source] is authorized by [authenticator]: by its
    {!signing_key}, at the cost of the check of its signature and of the
    access to the keyring.

    The legacy path: a plain signature of an upgraded account whose
    keyring is the key of its address alone (named [default]), besides its
    rescue key, is charged
    exactly as the signature of the manager key of an implicit account,
    with no charge for the keyring or its hash, so that upgrading does not
    change the costs of the wallets which do not know stateful accounts. *)
val authorization :
  Implicit_account_repr.t ->
  authenticator ->
  'kind Kind.manager operation ->
  authorization tzresult

(** [plain_signature_cost_without_keyring authorization op] is, when [op]
    has a plain signature charged the access to the keyring of its stateful
    source (which it is not on the legacy path), the cost of the same
    signature without this access: its cost on a branch where the source is
    not stateful, or where its keyring is the key of its address alone,
    besides its rescue key. *)
val plain_signature_cost_without_keyring :
  authorization -> 'kind Kind.manager operation -> Gas.cost option

(** [check_signature ~chain_id authorization op ()] checks the signature
    of [op] with the key of [authorization]. It does not read the context:
    the mempool may run it in parallel. *)
val check_signature :
  chain_id:Chain_id.t ->
  authorization ->
  'kind Kind.manager operation ->
  unit ->
  unit tzresult
