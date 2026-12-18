(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Upgrade of implicit accounts to stateful accounts.

    An implicit account (tz1..tz4) upgrades in place by calling the
    upgrader, a native contract ({!Script_native_repr.Upgrader}) at the
    fixed address [KT1UpgradeToStatefuLAccountNow2YZN5k], so that any
    wallet able to call a smart contract can upgrade. The upgrader only
    installs the keyring [{default: <revealed key of the account>}]: it
    never takes keys, so that a dapp cannot have an account upgraded to
    keys of its choice; keys are changed afterwards by the keyring
    entrypoints, with a named-key signature. Its behavior is in
    {!Script_native}; this module holds its steps, and the installation of
    keyrings, shared with the [Init_account] of tza accounts. *)

open Alpha_context

(** {2 Keyrings}

    The keyrings of the [Init_account] of tza accounts ({!install_keyring}),
    and their storage, which the upgrader also builds
    ({!keyring_storage_expr}). *)

type error += Invalid_initial_storage of {reason : string}

(** [keyring_of_initial_storage expr] is the keyring whose storage is
    [expr], which must be a Michelson sequence of
    [Pair (String name) (Bytes pk)] entries, [pk] the binary encoding of a
    public key (the Optimized form of the Michelson [key] type): between
    1 and {!Authenticator_repr.max_keys} entries, with well-formed and
    distinct names, one of them {!Authenticator_repr.default_key_name}.
    Fails with [Invalid_initial_storage] otherwise. *)
val keyring_of_initial_storage :
  Script_repr.expr -> Authenticator_repr.keys tzresult

(** [proven_keyring_of_initial_keyring expr] is the keyring of an
    [Init_account], each key with its proof of possession. [expr] must be
    the Optimized form of a value of the type of the argument of
    [%set_keys], [list (pair (string %name) (key %key) (signature
    %proof_of_possession))]: a Michelson sequence of
    [Pair (String name) (Pair (Bytes pk) (Bytes proof))] entries, [pk] the
    binary encoding of a public key and [proof] the one of a signature;
    between 1 and {!Authenticator_repr.max_keys} entries, with well-formed
    and distinct names, one of them {!Authenticator_repr.default_key_name}.
    The proofs are not checked. Fails with [Invalid_initial_storage]
    otherwise. *)
val proven_keyring_of_initial_keyring :
  Script_repr.expr ->
  (string * Signature.Public_key.t * Signature.t) list tzresult

(** The keys of a keyring given with their proofs of possession. *)
val keys_of_proven_keyring :
  (string * Signature.Public_key.t * Signature.t) list ->
  Authenticator_repr.keys

(** [keyring_storage_expr keys] is the storage of the keyring holding
    [keys], in Optimized form. *)
val keyring_storage_expr : Authenticator_repr.keys -> Script.expr

(** The cost of the check of the proof of possession of a BLS key, as for a
    [Reveal] or an [Update_consensus_key]. *)
val bls_proof_cost : Bls.Public_key.t -> Gas.cost

(** The gas of the checks of the keyring [initial_keyring] of an
    [Init_account]: the decoding of {!Authenticator_repr.max_keys} keys and
    proofs, and the serialization and the hash of the keyring storage
    (bounded by those of the bytes of [initial_keyring], which holds the
    proofs too). *)
val keyring_checks_cost : Script.lazy_expr -> Gas.cost tzresult

(** [install_keyring ctxt source ~initial_keyring ~check_keys] makes
    [source] a stateful account with the keys of [initial_keyring], after
    consuming {!keyring_checks_cost} and checking it with
    {!proven_keyring_of_initial_keyring}, then with [check_keys] (the
    proofs of possession of its BLS keys), for the [Init_account] of the
    tza account [source], which must be allocated. The storage of the
    keyring is {!keyring_storage_expr} of its keys: the proofs are not
    stored. Returns the number of bytes allocated, which the caller
    burns. *)
val install_keyring :
  context ->
  Implicit_account_repr.t ->
  initial_keyring:Script.lazy_expr ->
  check_keys:
    (context ->
    (string * Signature.Public_key.t * Signature.t) list ->
    context tzresult) ->
  (context * Z.t) tzresult Lwt.t

(** {2 The upgrader}

    A call to [%upgrade] runs, in order: {!check_call},
    {!check_rescue_key_scheme}, {!check_not_stateful}, {!revealed_key},
    {!check_acknowledgment}, the check of the proof of possession of the
    rescue key, then {!install_own_key}. *)

type error +=
  | Not_direct_call of {
      sender : Destination.t;
      source : Implicit_account_repr.t;
    }
  | Tza_source of {source : Implicit_account_repr.t}
  | Already_stateful of {source : Implicit_account_repr.t}
  | Non_zero_amount of {amount : Tez.t}
  | Unrevealed_key of {source : Implicit_account_repr.t}
  | Invalid_acknowledgment_signature of {source : Implicit_account_repr.t}

(** [check_call ~sender ~source ~amount] checks a call to the upgrader by
    [sender], in an operation of [source] (the [SOURCE]), transferring
    [amount]. Fails with:
    - [Non_zero_amount] unless [amount] is zero: the upgrader holds no
      tez;
    - [Not_direct_call] unless [sender] is the implicit account [source]:
      an account is only upgraded by its own transaction, never by a
      contract it calls;
    - [Tza_source] if [source] is a tza account, stateful from its
      creation. *)
val check_call :
  sender:Destination.t ->
  source:Implicit_account_repr.t ->
  amount:Tez.t ->
  unit tzresult

(** [check_not_stateful ctxt source] fails with [Already_stateful] if
    [source] is a stateful account; the read is charged. *)
val check_not_stateful :
  context -> Implicit_account_repr.t -> context tzresult Lwt.t

(** [revealed_key ctxt source] is the revealed manager key of [source]
    (which is not stateful), its read charged. Fails with
    [Unrevealed_key] if it is not revealed. *)
val revealed_key :
  context -> Implicit_account_repr.t -> (context * public_key) tzresult Lwt.t

(** [check_rescue_key_scheme rescue_key] fails with
    [Contract_manager_storage.Invalid_rescue_key_scheme] unless
    [rescue_key] is a SLH-DSA-SHA2-128s key. Its proof of possession is
    checked by the upgrader as for any key entering a keyring. *)
val check_rescue_key_scheme : public_key -> unit tzresult

(** [install_own_key ctxt source key ~rescue_key] makes [source] a
    stateful account whose keyring is [{default: key; rescue_key:
    rescue_key}], and removes its manager key. The keyring is built here
    from keys checked before ({!check_rescue_key_scheme} and the proof of
    possession of [rescue_key]), so it is not checked
    as the keyring of an [Init_account]; its serialization and hash are
    charged once. Returns the number of bytes allocated, which the payer
    burns. *)
val install_own_key :
  context ->
  Implicit_account_repr.t ->
  public_key ->
  rescue_key:public_key ->
  (context * Z.t) tzresult Lwt.t

(** [acknowledgment_statement ~chain_id account rescue_public_key] is the
    statement which the key of [account] signs to acknowledge its upgrade,
    exactly:

    ["Tezos: upgrade account <account> on chain <chain_id> to a stateful
    account with rescue key <rescue_public_key>. The rescue key cannot
    recover a lost key. It can be used to recover the funds of this account
    if the network deprecates an insecure signature scheme."]

    (on one line, words separated by single spaces) where [<account>] and
    [<chain_id>] are in Base58Check, and [<rescue_public_key>] is the
    rescue key in Base58Check ([SLpk...]). *)
val acknowledgment_statement :
  chain_id:Chain_id.t -> Implicit_account_repr.t -> public_key -> string

(** [acknowledgment_bytes ~chain_id account rescue_public_key] are the bytes
    signed to acknowledge: the Michelson [PACK] of the string
    {!acknowledgment_statement}, i.e. [0x05] followed by the binary encoding of
    the Micheline string. This is what a wallet signs with the generic
    sign-payload flow for Micheline expressions, and what [CHECK_SIGNATURE]
    checks on packed data: no watermark. *)
val acknowledgment_bytes :
  chain_id:Chain_id.t -> Implicit_account_repr.t -> public_key -> bytes

(** [check_acknowledgment ctxt ~chain_id source ~key ~rescue_public_key
    ~signature] checks that [signature] is a signature by [key] of
    {!acknowledgment_bytes}, charging the packing and the signature check as
    [PACK] and [CHECK_SIGNATURE]. Fails with [Invalid_acknowledgment_signature].
    *)
val check_acknowledgment :
  context ->
  chain_id:Chain_id.t ->
  Implicit_account_repr.t ->
  key:public_key ->
  rescue_public_key:public_key ->
  signature:Signature.t ->
  context tzresult
