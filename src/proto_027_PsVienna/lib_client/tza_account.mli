(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** Client-side derivation of counterfactual (tza) accounts.

    A tza address commits to the account's authentication policy:

      [tza = Blake2b-20(keyring_code_hash ‖ initial_storage_bytes ‖ salt)]

    where [initial_storage_bytes] is the canonical binary encoding of
    the keyring storage in Optimized form. Everything here is pure:
    [keyring_code_hash] is a constant of the protocol library, so the
    address is computable before the account exists on-chain and
    without any node access. *)

open Protocol

(** The code hash of the keyring ([Authenticator_repr.keyring_code_hash]);
    the [authenticator_code_hash] every [Init_account] names. *)
val authenticator_code_hash : Script_expr_hash.t

(** [initial_storage_expr ~keys] is the keyring initial storage for
    the [(name, pk)] entries of [keys], in Optimized form (keys as raw
    public-key bytes): the storage the address commits to. *)
val initial_storage_expr :
  keys:(string * Signature.public_key) list -> Script_repr.expr

(** [initial_keyring_expr ~keys] is the [initial_keyring] of an
    [Init_account] for the [(name, pk, proof)] entries of [keys], [proof]
    being the proof of possession of [pk]: a value of the type of the
    argument of [%set_keys], in Optimized form (keys and proofs as raw
    bytes), the only form [Init_account] accepts on the wire. The address
    does not commit to it but to {!initial_storage_expr} of its names and
    keys. *)
val initial_keyring_expr :
  keys:(string * Signature.public_key * Signature.t) list -> Script_repr.expr

(** Canonical binary encoding of {!initial_storage_expr} — the exact
    bytes the address commits to. *)
val initial_storage_bytes : keys:(string * Signature.public_key) list -> bytes

(** [derive ~keys ~salt] is the counterfactual address committed by
    [(keys, salt)]. Fails if the protocol would reject
    the [Init_account] of this address (invalid keyring, e.g. duplicate key
    names or more than 10 keys, or salt longer than 32 bytes). *)
val derive :
  keys:(string * Signature.public_key) list ->
  salt:bytes ->
  Implicit_account_repr.t tzresult
