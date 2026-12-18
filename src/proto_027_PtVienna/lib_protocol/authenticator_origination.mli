(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** The keyrings of stateful accounts, stored at their addresses in
    [Storage.Authenticator]. *)

(** [update_storage ctxt source storage] replaces the storage of the
    authenticator of [source] and records its hash (see
    {!Storage.Authenticator.Hash}). It replaces the storage of the
    authenticator of [source], and returns the new used space and the
    space to pay: its growth beyond the space already paid. The reads of
    the paid and used space are charged (the storage and its hash are
    charged as its serialization and a Blake2b hash). *)
val update_storage :
  Raw_context.t ->
  Implicit_account_repr.t ->
  Script_repr.lazy_expr ->
  (Raw_context.t * Z.t * Z.t) tzresult Lwt.t

(** [install_at_implicit ctxt source ~initial_storage] makes [source] a
    stateful account, for an [Init_account] or the upgrader (see
    {!Upgrader.install_keyring}): its authenticator is the
    native keyring, with the storage [initial_storage], whose hash is recorded (see
    {!Storage.Authenticator.Hash}). [source] is a new tza account, or an
    implicit account upgraded in place, whose manager key is then removed:
    its keyring supersedes it. Returns the number of bytes written, which
    the caller burns from the account. *)
val install_at_implicit :
  Raw_context.t ->
  Implicit_account_repr.t ->
  initial_storage:Script_repr.lazy_expr ->
  (Raw_context.t * Z.t) tzresult Lwt.t

(** The gas charged to read the hash of the authenticator of an account,
    [hash] (see {!Storage.Authenticator.Hash}): with
    {!Storage_costs.read_access}. *)
val hash_read_cost : Authenticator_repr.Hash.t option -> Gas_limit_repr.cost

(** [is_installed ctxt source] returns [true] iff [source] has an
    authenticator entry at the implicit-address namespace. Gas-free
    [mem] check on [Storage.Authenticator.Hash]. *)
val is_installed :
  Raw_context.t -> Implicit_account_repr.t -> bool tzresult Lwt.t

(** Same as {!is_installed}, charged as a storage read: for callers which may
    repeat it at will, such as the [VIEW] instruction. *)
val is_installed_carbonated :
  Raw_context.t ->
  Implicit_account_repr.t ->
  (Raw_context.t * bool) tzresult Lwt.t
