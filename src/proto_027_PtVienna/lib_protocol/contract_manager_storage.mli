(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2021 Nomadic Labs, <contact@nomadic-labs.com>               *)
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

type error +=
  | (* `Branch *) Unrevealed_manager_key of Contract_repr.t
  | (* `Permanent *)
      Inconsistent_hash of {
      public_key : Signature.Public_key.t;
      expected_hash : Implicit_account_repr.t;
      provided_hash : Implicit_account_repr.t;
    }
  | (* `Branch *) Previously_revealed_key of Contract_repr.t
  | (* `Branch *) Missing_manager_contract of Contract_repr.t
  | (* `Permanent *) Duplicate_key_name of {key_name : string}
  | (* `Permanent *) Missing_default_key
  | (* `Permanent *) Missing_rescue_key
  | (* `Permanent *) Invalid_rescue_key_scheme
  | (* `Permanent *) Invalid_keyring_storage

(** [init ctxt contract manager] associates [manager] to [contract]. This
    function is undefined if [contract] has already a manager associated to it.
*)
val init :
  Raw_context.t ->
  Contract_repr.t ->
  Manager_repr.manager_key ->
  Raw_context.t tzresult Lwt.t

val is_manager_key_revealed :
  Raw_context.t -> Implicit_account_repr.t -> bool tzresult Lwt.t

(** [check_publick_key pk pkh] asserts that the provided [pk] is
   consistent with the expected public key hash [pkh], otherwise
   fails with an [Inconsistent_hash] error. *)
val check_public_key :
  Signature.Public_key.t -> Implicit_account_repr.t -> unit tzresult

(** [reveal_manager_key ?check_consistency ctxt manager pk] reveals
   the public key [pk] for a given unrevealed [manager]. If the
   optional [?check_consistency] flag is set (and it is set by
   default), it will re-check the same consistency checks than
   [check_public_key] above, otherwise it will assume [manager] is
   indeed the hash of [pk]. It is expected to fail with
   [Previously_revealed_key contract] if [manager] was already
   revealed, and with [Inconsistent_hash] if the (unrevealed) [manager]
   doesn't match the expected hash of the implicit contract associated
   to [pk]. *)
val reveal_manager_key :
  ?check_consistency:bool ->
  Raw_context.t ->
  Implicit_account_repr.t ->
  Signature.Public_key.t ->
  Raw_context.t tzresult Lwt.t

(** [check_keyring_names storage] fails with [Duplicate_key_name] when
    two entries of the keyring [storage] have the same name (the
    [%authenticate_manager] view and the protocol would otherwise resolve
    that name to different keys), with [Missing_default_key] when no
    entry is named [default] (the manager key of the account), with
    [Missing_rescue_key] when no entry is named [rescue_key], and with
    [Invalid_rescue_key_scheme] when the key named [rescue_key] is not a
    SLH-DSA-SHA2-128s key. *)
val check_keyring_names : Script_repr.expr -> unit tzresult

(** Same checks as {!check_keyring_names} on already decoded keys. *)
val check_decoded_keyring :
  (string * Signature.Public_key.t) list -> unit tzresult

(** [keyring_keys storage] are the [(name, key)] entries of the keyring
    storage [storage] (keys in Readable or Optimized form); fails with
    [Invalid_keyring_storage] if an entry does not decode. *)
val keyring_keys :
  Script_repr.expr -> (string * Signature.Public_key.t) list tzresult

(** [read_keyring ctxt pkh] reads the keyring of the stateful account
    [pkh]: [None] if [pkh] has none, otherwise its keys, by name, and its
    size in bytes. The read is charged to [ctxt]. *)
val read_keyring :
  Raw_context.t ->
  Implicit_account_repr.t ->
  (Raw_context.t * ((string * Signature.Public_key.t) list * int) option)
  tzresult
  Lwt.t

(** [get_manager_key ?error ctxt pkh] returns the revealed manager key of the
    contract represented by [pkh]. When [error] is not provided this function
    fails with "get_manager_key" error if [pkh] does not have a manager, and
    with [Unrevealed_manager_key] error if the manager has not revealed its key.
    When [error] is provided, the function fails with the provided [error] in
    both cases. *)
val get_manager_key :
  ?error:error ->
  Raw_context.t ->
  Implicit_account_repr.t ->
  Signature.Public_key.t tzresult Lwt.t

(** Same as {!get_manager_key}, but returns the context charged with the gas
    of the read of the keyring of a stateful account ({!get_manager_key}
    only checks that the gas suffices). For code running under the gas limit
    of an operation. *)
val get_manager_key_carbonated :
  ?error:error ->
  Raw_context.t ->
  Implicit_account_repr.t ->
  (Raw_context.t * Signature.Public_key.t) tzresult Lwt.t

(** Same as {!get_manager_key_carbonated}, but also returns, for a stateful
    account, the [(name, key)] entries of its keyring, in their order
    ([None] for an account which is not stateful). *)
val get_manager_keys_carbonated :
  ?error:error ->
  Raw_context.t ->
  Implicit_account_repr.t ->
  (Raw_context.t
  * Signature.Public_key.t
  * (string * Signature.Public_key.t) list option)
  tzresult
  Lwt.t

val remove_existing :
  Raw_context.t -> Contract_repr.t -> Raw_context.t tzresult Lwt.t
