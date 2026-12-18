(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Kind of native contracts supported. *)
type t =
  | CLST  (** CLST is the canonical liquid staking token contract. *)
  | Keyring
      (** The keyring authenticator of stateful accounts: a list of named
          keys, stored at the address of the account. *)
  | Upgrader
      (** The upgrader: called by an implicit account, it upgrades it to a
          stateful account (see {!Upgrader}). It has no storage ([Unit])
          and holds no tez. *)

(** Representation of native contracts in the Cache or as a result of fetching
    in the storage. This is equivalent to `Script.t` for native contracts, that
    represents both the contract code and its storage. *)
type with_storage = {kind : t; storage : Script_repr.lazy_expr}

module CLST_contract : sig
  val initial_storage : Script_repr.lazy_expr

  val with_initial_storage : with_storage
end

module Upgrader_contract : sig
  (** The address of the upgrader,
      [KT1UpgradeToStatefuLAccountNow2YZN5k]: a fixed address chosen for
      readability (as the burn address [tz1burnburn...]), the same on
      every chain. No contract can be originated at it: that would need a
      preimage of the hash. *)
  val contract_hash : Contract_hash.t

  val with_initial_storage : with_storage
end

val encoding : t Data_encoding.t

val with_storage_encoding : with_storage Data_encoding.t

(** [to_string kind] is the name of [kind] in RPC paths. *)
val to_string : t -> string

(** [of_string name] is the kind named [name] in RPC paths, or an error
    if [name] names no kind. *)
val of_string : string -> (t, string) result

val rpc_arg : t RPC_arg.arg

val equal : t -> t -> bool
