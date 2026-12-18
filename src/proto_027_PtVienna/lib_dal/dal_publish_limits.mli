(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Fee and gas limit of the [Dal_publish_commitment] operations injected
    by the DAL node. *)

open Protocol
open Alpha_context

(** Fee of the operation of an account which is not stateful (plain
    signature): unchanged, it covers all the schemes of implicit
    accounts. *)
val plain_fee : Tez.t

(** Gas limit of the operation of an account which is not stateful. *)
val plain_gas_limit : Gas.Arith.integral

(** [stateful ~public_key ~authenticator_hash ~unsigned_size] is the fee
    and gas limit of the operation of a stateful account signed (as its
    [default] key) by [public_key], whose unsigned bytes are
    [unsigned_size] bytes long: the plain limits, plus the gas of the
    signature check of the scheme of [public_key] and of the read of the
    keyring, and the fee of that gas and of the bytes of the named-key
    signature, at the default minimal fees of the mempool. *)
val stateful :
  public_key:Signature.public_key ->
  authenticator_hash:Authenticator_repr.Hash.t ->
  unsigned_size:int ->
  Tez.t * Gas.Arith.integral
