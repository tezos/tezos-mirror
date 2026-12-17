(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** An optional BLS public key, given in Base58. *)
val public_key_arg :
  doc:string ->
  ?short:char ->
  long:string ->
  placeholder:string ->
  ?env:string ->
  unit ->
  ( Signature.Bls.Public_key.t option,
    Protocol_client_context.full )
  Tezos_clic.arg

val commands : unit -> Protocol_client_context.full Tezos_clic.command list
