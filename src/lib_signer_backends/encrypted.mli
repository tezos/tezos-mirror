(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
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

val scheme : string

val aggregate_scheme : string

module Make (C : sig
  val scheme : string

  val cctxt : Client_context.io_wallet
end) : Client_keys.SIGNER

val decrypt :
  #Client_context.io_wallet ->
  ?name:string ->
  Client_keys.sk_uri ->
  Tezos_crypto.Signature.secret_key tzresult Lwt.t

val decrypt_all : #Client_context.io_wallet -> unit tzresult Lwt.t

val decrypt_list :
  #Client_context.io_wallet -> string list -> unit tzresult Lwt.t

(** Encrypts a secret key using the given password *)
val encrypt :
  Tezos_crypto.Signature.secret_key ->
  bytes ->
  Client_keys.sk_uri tzresult Lwt.t

(** Prompts password twice to user for confirmation and returns
    the corresponding encrypted secret key *)
val prompt_twice_and_encrypt :
  #Client_context.io ->
  Tezos_crypto.Signature.secret_key ->
  Client_keys.sk_uri tzresult Lwt.t

(** [encrypt_bytes cctxt secret] prompts twice for a password and encrypts
    [secret] with it (PBKDF2 key derivation and a secret box, as for
    secret keys). *)
val encrypt_bytes : #Client_context.io -> bytes -> bytes tzresult Lwt.t

(** [decrypt_bytes cctxt ~name payload] decrypts [payload], encrypted by
    {!encrypt_bytes}, with a password of the password file or already
    entered, or else asked for (as for encrypted secret keys). *)
val decrypt_bytes :
  #Client_context.io_wallet -> name:string -> bytes -> bytes tzresult Lwt.t

val encrypt_sapling_key :
  #Client_context.io ->
  Tezos_sapling.Core.Wallet.Spending_key.t ->
  Client_keys.sapling_uri tzresult Lwt.t

val decrypt_sapling_key :
  #Client_context.io ->
  Client_keys.sapling_uri ->
  Tezos_sapling.Core.Wallet.Spending_key.t tzresult Lwt.t

module Internal_for_tests : sig
  (** The number of passwords known to the process (from password files and
      prompts). *)
  val known_passwords_count : unit -> int
end
