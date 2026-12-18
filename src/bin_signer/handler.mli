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

(** Storage for keys that have been authorized for baking. *)
module Authorized_key :
  Client_aliases.Alias with type t := Tezos_crypto.Signature.public_key

(** [public_key cctxt pkh] returns the public key whose hash is [pkh]
    iff it is present if [cctxt]. *)
val public_key :
  #Client_context.wallet ->
  Tezos_crypto.Signature.public_key_hash ->
  Tezos_crypto.Signature.public_key tzresult Lwt.t

(** [sign cctxt req ?magic_bytes ~check_high_watermark ~require_auth]
    signs [req] and returns a signature. *)
val sign :
  ?signing_version:Signature.version ->
  ?magic_bytes:int list ->
  check_high_watermark:bool ->
  require_auth:bool ->
  #Client_context.wallet ->
  Signer_messages.Sign.Request.t ->
  Tezos_crypto.Signature.t tzresult Lwt.t

(** [deterministic_nonce cctxt req ~require_auth] generates
    deterministically a nonce from [req.data]. *)
val deterministic_nonce :
  #Client_context.wallet ->
  Signer_messages.Deterministic_nonce.Request.t ->
  require_auth:bool ->
  Bytes.t tzresult Lwt.t

(** [deterministic_nonce_hash cctxt req ~require_auth] generates
    deterministically a nonce from [req.data] and returns the hash of
    this nonce. *)
val deterministic_nonce_hash :
  #Client_context.wallet ->
  Signer_messages.Deterministic_nonce_hash.Request.t ->
  require_auth:bool ->
  Bytes.t tzresult Lwt.t

(** [supports_deterministic_nonces cctxt pkh] determines whether the signer
    provides the deterministic nonce functionality. *)
val supports_deterministic_nonces :
  #Client_context.wallet ->
  Tezos_crypto.Signature.public_key_hash ->
  bool tzresult Lwt.t

(** [known_keys cctxt] returns the list of public key hashes known to the
    signer. *)
val known_keys :
  #Client_context.wallet ->
  Tezos_crypto.Signature.public_key_hash list tzresult Lwt.t

(** [bls_prove_possession cctxt ?override_pk ~require_auth pkh signature]
    returns a BLS proof of possession for the key [pkh], over [override_pk]
    when provided instead of over the key's own public key.

    When [require_auth] is set, [signature] must be a signature by one of the
    authorized keys over
    {!Signer_messages.Bls_prove_possession.Request.to_sign}, which binds both
    [pkh] and [override_pk]. Without that check the signer would produce, for
    unauthenticated callers, a proof of possession over a caller-chosen public
    key. *)
val bls_prove_possession :
  #Client_context.wallet ->
  ?override_pk:Tezos_crypto.Signature.Bls.Public_key.t ->
  require_auth:bool ->
  Signature.public_key_hash ->
  Tezos_crypto.Signature.t option ->
  Tezos_crypto.Signature.Bls.t tzresult Lwt.t

(** [bls48_prove_possession cctxt ~require_auth pkh signature] returns the
    proof of possession of the BLS48-581 ([tz7]) key [pkh], over its public
    key. When [require_auth] is set, [signature] must be a signature by one
    of the authorized keys over
    {!Signer_messages.Bls48_prove_possession.Request.to_sign}. *)
val bls48_prove_possession :
  #Client_context.wallet ->
  require_auth:bool ->
  Signature.public_key_hash ->
  Tezos_crypto.Signature.t option ->
  Tezos_crypto.Signature.Bls48.t tzresult Lwt.t

(** Prove possession over a typed subject after authenticating the request. *)
val key_proof :
  #Client_context.wallet ->
  require_auth:bool ->
  Signer_messages.Key_proof.Request.t ->
  Tezos_crypto.Signature.t tzresult Lwt.t
