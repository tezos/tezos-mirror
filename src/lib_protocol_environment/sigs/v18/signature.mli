(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2022 Nomadic Labs. <contact@nomadic-labs.com>               *)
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

type public_key_hash =
  | Ed25519 of Ed25519.Public_key_hash.t
  | Secp256k1 of Secp256k1.Public_key_hash.t
  | P256 of P256.Public_key_hash.t
  | Bls of Bls.Public_key_hash.t
  | Mldsa44 of Mldsa44.Public_key_hash.t
  | Slhdsa of Slhdsa.Public_key_hash.t
  | Bls48 of Bls48.Public_key_hash.t

type public_key =
  | Ed25519 of Ed25519.Public_key.t
  | Secp256k1 of Secp256k1.Public_key.t
  | P256 of P256.Public_key.t
  | Bls of Bls.Public_key.t
  | Mldsa44 of Mldsa44.Public_key.t
  | Slhdsa of Slhdsa.Public_key.t
  | Bls48 of Bls48.Public_key.t

type watermark =
  | Block_header of Chain_id.t
  | Endorsement of Chain_id.t
  | Generic_operation
  | Custom of bytes

type signature =
  | Ed25519 of Ed25519.t
  | Secp256k1 of Secp256k1.t
  | P256 of P256.t
  | Bls of Bls.t
  | Mldsa44 of Mldsa44.t
  | Slhdsa of Slhdsa.t
  | Bls48 of Bls48.t
  | Unknown of Bytes.t

type prefix =
  | Bls_prefix of Bytes.t
  | Mldsa44_prefix of Bytes.t
  | Slhdsa_prefix of Bytes.t
  | Bls48_prefix of Bytes.t

include
  S.SPLIT_SIGNATURE
    with type Public_key_hash.t = public_key_hash
     and type Public_key.t = public_key
     and type watermark := watermark
     and type prefix := prefix
     and type t = signature

val size : t -> int

(** [pop_verify pk ?msg proof] checks that [proof] is a BLS proof of
    possession of the secret key of [pk] over [msg], or over [pk] itself
    when [msg] is not given. *)
val pop_verify : Bls.Public_key.t -> ?msg:Bytes.t -> Bytes.t -> bool

(** [pop_verify_bls48 pk ?msg proof] checks that [proof] is a proof of
    possession of the secret key of the BLS48-581 public key [pk] over the
    raw bytes [msg], or over [pk] itself when [msg] is not given. *)
val pop_verify_bls48 : Bls48.Public_key.t -> ?msg:Bytes.t -> Bytes.t -> bool
