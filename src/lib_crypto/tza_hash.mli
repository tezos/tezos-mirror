(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** Identifier of a counterfactual ([tza]) implicit account.

    A 20-byte Blake2b digest — the same digest length as the tz1..tz7
    public key hashes — over the account's authentication-policy
    commitment
    [(authenticator_code_hash ‖ initial_storage_bytes ‖ salt)], with
    b58check prefix [tza(36)]. Unlike tz1..tz7, the preimage is an
    authenticator configuration rather than a single public key, so the
    address is computable off-chain before the account exists on-chain. *)

include S.HASH
