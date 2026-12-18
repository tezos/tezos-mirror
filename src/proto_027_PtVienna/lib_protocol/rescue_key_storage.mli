(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Rescue keys of stateful accounts: the key named [rescue_key] of their
    keyring, a SLH-DSA-SHA2-128s key which never signs. *)

(** [find ctxt account] is the rescue key of [account], or [None] if it
    is not a stateful account. The read is not charged: for RPCs only. *)
val find :
  Raw_context.t ->
  Implicit_account_repr.t ->
  Signature.Public_key.t option tzresult Lwt.t
