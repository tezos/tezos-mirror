(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2026 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Fast shell-side state threaded through block validation. *)
type block_validation_state

val init_block_validation_state :
  Protocol.validation_state -> block_validation_state

val check_block_operation :
  block_validation_state ->
  Protocol.Alpha_context.packed_operation ->
  block_validation_state tzresult Lwt.t

(** Raised when an external staker's [`stake`] amount is too small to mint any
    staking pseudotoken at the delegate's current conversion rate (the
    down-rounded credit would be zero), which would transfer the tez into the
    delegate's frozen deposits with no pseudotoken minted in exchange. Exposed
    so that the operation-simulation RPC can reject such operations with the
    same error as block validation. *)
type Environment.Error_monad.error +=
  | Stake_amount_too_small of Protocol.Alpha_context.Tez.t

(** [stake_mints_no_pseudotoken ctxt ~staker ~amount] returns [true] when a
    [`stake`] of [amount] by [staker] would mint no staking pseudotoken given
    the current [ctxt] (external staker whose amount rounds down to zero
    pseudotokens). Returns [false] for cases that either mint a pseudotoken or
    are rejected by the protocol on their own (self-stake, no delegate,
    non-positive amount, uninitialized or fully-slashed pool). *)
val stake_mints_no_pseudotoken :
  Protocol.Alpha_context.t ->
  staker:Protocol.Alpha_context.public_key_hash ->
  amount:Protocol.Alpha_context.Tez.t ->
  bool Environment.Error_monad.tzresult Lwt.t

(** Errors for a refutation Proof move whose inbox proof comes without the
    index proof of its head cell in the same batch, shows indices that index
    proof contradicts, or holds cells this node cannot read back. *)
type Environment.Error_monad.error +=
  | Sc_rollup_inbox_proof_missing_index_proof of {
      head :
        Protocol.Alpha_context.Sc_rollup.Inbox_merkelized_payload_hashes.Hash.t;
    }
  | Sc_rollup_inbox_proof_relabelled_indices of {
      head :
        Protocol.Alpha_context.Sc_rollup.Inbox_merkelized_payload_hashes.Hash.t;
    }
  | Sc_rollup_inbox_proof_unreadable_cells of {
      head :
        Protocol.Alpha_context.Sc_rollup.Inbox_merkelized_payload_hashes.Hash.t;
    }

(** [find_relabelled_inbox_proof op] returns the error of the first refutation
    Proof move of [op] whose inbox proof its own batch does not back, or backs
    with indices the skip list contradicts. *)
val find_relabelled_inbox_proof :
  Protocol.Alpha_context.packed_operation ->
  Environment.Error_monad.error Environment.Error_monad.trace option
