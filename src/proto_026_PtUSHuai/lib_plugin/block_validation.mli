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
