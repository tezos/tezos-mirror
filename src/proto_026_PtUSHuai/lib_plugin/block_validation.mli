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

(** Error for a refutation Proof move or an outbox execution whose PVM proof
    is an ill-formed Merkle proof (see
    [Merkle_proof_encoding.V2.Tree2.well_formed_tree_proof]). *)
type Environment.Error_monad.error +=
  | Sc_rollup_ill_formed_pvm_proof of {
      rollup : Protocol.Alpha_context.Sc_rollup.t;
    }

(** Error for a refutation [Proof] move on a game the same operation opens or
    reopens. The start-of-block context does not describe that game, so the
    plugin cannot replay the proof for its blinded-read check, and rejects it. *)
type Environment.Error_monad.error +=
  | Sc_rollup_proof_on_game_started_in_same_operation of {
      rollup : Protocol.Alpha_context.Sc_rollup.t;
      stakers : Protocol.Alpha_context.Sc_rollup.Game.Index.t;
    }

(** Error for a refutation [Proof] move on a game absent from the
    start-of-block context, e.g. opened by an earlier operation of the block.
    The plugin has no snapshot to replay the proof on, and rejects it. *)
type Environment.Error_monad.error +=
  | Sc_rollup_refute_move_on_absent_game of {
      rollup : Protocol.Alpha_context.Sc_rollup.t;
      stakers : Protocol.Alpha_context.Sc_rollup.Game.Index.t;
    }

(** [find_ill_formed_pvm_proof_any_kind op] returns the error of the first PVM
    proof of [op] (refutation Proof move or outbox execution) that is an
    ill-formed tree proof and no RISC-V proof. It reads nothing but [op]. *)
val find_ill_formed_pvm_proof_any_kind :
  Protocol.Alpha_context.packed_operation ->
  Environment.Error_monad.error option

(** [find_ill_formed_pvm_proof ctxt op] returns the error of the first PVM
    proof of [op] that is an ill-formed tree proof, for a rollup of [ctxt]
    whose PVM uses tree proofs. *)
val find_ill_formed_pvm_proof :
  Protocol.Alpha_context.context ->
  Protocol.Alpha_context.packed_operation ->
  Environment.Error_monad.error option Lwt.t
