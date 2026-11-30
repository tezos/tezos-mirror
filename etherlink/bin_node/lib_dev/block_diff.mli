(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Differences between what two kernels produced when applying the same
    blueprint: a reference kernel, and a candidate kernel compared with it. The
    shadow mode of the observer (see {!Shadow_kernel}) compares the shadow
    kernel (candidate) with the kernel of the node (reference). These functions
    are pure. *)

(** What differs between the reference and candidate kernels. *)
type kind =
  | Candidate_failure
      (** The candidate kernel produced no block, or not an EVM block. *)
  | Block_hash  (** The hashes of the EVM blocks differ. *)
  | Tezos_block_missing_in_candidate
      (** Only the reference kernel produced a Tezos block. *)
  | Tezos_block_missing_in_reference
      (** Only the candidate kernel produced a Tezos block. *)
  | Tezos_block_hash  (** The hashes of the Tezos blocks differ. *)

(** [kind_to_string kind] is the snake case name of [kind]. *)
val kind_to_string : kind -> string

(** A transaction of a block: its position in the block, and its hash. *)
type transaction = {index : int; hash : Ethereum_types.hash}

(** A difference of kind [kind] at level [level]: [reference] and [candidate]
    render what the reference and candidate kernels produced, and are empty for
    the kernel which produced nothing. [transaction] is the transaction of the
    block the row is about, or [None] for a difference of the block itself. *)
type row = {
  level : Z.t;
  transaction : transaction option;
  kind : kind;
  reference : string;
  candidate : string;
}

(** [compare_blocks ~level reference candidate] is the difference between the
    blocks of level [level], if their hashes differ. *)
val compare_blocks :
  level:Z.t -> 'a Ethereum_types.block -> 'a Ethereum_types.block -> row list

(** [compare_tezos_blocks ~level reference candidate] is the difference between
    the Tezos blocks of the Michelson runtime of Tezos X, produced alongside the
    EVM block of level [level] (if any): one of them is missing, or their
    hashes differ. *)
val compare_tezos_blocks :
  level:Z.t ->
  L2_types.Tezos_block.t option ->
  L2_types.Tezos_block.t option ->
  row list
