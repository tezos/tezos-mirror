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
  | Block_state_root  (** The state roots of the EVM blocks differ. *)
  | Block_parent_hash  (** The parent hashes of the EVM blocks differ. *)
  | Block_transactions_root
      (** The transactions roots of the EVM blocks differ. *)
  | Block_receipts_root  (** The receipts roots of the EVM blocks differ. *)
  | Block_logs_bloom  (** The logs blooms of the EVM blocks differ. *)
  | Block_miner  (** The miners of the EVM blocks differ. *)
  | Block_gas_limit  (** The gas limits of the EVM blocks differ. *)
  | Block_gas_used  (** The gas used by the EVM blocks differ. *)
  | Block_timestamp  (** The timestamps of the EVM blocks differ. *)
  | Block_extra_data  (** The extra data of the EVM blocks differ. *)
  | Block_base_fee_per_gas
      (** The base fees per gas of the EVM blocks differ. *)
  | Block_hash
      (** The hashes of the EVM blocks differ, and no other field explains
          it. *)
  | Tezos_block_missing_in_candidate
      (** Only the reference kernel produced a Tezos block. *)
  | Tezos_block_missing_in_reference
      (** Only the candidate kernel produced a Tezos block. *)
  | Tezos_state_root  (** The state roots of the Tezos blocks differ. *)
  | Tezos_level  (** The levels of the Tezos blocks differ. *)
  | Tezos_parent_hash  (** The parent hashes of the Tezos blocks differ. *)
  | Tezos_timestamp  (** The timestamps of the Tezos blocks differ. *)
  | Tezos_protocol  (** The protocols of the Tezos blocks differ. *)
  | Tezos_next_protocol  (** The next protocols of the Tezos blocks differ. *)
  | Tezos_operations  (** The operations of the Tezos blocks differ. *)
  | Tezos_block_hash
      (** The hashes of the Tezos blocks differ, and no other field explains
          it. *)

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

(** [compare_blocks ~compare_state_root ~level reference candidate] are the
    differences between the headers of the two blocks of level [level]: the
    fields their hash is computed from, and their base fee per gas.

    The [state_root] is only compared if [compare_state_root] is [true]: its
    formula is defined by the kernel, so two kernel versions may disagree on it
    even though they execute identically. The block hash itself is only
    reported when no other field, not even an ignored state root, explains its
    difference. *)
val compare_blocks :
  compare_state_root:bool ->
  level:Z.t ->
  'a Ethereum_types.block ->
  'a Ethereum_types.block ->
  row list

(** [compare_tezos_blocks ~compare_state_root ~level reference candidate] are
    the differences between the Tezos blocks of the Michelson runtime of
    Tezos X, produced alongside the EVM block of level [level] (if any). When
    only one kernel produced a block, they are one row that says which one.
    When their hashes differ, they are the fields their hash is computed from,
    as for {!compare_blocks}, their operations being compared as a whole. *)
val compare_tezos_blocks :
  compare_state_root:bool ->
  level:Z.t ->
  L2_types.Tezos_block.t option ->
  L2_types.Tezos_block.t option ->
  row list
