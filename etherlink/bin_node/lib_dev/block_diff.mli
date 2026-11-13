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
  | Receipt_tx_hash  (** The transaction hashes of the receipts differ. *)
  | Receipt_status  (** The statuses of the receipts differ. *)
  | Receipt_gas_used  (** The gas used of the receipts differ. *)
  | Receipt_cumulative_gas_used
      (** The cumulative gas used of the receipts differ. *)
  | Receipt_effective_gas_price
      (** The effective gas prices of the receipts differ. *)
  | Receipt_type  (** The transaction types of the receipts differ. *)
  | Receipt_from  (** The senders of the receipts differ. *)
  | Receipt_to  (** The recipients of the receipts differ. *)
  | Receipt_contract_address
      (** The created contract addresses of the receipts differ. *)
  | Receipt_logs  (** The logs of the receipts differ. *)
  | Receipt_missing_in_reference
      (** Only the candidate kernel produced a receipt at this position. *)
  | Receipt_missing_in_candidate
      (** Only the reference kernel produced a receipt at this position. *)
  | Receipts_unreadable  (** The receipts of an EVM block cannot be read. *)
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
  | Tezos_operations
      (** The encoded operations of the Tezos blocks differ, but neither their
          decoded operations nor their gas figures do. *)
  | Tezos_operations_undecodable
      (** The operations of a Tezos block, or their receipts, cannot be
          decoded. *)
  | Tezos_operation_missing_in_candidate
      (** Only the reference kernel produced an operation at this position. *)
  | Tezos_operation_missing_in_reference
      (** Only the candidate kernel produced an operation at this position. *)
  | Tezos_operation_hash  (** The hashes of the Tezos operations differ. *)
  | Tezos_operation_receipt  (** The receipts of the Tezos operations differ. *)
  | Tezos_milligas_top_level
      (** The milligas consumed by the top-level operations differ. *)
  | Tezos_milligas_crac_from_evm
      (** The milligas consumed by the cross-runtime calls from the EVM differ. *)
  | Tezos_nb_operations
      (** The numbers of manager operations of the Tezos blocks differ, without
          the cross-runtime calls from the EVM. *)
  | Tezos_block_hash
      (** The hashes of the Tezos blocks differ, and no other field explains
          it. *)

(** [kind_to_string kind] is the snake case name of [kind]. *)
val kind_to_string : kind -> string

(** The hash of a transaction: of an EVM transaction, or of an operation of the
    Michelson runtime of Tezos X. *)
type transaction_hash =
  | Evm_transaction of Ethereum_types.hash
  | Tezos_operation of Operation_hash.t

(** [transaction_hash_to_string hash] is [hash] in hexadecimal for an EVM
    transaction, and in base58 for a Tezos operation. *)
val transaction_hash_to_string : transaction_hash -> string

(** A transaction of a block: its position in the block, and its hash. *)
type transaction = {index : int; hash : transaction_hash}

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

(** [compare_all_receipts ~level reference candidate] are the differences
    between the receipts of the blocks of level [level]: the receipts are
    compared by position, field by field. If [reference] or [candidate] is an
    error, they are one [Receipts_unreadable] row that renders it. *)
val compare_all_receipts :
  level:Z.t ->
  Transaction_receipt.t list tzresult ->
  Transaction_receipt.t list tzresult ->
  row list

(** [compare_tezos_blocks ~compare_state_root ~level reference candidate] are
    the differences between the Tezos blocks of the Michelson runtime of
    Tezos X, produced alongside the EVM block of level [level] (if any). When
    only one kernel produced a block, they are one row that says which one.
    When their hashes differ, they are the fields their hash is computed from,
    as for {!compare_blocks}. Their operations are decoded as the node does, to
    report one row per operation whose hash or receipt differs, and the gas
    figures. *)
val compare_tezos_blocks :
  compare_state_root:bool ->
  level:Z.t ->
  L2_types.Tezos_block.t option ->
  L2_types.Tezos_block.t option ->
  row list

(** [diverged_transactions rows] is the number of distinct transactions that
    [rows] are about. *)
val diverged_transactions : row list -> int
