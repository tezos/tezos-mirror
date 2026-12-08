(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2024 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2024 Functori <contact@functori.com>                        *)
(*                                                                           *)
(*****************************************************************************)

(** The EVM node’s store is built around and SQLite database. *)
include module type of Sqlite

(** [init ?max_conn_reuse_count ~data_dir ~perm ()] returns a handler to the EVM
    node store located under [data_dir]. If no store is located in [data_dir],
    an empty store is created. Also returns if the store was created ([true]) or
    was already existing ([false]).

    If [perm] is [Read_only], then SQL requests requiring write access will
    fail. With [Read_write], they will succeed as expected. *)
val init :
  ?max_conn_reuse_count:int ->
  ?sqlite_compression:Configuration.sqlite_compression_config ->
  chain_family:_ L2_types.chain_family ->
  data_dir:string ->
  perm:perm ->
  unit ->
  t tzresult Lwt.t

(** [compress_store ~sqlite_compression ~chain_family ~data_dir ()]
    opens the store located under [data_dir] in read-write mode, runs
    the zstd compression migration on legacy uncompressed rows, then
    closes the store. The node must not be running. *)
val compress_store :
  sqlite_compression:Configuration.sqlite_compression_config ->
  chain_family:_ L2_types.chain_family ->
  data_dir:string ->
  unit ->
  unit tzresult Lwt.t

(** name of the sqlite file *)
val sqlite_file_name : string

module Blueprints : sig
  val store : conn -> Blueprint_types.t -> unit tzresult Lwt.t

  val find :
    conn -> Ethereum_types.quantity -> Blueprint_types.t option tzresult Lwt.t

  val find_with_events_legacy :
    conn ->
    Ethereum_types.quantity ->
    Blueprint_types.Legacy.with_events option tzresult Lwt.t

  val find_with_events :
    conn ->
    Ethereum_types.quantity ->
    Blueprint_types.with_events option tzresult Lwt.t

  val get_with_events :
    conn ->
    Ethereum_types.quantity ->
    Blueprint_types.with_events tzresult Lwt.t

  val find_range :
    conn ->
    from:Ethereum_types.quantity ->
    to_:Ethereum_types.quantity ->
    (Ethereum_types.quantity * Blueprint_types.payload) list tzresult Lwt.t

  (** [find_range_with_events conn ~from ~to_] returns the consecutive
      blueprints with their events starting at [from] and up to [to_]
      (included). It stops at the first missing level, and returns the empty
      list if [from] is missing. It runs four queries whatever the size of
      the range, and is equivalent to calling {!find_with_events} on each
      level. *)
  val find_range_with_events :
    conn ->
    from:Ethereum_types.quantity ->
    to_:Ethereum_types.quantity ->
    Blueprint_types.with_events list tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t
end

module Context_hashes : sig
  val store :
    conn -> Ethereum_types.quantity -> Pvm.Context.hash -> unit tzresult Lwt.t

  val find :
    conn -> Ethereum_types.quantity -> Pvm.Context.hash option tzresult Lwt.t

  val find_latest :
    conn -> (Ethereum_types.quantity * Pvm.Context.hash) option tzresult Lwt.t

  val get_latest :
    conn -> (Ethereum_types.quantity * Pvm.Context.hash) tzresult Lwt.t

  val find_earliest :
    conn -> (Ethereum_types.quantity * Pvm.Context.hash) option tzresult Lwt.t

  val get_earliest :
    conn -> (Ethereum_types.quantity * Pvm.Context.hash) tzresult Lwt.t

  val find_finalized :
    conn -> (Ethereum_types.quantity * Pvm.Context.hash) option tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t
end

type pending_kernel_upgrade = {
  kernel_upgrade : Evm_events.Upgrade.t;
  injected_before : Ethereum_types.quantity;
}

type pending_sequencer_upgrade = {
  sequencer_upgrade : Evm_events.Sequencer_upgrade.t;
  injected_before : Ethereum_types.quantity;
}

module Kernel_upgrades : sig
  val store :
    conn ->
    Ethereum_types.quantity ->
    Evm_events.Upgrade.t ->
    unit tzresult Lwt.t

  val activation_levels : conn -> Ethereum_types.quantity list tzresult Lwt.t

  val find_latest_pending : conn -> pending_kernel_upgrade option tzresult Lwt.t

  val record_apply : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  (** [find_latest_injecter_after n] returns the latest upgrade injected after
   the blueprint [n] was applied. *)
  val find_latest_injected_after :
    conn ->
    Ethereum_types.quantity ->
    Evm_events.Upgrade.t option tzresult Lwt.t
end

module Sequencer_upgrades : sig
  val store :
    conn ->
    Ethereum_types.quantity ->
    Evm_events.Sequencer_upgrade.t ->
    unit tzresult Lwt.t

  val activation_levels : conn -> Ethereum_types.quantity list tzresult Lwt.t

  val find_latest_pending :
    conn -> pending_sequencer_upgrade option tzresult Lwt.t

  val record_apply : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  (** [find_latest_injecter_after n] returns the latest sequencer
      upgrade injected after the blueprint [n] was applied. *)
  val find_latest_injected_after :
    conn ->
    Ethereum_types.quantity ->
    Evm_events.Sequencer_upgrade.t option tzresult Lwt.t
end

module Delayed_transactions : sig
  val store :
    conn ->
    Ethereum_types.quantity ->
    Evm_events.Delayed_transaction.t ->
    unit tzresult Lwt.t

  val at_level :
    conn ->
    Ethereum_types.quantity ->
    Evm_events.Delayed_transaction.t list tzresult Lwt.t

  val at_hash :
    conn ->
    Ethereum_types.hash ->
    Evm_events.Delayed_transaction.t option tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t
end

module Blocks : sig
  val store :
    ?tez_block:L2_types.Tezos_block.t ->
    conn ->
    Ethereum_types.legacy_transaction_object Ethereum_types.block ->
    unit tzresult Lwt.t

  val tez_store : conn -> L2_types.Tezos_block.t -> unit tzresult Lwt.t

  (** [find_with_level ~full_transaction_object conn level] returns the block
      if it's present in the storage. If [full_transaction_object] is set to true,
      it will also retrieve the transactions objects part of the block. *)
  val find_with_level :
    full_transaction_object:bool ->
    conn ->
    Ethereum_types.quantity ->
    Transaction_object.t Ethereum_types.block option tzresult Lwt.t

  (* See {!find_with_level}. Fails if the block is absent from the store
     instead of returning [None]. *)
  val get_with_level :
    full_transaction_object:bool ->
    conn ->
    Ethereum_types.quantity ->
    Transaction_object.t Ethereum_types.block tzresult Lwt.t

  (** [tez_find_with_level conn level] returns the block of level [level]
      if it's present in the storage. *)
  val tez_find_with_level :
    conn ->
    Ethereum_types.quantity ->
    L2_types.Tezos_block.t option tzresult Lwt.t

  (** Same as {!find_with_level} but finds with the block hash instead of block
      number. *)
  val find_with_hash :
    full_transaction_object:bool ->
    conn ->
    Ethereum_types.block_hash ->
    Transaction_object.t Ethereum_types.block option tzresult Lwt.t

  val find_hash_of_number :
    conn ->
    Ethereum_types.quantity ->
    Ethereum_types.block_hash option tzresult Lwt.t

  val find_tez_hash_of_number :
    conn ->
    Ethereum_types.quantity ->
    Ethereum_types.block_hash option tzresult Lwt.t

  val find_number_of_hash :
    conn ->
    Ethereum_types.block_hash ->
    Ethereum_types.quantity option tzresult Lwt.t

  val find_number_of_tez_hash :
    conn ->
    Ethereum_types.block_hash ->
    Ethereum_types.quantity option tzresult Lwt.t

  (** [find_hashes_of_number conn level] returns, for the block stored at
      [level], a pair [(hash, tez_hash)] where [hash] is the EVM block hash
      and [tez_hash] is the hash of the associated Tezos block produced by
      the TezosX runtime. [tez_hash] is [None] when no Tezos block is
      associated with [level] — in particular, for levels before the
      Michelson runtime sunrise level. Returns [None] if no block is
      stored at [level]. *)
  val find_hashes_of_number :
    conn -> Ethereum_types.quantity -> Meta_block.hashes option tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  (** [tezosx_find_tez_block_with_level conn level] returns the Tezos block
      produced by the TezosX runtime at the given level, if present. *)
  val tezosx_find_tez_block_with_level :
    conn ->
    Ethereum_types.quantity ->
    L2_types.Tezos_block.t option tzresult Lwt.t
end

module Block_storage_mode : sig
  (** [legacy conn] returns [true] if the EVM node storage uses the legacy
      block storage (i.e., Irmin). *)
  val legacy : conn -> bool tzresult Lwt.t

  (** [force_legacy conn] forces the node to use the legacy block storage. It
      is a requirement for the [init from rollup node] command, and should not
      be used in other context. *)
  val force_legacy : conn -> unit tzresult Lwt.t
end

val context_hash_of_block_hash :
  conn -> Ethereum_types.block_hash -> Pvm.Context.hash option tzresult Lwt.t

module Transactions : sig
  (** [store ~compact_receipt_encoding conn info] persists [info] in the
      [transactions] table. When [compact_receipt_encoding] is [true], the
      receipt fields are written using the compact encoding (empty-bytes
      logs_bloom for all-zero blooms, per-log context fields stripped). When
      [false], rows are written in the legacy format readable by node releases
      that predate the compact encoding. *)
  val store :
    compact_receipt_encoding:bool ->
    conn ->
    Transaction_info.t ->
    unit tzresult Lwt.t

  val find_receipt :
    conn -> Ethereum_types.hash -> Transaction_receipt.t option tzresult Lwt.t

  val find_object :
    conn -> Ethereum_types.hash -> Transaction_object.t option tzresult Lwt.t

  (** [receipts_of_block_number conn block_number] returns all the receipts found
      from level [block_number]. The function does not check if the block exists. *)
  val receipts_of_block_number :
    conn -> Ethereum_types.quantity -> Transaction_receipt.t list tzresult Lwt.t

  (** [receipts_of_block_range ?mask conn block_number len] returns all the
      receipts found in [len] blocks, starting from level [block_number]. The
      function does not check if these blocks exist. [mask] can be provided to
      filter only receipts which include this bloom filter. *)
  val receipts_of_block_range :
    ?mask:Ethbloom.t ->
    conn ->
    Ethereum_types.quantity ->
    int ->
    Transaction_receipt.t list tzresult Lwt.t
end

module Irmin_chunks : sig
  val insert :
    conn ->
    Ethereum_types.quantity ->
    Time.Protocol.t ->
    unit Error_monad.tzresult Lwt.t

  val nth :
    conn ->
    int ->
    (Ethereum_types.quantity * Time.Protocol.t) option tzresult Lwt.t

  val latest :
    conn -> (Ethereum_types.quantity * Time.Protocol.t) option tzresult Lwt.t

  val clear : conn -> unit tzresult Lwt.t
end

module Pending_confirmations : sig
  val insert :
    conn ->
    Ethereum_types.quantity ->
    Ethereum_types.block_hash ->
    unit tzresult Lwt.t

  val find_with_level :
    conn ->
    Ethereum_types.quantity ->
    Ethereum_types.block_hash option tzresult Lwt.t

  val delete_with_level : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  (** [clear conn] removes every pending confirmation from the store. *)
  val clear : conn -> unit tzresult Lwt.t

  (** [clear_after conn level] removes every pending confirmation strictly
      above [level], leaving the confirmations up to and including [level]. *)
  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  val is_empty : conn -> bool tzresult Lwt.t
end

module L1_l2_levels_relationships : sig
  type t = {l1_level : int32; current_number : Ethereum_types.quantity}

  val store :
    conn ->
    l1_level:int32 ->
    latest_l2_level:Ethereum_types.quantity ->
    unit tzresult Lwt.t

  val find : conn -> t option tzresult Lwt.t

  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t
end

module L1_l2_finalized_levels : sig
  type t = {
    start_l2_level : Ethereum_types.quantity;
    end_l2_level : Ethereum_types.quantity;
  }

  val store :
    conn ->
    l1_level:int32 ->
    start_l2_level:Ethereum_types.quantity ->
    end_l2_level:Ethereum_types.quantity ->
    unit tzresult Lwt.t

  (** [find conn ~l1_level] returns the finalized L2 levels for a given L1
      level. *)
  val find : conn -> l1_level:int32 -> t option tzresult Lwt.t

  (** [last conn] returns the last finalized L1-L2 level relationship in the
      store. *)
  val last : conn -> (int32 * t) option tzresult Lwt.t

  (** [find_l1_level conn ~l2_level] returns the L1 level in which the L2 level
      [l2_level] was finalized. *)
  val find_l1_level :
    conn -> l2_level:Ethereum_types.quantity -> int32 option tzresult Lwt.t

  (** [list_by_l2_levels conn ~start_l2_level ~end_l2_level] returns all
      finalized L1-L2 level relationships where the end L2 level is between
      [start_l2_level] and [end_l2_level]. Requests are paginated by 10000
      blocks.  Each relationship maps an L1 level to a range (strict on the
      left, inclusive on the right) of L2 levels that were finalized at that L1
      level. *)
  val list_by_l2_levels :
    conn ->
    start_l2_level:Ethereum_types.quantity ->
    end_l2_level:Ethereum_types.quantity ->
    (int32 * t) list tzresult Lwt.t

  (** [list_by_l1_levels conn ~start_l1_level ~end_l1_level] returns all
      finalized L1-L2 level relationships where the L1 level is is between
      [start_l1_level] and [end_l1_level]. Requests are paginated by 10000
      blocks.  Each relationship maps an L1 level to a range (strict on the
      left, inclusive on the right) of L2 levels that were finalized at that L1
      level. *)
  val list_by_l1_levels :
    conn ->
    start_l1_level:int32 ->
    end_l1_level:int32 ->
    (int32 * t) list tzresult Lwt.t

  val clear_before : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t

  (** [clear_after conn level] removes every finalized L2 level strictly above
      [level]. A single L1 level can finalize a range of L2 blocks: the row
      straddling [level] is trimmed down to [level] (keeping the healthy L2
      blocks it also covers) rather than deleted, and the rows lying strictly
      above are removed. *)
  val clear_after : conn -> Ethereum_types.quantity -> unit tzresult Lwt.t
end

type metadata = {
  smart_rollup_address : Address.t;
  history_mode : Configuration.history_mode;
}

module Metadata : sig
  val store : conn -> metadata -> unit tzresult Lwt.t

  val get : conn -> metadata tzresult Lwt.t

  val find : conn -> metadata option tzresult Lwt.t

  val store_history_mode :
    conn -> Configuration.history_mode -> unit tzresult Lwt.t

  val find_history_mode :
    conn -> Configuration.history_mode option tzresult Lwt.t

  val get_history_mode : conn -> Configuration.history_mode tzresult Lwt.t
end

(** [reset_after conn ~l2_level] clear the table that has information related to l2
    level after [l2_level] *)
val reset_after :
  conn -> l2_level:Ethereum_types.quantity -> unit tzresult Lwt.t

(** [reset_before conn ~l2_level] clears the bookkeeping tables (context
    hashes, L1/L2 levels relationships, Irmin chunks) below [l2_level], which
    becomes the retention bound. The large tables are pruned progressively
    below this bound by {!prune_step}. *)
val reset_before :
  conn -> l2_level:Ethereum_types.quantity -> unit tzresult Lwt.t

(** [prune_step conn ~history_mode ~max_levels ~max_rows] removes one step of
    the data that [history_mode] does not retain below the retention bound (the
    level of the earliest context hash, see {!reset_before}):
    - the blocks, transactions and, in rolling mode, blueprints of at most the
      [max_levels] oldest levels below the bound, ending at the level holding
      the [max_rows]-th transaction, so it removes fewer than [max_rows]
      transactions plus those of one level;
    - in rolling mode, all the delayed transactions and kernel and sequencer
      upgrades below the bound.

    It removes nothing if nothing is left below the bound, if there is no
    bound, or if [history_mode] is archive or full. It is meant to be called
    once per block, so that pruning a whole retention chunk never delays a
    block by more than one bounded step. *)
val prune_step :
  conn ->
  history_mode:Configuration.history_mode ->
  max_levels:int ->
  max_rows:int ->
  unit tzresult Lwt.t
