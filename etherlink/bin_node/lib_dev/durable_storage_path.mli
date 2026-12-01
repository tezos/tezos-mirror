(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2023 Marigold <contact@marigold.dev>                        *)
(* Copyright (c) 2023-2025 Functori <contact@functori.com>                   *)
(* Copyright (c) 2023 Trilitech <contact@trili.tech>                         *)
(*                                                                           *)
(*****************************************************************************)

open Ethereum_types

type path = string

val etherlink_root : path

val etherlink_safe_root : path

(** [/tez/tez_accounts/contracts/index] — root of the Michelson contracts
    indexable storage. Standalone Tezlink and TezosX-mode KT1
    originations both write here. *)
val michelson_contracts_index : path

(** [/tez/tez_accounts/big_map] — root of the Michelson big_map subtree
    that the kernel writes under the Tezlink context root. *)
val tezos_big_map_root : path

(** [michelson_contract_dir contract] is the durable storage path of [contract]'s directory
    under the Michelson contracts index. The directory contains all data
    related to the contract, including balance, storage and code. *)
val michelson_contract_dir : Tezos_types.Contract.t -> path

(** [michelson_contract_storage contract] is the durable storage path of
    [contract]'s Michelson storage script
    ([/tez/tez_accounts/contracts/index/<hex>/data/storage]). *)
val michelson_contract_storage : Tezos_types.Contract.t -> path

(** [michelson_contract_code contract] is the durable storage path of
    [contract]'s Michelson code script
    ([/tez/tez_accounts/contracts/index/<hex>/data/code]). *)
val michelson_contract_code : Tezos_types.Contract.t -> path

(** [michelson_contract_origin contract] is the durable storage path of
    [contract]'s classification record ([Native]/[Alias])
    ([/tez/tez_accounts/contracts/index/<hex>/origin]). *)
val michelson_contract_origin : Tezos_types.Contract.t -> path

(** [michelson_contract_balance contract] is the durable storage path of
    [contract]'s balance under the legacy Path data model
    ([/tez/tez_accounts/contracts/index/<hex>/balance]). *)
val michelson_contract_balance : Tezos_types.Contract.t -> path

(** [michelson_contract_info contract] is the durable storage path of
    [contract]'s aggregated storage-accounting record — the
    [code_size]/[storage_size]/[used_bytes]/[paid_bytes] bundle
    ([/tez/tez_accounts/contracts/index/<hex>/info]). *)
val michelson_contract_info : Tezos_types.Contract.t -> path

(** [tezos_big_map_value id key_hash] is the durable storage path of
    big_map [id]'s value at [key_hash]
    ([/tez/tez_accounts/big_map/<id>/<key_hex>]). *)
val tezos_big_map_value :
  Tezlink_imports.Imported_context.Big_map.Id.t ->
  Tezlink_imports.Imported_protocol.Script_expr_hash.t ->
  path

(** [tezos_big_map_key_type id] is the durable storage path of big_map
    [id]'s declared key type ([/tez/tez_accounts/big_map/<id>/key_type]). *)
val tezos_big_map_key_type :
  Tezlink_imports.Imported_context.Big_map.Id.t -> path

(** [tezos_big_map_value_type id] is the durable storage path of big_map
    [id]'s declared value type
    ([/tez/tez_accounts/big_map/<id>/value_type]). *)
val tezos_big_map_value_type :
  Tezlink_imports.Imported_context.Big_map.Id.t -> path

(** [tezos_big_map_total_bytes id] is the durable storage path of big_map
    [id]'s aggregate size counter
    ([/tez/tez_accounts/big_map/<id>/total_bytes]), maintained by the
    Michelson runtime kernel and encoded as a [Data_encoding.z]. *)
val tezos_big_map_total_bytes :
  Tezlink_imports.Imported_context.Big_map.Id.t -> path

(** [/tez/tez_accounts/address_registry] — root of the address-registry
    subtree the kernel maintains for the [INDEX_ADDRESS] opcode. *)
val michelson_address_registry_root : path

(** [michelson_address_registry_index destination] is the durable storage
    path of the index assigned to [destination] by the [INDEX_ADDRESS]
    opcode ([/tez/tez_accounts/address_registry/<destination_hex>]),
    maintained by the Michelson runtime kernel and encoded as a
    [Data_encoding.n]. *)
val michelson_address_registry_index :
  Tezlink_imports.Imported_context.Destination.t -> path

(** [/kernel/boot.wasm] — path of the kernel's WASM blob, the entry
    point [Pvm.Kernel] runs. Writable by the EVM node only for
    debugger / replay overrides. *)
val kernel_boot_wasm : path

(** [contract_hex contract] is the hex-encoded binary form of [contract]
    used as a directory name under {!michelson_contracts_index}. *)
val contract_hex : Tezos_types.Contract.t -> string

(** [/tez/tez_accounts/tezosx] — root of the TezosX projected accounts
    and cross-runtime alias subtree. *)
val michelson_ledger_root : path

(** [/tez/tez_accounts/tezosx/__system__/alias_implementation] — the single
    shared Michelson implementation backing every Tezos X alias. *)
val michelson_alias_implementation : path

(** Root under which Michelson blocks are stored. From storage version 62 they
    live directly under the Michelson world state ([/tez/world_state]),
    mirroring the EVM layout under [etherlink_root]; a pre-V62 kernel
    (Previewnet is V60) still writes the legacy [/tez/world_state/tez_blocks]
    root, so the node reads blocks there while such a kernel is running. *)
val michelson_block_root : storage_version:int -> path

(** Presence marker for a recent Michelson block hash (the kernel's
    [live_blocks] set); the argument is the lowercase hex of the 32-byte hash. *)
val michelson_live_block : storage_version:int -> string -> path

val block_root_of_chain_family :
  storage_version:int -> _ L2_types.chain_family -> path

val reboot_counter : string

module BASE : sig
  val make : string -> path
end

val evm_node_flag : storage_version:int -> path

val chain_id : storage_version:int -> path

val michelson_runtime_chain_id : path

val minimum_base_fee_per_gas : path

(** Path of the gas backlog: [/common_world_state/fees/backlog] on V73+
    kernels, [/evm/world_state/fees/backlog] before. *)
val backlog : storage_version:int -> path

val da_fee_per_byte : path

val michelson_to_evm_gas_multiplier : path

val kernel_version : storage_version:int -> path

val kernel_verbosity : storage_version:int -> path

val storage_version_base : path

val storage_version_legacy : path

val kernel_root_hash : storage_version:int -> path

val kernel_upgrade : storage_version:int -> path

val sequencer_upgrade : storage_version:int -> path

val delayed_inbox : storage_version:int -> path

(** The path of the address that receives the DA fees:
    [/common_world_state/sequencer_pool_address] on V76+ kernels,
    [/evm/world_state/sequencer_pool_address] on V58 to V75 kernels,
    [/evm/sequencer_pool_address] before. *)
val sequencer_pool_address : storage_version:int -> path

val sequencer_key : storage_version:int -> path

(** The paths of the sequencer key, newest first:
    [/common_world_state/sequencer] on V75+ kernels,
    [/evm/world_state/sequencer] on V51 to V74 kernels, [/evm/sequencer]
    before. *)
val sequencer_key_locations : path list

val sequencer_change_counter : storage_version:int -> path

val maximum_gas_per_transaction : storage_version:int -> path

val evm_version : storage_version:int -> path

val michelson_runtime_sunrise_level : storage_version:int -> path

val michelson_runtime_target_sunrise_level : storage_version:int -> path

val maximum_allowed_ticks : storage_version:int -> path

(** Kernel communication canal for individual transaction execution (instant confirmations) *)
module Single_tx : sig
  val input_tx : path
end

(** Kernel communication canal for Tezos X operation simulation *)
module Tezosx_simulation : sig
  val input : path

  val result : path
end

(** Kernel communication channel for Tezos X Michelson entrypoints query *)
module Tezosx_entrypoints : sig
  val input : path

  val result : path
end

(** Kernel communication channel for running an arbitrary Michelson
    script against the current state, without originating it *)
module Tezosx_run_code : sig
  val input : path

  val result : path
end

module Tezosx_compute_alias : sig
  val input : path

  val result : path
end

val delayed_input : storage_version:int -> path

(** Kernel communication canal for block assembling (instant confirmations) *)
module Assemble_block : sig
  val input : path
end

(** Paths related to accounts. *)
module Accounts : sig
  (** Root of the accounts subtree, version-aware. *)
  val accounts_root : storage_version:int -> path

  (** Path to the account's info. Should be used in place of `balance`, `nonce` and `code` *)
  val info : storage_version:int -> address -> path

  (** Path to the account's balance. DEPRECATED use `info` *)
  val balance : storage_version:int -> address -> path

  (** Path to the account's nonce. DEPRECATED use `info` *)
  val nonce : storage_version:int -> address -> path

  (** Path to the account's code. *)
  val code : storage_version:int -> address -> path

  (** Path to the account's code hash. DEPRECATED use `info` *)
  val code_hash : storage_version:int -> address -> path

  type error += Invalid_address of string | Invalid_key of string

  (** Validated EVM address (exactly 40 hex characters). The only way to
      construct a value is through {!fixed_address}, which surfaces
      [Invalid_address] for malformed inputs. Coerces to a {!path} so
      callers can observe the underlying string without re-validating. *)
  type fixed_address = private path

  (** Validated EVM storage-slot index (exactly 64 hex characters). The only
      way to construct a value is through {!fixed_index}, which surfaces
      [Invalid_key] for malformed inputs. Coerces to a {!path} so callers
      can observe the underlying string without re-validating. *)
  type fixed_index = private path

  (** [fixed_address ~storage_version a] returns [a] tagged as validated, or
      fails with [Invalid_address] if the underlying hex string is not 40
      characters. *)
  val fixed_address : storage_version:int -> address -> fixed_address tzresult

  (** [fixed_index s] returns [s] tagged as validated, or fails with
      [Invalid_key] if [s] is not 64 hex characters. *)
  val fixed_index : path -> fixed_index tzresult

  (** Path to a storage slot for a validated address/index pair. *)
  val storage : fixed_address -> fixed_index -> path

  (** Directory holding all storage slots of a validated address. *)
  val storage_dir : fixed_address -> path
end

module Code : sig
  (** Root of the codes subtree, version-aware. *)
  val codes : storage_version:int -> path

  (** Path to the code storage for a given hash. *)
  val code_storage : storage_version:int -> hash -> path

  (** Path to the bytecode bytes for a given hash. *)
  val code : storage_version:int -> hash -> path
end

module Blueprint : sig
  val current_generation : storage_version:int -> path

  val chunk :
    storage_version:int -> blueprint_number:Z.t -> chunk_index:int -> path

  val nb_chunks : storage_version:int -> blueprint_number:Z.t -> path

  val generation : storage_version:int -> blueprint_number:Z.t -> path
end

(** Paths related to blocks. *)
module Block : sig
  (** Block number is either the current head or a specific height. *)
  type number = Current | Nth of Z.t

  (** Path to the given block. *)
  val by_hash : root:path -> block_hash -> path

  (** Path to the current block data. *)
  val current_block : root:path -> path

  (** Path to the current block number. *)
  val current_number : root:path -> path

  (** Path to the current block hash. *)
  val current_hash : root:path -> path

  (** Path to the current block receipts. *)
  val current_receipts : root:path -> path

  (** Path to the current block transactions objects. *)
  val current_transactions_objects : root:path -> path
end

(** Paths related to block headers. *)
module BlockHeader : sig
  (** The paths of the current block header, newest first:
      [/common_world_state/current_block_header] on V74+ kernels,
      [/base/current_block_header] on V54 to V73 kernels. At most one of them
      holds the header. *)
  val locations : path list
end

(** Can't be used if storage version >= 41 *)
module Indexes : sig
  (** Make the path to the indexed block hash.

      Phase 6 (V58) reorganized the block-index path from
      [<root>/indexes/blocks/{N}] to [<root>/blocks/indexes/{N}].
      This applies to every root (EVM and Michelson alike):
      block_storage.rs uses the new layout unconditionally. *)
  val block_by_number : storage_version:int -> root:path -> Block.number -> path
end

(** Can't be used if storage version >= 41 *)
module Transaction_receipt : sig
  val receipts : path

  (** Path to the given transaction receipt. *)
  val receipt : hash -> path
end

(** Can't be used if storage version >= 41 *)
module Transaction_object : sig
  val objects : path

  (** Path to the given transaction object. *)
  val object_ : hash -> path
end

module Delayed_transaction : sig
  (** Path to the list of hashes of the delayed inbox. *)
  val hashes : storage_version:int -> path

  (** Path to the delayed transaction. *)
  val transaction : storage_version:int -> hash -> path
end

module Evm_events : sig
  (** Path to the list of events of the kernel. *)
  val events : storage_version:int -> path

  (** Path to the length. *)
  val length : storage_version:int -> path

  (** Path to the nth event of the kernel. *)
  val nth_event : storage_version:int -> int -> path
end

module Http_trace : sig
  (** Durable storage flag that enables per-transaction HTTP trace capture
      during a block replay. Written by the EVM node through
      [alter_evm_state] before the replay, read once per block by the
      kernel. *)
  val enabled_flag : path

  (** Path at which the kernel writes the RLP-encoded list of HTTP traces
      for the transaction [transaction_hash] (a hex string, without [0x]
      prefix). On V72+ kernels it is under
      [/common_world_state/__http_trace/traces], and exists only on replay
      states. A missing key means the transaction
      performed no cross-runtime HTTP call. *)
  val for_tx : storage_version:int -> transaction_hash:path -> path
end

module Trace : sig
  (** Path under which the traces of [transaction_hash] are stored, or the
      root when [transaction_hash] is [None]. On V72+ kernels the root is
      [/common_world_state/trace], and exists only on replay and simulation
      states. *)
  val root_indexed_by_hash :
    storage_version:int -> transaction_hash:path option -> path

  (** Path where is stored the input of the tracer: [/base/trace/input] on
      V60+ kernels, [/evm/trace/input] before. *)
  val input : storage_version:int -> path

  (** Path where is stored the gas consumed by the call. *)
  val output_gas : storage_version:int -> transaction_hash:path option -> path

  (** Path where the result of the traced transaction is stored. *)
  val output_failed :
    storage_version:int -> transaction_hash:path option -> path

  (** Path where is stored the value returned by the transaction's execution. *)
  val output_return_value :
    storage_version:int -> transaction_hash:path option -> path

  val logs_length : storage_version:int -> transaction_hash:path option -> path

  val opcode :
    storage_version:int -> transaction_hash:path option -> int -> path

  (** Path where is stored the number of call trace items *)
  val call_trace_length :
    storage_version:int -> transaction_hash:path option -> path

  (** Path where is stored the [i]eth trace *)
  val call_trace :
    storage_version:int -> transaction_hash:path option -> int -> path
end

(** Path at which the EVM call simulation result is exposed. Used as an
    insight key — caller splits it into path components via [to_components]. *)
val evm_simulation_result : storage_version:int -> path

(** Path at which the EVM call simulation HTTP traces are exposed. *)
val evm_simulation_http_traces : storage_version:int -> path

(** Path at which the Tezlink simulation result is exposed. *)
val tez_simulation_result : storage_version:int -> path

(** Split a path like [/foo/bar/baz] into [["foo"; "bar"; "baz"]] — the
    component list expected by [Simulation.Encodings.Durable_storage_key]. *)
val to_components : path -> string list

module Chain_configuration : sig
  val minimum_base_fee_per_gas :
    storage_version:int -> L2_types.chain_id -> path

  val da_fee_per_byte : storage_version:int -> L2_types.chain_id -> path

  val maximum_gas_per_transaction :
    storage_version:int -> L2_types.chain_id -> path

  val chain_family : storage_version:int -> L2_types.chain_id -> path

  val world_state : storage_version:int -> L2_types.chain_id -> path
end

module Feature_flags : sig
  val multichain : path

  val tezos_runtime : path
end
