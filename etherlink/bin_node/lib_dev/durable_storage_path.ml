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

let reboot_counter = "/readonly/kernel/env/reboot_counter"

let world_state = "/world_state"

module BASE = struct
  let root = "/base"

  let make s = root ^ s
end

module EVM = struct
  let root = "/evm"

  let make s = root ^ s

  module World_state = struct
    let make s = root ^ world_state ^ s
  end

  module Eth_accounts = struct
    let accounts_path = "/eth_accounts"

    let make s = root ^ accounts_path ^ s
  end
end

module Common_world_state = struct
  let root = "/common_world_state"

  let make s = root ^ s
end

module TEZ = struct
  let root = "/tez"

  module World_state = struct
    let make s = root ^ world_state ^ s
  end

  module Tez_accounts = struct
    let accounts_path = "/tez_accounts"

    let make s = root ^ accounts_path ^ s
  end
end

let evm_node_flag_legacy = "/__evm_node"

let evm_node_flag_base = BASE.make evm_node_flag_legacy

let evm_node_flag ~storage_version =
  if Storage_version.ipc_paths_moved_to_base ~storage_version then
    evm_node_flag_base
  else evm_node_flag_legacy

module Single_tx = struct
  let input_tx = BASE.make "/instant_confirmation/input_tx"
end

module Tezosx_simulation = struct
  let path = BASE.make "/__simulation"

  let input = path ^ "/input"

  let result = path ^ "/result"
end

module Tezosx_entrypoints = struct
  let path = BASE.make "/tezosx_entrypoints"

  let input = path ^ "/input"

  let result = path ^ "/result"
end

module Tezosx_run_code = struct
  let path = BASE.make "/tezosx_run_code"

  let input = path ^ "/input"

  let result = path ^ "/result"
end

module Tezosx_compute_alias = struct
  let path = BASE.make "/tezosx_compute_alias"

  let input = path ^ "/input"

  let result = path ^ "/result"
end

let delayed_input ~storage_version =
  if Storage_version.ipc_paths_moved_to_base ~storage_version then
    BASE.make "/__delayed_input"
  else "/__delayed_input"

module Assemble_block = struct
  let input = BASE.make "/instant_confirmation/assemble_block/input"
end

let etherlink_root = EVM.World_state.make ""

let etherlink_safe_root = "/tmp" ^ etherlink_root

let michelson_contracts_index = TEZ.Tez_accounts.make "/contracts/index"

(** [/tez/tez_accounts/big_map] — root of the Michelson big_map subtree
    that the kernel ([etherlink/kernel_latest/tezos_execution/src/context.rs])
    writes under the Tezlink context root. *)
let tezos_big_map_root = TEZ.Tez_accounts.make "/big_map"

(** [/kernel/boot.wasm] — path of the kernel's WASM blob, the entry
    point [Pvm.Kernel] runs. Writable by the EVM node only for
    debugger / replay overrides. *)
let kernel_boot_wasm = "/kernel/boot.wasm"

let contract_hex contract =
  let raw_key =
    Data_encoding.Binary.to_bytes_exn Tezos_types.Contract.encoding contract
  in
  let (`Hex s) = Hex.of_bytes raw_key in
  s

let michelson_contract_dir contract =
  michelson_contracts_index ^ "/" ^ contract_hex contract

let michelson_contract_storage contract =
  michelson_contract_dir contract ^ "/data/storage"

let michelson_contract_code contract =
  michelson_contract_dir contract ^ "/data/code"

(* Classification record of an originated account (Native | Alias). Read to
   resolve a code-less Tezos X alias to the shared implementation. *)
let michelson_contract_origin contract =
  michelson_contract_dir contract ^ "/origin"

let michelson_contract_balance contract =
  michelson_contract_dir contract ^ "/balance"

let michelson_contract_info contract = michelson_contract_dir contract ^ "/info"

let tezos_big_map_dir id =
  tezos_big_map_root ^ "/"
  ^ Z.to_string (Tezlink_imports.Imported_context.Big_map.Id.unparse_to_z id)

let tezos_big_map_value id key_hash =
  let raw_hash =
    Tezlink_imports.Imported_protocol.Script_expr_hash.to_bytes key_hash
  in
  let (`Hex key_hex) = Hex.of_bytes raw_hash in
  tezos_big_map_dir id ^ "/" ^ key_hex

let tezos_big_map_key_type id = tezos_big_map_dir id ^ "/key_type"

let tezos_big_map_value_type id = tezos_big_map_dir id ^ "/value_type"

let tezos_big_map_total_bytes id = tezos_big_map_dir id ^ "/total_bytes"

(** [/tez/tez_accounts/address_registry] — root of the address-registry
    subtree the kernel maintains for the [INDEX_ADDRESS] opcode (module
    [address_registry] of
    [etherlink/kernel_latest/tezos_execution/src/context.rs]). *)
let michelson_address_registry_root = TEZ.Tez_accounts.make "/address_registry"

let michelson_address_registry_index destination =
  let raw_key =
    Data_encoding.Binary.to_bytes_exn
      Tezlink_imports.Imported_context.Destination.encoding
      destination
  in
  (* Mirrors the kernel's [address_registry::entry_path]: the lowercase hex of
     the 22-byte binary address. It is always 44 characters long, so it can
     never collide with the sibling [/counter] key holding the next index to
     hand out. *)
  let (`Hex destination_hex) = Hex.of_bytes raw_key in
  michelson_address_registry_root ^ "/" ^ destination_hex

let michelson_ledger_root = TEZ.Tez_accounts.make "/tezosx"

(* Single shared Michelson implementation backing every Tezos X alias.
   Mirrors the kernel's [ALIAS_IMPLEMENTATION_PATH]. *)
let michelson_alias_implementation =
  TEZ.Tez_accounts.make "/tezosx/__system__/alias_implementation"

(** Root under which Michelson blocks are stored. From storage version 62 they
    live directly under the Michelson world state ([/tez/world_state]),
    mirroring the EVM layout under [etherlink_root]; a pre-V62 kernel
    (Previewnet is V60) still writes the legacy [/tez/world_state/tez_blocks]
    root, so the node reads blocks there while such a kernel is running. *)
let michelson_block_root ~storage_version =
  if Storage_version.michelson_blocks_at_world_state_root ~storage_version then
    TEZ.World_state.make ""
  else TEZ.World_state.make "/tez_blocks"

(* Presence marker for a recent Michelson block hash (the kernel's [live_blocks]
   set, keyed by the lowercase hex of the 32-byte block hash). *)
let michelson_live_block ~storage_version hash_hex =
  michelson_block_root ~storage_version ^ "/live_blocks/" ^ hash_hex

let block_root_of_chain_family (type f) ~storage_version
    (chain_family : f L2_types.chain_family) =
  match chain_family with
  | L2_types.EVM -> etherlink_root
  (* Michelson block data lives at the root the kernel passes to
     [block_storage::store_current], see [BlockInProgress::finalize_and_store]. *)
  | L2_types.Michelson -> michelson_block_root ~storage_version

let chain_id ~storage_version =
  if Storage_version.evm_config_moved_to_world_state ~storage_version then
    EVM.World_state.make "/chain_id"
  else EVM.make "/chain_id"

let michelson_runtime_chain_id = TEZ.World_state.make "/chain_id"

let minimum_base_fee_per_gas =
  EVM.World_state.make "/fees/minimum_base_fee_per_gas"

let backlog ~storage_version =
  if Storage_version.backlog_moved_to_common_world_state ~storage_version then
    Common_world_state.make "/fees/backlog"
  else EVM.World_state.make "/fees/backlog"

let da_fee_per_byte = EVM.World_state.make "/fees/da_fee_per_byte"

let michelson_to_evm_gas_multiplier =
  EVM.World_state.make "/fees/michelson_to_evm_gas_multiplier"

let kernel_version ~storage_version =
  if Storage_version.governance_config_moved_to_base ~storage_version then
    BASE.make "/kernel_version"
  else EVM.make "/kernel_version"

let kernel_verbosity ~storage_version =
  if Storage_version.governance_config_moved_to_base ~storage_version then
    BASE.make "/logging_verbosity"
  else EVM.make "/logging_verbosity"

let storage_version_base = BASE.make "/storage_version"

let storage_version_legacy = EVM.make "/storage_version"

let kernel_root_hash ~storage_version =
  if Storage_version.governance_config_moved_to_base ~storage_version then
    BASE.make "/kernel_root_hash"
  else EVM.make "/kernel_root_hash"

let kernel_upgrade ~storage_version =
  if Storage_version.governance_config_moved_to_base ~storage_version then
    BASE.make "/kernel_upgrade"
  else EVM.make "/kernel_upgrade"

let sequencer_upgrade ~storage_version =
  if
    Storage_version.sequencer_state_moved_to_common_world_state ~storage_version
  then Common_world_state.make "/sequencer_upgrade"
  else if
    Storage_version.sequencer_key_storage_migrated_to_world_state
      ~storage_version
  then EVM.World_state.make "/sequencer_upgrade"
  else EVM.make "/sequencer_upgrade"

let delayed_inbox ~storage_version =
  if Storage_version.governance_config_moved_to_base ~storage_version then
    BASE.make "/delayed-inbox"
  else EVM.make "/delayed-inbox"

let sequencer_pool_address ~storage_version =
  if
    Storage_version.sequencer_pool_address_moved_to_common_world_state
      ~storage_version
  then Common_world_state.make "/sequencer_pool_address"
  else if Storage_version.evm_config_moved_to_world_state ~storage_version then
    EVM.World_state.make "/sequencer_pool_address"
  else EVM.make "/sequencer_pool_address"

let sequencer_key_common_world_state = Common_world_state.make "/sequencer"

let sequencer_key_world_state = EVM.World_state.make "/sequencer"

let sequencer_key_legacy = EVM.make "/sequencer"

let sequencer_key ~storage_version =
  if
    Storage_version.sequencer_state_moved_to_common_world_state ~storage_version
  then sequencer_key_common_world_state
  else if
    Storage_version.sequencer_key_storage_migrated_to_world_state
      ~storage_version
  then sequencer_key_world_state
  else sequencer_key_legacy

let sequencer_key_locations =
  [
    sequencer_key_common_world_state;
    sequencer_key_world_state;
    sequencer_key_legacy;
  ]

(* The counter has no path before the world state. *)
let sequencer_change_counter ~storage_version =
  if
    Storage_version.sequencer_state_moved_to_common_world_state ~storage_version
  then Common_world_state.make "/sequencer_change_counter"
  else EVM.World_state.make "/sequencer_change_counter"

let maximum_gas_per_transaction ~storage_version =
  if Storage_version.evm_config_moved_to_world_state ~storage_version then
    EVM.World_state.make "/maximum_gas_per_transaction"
  else EVM.make "/maximum_gas_per_transaction"

let evm_version ~storage_version =
  if Storage_version.evm_config_moved_to_world_state ~storage_version then
    EVM.World_state.make "/evm_version"
  else EVM.make "/evm_version"

let michelson_runtime_sunrise_level ~storage_version =
  if
    Storage_version.michelson_runtime_paths_moved_to_world_state
      ~storage_version
  then TEZ.World_state.make "/michelson_runtime/sunrise_level"
  else EVM.make "/michelson_runtime/sunrise_level"

let michelson_runtime_target_sunrise_level ~storage_version =
  if
    Storage_version.michelson_runtime_target_sunrise_level_moved_to_base
      ~storage_version
  then BASE.make "/michelson_runtime_target_sunrise_level"
  else if
    Storage_version.michelson_runtime_paths_moved_to_world_state
      ~storage_version
  then TEZ.World_state.make "/michelson_runtime/target_sunrise_level"
  else EVM.make "/michelson_runtime/target_sunrise_level"

let maximum_allowed_ticks ~storage_version =
  if Storage_version.governance_config_moved_to_base ~storage_version then
    BASE.make "/maximum_allowed_ticks"
  else EVM.make "/maximum_allowed_ticks"

module Accounts = struct
  let accounts_root ~storage_version =
    if Storage_version.evm_accounts_isolated ~storage_version then
      EVM.Eth_accounts.make ""
    else EVM.World_state.make "/eth_accounts"

  let info_path = "/info"

  let balance_path = "/balance"

  let nonce_path = "/nonce"

  let code_path = "/code"

  let code_hash = "/code.hash"

  let storage_path = "/storage"

  let account ~storage_version (Address (Hex s)) =
    accounts_root ~storage_version ^ "/" ^ s

  let info ~storage_version address =
    account ~storage_version address ^ info_path

  let balance ~storage_version address =
    account ~storage_version address ^ balance_path

  let nonce ~storage_version address =
    account ~storage_version address ^ nonce_path

  let code ~storage_version address =
    account ~storage_version address ^ code_path

  let code_hash ~storage_version address =
    account ~storage_version address ^ code_hash

  type error += Invalid_address of string | Invalid_key of string

  let () =
    register_error_kind
      `Permanent
      ~id:"durable_storage_invalid_address"
      ~title:"Invalid address"
      ~description:"Tried to access the account storage of an invalid address."
      ~pp:(fun ppf path ->
        Format.fprintf ppf "No account storage for invalid address %s" path)
      Data_encoding.(obj1 (req "durable_storage_invalid_address" string))
      (function Invalid_address path -> Some path | _ -> None)
      (fun path -> Invalid_address path) ;
    register_error_kind
      `Permanent
      ~id:"durable_storage_invalid_key"
      ~title:"Invalid storage key"
      ~description:"Tried to access an invalid key in an account storage."
      ~pp:(fun ppf path ->
        Format.fprintf ppf "%s is not a valid storage key" path)
      Data_encoding.(obj1 (req "durable_storage_invalid_key" string))
      (function Invalid_key path -> Some path | _ -> None)
      (fun path -> Invalid_key path)

  (* Validated wrappers: their values are only constructed through
     [fixed_address] / [fixed_index], which check the length of the
     underlying hex strings. The representations are abstract via
     [.mli] so callers cannot bypass the validators. *)
  type fixed_address = path

  type fixed_index = path

  let fixed_address ~storage_version (Address (Hex s)) =
    let open Result_syntax in
    if String.length s = 40 then
      return (accounts_root ~storage_version ^ "/" ^ s)
    else tzfail (Invalid_address s)

  let fixed_index s =
    let open Result_syntax in
    if String.length s = 64 then return s else tzfail (Invalid_key s)

  let storage addr idx = String.concat "" [addr; storage_path; "/"; idx]

  let storage_dir addr = addr ^ storage_path
end

module Code = struct
  let codes ~storage_version =
    if Storage_version.evm_accounts_isolated ~storage_version then
      EVM.Eth_accounts.make "/eth_codes"
    else EVM.World_state.make "/eth_codes"

  let code_storage ~storage_version (Hash (Hex hash)) =
    codes ~storage_version ^ "/" ^ hash

  let code_path = "/code"

  let code ~storage_version code_hash =
    code_storage ~storage_version code_hash ^ code_path
end

module Blueprint = struct
  let blueprints_root ~storage_version =
    if Storage_version.governance_config_moved_to_base ~storage_version then
      BASE.make "/blueprints"
    else EVM.make "/blueprints"

  let current_generation ~storage_version =
    blueprints_root ~storage_version ^ "/generation"

  let blueprint ~storage_version blueprint_number =
    blueprints_root ~storage_version ^ "/" ^ Z.to_string blueprint_number

  let chunk ~storage_version ~blueprint_number ~chunk_index =
    blueprint ~storage_version blueprint_number
    ^ "/" ^ string_of_int chunk_index

  let nb_chunks ~storage_version ~blueprint_number =
    blueprint ~storage_version blueprint_number ^ "/nb_chunks"

  let generation ~storage_version ~blueprint_number =
    blueprint ~storage_version blueprint_number ^ "/generation"
end

module Block = struct
  type number = Current | Nth of Z.t

  let by_hash ~root (Block_hash (Hex hash)) = root ^ "/blocks" ^ "/" ^ hash

  let current_block_parent ~root = root ^ "/blocks/current"

  let current_block ~root = current_block_parent ~root ^ "/block"

  let current_number ~root = current_block_parent ~root ^ "/number"

  let current_hash ~root = current_block_parent ~root ^ "/hash"

  let current_receipts ~root =
    current_block_parent ~root ^ "/transactions_receipts"

  let current_transactions_objects ~root =
    current_block_parent ~root ^ "/transactions_objects"
end

module BlockHeader = struct
  let locations =
    [
      Common_world_state.make "/current_block_header";
      BASE.make "/current_block_header";
    ]
end

module Indexes = struct
  (* Phase 6 (V58) reorganized the block-index path from
     [<world_state>/indexes/blocks/{N}] to
     [<world_state>/blocks/indexes/{N}]. This applies to every root
     (EVM and Michelson alike): block_storage.rs uses the new layout
     unconditionally for all chains. *)

  let legacy_blocks ~root = root ^ "/indexes/blocks"

  let new_blocks ~root = root ^ "/blocks/indexes"

  let blocks ~storage_version ~root =
    if Storage_version.evm_config_moved_to_world_state ~storage_version then
      new_blocks ~root
    else legacy_blocks ~root

  let number_to_string = function
    | Block.Current -> "current"
    | Nth i -> Z.to_string i

  let block_by_number ~storage_version ~root number =
    blocks ~storage_version ~root ^ "/" ^ number_to_string number
end

module Transaction_receipt = struct
  let receipts = EVM.World_state.make "/transactions_receipts"

  let receipt (Hash (Hex tx_hash)) = receipts ^ "/" ^ tx_hash
end

module Transaction_object = struct
  let objects = EVM.World_state.make "/transactions_objects"

  let object_ (Hash (Hex tx_hash)) = objects ^ "/" ^ tx_hash
end

module Delayed_transaction = struct
  let hashes ~storage_version =
    if Storage_version.governance_config_moved_to_base ~storage_version then
      BASE.make "/delayed-inbox"
    else EVM.make "/delayed-inbox"

  let transaction ~storage_version (Hash (Hex tx_hash)) =
    hashes ~storage_version ^ "/" ^ tx_hash ^ "/data"
end

module Evm_events = struct
  let events ~storage_version =
    if Storage_version.governance_config_moved_to_base ~storage_version then
      BASE.make "/rollup_events"
    else EVM.make "/events"

  let length ~storage_version = events ~storage_version ^ "/" ^ "length"

  let nth_event ~storage_version i =
    events ~storage_version ^ "/" ^ string_of_int i
end

module Http_trace = struct
  (* Replay-only output: in [/common_world_state] on V72+ kernels, in
     [/evm/world_state] on V70-V71 kernels and before V60. *)
  let world_state_root = EVM.World_state.make "/__http_trace/traces"

  let root ~storage_version =
    if Storage_version.traces_moved_to_common_world_state ~storage_version then
      Common_world_state.make "/__http_trace/traces"
    else if Storage_version.traces_moved_to_evm_world_state ~storage_version
    then world_state_root
    else if Storage_version.simulation_trace_ipc_moved_to_base ~storage_version
    then BASE.make "/__http_trace/traces"
    else world_state_root

  let enabled_flag = BASE.make "/__http_trace_enabled"

  let for_tx ~storage_version ~transaction_hash =
    root ~storage_version ^ "/" ^ transaction_hash
end

module Trace = struct
  (* Replay/simulation output. *)
  let root ~storage_version =
    if Storage_version.traces_moved_to_common_world_state ~storage_version then
      Common_world_state.make "/trace"
    else if Storage_version.traces_moved_to_evm_world_state ~storage_version
    then EVM.World_state.make "/trace"
    else if Storage_version.simulation_trace_ipc_moved_to_base ~storage_version
    then BASE.make "/trace"
    else EVM.make "/trace"

  let root_indexed_by_hash ~storage_version ~transaction_hash =
    match transaction_hash with
    | Some transaction_hash -> root ~storage_version ^ "/" ^ transaction_hash
    | None -> root ~storage_version

  let input ~storage_version =
    if Storage_version.simulation_trace_ipc_moved_to_base ~storage_version then
      BASE.make "/trace/input"
    else EVM.make "/trace/input"

  let output_gas ~storage_version ~transaction_hash =
    root_indexed_by_hash ~storage_version ~transaction_hash ^ "/gas"

  let output_failed ~storage_version ~transaction_hash =
    root_indexed_by_hash ~storage_version ~transaction_hash ^ "/failed"

  let output_return_value ~storage_version ~transaction_hash =
    root_indexed_by_hash ~storage_version ~transaction_hash ^ "/return_value"

  let opcodes_root ~storage_version ~transaction_hash =
    root_indexed_by_hash ~storage_version ~transaction_hash ^ "/struct_logs"

  let logs_length ~storage_version ~transaction_hash =
    opcodes_root ~storage_version ~transaction_hash ^ "/length"

  let opcode ~storage_version ~transaction_hash i =
    opcodes_root ~storage_version ~transaction_hash ^ "/" ^ string_of_int i

  let call_trace_root ~storage_version ~transaction_hash =
    root_indexed_by_hash ~storage_version ~transaction_hash ^ "/call_trace"

  let call_trace_length ~storage_version ~transaction_hash =
    call_trace_root ~storage_version ~transaction_hash ^ "/length"

  let call_trace ~storage_version ~transaction_hash i =
    call_trace_root ~storage_version ~transaction_hash ^ "/" ^ string_of_int i
end

(* Simulation insight paths. Each is the path the kernel writes during a
   [simulate_and_read*] host call; the EVM node requests it back through
   [Durable_storage_key], so simulator.ml needs the path components, not
   the path string. *)
let evm_simulation_result ~storage_version =
  if Storage_version.simulation_trace_ipc_moved_to_base ~storage_version then
    BASE.make "/evm_simulation_result"
  else EVM.make "/simulation_result"

let evm_simulation_http_traces ~storage_version =
  if Storage_version.simulation_trace_ipc_moved_to_base ~storage_version then
    BASE.make "/simulation_http_traces"
  else EVM.make "/simulation_http_traces"

let tez_simulation_result ~storage_version =
  if Storage_version.simulation_trace_ipc_moved_to_base ~storage_version then
    BASE.make "/tez_simulation_result"
  else TEZ.World_state.make "/simulation_result"

(* Split a [/foo/bar/baz] path into the [["foo"; "bar"; "baz"]] component
   list expected by [Simulation.Encodings.Durable_storage_key]. *)
let to_components path =
  String.split_on_char '/' path |> List.filter (fun s -> s <> "")

module Chain_configuration = struct
  open L2_types

  let root ~storage_version chain_id =
    let prefix =
      if Storage_version.governance_config_moved_to_base ~storage_version then
        BASE.make "/chain_configurations/"
      else EVM.make "/chain_configurations/"
    in
    prefix ^ Chain_id.to_string chain_id

  let minimum_base_fee_per_gas ~storage_version chain_id =
    root ~storage_version chain_id ^ "/minimum_base_fee_per_gas"

  let da_fee_per_byte ~storage_version chain_id =
    root ~storage_version chain_id ^ "/da_fee_per_byte"

  let maximum_gas_per_transaction ~storage_version chain_id =
    root ~storage_version chain_id ^ "/maximum_gas_per_transaction"

  let chain_family ~storage_version chain_id =
    root ~storage_version chain_id ^ "/chain_family"

  let world_state ~storage_version chain_id =
    root ~storage_version chain_id ^ "/world_state"
end

module Feature_flags = struct
  let root = BASE.make "/feature_flags"

  let multichain = root ^ "/enable_multichain"

  let tezos_runtime = root ^ "/enable_tezos_runtime"
end
