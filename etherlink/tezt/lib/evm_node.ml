(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2023 Functori <contact@functori.com>                        *)
(* Copyright (c) 2023 Marigold <contact@marigold.dev>                        *)
(* Copyright (c) 2024-2025 Functori <contact@functori.com>                   *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

type time_between_blocks = Nothing | Time_between_blocks of float

type history_mode = Archive | Rolling of int | Full of int | Seed of int

type tez_contract = {address : string; path : string; initial_storage : string}

(** Configuration shared by Sequencer and Sandbox modes. *)
type sequencer_config = {
  time_between_blocks : time_between_blocks option;
  genesis_timestamp : Client.timestamp option;
  max_number_of_chunks : int option;
  wallet_dir : string option;
}

type l2_setup = {
  l2_chain_id : int;
  l2_chain_family : string;
  world_state_path : string option;
  eth_bootstrap_accounts : string list option;
  tez_bootstrap_accounts : Account.key list option;
  tez_bootstrap_contracts : tez_contract list option;
  sequencer_pool_address : string option;
  minimum_base_fee_per_gas : Wei.t option;
  michelson_to_evm_gas_multiplier : int64 option;
  da_fee_per_byte : Wei.t option;
  maximum_gas_per_transaction : int64 option;
  michelson_runtime_chain_id : string option;
}

let eth_default_bootstrap_accounts =
  List.map
    (fun account -> account.Eth_account.address)
    (Array.to_list Eth_account.bootstrap_accounts)

let tez_default_bootstrap_accounts = Array.to_list Account.Bootstrap.keys

let default_l2_setup ~l2_chain_id =
  {
    l2_chain_id;
    l2_chain_family = "EVM";
    world_state_path = Some "/evm/world_state";
    eth_bootstrap_accounts = Some eth_default_bootstrap_accounts;
    tez_bootstrap_accounts = Some tez_default_bootstrap_accounts;
    tez_bootstrap_contracts = None;
    sequencer_pool_address = None;
    minimum_base_fee_per_gas = None;
    michelson_to_evm_gas_multiplier = None;
    da_fee_per_byte = None;
    maximum_gas_per_transaction = None;
    michelson_runtime_chain_id = None;
  }

type mode =
  | Observer of {
      rollup_node_endpoint : string option;
      evm_node_endpoint : string;
    }
  | Sequencer of {
      rollup_node_endpoint : string;
      sequencer_config : sequencer_config;
      sequencer_keys : string list;
      max_blueprints_lag : int option;
      max_blueprints_ahead : int option;
      max_blueprints_catchup : int option;
      catchup_cooldown : int option;
      dal_slots : int list option;
      sequencer_sunset_sec : int option;
    }
  | Sandbox of {
      sequencer_config : sequencer_config;
      network : string option;
      funded_addresses : string list;
      sequencer_keys : string list;
      michelson_hard_gas_limit_per_block : int option;
    }
  | Rpc of mode

type node_setup = {
  path : string;
  name : string;
  runner : Runner.t option;
  history_mode : history_mode option;
  data_dir : string option;
  config_file : string option;
  rpc_addr : string option;
  rpc_port : int;
  restricted_rpcs : string option;
  spawn_rpc : int option;
  websockets : bool;
  initial_kernel : string option;
  preimages_dir : string option;
  private_rpc_port : int option;
  tx_queue_max_lifespan : int option;
  tx_queue_max_size : int option;
  tx_queue_tx_per_addr_limit : int option;
}

type kernel_setup = {
  kernel : Kernel.t;
  l2_chain_ids : int list option;
  max_delayed_inbox_blueprint_length : int option;
  kernel_compat : string option;
  remove_whitelist : bool option;
  kernel_root_hash : string option;
  chain_id : int option;
  eth_bootstrap_balance : Wei.t option;
  eth_bootstrap_accounts : string list option;
  tez_bootstrap_balance : Tez.t option;
  tez_bootstrap_accounts : Account.key list option;
  tez_bootstrap_contracts : string list option;
  sequencer : string option;
  delayed_bridge : string option;
  ticketer : string option;
  administrator : string option;
  sequencer_governance : string option;
  kernel_governance : string option;
  kernel_security_governance : string option;
  minimum_base_fee_per_gas : Wei.t option;
  michelson_to_evm_gas_multiplier : int64 option;
  da_fee_per_byte : Wei.t option;
  delayed_inbox_timeout : int option;
  delayed_inbox_min_levels : int option;
  sequencer_pool_address : string option;
  maximum_allowed_ticks : int64 option;
  maximum_gas_per_transaction : int64 option;
  max_blueprint_lookahead_in_seconds : int64 option;
  set_account_code : (string * string) list option;
  enable_fa_bridge : bool option;
  enable_revm : bool option;
  enable_dal : bool option;
  dal_slots : int list option;
  dal_publishers_whitelist : string list option;
  disable_legacy_dal_signals : bool option;
  enable_fast_withdrawal : bool option;
  enable_fast_fa_withdrawal : bool option;
  enable_michelson_gas_refund : bool option;
  enable_stateful_accounts : bool option;
  enable_debug_precompiles : bool option;
  evm_version : Evm_version.t option;
  with_runtimes : Tezosx_runtime.t list option;
  tezosx_target_sunrise_levels : (Tezosx_runtime.t * int) list option;
  michelson_runtime_chain_id : string option;
}

let make_kernel_setup ?kernel ?l2_chain_ids ?max_delayed_inbox_blueprint_length
    ?kernel_compat ?remove_whitelist ?kernel_root_hash ?(chain_id = 1337)
    ?eth_bootstrap_balance
    ?(eth_bootstrap_accounts = eth_default_bootstrap_accounts)
    ?tez_bootstrap_balance ?tez_bootstrap_accounts ?tez_bootstrap_contracts
    ?sequencer ?delayed_bridge ?ticketer ?administrator ?sequencer_governance
    ?kernel_governance ?kernel_security_governance ?minimum_base_fee_per_gas
    ?michelson_to_evm_gas_multiplier ?da_fee_per_byte ?delayed_inbox_timeout
    ?delayed_inbox_min_levels ?sequencer_pool_address ?maximum_allowed_ticks
    ?maximum_gas_per_transaction ?max_blueprint_lookahead_in_seconds
    ?set_account_code ?enable_fa_bridge ?enable_revm ?enable_dal ?dal_slots
    ?dal_publishers_whitelist ?disable_legacy_dal_signals
    ?enable_fast_withdrawal ?enable_fast_fa_withdrawal
    ?enable_michelson_gas_refund ?enable_stateful_accounts
    ?enable_debug_precompiles ?evm_version ?with_runtimes
    ?tezosx_target_sunrise_levels ?michelson_runtime_chain_id () =
  let tez_bootstrap_accounts =
    match tez_bootstrap_accounts with
    | Some _ -> tez_bootstrap_accounts
    | None ->
        if Tezosx_runtime.(mem Tezos with_runtimes) then
          Some tez_default_bootstrap_accounts
        else Some []
  in
  {
    kernel = Option.value ~default:Kernel.Latest kernel;
    l2_chain_ids;
    max_delayed_inbox_blueprint_length;
    kernel_compat;
    remove_whitelist;
    kernel_root_hash;
    chain_id = Some chain_id;
    eth_bootstrap_balance;
    eth_bootstrap_accounts = Some eth_bootstrap_accounts;
    tez_bootstrap_balance;
    tez_bootstrap_accounts;
    tez_bootstrap_contracts;
    sequencer;
    delayed_bridge;
    ticketer;
    administrator;
    sequencer_governance;
    kernel_governance;
    kernel_security_governance;
    minimum_base_fee_per_gas;
    michelson_to_evm_gas_multiplier;
    da_fee_per_byte;
    delayed_inbox_timeout;
    delayed_inbox_min_levels;
    sequencer_pool_address;
    maximum_allowed_ticks;
    maximum_gas_per_transaction;
    max_blueprint_lookahead_in_seconds;
    set_account_code;
    enable_fa_bridge;
    enable_revm;
    enable_dal;
    dal_slots;
    dal_publishers_whitelist;
    disable_legacy_dal_signals;
    enable_fast_withdrawal;
    enable_fast_fa_withdrawal;
    enable_michelson_gas_refund;
    enable_stateful_accounts;
    enable_debug_precompiles;
    evm_version;
    with_runtimes;
    tezosx_target_sunrise_levels;
    michelson_runtime_chain_id;
  }

module Per_level_map = Map.Make (Int)

let daemon_default_colors =
  Log.Color.[|FG.green; FG.yellow; FG.cyan; FG.magenta|]

module Parameters = struct
  type persistent_state = {
    arguments : string list;
    mutable pending_ready : unit option Lwt.u list;
    mutable last_injected_level : int;
    mutable pending_blueprint_injected : unit option Lwt.u list Per_level_map.t;
    mutable last_applied_level : int;
    mutable pending_blueprint_applied : unit option Lwt.u list Per_level_map.t;
    mutable last_finalized_level : int;
    mutable pending_blueprint_finalized :
      unit option Lwt.u list Per_level_map.t;
    mode : mode;
    mutable history : history_mode option;
    data_dir : string;
    config_file : string option;
    rpc_addr : string;
    rpc_port : int;
    websockets : bool;
    runner : Runner.t option;
    restricted_rpcs : string option;
    spawn_rpc : int option;
    initial_kernel : string option;
    preimages_dir : string option;
    private_rpc_port : int option;
    tx_queue_max_lifespan : int option;
    tx_queue_max_size : int option;
    tx_queue_tx_per_addr_limit : int option;
  }

  type session_state = {mutable ready : bool}

  let base_default_name = "evm_node"

  let default_colors = daemon_default_colors
end

open Parameters
include Daemon.Make (Parameters)

let mode t = t.persistent_state.mode

let is_sequencer t =
  match t.persistent_state.mode with
  | Sequencer _ | Sandbox _ -> true
  | Observer _ | Rpc _ -> false

let is_observer t =
  match t.persistent_state.mode with
  | Sequencer _ | Sandbox _ | Rpc _ -> false
  | Observer _ -> true

let initial_kernel t = t.persistent_state.initial_kernel

let can_apply_blueprint t =
  match t.persistent_state.mode with
  | Sequencer _ | Sandbox _ | Observer _ -> true
  | Rpc _ -> false

let connection_arguments ?rpc_addr ?rpc_port ?runner () =
  let rpc_port =
    match rpc_port with None -> Port.fresh () | Some port -> port
  in
  let rpc_host =
    match rpc_addr with Some addr -> addr | None -> Runner.address runner
  in
  let rpc_addr_arg =
    match (rpc_addr, runner) with
    | None, None -> []
    | None, Some _ -> ["--rpc-addr"; Unix.(string_of_inet_addr inet_addr_any)]
    | Some addr, _ -> ["--rpc-addr"; addr]
  in
  (["--rpc-port"; string_of_int rpc_port] @ rpc_addr_arg, rpc_host, rpc_port)

let trigger_ready sc_node value =
  let pending = sc_node.persistent_state.pending_ready in
  sc_node.persistent_state.pending_ready <- [] ;
  List.iter (fun pending -> Lwt.wakeup_later pending value) pending

let trigger_blueprint_injected evm_node level =
  let pending = evm_node.persistent_state.pending_blueprint_injected in
  let pending_for_level = Per_level_map.find_opt level pending in
  evm_node.persistent_state.last_injected_level <- level ;
  evm_node.persistent_state.pending_blueprint_injected <-
    Per_level_map.remove level pending ;
  List.iter (fun pending -> Lwt.wakeup_later pending (Some ()))
  @@ Option.value ~default:[] pending_for_level

let trigger_blueprint_finalized evm_node level =
  let pending = evm_node.persistent_state.pending_blueprint_finalized in
  let pending_for_level = Per_level_map.find_opt level pending in
  evm_node.persistent_state.last_finalized_level <- level ;
  evm_node.persistent_state.pending_blueprint_finalized <-
    Per_level_map.remove level pending ;
  List.iter (fun pending -> Lwt.wakeup_later pending (Some ()))
  @@ Option.value ~default:[] pending_for_level

let trigger_blueprint_applied evm_node level =
  let pending = evm_node.persistent_state.pending_blueprint_applied in
  let pending_for_level = Per_level_map.find_opt level pending in
  evm_node.persistent_state.last_applied_level <- level ;
  evm_node.persistent_state.pending_blueprint_applied <-
    Per_level_map.remove level pending ;
  List.iter (fun pending -> Lwt.wakeup_later pending (Some ()))
  @@ Option.value ~default:[] pending_for_level

let set_ready evm_node =
  (match evm_node.status with
  | Not_running -> ()
  | Running status -> status.session_state.ready <- true) ;
  trigger_ready evm_node (Some ())

let event_ready_name = "is_ready.v0"

let event_blueprint_injected_name = "blueprint_injection.v0"

let event_blueprint_finalized_name =
  "evm_events_follower_upstream_blueprint_applied.v0"

let event_blueprint_applied_name = "blueprint_application.v0"

let handle_is_ready_event (evm_node : t) {name; value = _; timestamp = _} =
  if name = event_ready_name then set_ready evm_node else ()

let handle_blueprint_injected_event (evm_node : t) {name; value; timestamp = _}
    =
  if name = event_blueprint_injected_name then
    trigger_blueprint_injected evm_node JSON.(value |> as_int)
  else ()

let handle_blueprint_finalized_event (evm_node : t) {name; value; timestamp = _}
    =
  if name = event_blueprint_finalized_name then
    trigger_blueprint_finalized evm_node JSON.(value |-> "level" |> as_int)
  else ()

let handle_blueprint_applied_event (evm_node : t) {name; value; timestamp = _} =
  if name = event_blueprint_applied_name then
    trigger_blueprint_applied evm_node
    @@ JSON.(
         match value |-> "level" |> as_int_opt with
         | Some i -> i (* in devmode. To delete at next upgrade *)
         | None -> value |> as_int (* in prod *))
  else ()

let resolve_or_timeout ?(timeout = 30.) evm_node ~name promise =
  let res = ref None in
  let promise =
    let* result = promise in
    res := Some result ;
    unit
  in
  let* () = Lwt.pick [promise; Lwt_unix.sleep timeout] in
  match !res with
  | Some v -> return v
  | None -> Test.fail "Timeout waiting for %s of %s" name evm_node.name

let wait_for_event ?timeout evm_node ~event f =
  resolve_or_timeout ?timeout evm_node ~name:event @@ wait_for evm_node event f

let raise_terminated_when_none ?where evm_node ~event promise =
  let* res = promise in
  match res with
  | Some x -> return x
  | None ->
      raise (Terminated_before_event {daemon = evm_node.name; event; where})

let wait_for_event_listener ?timeout evm_node ~event promise =
  resolve_or_timeout ?timeout evm_node ~name:event
  @@ raise_terminated_when_none evm_node ~event promise

let wait_for_ready ?timeout evm_node =
  match evm_node.status with
  | Running {session_state = {ready = true; _}; _} -> unit
  | Not_running | Running {session_state = {ready = false; _}; _} ->
      let promise, resolver = Lwt.task () in
      evm_node.persistent_state.pending_ready <-
        resolver :: evm_node.persistent_state.pending_ready ;
      wait_for_event_listener ?timeout evm_node ~event:event_ready_name promise

let wait_for_blueprint_finalized ?timeout evm_node level =
  match evm_node.status with
  | Running {session_state = {ready = true; _}; _}
    when is_sequencer evm_node || is_observer evm_node ->
      let current_level = evm_node.persistent_state.last_finalized_level in
      if level <= current_level then unit
      else
        let promise, resolver = Lwt.task () in
        evm_node.persistent_state.pending_blueprint_finalized <-
          Per_level_map.update
            level
            (fun pending -> Some (resolver :: Option.value ~default:[] pending))
            evm_node.persistent_state.pending_blueprint_finalized ;
        wait_for_event_listener
          ?timeout
          evm_node
          ~event:event_blueprint_finalized_name
          promise
  | Running {session_state = {ready = true; _}; _} ->
      failwith "EVM node is not a stateful node"
  | Not_running | Running {session_state = {ready = false; _}; _} ->
      failwith "EVM node is not ready"

let wait_for_observer_finalized_level ?timeout evm_node level =
  wait_for_event
    ?timeout
    evm_node
    ~event:"evm_context_observer_applied_finalized_levels.v0"
  @@ fun json ->
  let found_level = JSON.(json |> as_string |> int_of_string) in
  if found_level >= level then Some () else None

let wait_for_blueprint_injected ?timeout evm_node level =
  match evm_node.status with
  | Running {session_state = {ready = true; _}; _} when is_sequencer evm_node ->
      let current_level = evm_node.persistent_state.last_injected_level in
      if level <= current_level then unit
      else
        let promise, resolver = Lwt.task () in
        evm_node.persistent_state.pending_blueprint_injected <-
          Per_level_map.update
            level
            (fun pending -> Some (resolver :: Option.value ~default:[] pending))
            evm_node.persistent_state.pending_blueprint_injected ;
        wait_for_event_listener
          ?timeout
          evm_node
          ~event:event_blueprint_injected_name
          promise
  | Running {session_state = {ready = true; _}; _} ->
      failwith "EVM node is not a sequencer"
  | Not_running | Running {session_state = {ready = false; _}; _} ->
      failwith "EVM node is not ready"

let wait_for_blueprint_applied ?timeout evm_node level =
  match evm_node.status with
  | Running {session_state = {ready = true; _}; _}
    when can_apply_blueprint evm_node ->
      let current_level = evm_node.persistent_state.last_applied_level in
      if level <= current_level then unit
      else
        let promise, resolver = Lwt.task () in
        evm_node.persistent_state.pending_blueprint_applied <-
          Per_level_map.update
            level
            (fun pending -> Some (resolver :: Option.value ~default:[] pending))
            evm_node.persistent_state.pending_blueprint_applied ;
        wait_for_event_listener
          ?timeout
          evm_node
          ~event:event_blueprint_applied_name
          promise
  | Running {session_state = {ready = true; _}; _} ->
      Format.ksprintf
        failwith
        "EVM node %s cannot apply blueprints"
        evm_node.name
  | Not_running | Running {session_state = {ready = false; _}; _} ->
      Format.ksprintf failwith "EVM node %s is not ready" evm_node.name

let wait_for_blueprint_invalid_applied evm_node =
  wait_for_event evm_node ~event:"blueprint_invalid_applied.v0" @@ fun _ ->
  Some ()

let wait_for_blueprint_injected_on_dal ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"blueprint_injection_on_DAL.v0"
  @@ JSON.(
       fun json ->
         let level = json |-> "level" |> as_int in
         let nb_chunks = json |-> "nb_chunks" |> as_int in
         Some (level, nb_chunks))

let wait_for_signal_signed ?timeout evm_node =
  let open JSON in
  let as_slot_index_and_published_level json =
    (json |-> "slot_index" |> as_int, json |-> "published_level" |> as_int)
  in
  wait_for_event ?timeout evm_node ~event:"signal_publisher_signal_signed.v0"
  @@ JSON.(
       fun json ->
         let smart_rollup_address =
           json |-> "smart_rollup_address" |> as_string
         in
         let signals = json |-> "signals" |> as_list in
         Some
           ( smart_rollup_address,
             List.map as_slot_index_and_published_level signals ))

let wait_for_rollup_node_follower_disabled ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"rollup_node_follower_disabled.v0"
  @@ Fun.const (Some ())

let wait_for_flush_delayed_inbox ?timeout ?level evm_node =
  wait_for_event ?timeout evm_node ~event:"flush_delayed_inbox.v0"
  @@ fun json ->
  let found_level = JSON.(json |-> "level" |> as_int) in
  match level with
  | Some level when level = found_level -> Some found_level
  | None -> Some found_level
  | Some _ -> None

let wait_for_blueprint_invalid ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"blueprint_invalid.v0"
  @@ Fun.const (Some ())

let wait_for_predownload_kernel ?timeout evm_node ~root_hash =
  wait_for_event ?timeout evm_node ~event:"predownload_kernel.v0" @@ fun json ->
  json |> JSON.as_string |> fun hash ->
  if root_hash = hash then Some () else None

let wait_for_predownload_kernel_failed ?timeout evm_node ~root_hash =
  wait_for_event ?timeout evm_node ~event:"predownload_kernel_failed.v0"
  @@ fun json ->
  let event_root_hash = JSON.(json |-> "version" |> as_string) in
  if root_hash = event_root_hash then Some () else None

let wait_for_kernel_activation_dry_run ?timeout evm_node ~root_hash =
  wait_for_event ?timeout evm_node ~event:"kernel_activation_dry_run.v0"
  @@ fun json ->
  json |> JSON.as_string |> fun hash ->
  if root_hash = hash then Some () else None

let wait_for_kernel_activation_dry_run_failed ?timeout evm_node ~root_hash =
  wait_for_event ?timeout evm_node ~event:"kernel_activation_dry_run_failed.v0"
  @@ fun json ->
  json |> JSON.as_string |> fun hash ->
  if root_hash = hash then Some () else None

let wait_for_pending_upgrade ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"pending_upgrade.v0"
  @@ JSON.(
       fun json ->
         let root_hash = json |-> "root_hash" |> as_string in
         let timestamp = json |-> "timestamp" |> as_string in
         Some (root_hash, timestamp))

let wait_for_successful_upgrade ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"applied_upgrade.v0"
  @@ JSON.(
       fun json ->
         let root_hash = json |-> "root_hash" |> as_string in
         let level = json |-> "level" |> as_int in
         Some (root_hash, level))

let wait_for_pending_sequencer_upgrade ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"pending_sequencer_upgrade.v0"
  @@ JSON.(
       fun json ->
         let sequencer = json |-> "sequencer" |> as_string in
         let pool_address = json |-> "pool_address" |> as_string in
         let timestamp = json |-> "timestamp" |> as_string in
         Some (sequencer, pool_address, timestamp))

let wait_for_spawn_rpc_ready ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"spawn_rpc_is_ready.v0"
  @@ Fun.const (Some ())

let wait_for_drift_monitor_ready ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"drift_monitor_is_ready.v0"
  @@ Fun.const (Some ())

let wait_for_prevalidator_is_ready ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"prevalidator_is_ready.v0"
  @@ Fun.const (Some ())

let wait_for_import_finished ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"import_finished.v0"
  @@ Fun.const (Some ())

let wait_for_finished_exporting_snapshot ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"finished_exporting_snapshot.v0"
  @@ fun json ->
  let filename = JSON.(json |> as_string) in
  Some filename

let wait_for_block_producer_locked ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"block_producer_locked.v0"
  @@ Fun.const (Some ())

let wait_for_block_producer_tx_injected ?timeout evm_node =
  wait_for_event
    ?timeout
    evm_node
    ~event:"block_producer_transaction_injected.v0"
  @@ fun json ->
  let hash = JSON.(json |> as_string) in
  Some hash

let wait_for_retrying_connect ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"retrying_connect.v0"
  @@ Fun.const (Some ())

let wait_for_connection_acquired ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"connection_acquired.v0"
  @@ Fun.const (Some ())

let wait_for_trying_reconnection ?timeout evm_node =
  wait_for_event
    ?timeout
    evm_node
    ~event:"rollup_node_follower_trying_reconnection.v0"
  @@ Fun.const (Some ())

type delayed_transaction_kind = Deposit | Transaction | FaDeposit | Operation

let delayed_transaction_kind_of_string = function
  | "transaction" -> Transaction
  | "deposit" -> Deposit
  | "fa_deposit" -> FaDeposit
  | "operation" -> Operation
  | s -> Test.fail "%s is neither a transaction or deposit" s

let wait_for_rollup_node_follower_connection_acquired ?timeout evm_node =
  wait_for_event
    ?timeout
    evm_node
    ~event:"rollup_node_follower_connection_acquired.v0"
  @@ Fun.const (Some ())

type 'a evm_event_kind =
  | Kernel_upgrade : (string * Client.Time.t) evm_event_kind
  | Sequencer_upgrade : (string * Hex.t * Client.Time.t) evm_event_kind
  | Blueprint_applied : (int * string) evm_event_kind
  | New_delayed_transaction : (delayed_transaction_kind * string) evm_event_kind

let string_of_evm_event_kind : type a. a evm_event_kind -> string = function
  | Kernel_upgrade -> "kernel_upgrade"
  | Sequencer_upgrade -> "sequencer_upgrade"
  | Blueprint_applied -> "blueprint_applied"
  | New_delayed_transaction -> "new_delayed_transaction"

let parse_evm_event_kind : type a. a evm_event_kind -> JSON.t -> a option =
 fun kind json ->
  let open JSON in
  match kind with
  | Kernel_upgrade -> (
      match as_list (json |-> "event") with
      | [hash; timestamp] ->
          let hash = as_string hash in
          let timestamp = as_string timestamp |> Client.Time.of_notation_exn in
          Some (hash, timestamp)
      | _ ->
          Test.fail
            ~__LOC__
            "invalid json for the evm event kind kernel upgrade")
  | Sequencer_upgrade -> (
      match as_list (json |-> "event") with
      | [hash; pool_address; timestamp] ->
          let hash = as_string hash in
          let pool_address = as_string pool_address |> Hex.of_string in
          let timestamp = as_string timestamp |> Client.Time.of_notation_exn in
          Some (hash, pool_address, timestamp)
      | _ ->
          Test.fail
            ~__LOC__
            "invalid json for the evm event kind sequencer upgrade")
  | Blueprint_applied -> (
      match as_list (json |-> "event") with
      | [number; hash] ->
          let number = as_int number in
          let hash = as_string hash in
          Some (number, hash)
      | _ ->
          Test.fail
            ~__LOC__
            "invalid json for the evm event kind blueprint applied")
  | New_delayed_transaction -> (
      match as_list_opt (json |-> "event") with
      | Some [kind; hash; _raw] ->
          let kind = delayed_transaction_kind_of_string (as_string kind) in
          let hash = as_string hash in
          Some (kind, hash)
      | _ ->
          Test.fail
            ~__LOC__
            "invalid json for the evm event kind new delayed transaction")

let wait_for_evm_event ?timeout event ?(check = parse_evm_event_kind event)
    evm_node =
  wait_for_event ?timeout evm_node ~event:"evm_events_new_event.v0"
  @@ JSON.(
       fun json ->
         let found_event_kind = json |-> "kind" |> as_string in
         let expected_event_kind = string_of_evm_event_kind event in
         if expected_event_kind = found_event_kind then check json else None)

let wait_for_shutdown_event ?(can_terminate = false) evm_node =
  let shutdown_event = "shutting_down.v0" in
  Lwt.catch
    (fun () ->
      wait_for evm_node shutdown_event @@ fun json ->
      JSON.(json |> as_int |> Option.some |> Option.some))
    (function
      | Terminated_before_event {event; _}
        when event = shutdown_event && can_terminate ->
          Lwt.return_none
      | exn -> Lwt.reraise exn)

let wait_for_diverged evm_node =
  wait_for evm_node "evm_events_follower_diverged.v0" @@ fun json ->
  let open JSON in
  let level = json |-> "level" |> as_int in
  let expected_hash = json |-> "expected_hash" |> as_string in
  let found_hash = json |-> "found_hash" |> as_string in
  Some (level, expected_hash, found_hash)

let wait_for_assemble_block_diverged ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"assemble_block_diverged.v0"
  @@ fun json ->
  let level = JSON.(json |> as_int) in
  Some level

let wait_for_reset evm_node =
  wait_for evm_node "evm_context_reset_at_level.v0" @@ fun _json -> Some ()

let wait_for_missing_blueprint evm_node =
  wait_for evm_node "evm_events_follower_missing_blueprint.v0" @@ fun json ->
  let open JSON in
  let level = json |-> "level" |> as_int in
  let expected_hash = json |-> "expected_hash" |> as_string in
  Some (level, expected_hash)

let wait_for_rollup_node_ahead evm_node =
  wait_for evm_node "evm_events_follower_rollup_node_ahead.v0" @@ fun json ->
  let open JSON in
  let level = json |> as_int in
  Some level

let wait_for_tx_queue_add_transaction ?timeout ?hash evm_node =
  wait_for_event ?timeout evm_node ~event:"tx_queue_add_transaction.v0"
  @@ fun json ->
  let found_hash = JSON.(json |> as_string) in
  match hash with
  | Some hash -> if found_hash = hash then Some found_hash else None
  | None -> Some found_hash

let wait_for_tx_queue_transaction_confirmed ?timeout ?hash evm_node =
  wait_for_event ?timeout evm_node ~event:"tx_queue_transaction_confirmed.v0"
  @@ fun json ->
  let found_hash = JSON.(json |> as_string) in
  match hash with
  | Some hash -> if found_hash = hash then Some found_hash else None
  | None -> Some found_hash

let wait_for_tx_queue_transaction_dropped ?timeout ?hash evm_node =
  wait_for_event ?timeout evm_node ~event:"tx_queue_transaction_dropped.v0"
  @@ fun json ->
  let found_hash = JSON.(json |> as_string) in
  match hash with
  | Some hash -> if found_hash = hash then Some found_hash else None
  | None -> Some found_hash

let wait_for_tx_queue_injecting_transaction ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"tx_queue_injecting_transaction.v0"
  @@ fun json -> JSON.(json |> as_int |> Option.some)

let wait_for_tx_queue_cleared ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"tx_queue_cleared.v0"
  @@ Fun.const (Some ())

let wait_for_block_producer_rejected_transaction ?timeout ?hash evm_node =
  wait_for_event
    ?timeout
    evm_node
    ~event:"block_producer_transaction_rejected.v0"
  @@ fun json ->
  let found_hash = JSON.(json |-> "tx_hash" |> as_string) in
  let reason = JSON.(json |-> "error" |> as_string) in
  match hash with
  | Some hash -> if found_hash = hash then Some reason else None
  | None -> Some reason

let wait_for_split ?level evm_node =
  wait_for_event evm_node ~event:"evm_context_gc_split.v0" @@ fun json ->
  let event_level = JSON.(json |-> "level" |> as_int) in
  match level with
  | Some level -> if event_level = level then Some event_level else None
  | None -> Some event_level

let wait_for_gc_finished ?gc_level ?head_level evm_node =
  wait_for_event evm_node ~event:"evm_context_gc_finished.v0" @@ fun json ->
  let event_gc_level = JSON.(json |-> "gc_level" |> as_int) in
  let event_head_level = JSON.(json |-> "head_level" |> as_int) in
  match (gc_level, head_level) with
  | Some gc_level, Some head_level ->
      if event_gc_level = gc_level && head_level = event_head_level then
        Some (event_gc_level, gc_level)
      else None
  | Some gc_level, None ->
      if event_gc_level = gc_level then Some (event_gc_level, gc_level)
      else None
  | None, Some head_level ->
      if event_gc_level = head_level then Some (event_gc_level, event_gc_level)
      else None
  | None, None -> Some (event_gc_level, event_gc_level)

type processed_l1_level = {l1_level : int; finalized_blueprint : int}

let wait_for_processed_l1_level ?timeout ?level evm_node =
  wait_for_event ?timeout evm_node ~event:"evm_context_processed_l1_level.v0"
  @@ fun json ->
  let l1_level = JSON.(json |-> "level" |> as_int) in
  let finalized_blueprint = JSON.(json |-> "finalized_blueprint" |> as_int) in
  let res = {l1_level; finalized_blueprint} in
  match level with
  | None -> Some res
  | Some level -> if level = l1_level then Some res else None

let wait_for_start_history_mode ?history_mode evm_node =
  wait_for_event evm_node ~event:"evm_context_start_history_mode.v0"
  @@ fun json ->
  let event_history_mode = JSON.as_string json in
  match history_mode with
  | Some history_mode ->
      if history_mode = event_history_mode then Some history_mode
      else
        Test.fail
          "Started with wrong history mode (expected: %s; current %s)"
          history_mode
          event_history_mode
  | None -> Some event_history_mode

let wait_for_blueprint_catchup ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"blueprint_catchup.v0" @@ fun json ->
  let open JSON in
  let min = json |-> "min" |> as_int in
  let max = json |-> "max" |> as_int in
  Some (min, max)

let wait_for_blueprint_injection_failure ?timeout ?level evm_node =
  wait_for_event ?timeout evm_node ~event:"blueprint_injection_failure.v0"
  @@ fun json ->
  match level with
  | Some expected_level ->
      let open JSON in
      if json |-> "level" |> as_int = expected_level then Some () else None
  | None -> Some ()

let wait_for_next_block_info ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"next_block_info.v0" @@ fun json ->
  Some JSON.(json |-> "timestamp" |> as_string)

let wait_for_ic_reset ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"evm_context_ic_reset.v0"
  @@ fun _json -> Some ()

let wait_for_ic_reset_unexpected_level ?timeout evm_node =
  wait_for_event
    ?timeout
    evm_node
    ~event:"evm_context_ic_reset_unexpected_level.v0"
  @@ fun _json -> Some ()

let wait_for_ic_execute_skipped ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"evm_context_ic_execute_skipped.v0"
  @@ fun _json -> Some ()

let wait_for_inclusion ?timeout ?hash evm_node =
  wait_for_event ?timeout evm_node ~event:"inclusion.v0" @@ fun json ->
  let found_hash = JSON.(json |-> "txn_hash" |> as_string) in
  match hash with
  | Some expected_hash ->
      if String.equal expected_hash found_hash then Some found_hash else None
  | None -> Some found_hash

let wait_for_single_tx_execution_done ?timeout evm_node =
  wait_for_event ?timeout evm_node ~event:"single_tx_execution_done.v0"
  @@ fun json -> Some (JSON.as_string json)

let make_setup ?(path = Uses.path Constant.octez_evm_node) ?name ?runner
    ?history_mode ?data_dir ?config_file ?rpc_addr ?rpc_port ?restricted_rpcs
    ?spawn_rpc ?(websockets = false) ?initial_kernel ?preimages_dir
    ?(private_rpc_port = Port.fresh ()) ?tx_queue_max_lifespan
    ?tx_queue_max_size ?tx_queue_tx_per_addr_limit () =
  let rpc_port = Option.value ~default:(Port.fresh ()) rpc_port in
  let name = Option.value ~default:(fresh_name ()) name in
  {
    path;
    name;
    runner;
    history_mode;
    data_dir;
    config_file;
    rpc_addr;
    rpc_port;
    restricted_rpcs;
    spawn_rpc;
    websockets;
    initial_kernel;
    preimages_dir;
    private_rpc_port = Some private_rpc_port;
    tx_queue_max_lifespan;
    tx_queue_max_size;
    tx_queue_tx_per_addr_limit;
  }

let create ?(node_setup = make_setup ()) ~mode () =
  let arguments, rpc_addr, rpc_port =
    connection_arguments
      ?rpc_addr:node_setup.rpc_addr
      ~rpc_port:node_setup.rpc_port
      ?runner:node_setup.runner
      ()
  in
  let mode_prefix =
    match mode with
    | Sequencer _ -> "sequencer_"
    | Sandbox _ -> "sandbox_"
    | Observer _ -> "observer_"
    | Rpc _ -> "rpc_"
  in
  let name = mode_prefix ^ node_setup.name in
  let data_dir = Option.value ~default:(Temp.dir name) node_setup.data_dir in
  let evm_node =
    create
      ~path:node_setup.path
      ~name
      {
        arguments;
        pending_ready = [];
        last_injected_level = 0;
        pending_blueprint_injected = Per_level_map.empty;
        last_applied_level = 0;
        pending_blueprint_applied = Per_level_map.empty;
        last_finalized_level = 0;
        pending_blueprint_finalized = Per_level_map.empty;
        mode;
        history = node_setup.history_mode;
        data_dir;
        config_file = node_setup.config_file;
        rpc_addr;
        rpc_port;
        websockets = node_setup.websockets;
        restricted_rpcs = node_setup.restricted_rpcs;
        runner = node_setup.runner;
        spawn_rpc = node_setup.spawn_rpc;
        initial_kernel = node_setup.initial_kernel;
        preimages_dir = node_setup.preimages_dir;
        private_rpc_port = node_setup.private_rpc_port;
        tx_queue_max_lifespan = node_setup.tx_queue_max_lifespan;
        tx_queue_max_size = node_setup.tx_queue_max_size;
        tx_queue_tx_per_addr_limit = node_setup.tx_queue_tx_per_addr_limit;
      }
  in
  evm_node

let name evm_node = evm_node.name

let rpc_port evm_node = evm_node.persistent_state.rpc_port

let private_rpc_port evm_node = evm_node.persistent_state.private_rpc_port

let spawn_rpc evm_node = evm_node.persistent_state.spawn_rpc

let data_dir evm_node = evm_node.persistent_state.data_dir

let config_file evm_node = evm_node.persistent_state.config_file

let data_dir_arg evm_node = ["--data-dir"; evm_node.persistent_state.data_dir]

let config_file_arg evm_node =
  Cli_arg.optional_arg
    "config-file"
    Fun.id
    evm_node.persistent_state.config_file

let fund_args funded_addresses =
  List.fold_left
    (fun acc pk -> Cli_arg.optional_arg "fund" Fun.id (Some pk) @ acc)
    []
    funded_addresses

(* assume a valid config for the given command and uses new latest run
   command format. *)
let run_args evm_node =
  let shared_args =
    config_file_arg evm_node @ data_dir_arg evm_node
    @ evm_node.persistent_state.arguments
  in
  let initial_kernel = evm_node.persistent_state.initial_kernel in
  let sequencer_args {genesis_timestamp; wallet_dir; _} =
    Cli_arg.optional_arg
      "genesis-timestamp"
      (fun timestamp ->
        Client.time_of_timestamp timestamp |> Client.Time.to_notation)
      genesis_timestamp
    @ Cli_arg.optional_arg "wallet-dir" Fun.id wallet_dir
  in
  let mode_args =
    match evm_node.persistent_state.mode with
    | Sequencer {sequencer_config; _} ->
        ["run"; "sequencer"]
        @ Cli_arg.optional_arg "initial-kernel" Fun.id initial_kernel
        @ sequencer_args sequencer_config
    | Sandbox
        {
          sequencer_config;
          network;
          funded_addresses;
          sequencer_keys;
          michelson_hard_gas_limit_per_block;
        } ->
        let sequencer_keys =
          List.map (fun s -> ["--sequencer-key"; s]) sequencer_keys
          |> List.flatten
        in
        ["run"; "sandbox"]
        @ Cli_arg.optional_arg "kernel" Fun.id initial_kernel
        @ Cli_arg.optional_arg "network" Fun.id network
        @ sequencer_keys
        @ sequencer_args sequencer_config
        @ fund_args funded_addresses
        @ Cli_arg.optional_arg
            "michelson-hard-gas-limit-per-block"
            string_of_int
            michelson_hard_gas_limit_per_block
    | Observer _ ->
        ["run"; "observer"]
        @ Cli_arg.optional_arg "initial-kernel" Fun.id initial_kernel
    | Rpc _ -> ["experimental"; "run"; "rpc"]
  in
  mode_args @ shared_args

let run ?(wait = true) ?(end_test_on_failure = false) ?(extra_arguments = [])
    evm_node =
  on_event evm_node (handle_is_ready_event evm_node) ;
  on_event evm_node (handle_blueprint_injected_event evm_node) ;
  on_event evm_node (handle_blueprint_applied_event evm_node) ;
  on_event evm_node (handle_blueprint_finalized_event evm_node) ;
  let on_terminate (status : Unix.process_status) =
    (* Cancel all event listeners. *)
    trigger_ready evm_node None ;
    let pending_blueprint_injected =
      evm_node.persistent_state.pending_blueprint_injected
    in
    evm_node.persistent_state.pending_blueprint_injected <- Per_level_map.empty ;
    Per_level_map.iter
      (fun _ pending_list ->
        List.iter (fun pending -> Lwt.wakeup_later pending None) pending_list)
      pending_blueprint_injected ;
    let pending_blueprint_applied =
      evm_node.persistent_state.pending_blueprint_applied
    in
    evm_node.persistent_state.pending_blueprint_applied <- Per_level_map.empty ;
    Per_level_map.iter
      (fun _ pending_list ->
        List.iter (fun pending -> Lwt.wakeup_later pending None) pending_list)
      pending_blueprint_applied ;
    let pending_blueprint_finalized =
      evm_node.persistent_state.pending_blueprint_finalized
    in
    evm_node.persistent_state.pending_blueprint_finalized <- Per_level_map.empty ;
    Per_level_map.iter
      (fun _ pending_list ->
        List.iter (fun pending -> Lwt.wakeup_later pending None) pending_list)
      pending_blueprint_finalized ;
    match status with
    | WEXITED 100 when end_test_on_failure ->
        Test.fail "%s exited unexpectedly" evm_node.name
    | _ -> unit
  in
  let env =
    match Sys.getenv_opt "RUST_LOG" with
    | Some _ -> None
    | None ->
        Some
          String_map.(
            singleton
              "RUST_LOG"
              "octez_evm_node_wasm_runtime::write_debug=trace")
  in
  let* () =
    run
      ?env
      ?runner:evm_node.persistent_state.runner
      ~event_level:`Debug
      evm_node
      {ready = false}
      (run_args evm_node @ extra_arguments)
      ~on_terminate
  in
  let* () =
    if wait then
      let* () = wait_for_ready evm_node
      and* () =
        match evm_node.persistent_state.spawn_rpc with
        | None -> unit
        | Some _ -> wait_for_spawn_rpc_ready evm_node
      in
      unit
    else unit
  in
  unit

let spawn_command evm_node args =
  Process.spawn
    ~name:evm_node.name
    ~color:evm_node.color
    ?runner:evm_node.persistent_state.runner
    evm_node.path
  @@ args

let spawn_run ?(extra_arguments = []) evm_node =
  spawn_command evm_node (run_args evm_node @ extra_arguments)

(** [update_or_create_json ~origin key f json] is equivalent to
    [JSON.update key f json] but [json] can be [Null] in which case an
    object is created *)
let update_or_create_json ~origin key f json =
  JSON.update
    key
    (fun json ->
      let json =
        if JSON.is_null json then JSON.annotate ~origin (`O []) else json
      in
      f json)
    json

module Config_file = struct
  let json_put ~name value_json json =
    JSON.put
      (name, JSON.annotate ~origin:"evm_node.config_patch" @@ value_json)
      json

  let conditional_json_put ~name cond value_json json =
    if cond then json_put ~name value_json json else json

  let conditional_json_put_default ~name cond value_json ~default json =
    json_put ~name (if cond then value_json else default) json

  let optional_json_put ~name v f json =
    match v with None -> json | Some v -> json_put ~name (f v) json

  let filename evm_node =
    match evm_node.persistent_state.config_file with
    | Some config_file -> config_file
    | None -> Filename.concat evm_node.persistent_state.data_dir "config.json"

  let read evm_node =
    match evm_node.persistent_state.runner with
    | None -> Lwt.return (JSON.parse_file (filename evm_node))
    | Some runner ->
        let* content =
          Process.spawn ~runner "cat" [filename evm_node]
          |> Process.check_and_read_stdout
        in
        JSON.parse ~origin:"Evm_node.config_file.read" content |> Lwt.return

  let write node config =
    match node.persistent_state.runner with
    | None -> Lwt.return (JSON.encode_to_file (filename node) config)
    | Some runner ->
        let content = JSON.encode config in
        let cmd =
          Runner.Shell.(
            redirect_stdout (cmd [] "echo" [content]) (filename node))
        in
        let cmd, args = Runner.wrap_with_ssh runner cmd in
        Process.run cmd args

  let update node update =
    let* config = read node in
    let config = update config in
    write node config

  let json_update_experimental_feature f config =
    update_or_create_json
      ~origin:"config_update"
      "experimental_features"
      f
      config

  let update_experimental_feature evm_node
      (experimental_config_update : JSON.t -> JSON.t) =
    update evm_node
    @@ json_update_experimental_feature experimental_config_update
end

let spawn_init_config_minimal ?data_dir ?config_file
    ?(path = Uses.(path Constant.octez_evm_node)) ?(extra_arguments = []) () =
  Process.spawn ~name:"evm_node_init_config" path
  @@ ["init"; "config"]
  @ Cli_arg.optional_arg "data-dir" Fun.id data_dir
  @ Cli_arg.optional_arg "config-file" Fun.id config_file
  @ extra_arguments

let spawn_init_config ?(extra_arguments = []) evm_node =
  let ps = evm_node.persistent_state in
  let shared_args =
    data_dir_arg evm_node @ config_file_arg evm_node @ ps.arguments
    @ Cli_arg.optional_arg "restricted-rpcs" Fun.id ps.restricted_rpcs
    @ Cli_arg.optional_arg
        "history"
        (function
          | Archive -> "archive"
          | Rolling n -> sf "rolling:%d" n
          | Full n -> sf "full:%d" n
          | Seed n -> sf "seed:%d" n)
        ps.history
    @ Cli_arg.optional_switch "ws" ps.websockets
    @ Cli_arg.optional_arg "preimages-dir" Fun.id ps.preimages_dir
    @ Cli_arg.optional_arg "private-rpc-port" string_of_int ps.private_rpc_port
    @ Cli_arg.optional_arg
        "tx-pool-timeout-limit"
        string_of_int
        ps.tx_queue_max_lifespan
    @ Cli_arg.optional_arg "tx-pool-max-txs" string_of_int ps.tx_queue_max_size
    @ Cli_arg.optional_arg
        "tx-pool-tx-per-addr-limit"
        string_of_int
        ps.tx_queue_tx_per_addr_limit
  in
  let time_between_blocks_fmt = function
    | Nothing -> "none"
    | Time_between_blocks f -> Format.sprintf "%.3f" f
  in
  (* Common args from sequencer_config *)
  let sequencer_args {time_between_blocks; max_number_of_chunks; wallet_dir; _}
      =
    Cli_arg.optional_arg
      "time-between-blocks"
      time_between_blocks_fmt
      time_between_blocks
    @ Cli_arg.optional_arg
        "max-number-of-chunks"
        string_of_int
        max_number_of_chunks
    @ Cli_arg.optional_arg "wallet-dir" Fun.id wallet_dir
  in
  let mode_args =
    match ps.mode with
    | Rpc _ ->
        Tezt.Test.fail
          ~__LOC__
          "An rpc node should not have a config initialisation"
    | Sequencer
        {
          rollup_node_endpoint;
          sequencer_config;
          sequencer_keys;
          max_blueprints_lag;
          max_blueprints_ahead;
          max_blueprints_catchup;
          catchup_cooldown;
          dal_slots;
          sequencer_sunset_sec;
        } ->
        let sequencer_keys_args =
          List.map (fun s -> ["--sequencer-key"; s]) sequencer_keys
          |> List.flatten
        in
        sequencer_keys_args
        @ ["--rollup-node-endpoint"; rollup_node_endpoint]
        @ Cli_arg.optional_arg
            "maximum-blueprints-lag"
            string_of_int
            max_blueprints_lag
        @ Cli_arg.optional_arg
            "maximum-blueprints-ahead"
            string_of_int
            max_blueprints_ahead
        @ Cli_arg.optional_arg
            "maximum-blueprints-catch-up"
            string_of_int
            max_blueprints_catchup
        @ Cli_arg.optional_arg
            "catch-up-cooldown"
            string_of_int
            catchup_cooldown
        @ sequencer_args sequencer_config
        @ Cli_arg.optional_arg
            "dal-slots"
            (fun l -> String.concat "," (List.map string_of_int l))
            dal_slots
        @ Cli_arg.optional_arg "sunset-sec" string_of_int sequencer_sunset_sec
    | Sandbox {sequencer_config; sequencer_keys; _} ->
        let sequencer_keys_args =
          List.map (fun s -> ["--sequencer-key"; s]) sequencer_keys
          |> List.flatten
        in
        sequencer_keys_args
        @ [
            (* This argument is not necessary for the sandbox mode, however,
           the init configuration needs it. *)
            "--rollup-node-endpoint";
            "http://dummyvalue:8932";
          ]
        @ sequencer_args sequencer_config
    | Observer {rollup_node_endpoint; evm_node_endpoint} ->
        ["--evm-node-endpoint"; evm_node_endpoint]
        @ (match rollup_node_endpoint with
          | Some endpoint -> ["--rollup-node-endpoint"; endpoint]
          | None -> ["--dont-track-rollup-node"])
        @ Cli_arg.optional_switch "fail-on-divergence" true
  in
  spawn_command evm_node @@ ["init"; "config"] @ mode_args @ shared_args
  @ extra_arguments

let rpc_endpoint ?(local = false) ?(private_ = false) (evm_node : t) =
  let addr, port, path =
    let host =
      if local then Constant.default_host
      else Runner.address evm_node.persistent_state.runner
    in
    if private_ then
      match evm_node.persistent_state.private_rpc_port with
      | Some private_rpc_port -> (host, private_rpc_port, "/private")
      | None -> Test.fail "%s doesn't have a private RPC server" evm_node.name
    else (host, evm_node.persistent_state.rpc_port, "")
  in
  Format.sprintf "http://%s:%d%s" addr port path

let rpc_endpoint_record ?(local = false) (evm_node : t) =
  let host =
    if local then Constant.default_host
    else Runner.address evm_node.persistent_state.runner
  in
  let port = evm_node.persistent_state.rpc_port in
  Endpoint.make ~host ~scheme:"http" ~port ()

let endpoint = rpc_endpoint ?local:None

type rpc_server = Resto | Dream

let patch_config_with_experimental_feature
    ?(drop_duplicate_when_injection = false)
    ?(blueprints_publisher_order_enabled = false) ?(next_wasm_runtime = true)
    ?rpc_server ?spawn_rpc ?periodic_snapshot_path ?l2_chains
    ?preconfirmation_stream_enabled ?compact_receipt_encoding () =
  let open Config_file in
  json_update_experimental_feature @@ fun json ->
  conditional_json_put
    drop_duplicate_when_injection
    ~name:"drop_duplicate_on_injection"
    (`Bool true)
    json
  |> conditional_json_put
       blueprints_publisher_order_enabled
       ~name:"blueprints_publisher_order_enabled"
       (`Bool true)
  |> conditional_json_put
       next_wasm_runtime
       ~name:"next_wasm_runtime"
       (`Bool true)
  |> optional_json_put ~name:"rpc_server" rpc_server (function
       | Resto -> `String "resto"
       | Dream -> `String "dream")
  |> optional_json_put spawn_rpc ~name:"spawn_rpc" (fun port ->
         `O [("protected_port", `Float (float_of_int port))])
  |> optional_json_put
       ~name:"periodic_snapshot_path"
       periodic_snapshot_path
       (fun path -> `String path)
  |> optional_json_put ~name:"l2_chains" l2_chains (fun l2_chains ->
         `A
           (List.map
              (fun {l2_chain_id; l2_chain_family; _} ->
                `O
                  [
                    ("chain_id", `String (string_of_int l2_chain_id));
                    ("chain_family", `String l2_chain_family);
                  ])
              l2_chains))
  |> optional_json_put
       preconfirmation_stream_enabled
       ~name:"preconfirmation_stream_enabled"
       (fun bool -> `Bool bool)
  |> optional_json_put
       compact_receipt_encoding
       ~name:"compact_receipt_encoding"
       (fun bool -> `Bool bool)

let patch_config_websockets_if_enabled ?max_message_length
    ?(monitor_heartbeat = true) ?rate_limit =
  JSON.update "websockets" @@ fun json ->
  if JSON.is_null json then json
  else
    let open Config_file in
    optional_json_put
      max_message_length
      ~name:"max_message_length"
      (fun max -> `Float (float_of_int max))
      json
    (* Monitor websocket connections with frequent heartbeats and small timeout
       for the tests. *)
    |> conditional_json_put_default
         monitor_heartbeat
         ~name:"monitor_heartbeat"
         (`O [("ping_interval", `Float 0.5); ("ping_timeout", `Float 2.)])
         ~default:(`String "disabled")
    |> optional_json_put rate_limit ~name:"rate_limit" Fun.id

let patch_config_gc ?history_mode ?max_levels_per_block json =
  let json =
    Config_file.optional_json_put
      ~name:"history"
      history_mode
      (function
        | Archive -> `String "archive"
        | Rolling retention -> `String (Format.sprintf "rolling:%d" retention)
        | Full retention -> `String (Format.sprintf "full:%d" retention)
        | Seed retention -> `String (Format.sprintf "seed:%d" retention))
      json
  in
  match max_levels_per_block with
  | None -> json
  | Some max_levels ->
      update_or_create_json
        ~origin:"evm_node.config_patch"
        "gc"
        (Config_file.json_put
           ~name:"max_levels_per_block"
           (`Float (float_of_int max_levels)))
        json

let init ?patch_config ?node_setup ~mode ?end_test_on_failure ?extra_arguments
    () =
  let evm_node = create ?node_setup ~mode () in
  let* () = Process.check @@ spawn_init_config evm_node in
  let* () =
    match patch_config with
    | Some patch_config -> Config_file.update evm_node patch_config
    | None -> unit
  in
  let* () =
    match evm_node.persistent_state.spawn_rpc with
    | Some port ->
        Config_file.(
          update_experimental_feature evm_node
          @@ json_put
               ~name:"spawn_rpc"
               (`O [("protected_port", `Float (float_of_int port))]))
    | None -> return ()
  in
  let* () = run ?extra_arguments ?end_test_on_failure evm_node in
  return evm_node

let init_from_rollup_node_data_dir ?(omit_delayed_tx_events = false) evm_node
    rollup_node =
  let rollup_node_data_dir = Sc_rollup_node.data_dir rollup_node in
  let process =
    spawn_command
      evm_node
      (["init"; "from"; "rollup"; "node"; rollup_node_data_dir]
      @ data_dir_arg evm_node @ config_file_arg evm_node
      @ Cli_arg.optional_switch "omit-delayed-tx-events" omit_delayed_tx_events
      )
  in
  Process.check process

type request = {method_ : string; parameters : JSON.u}

let request_to_JSON {method_; parameters} : JSON.u =
  `O
    ([
       ("jsonrpc", `String "2.0");
       ("method", `String method_);
       ("id", `String "0");
     ]
    @ if parameters == `Null then [] else [("params", parameters)])

let build_request request =
  request_to_JSON request |> JSON.annotate ~origin:"evm_node"

let batch_requests requests =
  `A (List.map request_to_JSON requests) |> JSON.annotate ~origin:"evm_node"

(* We keep both encoding (with a single object or an array of objects) and both
   function on purpose, to ensure both encoding are supported by the server. *)
let call_evm_rpc ?(private_ = false) evm_node request =
  let endpoint = endpoint ~private_ evm_node in
  Curl.post ~name:("curl#" ^ evm_node.name) endpoint (build_request request)
  |> Runnable.run

let batch_evm_rpc ?(private_ = false) evm_node requests =
  let endpoint = endpoint ~private_ evm_node in
  let* json =
    Curl.post ~name:("curl#" ^ evm_node.name) endpoint (batch_requests requests)
    |> Runnable.run
  in
  return (JSON.as_list json)

let open_websocket ?(private_ = false) evm_node =
  let kind = if private_ then "private" else "public" in
  Websocket.connect
    ~name:(String.concat "_" ["ws"; kind; evm_node.name])
    (endpoint ~private_ evm_node ^ "/ws")

let call_evm_websocket websocket request =
  Websocket.send_recv websocket (build_request request)

let batch_evm_websocket websocket requests =
  let* l =
    Lwt_list.map_s
      (fun r -> Websocket.send websocket (build_request r))
      requests
  in
  Lwt_list.map_s (fun () -> Websocket.recv websocket) l

let jsonrpc ?websocket ?private_ evm_node =
  match websocket with
  | None -> call_evm_rpc ?private_ evm_node
  | Some ws -> call_evm_websocket ws

let batch_jsonrpc ?websocket ?private_ evm_node =
  match websocket with
  | None -> batch_evm_rpc ?private_ evm_node
  | Some ws -> batch_evm_websocket ws

let extract_result json = JSON.(json |-> "result")

let extract_error_message json = JSON.(json |-> "error" |-> "message")

let fetch_contract_code evm_node contract_address =
  let* code =
    call_evm_rpc
      evm_node
      {
        method_ = "eth_getCode";
        parameters = `A [`String contract_address; `String "latest"];
      }
  in
  return (extract_result code |> JSON.as_string)

let upgrade_payload ~root_hash ~activation_timestamp =
  let args =
    [
      "make";
      "upgrade";
      "payload";
      "with";
      "root";
      "hash";
      root_hash;
      "at";
      "activation";
      "timestamp";
      activation_timestamp;
    ]
  in
  let process = Process.spawn (Uses.path Constant.octez_evm_node) @@ args in
  let* payload = Process.check_and_read_stdout process in
  let payload =
    String.split_on_char '\n' (String.trim payload) |> List.rev |> List.hd
  in
  return (String.trim payload)

let reset evm_node ~l2_level =
  let args =
    ["reset"; "at"; string_of_int l2_level; "--force"] @ data_dir_arg evm_node
  in
  let process = Process.spawn evm_node.path @@ args in
  Process.check process

let spawn_compress_store evm_node =
  spawn_command evm_node (["compress"; "store"] @ data_dir_arg evm_node)

let compress_store evm_node = Process.check (spawn_compress_store evm_node)

let sequencer_upgrade_payload ?client ~public_key ~pool_address
    ~activation_timestamp () =
  let args =
    [
      "make";
      "sequencer";
      "upgrade";
      "payload";
      "with";
      "pool";
      "address";
      pool_address;
      "at";
      "activation";
      "timestamp";
      activation_timestamp;
      "for";
      public_key;
    ]
  in
  let process =
    Process.spawn (Uses.path Constant.octez_evm_node)
    @@ args
    @ Cli_arg.optional_arg
        "wallet-dir"
        Fun.id
        (Option.map Client.base_dir client)
  in
  let* payload = Process.check_and_read_stdout process in
  return (String.trim payload)

let debug_print_store_schemas ?(path = Uses.path Constant.octez_evm_node) ?hooks
    () =
  let args = ["debug"; "print"; "store"; "schemas"] in
  let process = Process.spawn ?hooks path @@ args in
  Process.check process

let man ?(path = Uses.path Constant.octez_evm_node) ?hooks () =
  let args = ["man"; "-v"; "3"] in
  let process = Process.spawn ?hooks path @@ args in
  Process.check process

let describe_config ?(path = Uses.path Constant.octez_evm_node) ?hooks () =
  let args = ["describe"; "config"] in
  let process = Process.spawn ?hooks path @@ args in
  Process.check process

let chunk_data ~rollup_address ?sequencer_key ?timestamp ?parent_hash ?number
    ?client data =
  let args = "chunk" :: "data" :: data in
  let sequencer =
    match sequencer_key with
    | None -> []
    | Some key -> ["--as-blueprint"; "--sequencer-key"; key]
  in
  let rollup_address = ["--rollup-address"; Fun.id rollup_address] in
  let timestamp = Cli_arg.optional_arg "timestamp" Fun.id timestamp in
  let parent_hash = Cli_arg.optional_arg "parent-hash" Fun.id parent_hash in
  let number = Cli_arg.optional_arg "number" string_of_int number in
  let process =
    Process.spawn (Uses.path Constant.octez_evm_node)
    @@ args @ rollup_address @ sequencer @ timestamp @ parent_hash @ number
    @ Cli_arg.optional_arg
        "wallet-dir"
        Fun.id
        (Option.map Client.base_dir client)
  in
  let* output = Process.check_and_read_stdout process in
  (* `tl` will remove the first line `Chunked_transactions :` *)
  let chunks = String.split_on_char '\n' (String.trim output) |> List.tl in
  return chunks

let patch_kernel evm_node path =
  match evm_node.status with
  | Running _ -> Test.fail "Cannot patch the kernel of a running node"
  | Not_running ->
      let args =
        [
          "patch";
          "kernel";
          "with";
          path;
          "--force";
          "--data-dir";
          data_dir evm_node;
        ]
      in
      let process = Process.spawn (Uses.path Constant.octez_evm_node) @@ args in
      Process.check process

let patch_state evm_node ~key ~value =
  match evm_node.status with
  | Running _ -> Test.fail "Cannot patch the state of a running node"
  | Not_running ->
      let args =
        [
          "patch";
          "state";
          "at";
          key;
          "with";
          value;
          "--data-dir";
          data_dir evm_node;
          "--force";
        ]
      in
      let process = Process.spawn (Uses.path Constant.octez_evm_node) @@ args in
      Process.check process

let execute_single_transaction evm_node ~raw_tx =
  let* _response =
    call_evm_rpc
      ~private_:true
      evm_node
      {method_ = "executeSingleTransaction"; parameters = `A [`String raw_tx]}
  in
  unit

let snapshot_store () =
  (* Use a single common snapshot store for all snapshots. *)
  Temp.dir "snapshots_store"

let snapshot_cmd desync args =
  if not desync then ["snapshot"] @ args
  else
    ["experimental"; "snapshot"]
    @ args
    @ ["--snapshot-store"; snapshot_store ()]

let export_snapshot =
  let cpt = ref 0 in
  fun ?(compress_on_the_fly = false) ~desync evm_node ->
    incr cpt ;
    let dir = Tezt.Temp.dir "evm_snapshots" in
    let snapshot_file = (dir // "evm-snapshot-nb%r-%l.") ^ string_of_int !cpt in
    let args =
      snapshot_cmd
        desync
        ([
           "export";
           "--data-dir";
           data_dir evm_node;
           "--snapshot-file";
           snapshot_file;
         ]
        @ Cli_arg.optional_switch
            "compress-on-the-fly"
            ((not desync) && compress_on_the_fly))
    in
    let process = spawn_command evm_node args in
    let parse process =
      let* output = Process.check_and_read_stdout process in
      match output =~* rex "Snapshot exported to ([^\n]*)" with
      | None -> Test.fail "Snapshot export failed"
      | Some filename -> return filename
    in
    Runnable.{value = process; run = parse}

let import_snapshot ?(force = false) ~desync evm_node ~snapshot_file =
  let args =
    snapshot_cmd
      desync
      (["import"; snapshot_file; "--data-dir"; data_dir evm_node]
      @ Cli_arg.optional_switch "force" force)
  in
  let process = spawn_command evm_node args in
  Runnable.{value = process; run = Process.check}

let snapshot_info ~desync ~snapshot_file =
  let cmd = snapshot_cmd desync ["info"; snapshot_file] in
  let process = Process.spawn (Uses.path Constant.octez_evm_node) cmd in
  Runnable.{value = process; run = Process.check_and_read_stdout}

let wait_termination (evm_node : t) =
  match evm_node.status with
  | Not_running -> unit
  | Running {process; _} ->
      let* _status = Process.wait process in
      unit

let ten_years_in_seconds = 3600 * 24 * 365 * 10 |> Int64.of_int

let make_kernel_installer_config (kernel_setup : kernel_setup) ~output () =
  let set_account_code =
    List.concat_map
      (fun (address, code) ->
        ["--set-code"; Format.sprintf "%s,%s" address code])
      (Option.value ~default:[] kernel_setup.set_account_code)
  in
  let l2_chain_ids =
    List.concat_map
      (fun l2_chain_id -> ["--l2-chain-id"; string_of_int l2_chain_id])
      (Option.value ~default:[] kernel_setup.l2_chain_ids)
  in
  let with_runtimes =
    let target_levels =
      Option.value ~default:[] kernel_setup.tezosx_target_sunrise_levels
    in
    List.concat_map
      (fun runtime ->
        let arg =
          match List.assoc_opt runtime target_levels with
          | None -> Tezosx_runtime.to_string runtime
          | Some level ->
              Format.sprintf "%s:%d" (Tezosx_runtime.to_string runtime) level
        in
        ["--with-runtime"; arg])
      (Option.value ~default:[] kernel_setup.with_runtimes)
  in
  let cmd =
    ["make"; "kernel"; "installer"; "config"; output]
    @ Cli_arg.optional_arg
        "max-delayed-inbox-blueprint-length"
        Int.to_string
        kernel_setup.max_delayed_inbox_blueprint_length
    @ Cli_arg.optional_arg "kernel-compat" Fun.id kernel_setup.kernel_compat
    @ Cli_arg.optional_switch
        "remove-whitelist"
        (Option.value ~default:false kernel_setup.remove_whitelist)
    @ Cli_arg.optional_arg
        "kernel-root-hash"
        Fun.id
        kernel_setup.kernel_root_hash
    @ Cli_arg.optional_arg "chain-id" string_of_int kernel_setup.chain_id
    @ l2_chain_ids
    @ Cli_arg.optional_arg "sequencer" Fun.id kernel_setup.sequencer
    @ Cli_arg.optional_arg "delayed-bridge" Fun.id kernel_setup.delayed_bridge
    @ Cli_arg.optional_arg "ticketer" Fun.id kernel_setup.ticketer
    @ Cli_arg.optional_arg "admin" Fun.id kernel_setup.administrator
    @ Cli_arg.optional_arg
        "sequencer-governance"
        Fun.id
        kernel_setup.sequencer_governance
    @ Cli_arg.optional_arg
        "kernel-governance"
        Fun.id
        kernel_setup.kernel_governance
    @ Cli_arg.optional_arg
        "kernel-security-governance"
        Fun.id
        kernel_setup.kernel_security_governance
    @ Cli_arg.optional_arg
        "minimum-base-fee-per-gas"
        Wei.to_string
        kernel_setup.minimum_base_fee_per_gas
    @ Cli_arg.optional_arg
        "michelson-to-evm-gas-multiplier"
        Int64.to_string
        kernel_setup.michelson_to_evm_gas_multiplier
    @ [
        "--da-fee-per-byte";
        Wei.to_string
          (Option.value ~default:Wei.zero kernel_setup.da_fee_per_byte);
      ]
    @ Cli_arg.optional_arg
        "delayed-inbox-timeout"
        string_of_int
        kernel_setup.delayed_inbox_timeout
    @ Cli_arg.optional_arg
        "delayed-inbox-min-levels"
        string_of_int
        kernel_setup.delayed_inbox_min_levels
    @ Cli_arg.optional_arg
        "sequencer-pool-address"
        Fun.id
        kernel_setup.sequencer_pool_address
    @ Cli_arg.optional_arg
        "maximum-allowed-ticks"
        Int64.to_string
        kernel_setup.maximum_allowed_ticks
    @ set_account_code
    @ Cli_arg.optional_arg
        "maximum-gas-per-transaction"
        Int64.to_string
        kernel_setup.maximum_gas_per_transaction
    @ [
        "--max-blueprint-lookahead-in-seconds";
        Int64.to_string
          (Option.value
             ~default:ten_years_in_seconds
             kernel_setup.max_blueprint_lookahead_in_seconds);
      ]
    @ Cli_arg.optional_switch
        "enable-fa-bridge"
        (Option.value ~default:false kernel_setup.enable_fa_bridge)
    @ Cli_arg.optional_switch
        "enable-revm"
        (Option.value ~default:false kernel_setup.enable_revm)
    @ Cli_arg.optional_switch
        "enable-michelson-gas-refund"
        (Option.value ~default:false kernel_setup.enable_michelson_gas_refund)
    @ Cli_arg.optional_switch
        "enable-stateful-accounts"
        (Option.value ~default:false kernel_setup.enable_stateful_accounts)
    @ Cli_arg.optional_switch
        "enable-dal"
        (Option.value ~default:false kernel_setup.enable_dal)
    @ Cli_arg.optional_switch
        "enable-fast-withdrawal"
        (Option.value ~default:false kernel_setup.enable_fast_withdrawal)
    @ Cli_arg.optional_switch
        "enable-fast-fa-withdrawal"
        (Option.value ~default:false kernel_setup.enable_fast_fa_withdrawal)
    @ Cli_arg.optional_arg
        "dal-slots"
        (fun l -> String.concat "," (List.map string_of_int l))
        kernel_setup.dal_slots
    @ Cli_arg.optional_arg
        "dal-publishers-whitelist"
        (fun l -> String.concat "," l)
        kernel_setup.dal_publishers_whitelist
    @ Cli_arg.optional_switch
        "disable-legacy-dal-signals"
        (Option.value ~default:false kernel_setup.disable_legacy_dal_signals)
    @ Cli_arg.optional_arg
        "eth-bootstrap-balance"
        Wei.to_string
        kernel_setup.eth_bootstrap_balance
    @ Cli_arg.optional_arg
        "evm-version"
        Evm_version.to_string
        kernel_setup.evm_version
    @ (match kernel_setup.eth_bootstrap_accounts with
      | None -> []
      | Some eth_bootstrap_accounts ->
          List.concat_map
            (fun account -> ["--eth-bootstrap-account"; account])
            eth_bootstrap_accounts)
    @ Cli_arg.optional_arg
        "tez-bootstrap-balance"
        Tez.to_string
        kernel_setup.tez_bootstrap_balance
    @ (match kernel_setup.tez_bootstrap_accounts with
      | None -> []
      | Some tez_bootstrap_accounts ->
          List.concat_map
            (fun account ->
              ["--tez-bootstrap-account"; account.Account.public_key])
            tez_bootstrap_accounts)
    @ (match kernel_setup.tez_bootstrap_contracts with
      | None -> []
      | Some tez_bootstrap_contracts ->
          List.flatten
          @@ List.map
               (fun tez_bootstrap_contract ->
                 ["--tez-bootstrap-contract"; tez_bootstrap_contract])
               tez_bootstrap_contracts)
    @ Cli_arg.optional_arg
        "michelson-runtime-chain-id"
        Fun.id
        kernel_setup.michelson_runtime_chain_id
    @ Cli_arg.optional_switch
        "enable-debug-precompiles"
        (Option.value ~default:false kernel_setup.enable_debug_precompiles)
    @ with_runtimes
  in
  let process = Process.spawn (Uses.path Constant.octez_evm_node) cmd in
  Runnable.{value = process; run = Process.check}

let make_l2_kernel_installer_config ?kernel_compat ?chain_id ?chain_family
    ?eth_bootstrap_balance ?tez_bootstrap_balance ?eth_bootstrap_accounts
    ?tez_bootstrap_accounts ?tez_bootstrap_contracts ?minimum_base_fee_per_gas
    ?michelson_to_evm_gas_multiplier ?(da_fee_per_byte = Wei.zero)
    ?sequencer_pool_address ?maximum_gas_per_transaction
    ?(set_account_code = []) ?world_state_path ~output () =
  let set_account_code =
    List.flatten
    @@ List.map
         (fun (address, code) ->
           ["--set-code"; Format.sprintf "%s,%s" address code])
         set_account_code
  in
  let cmd =
    ["make"; "l2"; "kernel"; "installer"; "config"; output]
    @ Cli_arg.optional_arg "kernel-compat" Fun.id kernel_compat
    @ Cli_arg.optional_arg "l2-chain-id" string_of_int chain_id
    @ Cli_arg.optional_arg "l2-chain-family" Fun.id chain_family
    @ Cli_arg.optional_arg
        "minimum-base-fee-per-gas"
        Wei.to_string
        minimum_base_fee_per_gas
    @ Cli_arg.optional_arg
        "michelson-to-evm-gas-multiplier"
        Int64.to_string
        michelson_to_evm_gas_multiplier
    @ Cli_arg.optional_arg "world-state-path" Fun.id world_state_path
    @ ["--da-fee-per-byte"; Wei.to_string da_fee_per_byte]
    @ Cli_arg.optional_arg
        "sequencer-pool-address"
        Fun.id
        sequencer_pool_address
    @ set_account_code
    @ Cli_arg.optional_arg
        "maximum-gas-per-transaction"
        Int64.to_string
        maximum_gas_per_transaction
    @ Cli_arg.optional_arg
        "eth-bootstrap-balance"
        Wei.to_string
        eth_bootstrap_balance
    @ Cli_arg.optional_arg
        "tez-bootstrap-balance"
        Tez.to_string
        tez_bootstrap_balance
    @ (match tez_bootstrap_accounts with
      | None -> []
      | Some tez_bootstrap_accounts ->
          List.flatten
          @@ List.map
               (fun tez_bootstrap_account ->
                 [
                   "--tez-bootstrap-account";
                   tez_bootstrap_account.Account.public_key;
                 ])
               tez_bootstrap_accounts)
    @ (match tez_bootstrap_contracts with
      | None -> []
      | Some contracts ->
          List.flatten
          @@ List.map
               (fun contract -> ["--tez-bootstrap-contract"; contract])
               contracts)
    @
    match eth_bootstrap_accounts with
    | None -> []
    | Some eth_bootstrap_accounts ->
        List.flatten
        @@ List.map
             (fun eth_bootstrap_account ->
               ["--eth-bootstrap-account"; eth_bootstrap_account])
             eth_bootstrap_accounts
  in
  let process = Process.spawn (Uses.path Constant.octez_evm_node) cmd in
  Runnable.{value = process; run = Process.check}

let preimages_dir evm_node =
  Option.value
    ~default:(data_dir evm_node // "wasm_2_0_0")
    evm_node.persistent_state.preimages_dir

let list_metrics ?hooks () =
  let cmd = ["list"; "metrics"] in
  let process = Process.spawn ?hooks (Uses.path Constant.octez_evm_node) cmd in
  Process.check process

let list_events ?hooks ?level ?(json = false) () =
  let cmd =
    ["list"; "events"]
    @ Cli_arg.optional_arg "level" Fun.id level
    @ Cli_arg.optional_switch "json" json
  in
  let process = Process.spawn ?hooks (Uses.path Constant.octez_evm_node) cmd in
  Process.check process

let switch_history_mode evm_node history =
  let hist =
    match history with
    | Archive -> "archive"
    | Rolling n -> sf "rolling:%d" n
    | Full n -> sf "full:%d" n
    | Seed n -> sf "seed:%d" n
  in
  let args =
    ["switch"; "history"; "to"; hist; "--data-dir"; data_dir evm_node]
  in
  let run process =
    let* () = Process.check process in
    evm_node.persistent_state.history <- Some history ;
    unit
  in
  let process = spawn_command evm_node args in
  {Runnable.value = process; run}

let trace_block evm_node block_number =
  let process =
    spawn_command
      evm_node
      (["trace"; "block"; string_of_int block_number]
      @ ["--data-dir"; data_dir evm_node])
  in
  let parse process =
    let* stdout = Process.check_and_read_stdout process in
    return (JSON.parse ~origin:"trace block CLI" stdout |> JSON.as_list)
  in
  Runnable.{value = process; run = parse}

let flush_delayed_inbox ?config_file ?wallet_dir ?sequencer_key ?(exclude = [])
    ?(force = false) evm_node =
  let process =
    spawn_command
      evm_node
      (["flush"; "delayed"; "inbox"; "--data-dir"; data_dir evm_node]
      @ Cli_arg.optional_arg "config-file" Fun.id config_file
      @ Cli_arg.optional_arg "wallet-dir" Fun.id wallet_dir
      @ Cli_arg.optional_arg "sequencer-key" Fun.id sequencer_key
      @ List.concat_map (fun hash -> ["--exclude"; hash]) exclude
      @ Cli_arg.optional_switch "force" force)
  in
  Runnable.{value = process; run = Process.check}

let trace_transaction ?tracer evm_node tx_hash =
  let tracer_args =
    match tracer with Some t -> ["--tracer"; t] | None -> []
  in
  let process =
    spawn_command
      evm_node
      (["trace"; "transaction"; tx_hash]
      @ tracer_args
      @ ["--data-dir"; data_dir evm_node])
  in
  let parse process =
    let* stdout = Process.check_and_read_stdout process in
    return (JSON.parse ~origin:"trace transaction CLI" stdout)
  in
  Runnable.{value = process; run = parse}

let switch_sequencer_to_observer ~(old_sequencer : t) ~(new_sequencer : t) =
  let rollup_node_endpoint =
    match mode old_sequencer with
    | Sequencer {rollup_node_endpoint; _} -> Some rollup_node_endpoint
    | _ -> invalid_arg "Evm_node is not a sequencer"
  in
  {
    old_sequencer with
    name = "observer_sequencer_" ^ fresh_name ();
    persistent_state =
      {
        old_sequencer.persistent_state with
        mode =
          Observer
            {rollup_node_endpoint; evm_node_endpoint = endpoint new_sequencer};
      };
  }
