(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2023-2024 Functori <contact@functori.com>                   *)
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

(** [u16_to_bytes n] translate an int in a binary string of two bytes
    (little endian).
    NB: Ints greater than 2 bytes are truncated. *)
val u16_to_bytes : int -> string

(** [add_0x s] will add the hexa prefix `0x` before the given string. *)
val add_0x : string -> string

(** [hex_of_bytes bytes] is the hexadecimal form of [bytes], prefixed with
    [0x]. *)
val hex_of_bytes : bytes -> string

(** [remove_0x s] removes the [0x] prefix in [s] if it is present. *)
val remove_0x : string -> string

(** [evm_alias_of_tezos_address address] computes the EVM alias the
    kernel derives for a Tezos address, as a lowercase [0x]-prefixed hex
    string: for a tz1/tz2/tz3, the RFC-26051 recoverable alias (CREATE2
    address of the rescue-account clone of its key hash); otherwise the
    first 20 bytes of the Keccak-256 digest of the UTF-8 bytes of the
    b58check string. *)
val evm_alias_of_tezos_address : string -> string

(** [mapping_position key map_position] computes the storage position for
    a value in a mapping given its [key] and the position of the map
    itself.
    It computes this position as:
    [keccack(LeftPad32(key, 0), LeftPad32(map_position, 0))]
    as specified in
    https://ethereum.org/en/developers/docs/apis/json-rpc/#eth_getlogs
*)
val mapping_position : string -> int -> string

(** Transform an hexadecimal string to an integer using {!Z.of_bits}. *)
val hex_string_to_int : string -> int

(** [hex_256_of_int n] returns the H256 of [n]. *)
val hex_256_of_int : int -> string

(** [hex_256_of_address address] returns the H256 of [address]. *)
val hex_256_of_address : Eth_account.t -> string

val genesis_time : Ptime.t

val genesis_timestamp : Client.timestamp

val days : int -> Ptime.span

val get_timestamp : int -> string

(** [produce_block timestampt ~sc_rollup_node ~client] moves
    [evm_node] to the next L2 level. *)
val produce_block :
  ?timestamp:string -> Evm_node.t -> (int, Rpc.error) result Lwt.t

(** [check_header ~previous_header ~current_header] checks that two
    consecutive headers are consistent. *)
val check_header :
  previous_header:JSON.t ->
  current_header:JSON.t ->
  chain_id:int option ->
  current_timestamp:string option ->
  unit

(** [check_block_info
      ~previous_block_info
      ~current_block_info
      ~chain_id
      ~current_timestamp
      ~expected_operations] checks that two
    consecutive block's info are consistent. *)
val check_block_info :
  previous_block_info:JSON.t ->
  current_block_info:JSON.t ->
  chain_id:int option ->
  current_timestamp:string option ->
  expected_operations:string list list ->
  unit

(** [next_evm_level ~evm_node] moves [evm_node] to the next L2
    level. *)
val next_evm_level : evm_node:Evm_node.t -> unit Lwt.t

(** [check_chain_id ~expected_chain_id ~chain_id] checks that
    the value received for chain_id is correct using the appropriate
    type conversions. *)
val check_chain_id : expected_chain_id:int -> chain_id:string -> unit

(** Path to the directory containing sample inputs. *)
val kernel_inputs_path : string

(** [read_tx_from_file ()] reads a file containing 100 transactions.
    The list returned contains pairs of the shape [(tx_raw, tx_hash)].
*)
val read_tx_from_file : unit -> (string * string) list

(** [force_kernel_upgrade ~sc_rollup_address ~sc_rollup_node ~node
    ~client] produces the force kernel upgrade and sends it via the
    client. [sc_rollup_address] is expected to be the b58 address. *)
val force_kernel_upgrade :
  sc_rollup_address:string ->
  sc_rollup_node:Sc_rollup_node.t ->
  client:Client.t ->
  unit Lwt.t

(** [upgrade ~sc_rollup_node ~sc_rollup_address ~admin ~admin_contract
    ~client ~upgrade_to ~activation_timestamp ] prepares the kernel
    upgrade payload and sends it to the layer 1. Returns the root hash
    of the kernel preimages. *)
val upgrade :
  sc_rollup_node:Sc_rollup_node.t ->
  sc_rollup_address:string ->
  admin:string ->
  admin_contract:string ->
  client:Client.t ->
  upgrade_to:Uses.t ->
  activation_timestamp:string ->
  string Lwt.t

(** [check_block_consistency ~left ~right ?error_msg ~blocks ()]
    checks that the block hash of [left] and [right] are equal. Fails
    if they are not with [error_msg] *)
val check_block_consistency :
  left:Evm_node.t ->
  right:Evm_node.t ->
  ?error_msg:string ->
  block:[< `Latest | `Level of int32 | `Finalized] ->
  unit ->
  unit Lwt.t

(** Checks latest block using {!check_block_consistency}. *)
val check_head_consistency :
  left:Evm_node.t -> right:Evm_node.t -> ?error_msg:string -> unit -> unit Lwt.t

(** [rollup_level sc_rollup_node] returns the current level of the
    rollup node, or [None] if it has not processed any level yet. *)
val rollup_level : Sc_rollup_node.t -> (int32, Rpc.error) result Lwt.t

(** [check_rollup_head_consistency ~evm_node ~sc_rollup_node ?error_msg ()]
    checks that the latest block of [evm_node] and the block at the level
    of the rollup node are equal. Fails if they are not with [error_msg] *)
val check_rollup_head_consistency :
  evm_node:Evm_node.t ->
  sc_rollup_node:Sc_rollup_node.t ->
  ?error_msg:string ->
  unit ->
  unit Lwt.t

(** [sequencer_upgrade ~sc_rollup_address ~sequencer_admin
    ~sequencer_admin_contract ~client ~upgrade_to
    ~activation_timestamp] prepares the sequencer upgrade payload and
    sends it to the layer 1. *)
val sequencer_upgrade :
  sc_rollup_address:string ->
  sequencer_admin:string ->
  sequencer_governance_contract:string ->
  client:Client.t ->
  upgrade_to:string ->
  pool_address:string ->
  activation_timestamp:string ->
  unit Lwt.t

(** [bake_until ?__LOC__ ?timeout_in_blocks ?timeout ~bake ~result_f ()] bakes
    using function [bake] until the function [result_f] returns a
    value or fails if:
    - it takes more than [timeout] sec, 30. by default.
    - it takes more than [timeout_in_blocks] blocks to bake, 5 by default.
*)
val bake_until :
  ?__LOC__:string ->
  ?timeout_in_blocks:int ->
  ?timeout:float ->
  bake:(unit -> 'a Lwt.t) ->
  result_f:(unit -> 'b option Lwt.t) ->
  unit ->
  'b Lwt.t

(** [bake_until_sync ?timeout_in_blocks ?timeout ~sc_rollup_node ~sequencer
    ~client] bakes blocks until the rollup node is synced with
    evm_node. Uses {!bake_until}. [timeout] also bounds the wait for the
    rollup node to process each baked level (instead of the 30s of
    {!Rollup.next_rollup_node_level}), so that a single expensive level —
    e.g. one activating a kernel upgrade — does not fail the test early. *)
val bake_until_sync :
  ?__LOC__:string ->
  ?timeout_in_blocks:int ->
  ?timeout:float ->
  sc_rollup_node:Sc_rollup_node.t ->
  sequencer:Evm_node.t ->
  client:Client.t ->
  unit ->
  unit Lwt.t

(** [bake_until_blueprint_forced ?timeout_in_blocks ?timeout
    ~sc_rollup_node ~evm_node ~client] bakes blocks until a blueprint
    is forced by the kernel. *)
val bake_until_blueprint_forced :
  ?__LOC__:string ->
  ?timeout_in_blocks:int ->
  ?timeout:float ->
  sc_rollup_node:Sc_rollup_node.t ->
  evm_node:Evm_node.t ->
  client:Client.t ->
  unit ->
  unit Lwt.t

(** [wait_for_transaction_receipt ?count ~evm_node ~transaction_hash ()] takes a
    transaction_hash and returns only when the receipt is non null, or [count]
    blocks have passed and the receipt is still not available. *)
val wait_for_transaction_receipt :
  ?websocket:Websocket.t ->
  ?count:int ->
  evm_node:Evm_node.t ->
  transaction_hash:string ->
  unit ->
  Transaction.transaction_receipt Lwt.t

(** [wait_for_application ?time_between_blocks ~produce_block apply] returns
    only when the `apply` yields, or fails when [max_blocks] blocks (10 by
    default, produced with [produce_block], every [time_between_blocks] -- 5s by
    default, have passed. *)
val wait_for_application :
  ?time_between_blocks:float ->
  ?max_blocks:int ->
  produce_block:(unit -> ('a, Rpc.error) result Lwt.t) ->
  (unit -> 'b Lwt.t) ->
  'b Lwt.t

val wait_for_event :
  ?timeout:float ->
  ?levels:int ->
  'a Lwt.t ->
  sequencer:Evm_node.t ->
  sc_rollup_node:Sc_rollup_node.t ->
  client:Client.t ->
  error_msg:(unit Lwt.t, Format.formatter, unit, 'b) format4 ->
  'a Lwt.t

(** [batch_n_transactions ~evm_node raw_transactions] batches [raw_transactions]
    to the [evm_node] and returns the requests and transaction hashes. *)
val batch_n_transactions :
  ?websocket:Websocket.t ->
  evm_node:Evm_node.t ->
  string list ->
  (Evm_node.request list * string list) Lwt.t

(** [send_n_transactions ~sc_rollup_node ~evm_node ?wait_for_blocks
    raw_transactions] batches [raw_transactions] to the [evm_node] and waits
    until the first one is applied in a block and returns, or fails if it isn't
    applied after [wait_for_blocks] blocks. *)
val send_n_transactions :
  ?websocket:Websocket.t ->
  produce_block:(unit -> ('a, Rpc.error) result Lwt.t) ->
  evm_node:Evm_node.t ->
  ?wait_for_blocks:int ->
  string list ->
  (Evm_node.request list * Transaction.transaction_receipt * string list) Lwt.t

val default_bootstrap_account_balance : Wei.t

(** Returns the timestamp of the L1 head block. *)
val l1_timestamp : Client.t -> Tezos_base.Time.Protocol.t Lwt.t

(** [find_and_execute_withdrawal ~withdrawal_level ~commitment_period ~challenge_window
    ~sc_rollup_node ~sc_rollup_address ~client] bakes enough levels to have
    a commitment and cement it, then constructs outbox proof
    and executes the outbox message *)
val find_and_execute_withdrawal :
  ?outbox_lookup_depth:int ->
  withdrawal_level:int ->
  commitment_period:int ->
  challenge_window:int ->
  sc_rollup_node:Sc_rollup_node.t ->
  sc_rollup_address:string ->
  client:Client.t ->
  unit ->
  int Lwt.t

(** Runs a sequencer in mode sandbox, with no connection needed to a
    rollup node. Will setup bootstrap accounts by default, for activated
    runtimes (EVM is always active). *)
val init_sequencer_sandbox :
  ?maximum_gas_per_transaction:int64 ->
  ?genesis_timestamp:Client.timestamp ->
  ?tx_queue_max_lifespan:int ->
  ?tx_queue_max_size:int ->
  ?tx_queue_tx_per_addr_limit:int ->
  ?set_account_code:(string * string) list ->
  ?da_fee_per_byte:Wei.t ->
  ?minimum_base_fee_per_gas:Wei.t ->
  ?history_mode:Evm_node.history_mode ->
  ?patch_config:(JSON.t -> JSON.t) ->
  ?websockets:bool ->
  ?kernel:Kernel.t ->
  ?evm_version:Evm_version.t ->
  ?sequencer_pool_address:string ->
  ?chain_id:int ->
  ?time_between_blocks:float ->
  ?eth_bootstrap_accounts:string list ->
  ?tez_bootstrap_accounts:Account.key list ->
  ?sequencer_keys:Account.key list ->
  ?with_runtimes:Tezosx_runtime.t list ->
  ?enable_michelson_gas_refund:bool ->
  ?michelson_hard_gas_limit_per_block:int ->
  ?enable_debug_precompiles:bool ->
  ?enable_stateful_accounts:bool ->
  unit ->
  Evm_node.t Lwt.t

(** [send_transaction_to_sequencer send evm_node] sends the
    transaction using [send] and produces a block to include it. *)
val send_transaction_to_sequencer :
  ?timestamp:string -> (unit -> 'a Lwt.t) -> Evm_node.t -> 'a Lwt.t

(** [send_raw_transactions_to_sequencer ?timeout ~raw_txs sequencer] sends the
    signed transactions [raw_txs] (hexadecimal, without [0x]) to [sequencer] in
    order, and produces a block once the block producer of [sequencer] holds all
    of them. Returns the number of transactions of that block, and the hashes
    that [sequencer] gives for [raw_txs], in the order of [raw_txs].

    With instant confirmations, the block producer holds a transaction only
    once it is preconfirmed, and [eth_sendRawTransaction] can answer before
    that: the function then waits for the preconfirmation of each transaction,
    for at most [timeout] seconds each. Without [timeout], it waits for ever
    for a transaction that the block producer drops.

    Fails if [sequencer] refuses a transaction or a preconfirmation times out. *)
val send_raw_transactions_to_sequencer :
  ?timeout:float ->
  raw_txs:string list ->
  Evm_node.t ->
  (int * string list) Lwt.t

(** Run [octez-client transfer amount from giver to bridge --entrypoint deposit --arg '(Pair "sr_address" l2_address)']. *)
val deposit :
  ?env:string String_map.t ->
  ?hooks:Process.hooks ->
  ?log_output:bool ->
  ?endpoint:Client.endpoint ->
  ?wait:string ->
  ?burn_cap:Tez.t ->
  ?fee:Tez.t ->
  ?gas_limit:int ->
  ?safety_guard:int ->
  ?storage_limit:int ->
  ?counter:int ->
  ?simulation:bool ->
  ?force:bool ->
  ?expect_failure:bool ->
  amount:Tez.t ->
  giver:string ->
  sr_address:string ->
  bridge:string ->
  l2_address:string ->
  Client.t ->
  unit Lwt.t

(** [check_operations ~__LOC__ ~client ?endpoint ~block ~expected ()]
    fetches the list of hashes of the manager operations of [block]
    and check it's equal to [expected]. *)
val check_operations :
  __LOC__:string ->
  client:Client.t ->
  ?endpoint:Client.endpoint ->
  block:string ->
  expected:string list ->
  unit ->
  unit Lwt.t

(** [produce_block_and_wait_for ?timestamp ~sequencer n]
    Produces a block at [timestamp] and wait for
    blueprint [n] to be applied. *)
val produce_block_and_wait_for :
  ?timestamp:string -> sequencer:Evm_node.t -> int -> unit Lwt.t

val register_sandbox :
  __FILE__:string ->
  ?uses_client:bool ->
  ?kernel:Kernel.t ->
  ?tx_queue_tx_per_addr_limit:int ->
  title:string ->
  ?tez_bootstrap_accounts:Account.key list ->
  ?set_account_code:(string * string) list ->
  ?da_fee_per_byte:Wei.t ->
  ?minimum_base_fee_per_gas:Wei.t ->
  ?sequencer_pool_address:string ->
  tags:string list ->
  ?patch_config:(JSON.t -> JSON.t) ->
  ?websockets:bool ->
  ?sequencer_keys:Account.key list ->
  ?regression:bool ->
  ?with_runtimes:Tezosx_runtime.t list ->
  ?chain_id:int ->
  ?enable_michelson_gas_refund:bool ->
  ?enable_debug_precompiles:bool ->
  ?enable_stateful_accounts:bool ->
  ?time_between_blocks:float ->
  ?evm_version:Evm_version.t ->
  (Evm_node.t -> unit Lwt.t) ->
  unit

type sandbox_test = {sandbox : Evm_node.t; observer : Evm_node.t}

val register_sandbox_with_observer :
  __FILE__:string ->
  ?uses_client:bool ->
  ?kernel:Kernel.t ->
  ?tx_queue_tx_per_addr_limit:int ->
  title:string ->
  ?eth_bootstrap_accounts:string list ->
  ?tez_bootstrap_accounts:Account.key list ->
  ?set_account_code:(string * string) list ->
  ?da_fee_per_byte:Wei.t ->
  ?minimum_base_fee_per_gas:Wei.t ->
  tags:string list ->
  ?patch_config:(JSON.t -> JSON.t) ->
  ?fail_on_divergence:bool ->
  ?websockets:bool ->
  ?genesis_timestamp:Client.timestamp ->
  ?sequencer_keys:Account.key list ->
  ?with_runtimes:Tezosx_runtime.t list ->
  ?extra_uses:Uses.t list ->
  ?observer_extra_arguments:(unit -> string list) ->
  (sandbox_test -> unit Lwt.t) ->
  unit

(** Foreign endpoint of the tezlink RPC served by [evm_node]. *)
val tezlink_foreign_endpoint : Evm_node.t -> Endpoint.t

(** Endpoint of the tezlink RPC served by [evm_node], as a [Client.endpoint]. *)
val tezlink_endpoint : Evm_node.t -> Client.endpoint

(** Client initialised against the tezlink RPC served by [evm_node]. *)
val tezlink_client : Evm_node.t -> Client.t Lwt.t

(** [inject_op_and_produce_block ~client_tezlink ~sequencer op] injects [op]
    through [client_tezlink], produces a block on [sequencer], and returns
    [op] as the block holds it, with its receipt. Fails the test if the block
    does not hold [op]. *)
val inject_op_and_produce_block :
  client_tezlink:Client.t -> sequencer:Evm_node.t -> Operation.t -> JSON.t Lwt.t

(** Address of the gateway contract of the Michelson runtime, through which
    Michelson operations call the EVM runtime. *)
val gateway_address : string

(** [check_is_valid_signature ~__LOC__ evm_node ~alias ~hash signature expected]
    calls [isValidSignature] (EIP-1271) of [alias] on the latest block of
    [evm_node], with a [hash] of 32 bytes and the raw bytes of [signature].
    Fails the test unless the answer is the EIP-1271 magic value when
    [expected] is [true], and [0xffffffff] when it is [false]. *)
val check_is_valid_signature :
  __LOC__:string ->
  Evm_node.t ->
  alias:string ->
  hash:bytes ->
  bytes ->
  bool ->
  unit Lwt.t

(** Direct (non JSON-RPC) endpoints exposed by a sequencer node. *)
module Sequencer_rpc : sig
  (** [get_blueprint sequencer number] fetches the blueprint at level
      [number] from [sequencer]. *)
  val get_blueprint : Evm_node.t -> int64 -> JSON.t Lwt.t

  (** [get_smart_rollup_address sequencer] fetches the smart rollup address
      [sequencer] is configured with. *)
  val get_smart_rollup_address : Evm_node.t -> string Lwt.t
end

(** [get_rollup_kernel_version ~sc_rollup_node ()] reads the kernel version
    from the durable storage of [sc_rollup_node]. *)
val get_rollup_kernel_version :
  ?kernel:Kernel.t -> sc_rollup_node:Sc_rollup_node.t -> unit -> string Lwt.t

(** [check_kernel_version ~evm_node ~equal expected] checks that the kernel
    version reported by [evm_node] is [expected] when [equal], and that it
    differs from it otherwise. Returns the version. *)
val check_kernel_version :
  evm_node:Evm_node.t -> equal:bool -> string -> string Lwt.t

(** Base fee of the transactions hardcoded in the tests. *)
val base_fee_for_hardcoded_tx : Wei.t

(** A deliberately high DA fee, used to show it does not apply to the
    delayed inbox. *)
val arb_da_fee_for_delayed_inbox : Wei.t

(** [get_one_receipt_from_latest_or_fail evm_node] returns the receipt of the
    single transaction of the latest block, and fails if the block does not
    contain exactly one. *)
val get_one_receipt_from_latest_or_fail :
  Evm_node.t -> Transaction.transaction_receipt Lwt.t

(** [expect_failure msg k] fails with [msg] if [k ()] succeeds. *)
val expect_failure :
  (unit Lwt.t, Format.formatter, unit, 'a) format4 ->
  (unit -> 'b Lwt.t) ->
  unit Lwt.t

(** [trace_log_body log] is the (address, topics, data) triple of a callTracer
    trace log, lowercased for comparison against [eth_getLogs]. *)
val trace_log_body : JSON.t -> string * string list * string

(** [trace_frame_has_logs_field frame] tells whether a callTracer frame
    carries a [logs] field at all — geth omits it on reverted frames rather
    than emitting an empty list. *)
val trace_frame_has_logs_field : JSON.t -> bool

(** The address that emits the native-token transfer logs of Amsterdam. *)
val transfer_log_emitter : string

(** [transfer_log ~from ~to_ amount] is the (emitter, topics, data) triple, in
    lowercase, of the log an Amsterdam transfer of [amount] from [from] to
    [to_] emits. *)
val transfer_log :
  from:string -> to_:string -> Wei.t -> string * string list * string

(** [transfer_logs logs] is the (emitter, topics, data) triple, in lowercase,
    of each of the native-token transfer logs of [logs], in order. *)
val transfer_logs :
  Transaction.tx_log list -> (string * string list * string) list

(** [Protocol] extended with a [register_test] that fails at run time, to
    catch tests registering directly instead of going through
    [register_test] or [register_both]. Sequencer test files alias it with
    [module Protocol = Test_helpers.Protocol_no_direct_register]. *)
module Protocol_no_direct_register : sig
  include module type of Protocol
end

(** [deploy_evm_contract ~sequencer ~sender ~nonce ~init_code ()] deploys an
    EVM contract from [init_code], produces a block, and returns the deployed
    contract address.  Fails if the deployment transaction reverts or yields no
    contract address. *)
val deploy_evm_contract :
  sequencer:Evm_node.t ->
  sender:Eth_account.t ->
  nonce:int ->
  init_code:string ->
  unit ->
  string Lwt.t
