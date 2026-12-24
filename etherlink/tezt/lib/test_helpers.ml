(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2023 Functori <contact@functori.com>                        *)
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

open Sc_rollup_helpers

let u16_to_bytes n =
  let bytes = Bytes.make 2 'a' in
  Bytes.set_uint16_le bytes 0 n ;
  Bytes.to_string bytes

let leftPad32 s =
  let s = Durable_storage_path.no_0x s in
  let len = String.length s in
  String.make (64 - len) '0' ^ s

let add_0x s = "0x" ^ s

let hex_of_bytes bytes = add_0x (Hex.show (Hex.of_bytes bytes))

let remove_0x s =
  if String.starts_with ~prefix:"0x" s then String.sub s 2 (String.length s - 2)
  else s

let evm_alias_of_tezos_address address =
  let keccak s =
    Bytes.to_string
      (Tezos_crypto.Hacl.Hash.Keccak_256.digest (Bytes.of_string s))
  in
  let of_hex h = Hex.to_string (`Hex h) in
  (* RFC-26051: tz1/tz2/tz3 aliases are the CREATE2 address, through the
     Safe singleton factory, of the rescue-account clone of their key
     hash. Constants from tz-alias-recovery's [artifacts/frozen.json]. *)
  let recoverable =
    let open Tezos_crypto.Signature in
    match Public_key_hash.of_b58check_opt address with
    | Some (Ed25519 pkh) ->
        Some
          ( "fee60e905d91905df9cd6bf8153976e9d77d5051",
            Ed25519.Public_key_hash.to_string pkh )
    | Some (Secp256k1 pkh) ->
        Some
          ( "47c81e55f51344d80a8e85c2add86257b51ea3d2",
            Secp256k1.Public_key_hash.to_string pkh )
    | Some (P256 pkh) ->
        Some
          ( "894b62c61b208184b80fd72803811ba35d818112",
            P256.Public_key_hash.to_string pkh )
    | Some _ | None -> None
  in
  let alias =
    match recoverable with
    | Some (implementation, pkh) ->
        let initcode =
          of_hex
            ("733822d2fe3dce6ce4f4c7f274e2415fa3fae66c3e3b15601e57600080fd5b604180602a6000396000f3"
           ^ "363d3d373d3d3d363d73" ^ implementation
           ^ "5af43d82803e903d91602b57fd5bf3")
          ^ pkh
        in
        let create2 =
          keccak
            (of_hex
               ("ff" ^ "914d7fec6aac8cd542e72bca78b30650d45643d7"
              ^ "9b8bb449a3d23b110d8c46424ba9b40748ac28bc7b99b7422a272950e17bb1d8"
               )
            ^ keccak initcode)
        in
        String.sub create2 12 20
    | None -> String.sub (keccak address) 0 20
  in
  add_0x (Hex.show (Hex.of_string alias))

let mapping_position index map_position =
  Tezos_crypto.Hacl.Hash.Keccak_256.digest
    (Hex.to_bytes
       (`Hex (leftPad32 index ^ leftPad32 (string_of_int map_position))))
  |> Hex.of_bytes |> Hex.show |> add_0x

let hex_string_to_int x = `Hex x |> Hex.to_string |> Z.of_bits |> Z.to_int

let hex_256_of_int n = Printf.sprintf "%064x" n

let hex_256_of_address acc =
  let s = acc.Eth_account.address in
  (* strip 0x and convert to lowercase *)
  let n = String.length s in
  let s = String.lowercase_ascii @@ String.sub s 2 (n - 2) in
  (* prepend 24 leading zeros *)
  String.("0x" ^ make 24 '0' ^ s)

let genesis_time = Client.Time.of_notation_exn "2020-01-01T00:00:00Z"

let genesis_timestamp = Client.At genesis_time

let days n = Ptime.Span.of_int_s (n * 86400)

let get_timestamp i =
  Ptime.add_span genesis_time (days (i + 1))
  |> Option.get |> Client.Time.to_notation

let produce_block ?timestamp evm_node =
  match Evm_node.mode evm_node with
  | Sandbox _ | Sequencer _ -> Rpc.produce_block ?timestamp evm_node
  | _ -> assert false

let check_chain_id ~expected_chain_id ~chain_id =
  let expected_chain_id =
    let bytes = Bytes.create 4 in
    Bytes.set_int32_be bytes 0 @@ Int32.of_int expected_chain_id ;
    bytes |> Tezos_crypto.Hashed.Chain_id.of_bytes_exn
    |> Tezos_crypto.Hashed.Chain_id.to_b58check
  in
  Check.(
    (chain_id = expected_chain_id)
      string
      ~error_msg:"Expected %R as chain_id but got %L")

let check_header ~previous_header ~current_header ~chain_id ~current_timestamp =
  Check.(
    ((JSON.(current_header |-> "level" |> as_int)
     - JSON.(previous_header |-> "level" |> as_int))
    = 1)
      int)
    ~error_msg:
      "The difference in level between consecutive blocks should be %R but got \
       %L" ;

  Check.(
    (JSON.(previous_header |-> "hash") = JSON.(current_header |-> "predecessor"))
      json)
    ~error_msg:"Expected predecessor hash of current header to be %L but got %R" ;

  (match chain_id with
  | Some chain_id ->
      Check.(
        (JSON.(previous_header |-> "chain_id")
        = JSON.(current_header |-> "chain_id"))
          json)
        ~error_msg:
          "Expected blocks to be in the same chain, but the current block is \
           in chain %R, while the previous block is in chain %L" ;

      check_chain_id
        ~expected_chain_id:chain_id
        ~chain_id:JSON.(current_header |-> "chain_id" |> as_string)
  | _ -> ()) ;

  match current_timestamp with
  | Some current_timestamp ->
      Check.(
        (JSON.(current_header |-> "timestamp" |> as_string) = current_timestamp)
          string)
        ~error_msg:
          "Expected the timestamp of the current_block to be %R, but got %L"
  | _ -> ()

(* Block info contains a raw header that differs slightly from the header returned by
   the header RPC.
   We need to append the hash and chain_id fields to our raw_header so that the function
   check_header doesn't fail. *)
let block_info_to_header block_info =
  let raw_header = JSON.(block_info |-> "header") in
  let hash_raw_header = JSON.(put ("hash", block_info |-> "hash") raw_header) in
  let header =
    JSON.(put ("chain_id", block_info |-> "chain_id") hash_raw_header)
  in
  header

let check_block_info ~previous_block_info ~current_block_info ~chain_id
    ~current_timestamp ~expected_operations =
  let () =
    check_header
      ~previous_header:(block_info_to_header previous_block_info)
      ~current_header:(block_info_to_header current_block_info)
      ~chain_id
      ~current_timestamp
  in
  (* For now operations are converted to dummy string.
     We convert to string operations to use the Check module *)
  let operations =
    JSON.(
      current_block_info |-> "operations" |> as_list
      |> List.map (fun operations ->
             let ops = as_list operations in
             List.map as_string ops))
  in
  Check.((operations = expected_operations) (list (list string)))
    ~error_msg:"List of operations is expected to be empty for now"

let next_evm_level ~evm_node =
  match Evm_node.mode evm_node with
  | Sequencer _ | Sandbox _ ->
      let open Rpc.Syntax in
      let*@ _l2_level = produce_block evm_node in
      unit
  | Observer _ -> Test.fail "Cannot create a new level with an Observer node"
  | Rpc _ -> Test.fail "Cannot create a new level with a Rpc node"

let kernel_inputs_path = "etherlink/tezt/tests/evm_kernel_inputs"

let read_tx_from_file () =
  read_file (kernel_inputs_path ^ "/100-inputs-for-proxy")
  |> String.trim |> String.split_on_char '\n'
  |> List.map (fun line ->
         match String.split_on_char ' ' line with
         | [tx_raw; tx_hash] -> (tx_raw, tx_hash)
         | _ -> failwith "Unexpected tx_raw and tx_hash.")

let force_kernel_upgrade ~sc_rollup_address ~sc_rollup_node ~client =
  let force_kernel_upgrade_payload =
    (* Framed protocol tag. *)
    "\000"
    (* Smart rollup address bytes. *)
    ^ Tezos_crypto.Hashed.Smart_rollup_address.(
        of_b58check_exn sc_rollup_address |> to_string)
    ^
    (* Force kernel upgrade tag.
         See [FORCE_KERNEL_UPGRADE_TAG] in [etherlink/kernel_latest/kernel/src/parsing.rs] *)
    "\255"
    |> Hex.of_string |> Hex.show
  in
  let* () =
    Sc_rollup_helpers.send_message
      client
      (sf "hex:[%S]" force_kernel_upgrade_payload)
  in
  let* _ = Rollup.next_rollup_node_level ~sc_rollup_node ~client in
  unit

let upgrade ~sc_rollup_node ~sc_rollup_address ~admin ~admin_contract ~client
    ~upgrade_to ~activation_timestamp =
  let preimages_dir =
    Filename.concat (Sc_rollup_node.data_dir sc_rollup_node) "wasm_2_0_0"
  in
  let* {root_hash; _} =
    Sc_rollup_helpers.prepare_installer_kernel ~preimages_dir upgrade_to
  in
  let* payload = Evm_node.upgrade_payload ~root_hash ~activation_timestamp in
  (* Sends the upgrade to L1. *)
  let* () =
    Client.transfer
      ~amount:Tez.zero
      ~giver:admin
      ~receiver:admin_contract
      ~arg:(sf {|Pair "%s" 0x%s|} sc_rollup_address payload)
      ~burn_cap:Tez.one
      client
  in
  let* _ = Rollup.next_rollup_node_level ~sc_rollup_node ~client in
  return root_hash

let check_block_consistency ~left ~right ?error_msg ~block () =
  let open Rpc.Syntax in
  let block =
    match block with
    | `Latest -> "latest"
    | `Level l -> Int32.to_string l
    | `Finalized -> "finalized"
  in
  let error_msg =
    Option.value
      ~default:
        Format.(
          sprintf
            "Nodes do not have the same head (%s is %%L while %s is %%R)"
            (Evm_node.name left)
            (Evm_node.name right))
      error_msg
  in
  let*@ left_head = Rpc.get_block_by_number ~block left in
  let*@ right_head = Rpc.get_block_by_number ~block right in
  Check.((left_head.number = right_head.number) int32) ~error_msg ;
  Check.((left_head.hash = right_head.hash) string) ~error_msg ;
  unit

let check_head_consistency ~left ~right ?error_msg () =
  check_block_consistency ~left ~right ?error_msg ~block:`Latest ()

let rollup_level_opt sc_rollup_node =
  let key = "/evm/world_state/blocks/current/number" in
  let* block_number =
    Sc_rollup_node.RPC.call sc_rollup_node
    @@ Sc_rollup_rpc.get_global_block_durable_state_value
         ~pvm_kind:"wasm_2_0_0"
         ~operation:Sc_rollup_rpc.Value
         ~key
         ()
  in
  match block_number with
  | None -> return None
  | Some bytes ->
      return
        (Some
           (Hex.to_bytes (`Hex bytes)
           |> Bytes.to_string |> Z.of_bits |> Z.to_int32))

let rollup_level sc_rollup_node =
  let* level_opt = rollup_level_opt sc_rollup_node in
  match level_opt with
  | None ->
      return (Error Rpc.{code = 404; message = "Level not found"; data = None})
  | Some level -> return (Ok level)

let check_rollup_head_consistency ~evm_node ~sc_rollup_node ?error_msg () =
  let open Rpc.Syntax in
  let*@ evm_node_head = Rpc.get_block_by_number ~block:"latest" evm_node in
  let*@ sc_rollup_node_block_number = rollup_level sc_rollup_node in

  Check.((evm_node_head.number = sc_rollup_node_block_number) int32)
    ~error_msg:
      (Option.value
         ~default:
           Format.(
             sprintf
               "EVM node head number (%ld) is different from the rollup node \
                head number (%ld)"
               evm_node_head.number
               sc_rollup_node_block_number)
         error_msg) ;

  unit

let sequencer_upgrade ~sc_rollup_address ~sequencer_admin
    ~sequencer_governance_contract ~client ~upgrade_to ~pool_address
    ~activation_timestamp =
  let* payload =
    Evm_node.sequencer_upgrade_payload
      ~client
      ~public_key:upgrade_to
      ~pool_address
      ~activation_timestamp
      ()
  in
  (* Sends the upgrade to L1. *)
  let* () =
    Client.transfer
      ~amount:Tez.zero
      ~giver:sequencer_admin
      ~receiver:sequencer_governance_contract
      ~arg:(sf {|Pair "%s" 0x%s|} sc_rollup_address payload)
      ~burn_cap:Tez.one
      client
  in
  Client.bake_for_and_wait ~keys:[] client

let bake_until ?__LOC__ ?(timeout_in_blocks = 20) ?(timeout = 30.) ~bake
    ~result_f () =
  let res = ref None in
  let rec go counter_block =
    let* opt = result_f () in
    match opt with
    | Some x ->
        res := Some x ;
        unit
    | None ->
        if counter_block > timeout_in_blocks then
          Test.fail
            ?__LOC__
            "Bake until has baked more than %d blocks but the condition is \
             still false."
            timeout_in_blocks
        else
          let* _ = bake () in
          go (counter_block + 1)
  in
  let* () = Lwt.pick [go 0; Lwt_unix.sleep timeout] in
  match !res with
  | Some x -> return x
  | None -> Test.fail ?__LOC__ "Bake until failed with a timeout"

let bake_until_sync ?__LOC__ ?timeout_in_blocks ?timeout ~sc_rollup_node
    ~sequencer ~client () =
  let bake () =
    (* Open-coded [Rollup.next_rollup_node_level], which hardcodes a 30s
       wait on the rollup node processing the baked level. Processing a
       single level can legitimately exceed 30s (e.g. the level activating
       a kernel upgrade pays an inline kernel compilation plus storage
       migrations), so the per-level wait must share the caller-provided
       [timeout] budget instead; the [Lwt.pick] in {!bake_until} still
       bounds the overall wall-clock time. *)
    let* l1_level = Client.bake_for_and_wait_level ~keys:[] client in
    let* _l1_lvl =
      Sc_rollup_node.wait_for_level ?timeout sc_rollup_node l1_level
    in
    unit
  in
  let result_f () =
    let open Rpc.Syntax in
    let* sc_rollup_node_block_number_opt = rollup_level_opt sc_rollup_node in
    let*@ sequencer_level = Rpc.generic_block_number sequencer in
    match sc_rollup_node_block_number_opt with
    | None -> Lwt.return_none
    | Some proxy_level ->
        if sequencer_level < proxy_level then
          Test.fail
            ~loc:__LOC__
            "Rollup node has more recent block. Not supposed to happen."
        else if sequencer_level = proxy_level then return @@ Some ()
        else Lwt.return_none
  in
  bake_until ?__LOC__ ?timeout_in_blocks ?timeout ~bake ~result_f ()

let bake_until_blueprint_forced ?__LOC__ ?timeout_in_blocks ?timeout
    ~sc_rollup_node ~evm_node ~client () =
  let bake () =
    let* _l1_lvl = Rollup.next_rollup_node_level ~sc_rollup_node ~client in
    unit
  in
  let result_f () =
    let open Rpc.Syntax in
    let* sc_rollup_node_block_number_opt = rollup_level_opt sc_rollup_node in
    let*@ evm_level = Rpc.generic_block_number evm_node in
    match sc_rollup_node_block_number_opt with
    | None -> Lwt.return_none
    | Some rollup_level ->
        if evm_level > rollup_level then
          (* Not all sequencer blueprints were propagated to the
             rollup yet, continue baking. *)
          Lwt.return_none
        else if evm_level = rollup_level then Lwt.return_none
        else Lwt.return_some ()
  in
  let* () =
    bake_until ?__LOC__ ?timeout_in_blocks ?timeout ~bake ~result_f ()
  in
  let* evm_level =
    let open Rpc.Syntax in
    let*@ evm_level = Rpc.generic_block_number evm_node in
    return evm_level
  in
  let forced_blueprint_applied =
    Evm_node.wait_for_blueprint_applied evm_node (Int32.to_int evm_level + 1)
  in
  let* _ = repeat 3 bake and* _ = forced_blueprint_applied in
  unit

(** [wait_for_transaction_receipt ~evm_node ~transaction_hash] takes an
    transaction_hash and returns only when the receipt is non null, or [count]
    blocks have passed and the receipt is still not available. *)
let wait_for_transaction_receipt ?websocket ?(count = 3) ~evm_node
    ~transaction_hash () =
  let rec loop count =
    let* () = Lwt_unix.sleep 5. in
    let* receipt =
      Evm_node.(
        jsonrpc
          ?websocket
          evm_node
          {
            method_ = "eth_getTransactionReceipt";
            parameters = `A [`String transaction_hash];
          })
    in
    if receipt |> Evm_node.extract_result |> JSON.is_null then
      if count > 0 then loop (count - 1)
      else Test.fail "Transaction still hasn't been included"
    else
      receipt |> Evm_node.extract_result
      |> Transaction.transaction_receipt_of_json |> return
  in
  loop count

let wait_for_application ?(time_between_blocks = 5.) ?(max_blocks = 10)
    ~produce_block apply =
  let open Rpc.Syntax in
  let max_iteration = max_blocks in
  let application_result = apply () in
  let rec loop current_iteration =
    let* () = Lwt_unix.sleep time_between_blocks in
    let*@ _ = produce_block () in
    if max_iteration < current_iteration then
      Test.fail
        "Baked more than %d blocks and the operation's application is still \
         pending"
        max_iteration ;
    match Lwt.state application_result with
    | Lwt.Return value -> Lwt.return value
    | Lwt.Fail exn -> raise exn
    | Lwt.Sleep -> loop (current_iteration + 1)
  in
  Lwt.pick [application_result; loop 0]

let wait_for_event ?(timeout = 30.) ?(levels = 10) event_watcher ~sequencer
    ~sc_rollup_node ~client ~error_msg =
  let open Rpc.Syntax in
  let event_value = ref None in
  let _ =
    let* return_value = event_watcher in
    event_value := Some return_value ;
    unit
  in
  let rec rollup_node_loop n =
    if n = 0 then Test.fail error_msg
    else
      let* _ = Rollup.next_rollup_node_level ~sc_rollup_node ~client in
      let*@ _ = produce_block sequencer in
      if Option.is_some !event_value then unit else rollup_node_loop (n - 1)
  in
  let* () = Lwt.pick [rollup_node_loop levels; Lwt_unix.sleep timeout] in
  match !event_value with
  | Some value -> return value
  | None -> Test.fail ~loc:__LOC__ "Waiting for event failed"

let batch_n_transactions ?websocket ~evm_node txs =
  let requests =
    List.map
      (fun tx ->
        Evm_node.
          {method_ = "eth_sendRawTransaction"; parameters = `A [`String tx]})
      txs
  in
  let* hashes = Evm_node.batch_jsonrpc ?websocket evm_node requests in
  let hashes =
    hashes
    |> List.map (fun json -> Evm_node.extract_result json |> JSON.as_string)
  in
  return (requests, hashes)

(* sending more than ~300 tx could fail, because or curl *)
let send_n_transactions ?websocket ~produce_block ~evm_node ?wait_for_blocks txs
    =
  let* requests, hashes = batch_n_transactions ?websocket ~evm_node txs in
  let first_hash = List.hd hashes in
  (* Let's wait until one of the transactions is injected into a block, and
      test this block contains the `n` transactions as expected. *)
  let* receipt =
    wait_for_application
      ~produce_block
      (wait_for_transaction_receipt
         ?websocket
         ?count:wait_for_blocks
         ~evm_node
         ~transaction_hash:first_hash)
  in
  return (requests, receipt, hashes)

let default_bootstrap_account_balance = Wei.of_eth_int 9999

let l1_timestamp client =
  let* l1_header = Client.RPC.call client @@ RPC.get_chain_block_header () in
  return
    JSON.(
      l1_header |-> "timestamp" |> as_string
      |> Tezos_base.Time.Protocol.of_notation_exn)

let find_and_execute_withdrawal ?(outbox_lookup_depth = 10) ~withdrawal_level
    ~commitment_period ~challenge_window ~sc_rollup_node ~sc_rollup_address
    ~client () =
  (* Bake enough levels to have a commitment and cement it. *)
  let* _ =
    repeat
      ((commitment_period * challenge_window) + 3)
      (fun () ->
        let* _ = Rollup.next_rollup_node_level ~sc_rollup_node ~client in
        unit)
  in

  (* Construct and execute the outbox proof. *)
  let find_outbox level =
    let rec aux level' =
      if level' > level + outbox_lookup_depth then
        Test.fail
          "Looked for an outbox for %d levels, stopping the loop"
          outbox_lookup_depth
      else
        let* outbox =
          Sc_rollup_node.RPC.call sc_rollup_node
          @@ Sc_rollup_rpc.get_global_block_outbox ~outbox_level:level' ()
        in
        if
          JSON.is_null outbox
          || (JSON.is_list outbox && JSON.as_list outbox = [])
        then aux (level' + 1)
        else return (JSON.as_list outbox |> List.length, level')
    in
    aux level
  in
  let* size, withdrawal_level = find_outbox withdrawal_level in
  let execute_withdrawal withdrawal_level message_index =
    let* outbox_proof =
      Sc_rollup_node.RPC.call sc_rollup_node
      @@ Sc_rollup_rpc.outbox_proof_simple
           ~message_index
           ~outbox_level:withdrawal_level
           ()
    in
    let Sc_rollup_rpc.{proof; commitment_hash} =
      match outbox_proof with
      | Some r -> r
      | None -> Test.fail "No outbox proof found for the withdrawal"
    in
    let*! () =
      Client.Sc_rollup.execute_outbox_message
        ~hooks
        ~burn_cap:(Tez.of_int 10)
        ~rollup:sc_rollup_address
          (* Execute with bootstrap5 as tests in general use bootstrap1 for the
             rollup node operators. We might break the 1M rule if we use
             the same key. *)
        ~src:Constant.bootstrap5.alias
        ~commitment_hash
        ~proof
        client
    in
    let* _ = Rollup.next_rollup_node_level ~sc_rollup_node ~client in
    unit
  in
  let* () =
    Lwt_list.iter_s
      (fun message_index -> execute_withdrawal withdrawal_level message_index)
      (List.init size Fun.id)
  in
  return withdrawal_level

let init_sequencer_sandbox ?maximum_gas_per_transaction ?genesis_timestamp
    ?tx_queue_max_lifespan ?tx_queue_max_size ?tx_queue_tx_per_addr_limit
    ?set_account_code ?da_fee_per_byte ?minimum_base_fee_per_gas ?history_mode
    ?patch_config ?websockets ?(kernel = Kernel.Latest) ?evm_version
    ?sequencer_pool_address ?chain_id ?time_between_blocks
    ?(eth_bootstrap_accounts =
      List.map
        (fun account -> account.Eth_account.address)
        (Array.to_list Eth_account.bootstrap_accounts))
    ?(tez_bootstrap_accounts = Evm_node.tez_default_bootstrap_accounts)
    ?(sequencer_keys = []) ?with_runtimes ?enable_michelson_gas_refund
    ?michelson_hard_gas_limit_per_block ?enable_debug_precompiles
    ?enable_stateful_accounts () =
  let patch_config =
    Option.map
      (fun input_patch json ->
        json
        |> Evm_node.patch_config_with_experimental_feature
             ~preconfirmation_stream_enabled:true
             ()
        |> input_patch)
      patch_config
  in
  let wallet_dir = Temp.dir "wallet" in
  let output_config = Temp.file "config.yaml" in
  let preimages_dir = Temp.dir "wasm_2_0_0" in
  let tez_bootstrap_accounts =
    (* tezos bootstrap accounts only relevant if tezos runtime is activated *)
    if not Tezosx_runtime.(mem Tezos with_runtimes) then []
    else tez_bootstrap_accounts
  in
  let kernel_setup =
    Evm_node.make_kernel_setup
      ?maximum_gas_per_transaction
      ?set_account_code
      ?da_fee_per_byte
      ?minimum_base_fee_per_gas
      ~eth_bootstrap_accounts
      ~tez_bootstrap_accounts
      ?evm_version
      ?with_runtimes
      ?chain_id
      ?enable_michelson_gas_refund
      ?enable_debug_precompiles
      ?enable_stateful_accounts
      ?kernel_compat:(Kernel.name_of kernel)
      ?sequencer_pool_address
      ?sequencer:
        (Option.map (fun k -> k.Account.public_key)
        @@ List.nth_opt sequencer_keys 0)
      ()
  in
  let*! () =
    Evm_node.make_kernel_installer_config kernel_setup ~output:output_config ()
  in
  let _tag, uses = Kernel.to_uses_and_tags kernel in
  let* {output; _} =
    Sc_rollup_helpers.prepare_installer_kernel
      ~preimages_dir
      ~config:(`Path output_config)
      uses
  in
  let () = Account.write Constant.all_secret_keys ~base_dir:wallet_dir in
  let sequencer_config : Evm_node.sequencer_config =
    {
      time_between_blocks =
        Some
          (match time_between_blocks with
          | Some f -> Time_between_blocks f
          | None -> Nothing);
      genesis_timestamp;
      max_number_of_chunks = None;
      wallet_dir = Some wallet_dir;
    }
  in
  let sequencer_mode =
    Evm_node.Sandbox
      {
        sequencer_config;
        network = None;
        funded_addresses = [];
        sequencer_keys =
          List.map
            (fun k -> Account.uri_of_secret_key k.Account.secret_key)
            sequencer_keys;
        michelson_hard_gas_limit_per_block;
      }
  in
  let node_setup =
    Evm_node.make_setup
      ?history_mode
      ?websockets
      ~initial_kernel:output
      ~preimages_dir
      ?tx_queue_max_lifespan
      ?tx_queue_max_size
      ?tx_queue_tx_per_addr_limit
      ()
  in
  Evm_node.init ~node_setup ?patch_config ~mode:sequencer_mode ()

(* Send the transaction but doesn't wait to be mined and does not
   produce a block after sending the transaction. *)
let send_transaction_to_sequencer_dont_produce_block
    (transaction : unit -> 'a Lwt.t) sequencer =
  let wait_for = Evm_node.wait_for_tx_queue_add_transaction sequencer in
  let transaction = transaction () in
  let* _ = wait_for in
  Lwt.return transaction

let send_raw_transactions_to_sequencer ?timeout ~raw_txs sequencer =
  let open Rpc.Syntax in
  let* config = Evm_node.Config_file.read sequencer in
  let instant_confirmations =
    JSON.(
      config |-> "experimental_features" |-> "preconfirmation_stream_enabled"
      |> as_bool_opt)
    |> Option.value ~default:false
  in
  let* sent =
    Lwt_list.map_s
      (fun raw_tx ->
        let preconfirmed =
          if instant_confirmations then
            let hash =
              `Hex raw_tx |> Hex.to_bytes
              |> Tezos_crypto.Hacl.Hash.Keccak_256.digest |> Hex.of_bytes
              |> Hex.show |> add_0x
            in
            let* _hash = Evm_node.wait_for_inclusion ?timeout ~hash sequencer in
            unit
          else unit
        in
        let*@ hash = Rpc.send_raw_transaction ~raw_tx sequencer in
        return (hash, preconfirmed))
      raw_txs
  in
  let* () = Lwt.join (List.map snd sent) in
  let*@ n = produce_block sequencer in
  return (n, List.map fst sent)

let send_transaction_to_sequencer ?timestamp (transaction : unit -> 'a Lwt.t)
    sequencer =
  let open Rpc.Syntax in
  let* () =
    match timestamp with
    | Some timestamp ->
        (* We must propose a timestamp else the sequencer set it to now *)
        let*@ () = Rpc.propose_next_block_timestamp ~timestamp sequencer in
        unit
    | None -> unit
  in

  let* transaction =
    send_transaction_to_sequencer_dont_produce_block transaction sequencer
  in
  (* Once the transaction us in the transaction pool the next block
     will include it. *)
  let*@ _ = produce_block ?timestamp sequencer in
  (* Resolve the transaction sends to make sure they were included. *)
  transaction

let deposit ?env ?hooks ?log_output ?endpoint ?wait ?burn_cap ?fee ?gas_limit
    ?safety_guard ?storage_limit ?counter ?simulation ?force ?expect_failure
    ~amount ~giver ~sr_address ~bridge ~l2_address client =
  let arg = Printf.sprintf "(Pair \"%s\" %s)" sr_address l2_address in
  Client.spawn_transfer
    ?env
    ?log_output
    ?endpoint
    ?hooks
    ?wait
    ?burn_cap
    ?fee
    ?gas_limit
    ?safety_guard
    ?storage_limit
    ?counter
    ?simulation
    ?force
    ~entrypoint:"deposit"
    ~arg
    ~amount
    ~giver
    ~receiver:bridge
    client
  |> Process.check ?expect_failure

let check_operations ~__LOC__ ~client ?endpoint ~block ~expected () =
  let* block =
    Client.RPC.call ~hooks ?endpoint client @@ RPC.get_chain_block ~block ()
  in
  let operations = JSON.(block |-> "operations" |> as_list) in
  let managers = JSON.(List.nth operations 3 |> as_list) in
  let hashes = List.map (fun o -> JSON.(o |-> "hash" |> as_string)) managers in
  Check.(
    (hashes = expected)
      (list string)
      ~__LOC__
      ~error_msg:"Expected %R Actual %L") ;
  unit

let produce_block_and_wait_for ?timestamp ~sequencer n =
  let open Rpc.Syntax in
  let* () =
    let*@ _ = produce_block ?timestamp sequencer in
    unit
  and* () = Evm_node.wait_for_blueprint_applied sequencer n in
  return ()

let register_sandbox ~__FILE__ ?(uses_client = false) ?kernel
    ?tx_queue_tx_per_addr_limit ~title ?tez_bootstrap_accounts ?set_account_code
    ?da_fee_per_byte ?minimum_base_fee_per_gas ?sequencer_pool_address ~tags
    ?patch_config ?websockets ?sequencer_keys ?(regression = false)
    ?with_runtimes ?chain_id ?enable_michelson_gas_refund
    ?enable_debug_precompiles ?enable_stateful_accounts ?time_between_blocks
    ?evm_version body =
  let register =
    if regression then Regression.register ?file:None
    else Test.register ?seed:None
  in
  register
    ~__FILE__
    ~title
    ~tags:
      (tags
      @ (Option.map (fun k -> Kernel.to_uses_and_tags k |> fst) kernel
        |> Option.to_list))
    ~uses_admin_client:
      (* using the client requires to use the admin client *)
      uses_client
    ~uses_client
    ~uses_node:false
    ~uses:
      [
        Constant.octez_evm_node;
        Constant.WASM.evm_kernel;
        Constant.smart_rollup_installer;
      ]
  @@ fun () ->
  let* sequencer =
    init_sequencer_sandbox
      ?kernel
      ?evm_version
      ?tx_queue_tx_per_addr_limit
      ?set_account_code
      ?da_fee_per_byte
      ?minimum_base_fee_per_gas
      ?sequencer_pool_address
      ?patch_config
      ?websockets
      ?sequencer_keys
      ?tez_bootstrap_accounts
      ?with_runtimes
      ?chain_id
      ?enable_michelson_gas_refund
      ?enable_debug_precompiles
      ?enable_stateful_accounts
      ?time_between_blocks
      ()
  in
  body sequencer

type sandbox_test = {sandbox : Evm_node.t; observer : Evm_node.t}

let register_sandbox_with_observer ~__FILE__ ?(uses_client = false) ?kernel
    ?tx_queue_tx_per_addr_limit ~title ?eth_bootstrap_accounts
    ?tez_bootstrap_accounts ?set_account_code ?da_fee_per_byte
    ?minimum_base_fee_per_gas ~tags ?patch_config ?fail_on_divergence
    ?websockets ?genesis_timestamp ?(sequencer_keys = [Constant.bootstrap1])
    ?with_runtimes ?(extra_uses = []) ?observer_extra_arguments body =
  Test.register
    ~__FILE__
    ~title
    ~tags:
      (tags
      @ (Option.map (fun k -> Kernel.to_uses_and_tags k |> fst) kernel
        |> Option.to_list))
    ~uses_admin_client:
      (* using the client requires to use the admin client *)
      uses_client
    ~uses_client
    ~uses_node:false
    ~uses:
      ([
         Constant.octez_evm_node;
         Constant.WASM.evm_kernel;
         Constant.smart_rollup_installer;
       ]
      @ Option.to_list (Option.map Kernel.to_uses kernel)
      @ extra_uses)
  @@ fun () ->
  let* sandbox =
    init_sequencer_sandbox
      ?kernel
      ?tx_queue_tx_per_addr_limit
      ?set_account_code
      ?da_fee_per_byte
      ?minimum_base_fee_per_gas
      ?patch_config
      ?websockets
      ?genesis_timestamp
      ?with_runtimes
      ?eth_bootstrap_accounts
      ?tez_bootstrap_accounts
      ~sequencer_keys
      ()
  in
  let* observer =
    Setup.run_new_observer_node
      ?patch_config
      ?fail_on_divergence
      ?websockets
      ?extra_arguments:
        (Option.map (fun arguments -> arguments ()) observer_extra_arguments)
      ~sc_rollup_node:None
      sandbox
  in
  body {sandbox; observer}

let tezlink_foreign_endpoint evm_node =
  let evm_node_endpoint = Evm_node.rpc_endpoint_record evm_node in
  {evm_node_endpoint with path = "/tezlink"}

let tezlink_endpoint evm_node =
  Client.Foreign_endpoint (tezlink_foreign_endpoint evm_node)

let tezlink_client evm_node =
  Client.init ~endpoint:(tezlink_endpoint evm_node) ()

let inject_op_and_produce_block ~client_tezlink ~sequencer operation =
  let open Rpc.Syntax in
  let* (`OpHash op_hash) =
    Operation.inject ~dont_wait:true operation client_tezlink
  in
  let*@ _count = Rpc.produce_block sequencer in
  let* all_passes =
    RPC_core.call
      (tezlink_foreign_endpoint sequencer)
      (RPC.get_chain_block_operations ())
  in
  match
    List.find_opt
      (fun op -> JSON.(op |-> "hash" |> as_string) = op_hash)
      JSON.(all_passes |=> 3 |> as_list)
  with
  | None ->
      Test.fail "Operation %s was not included in the produced block" op_hash
  | Some op -> return op

let gateway_address = "KT18oDJJKXMKhfE1bSuAPGp92pYcwVDiqsPw"

let check_is_valid_signature ~__LOC__ evm_node ~alias ~hash signature expected =
  let open Rpc.Syntax in
  let* calldata =
    Cast.calldata
      ~args:[hex_of_bytes hash; hex_of_bytes signature]
      "isValidSignature(bytes32,bytes)"
  in
  let*@ answer = Rpc.call ~to_:alias ~data:calldata evm_node in
  let magic = if expected then "1626ba7e" else "ffffffff" in
  Check.(
    (answer = add_0x (magic ^ String.make 56 '0'))
      string
      ~__LOC__
      ~error_msg:"Expected isValidSignature to return %R, got %L") ;
  unit

module Sequencer_rpc = struct
  let get_blueprint sequencer number =
    Runnable.run
    @@ Curl.get
         ~name:("curl#" ^ Evm_node.name sequencer)
         ~args:["--fail"]
         (Evm_node.endpoint sequencer
         ^ "/evm/blueprint/" ^ Int64.to_string number)

  let get_smart_rollup_address sequencer =
    let* res =
      Runnable.run
      @@ Curl.get
           ~name:("curl#" ^ Evm_node.name sequencer)
           ~args:["--fail"]
           (Evm_node.endpoint sequencer ^ "/evm/smart_rollup_address")
    in
    return (JSON.as_string res)
end

let get_rollup_kernel_version ?(kernel = Kernel.Latest) ~sc_rollup_node () =
  let* kernel_version =
    Sc_rollup_node.RPC.call sc_rollup_node
    @@ Sc_rollup_rpc.get_global_block_durable_state_value
         ~pvm_kind:"wasm_2_0_0"
         ~operation:Sc_rollup_rpc.Value
         ~key:(Durable_storage_path.kernel_version kernel)
         ()
  in
  match kernel_version with
  | None -> Test.fail "Kernel version not found in rollup node durable storage"
  | Some hex -> return (Hex.to_string (`Hex hex))

let check_kernel_version ~evm_node ~equal expected =
  let open Rpc.Syntax in
  let*@ kernel_version = Rpc.tez_kernelVersion evm_node in
  if equal then
    Check.((kernel_version = expected) string)
      ~error_msg:"Expected kernelVersion to be %R, got %L"
  else
    Check.((kernel_version <> expected) string)
      ~error_msg:"Expected kernelVersion to be different than %R" ;
  return kernel_version

let base_fee_for_hardcoded_tx = Wei.to_wei_z @@ Z.of_int 21000

let arb_da_fee_for_delayed_inbox = Wei.of_eth_int 10_000
(* da fee doesn't apply to delayed inbox, set it arbitrarily high
   to prove this *)

let get_one_receipt_from_latest_or_fail evm_node =
  let open Rpc.Syntax in
  let*@ block =
    Rpc.get_block_by_number ~full_tx_objects:false ~block:"latest" evm_node
  in
  match block.transactions with
  | Hash [tx_hash] -> (
      let*@ rpc_res = Rpc.get_transaction_receipt ~tx_hash evm_node in
      match rpc_res with
      | Some receipt -> return receipt
      | None -> Test.fail "Could not fetch the transaction receipt")
  | Hash _ | Empty ->
      Test.fail
        "Received a block with a transaction count different than the one \
         expected"
  | Full _ ->
      Test.fail
        "The EVM node returned the full transaction objects while it was \
         expected to return only the hashes"

let expect_failure msg k =
  Lwt.catch
    (fun () ->
      let* _ = k () in
      Test.fail msg)
    (fun _ -> unit)

let trace_log_body log =
  let open JSON in
  ( String.lowercase_ascii (log |-> "address" |> as_string),
    List.map
      (fun t -> String.lowercase_ascii (as_string t))
      (log |-> "topics" |> as_list),
    String.lowercase_ascii (log |-> "data" |> as_string) )

let trace_frame_has_logs_field frame =
  List.mem_assoc "logs" (JSON.as_object frame)

module Protocol_no_direct_register = struct
  include Protocol

  let register_test ~__FILE__ ~title ~tags ?uses ?uses_node ?uses_client
      ?uses_admin_client ?supports ?additional_tags
      (_body : Protocol.t -> unit Lwt.t) protocols =
    Protocol.register_test
      ~__FILE__
      ~title
      ~tags
      ?uses
      ?uses_node
      ?uses_client
      ?uses_admin_client
      ?supports
      ?additional_tags
      (fun _protocol ->
        Test.fail
          ~loc:__LOC__
          "Do not call Protocol.register_test directly. Use register_test, or \
           register_both instead.")
      protocols
  [@@warning "-unused-value-declaration"]
end

(** [deploy_evm_contract ~sequencer ~sender ~nonce ~init_code ()] deploys an
    EVM contract from [init_code], produces a block, and returns the deployed
    contract address.  Fails if the deployment transaction reverts or yields no
    contract address. *)
let deploy_evm_contract ~sequencer ~sender ~nonce ~init_code () =
  let open Rpc.Syntax in
  let* raw_tx =
    Cast.craft_deploy_tx
      ~source_private_key:sender.Eth_account.private_key
      ~chain_id:1337
      ~nonce
      ~gas:2_000_000
      ~gas_price:1_000_000_000
      ~data:init_code
      ()
  in
  let*@ tx_hash = Rpc.send_raw_transaction ~raw_tx sequencer in
  let*@ _block_number = Rpc.produce_block sequencer in
  let*@ receipt = Rpc.get_transaction_receipt ~tx_hash sequencer in
  match receipt with
  | Some {contractAddress = Some addr; status = true; _} -> return addr
  | Some {status = false; _} ->
      Test.fail "Contract deployment transaction failed"
  | _ -> Test.fail "No receipt or no contract address for deployment tx"

let transfer_log_emitter = "0xfffffffffffffffffffffffffffffffffffffffe"

let transfer_log_topic =
  "0xddf252ad1be2c89b69c2b068fc378daa952ba7f163c4a11628f55a4df523b3ef"

let transfer_log ~from ~to_ amount =
  let pad address =
    "0x" ^ String.make 24 '0' ^ String.lowercase_ascii (remove_0x address)
  in
  ( transfer_log_emitter,
    [transfer_log_topic; pad from; pad to_],
    "0x" ^ Z.format "%064x" (Wei.of_wei_z amount) )

let transfer_logs logs =
  List.filter_map
    (fun (log : Transaction.tx_log) ->
      if String.lowercase_ascii log.address = transfer_log_emitter then
        Some
          ( String.lowercase_ascii log.address,
            List.map String.lowercase_ascii log.topics,
            String.lowercase_ascii log.data )
      else None)
    logs
