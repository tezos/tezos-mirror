(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Ethereum_types

type kind =
  | Candidate_failure
  | Block_state_root
  | Block_parent_hash
  | Block_transactions_root
  | Block_receipts_root
  | Block_logs_bloom
  | Block_miner
  | Block_gas_limit
  | Block_gas_used
  | Block_timestamp
  | Block_extra_data
  | Block_base_fee_per_gas
  | Block_hash
  | Tezos_block_missing_in_candidate
  | Tezos_block_missing_in_reference
  | Tezos_state_root
  | Tezos_level
  | Tezos_parent_hash
  | Tezos_timestamp
  | Tezos_protocol
  | Tezos_next_protocol
  | Tezos_operations
  | Tezos_block_hash

let kind_to_string = function
  | Candidate_failure -> "candidate_failure"
  | Block_state_root -> "block_state_root"
  | Block_parent_hash -> "block_parent_hash"
  | Block_transactions_root -> "block_transactions_root"
  | Block_receipts_root -> "block_receipts_root"
  | Block_logs_bloom -> "block_logs_bloom"
  | Block_miner -> "block_miner"
  | Block_gas_limit -> "block_gas_limit"
  | Block_gas_used -> "block_gas_used"
  | Block_timestamp -> "block_timestamp"
  | Block_extra_data -> "block_extra_data"
  | Block_base_fee_per_gas -> "block_base_fee_per_gas"
  | Block_hash -> "block_hash"
  | Tezos_block_missing_in_candidate -> "tezos_block_missing_in_candidate"
  | Tezos_block_missing_in_reference -> "tezos_block_missing_in_reference"
  | Tezos_state_root -> "tezos_state_root"
  | Tezos_level -> "tezos_level"
  | Tezos_parent_hash -> "tezos_parent_hash"
  | Tezos_timestamp -> "tezos_timestamp"
  | Tezos_protocol -> "tezos_protocol"
  | Tezos_next_protocol -> "tezos_next_protocol"
  | Tezos_operations -> "tezos_operations"
  | Tezos_block_hash -> "tezos_block_hash"

type transaction = {index : int; hash : Ethereum_types.hash}

type row = {
  level : Z.t;
  transaction : transaction option;
  kind : kind;
  reference : string;
  candidate : string;
}

(** [block_row ~level kind reference candidate] is a row about the block of
    level [level] itself, rather than about one of its transactions. *)
let block_row ~level kind reference candidate =
  {level; transaction = None; kind; reference; candidate}

let block_hash_s (Ethereum_types.Block_hash h) = hex_to_string h

let quantity_s (Qty q) = Z.to_string q

let option_s to_string = Option.fold ~none:"" ~some:to_string

(** [block_field ~level kind to_string reference candidate] is the row
    reporting that the field [kind] of the blocks [reference] and [candidate]
    differs, if it does. *)
let block_field ~level kind to_string reference candidate =
  let reference = to_string reference in
  let candidate = to_string candidate in
  if String.equal reference candidate then []
  else [block_row ~level kind reference candidate]

(** [header_rows ~compare_state_root ~state_root ~others ~hash] are the rows
    of two block headers: [state_root] if [compare_state_root] is [true], then
    [others], then [hash] if neither [state_root] nor [others] explains the
    difference of the hashes. *)
let header_rows ~compare_state_root ~state_root ~others ~hash =
  let hash =
    if List.is_empty state_root && List.is_empty others then hash else []
  in
  (if compare_state_root then state_root else []) @ others @ hash

let compare_blocks ~compare_state_root ~level (reference : _ block)
    (candidate : _ block) =
  let field kind to_string =
    block_field ~level kind to_string reference candidate
  in
  let state_root =
    field Block_state_root (fun b -> hash_to_string b.stateRoot)
  in
  (* The other fields the block hash is computed from (but the number of the
     block, which the node checks), and the base fee per gas. *)
  let others =
    field Block_parent_hash (fun b -> block_hash_s b.parent)
    @ field Block_transactions_root (fun b -> hash_to_string b.transactionRoot)
    @ field Block_receipts_root (fun b -> hash_to_string b.receiptRoot)
    @ field Block_logs_bloom (fun b -> hex_to_string b.logsBloom)
    @ field Block_miner (fun b -> hex_to_string b.miner)
    @ field Block_gas_limit (fun b -> quantity_s b.gasLimit)
    @ field Block_gas_used (fun b -> quantity_s b.gasUsed)
    @ field Block_timestamp (fun b -> quantity_s b.timestamp)
    @ field Block_extra_data (fun b -> hex_to_string b.extraData)
    @ field Block_base_fee_per_gas (fun b ->
          option_s quantity_s b.baseFeePerGas)
  in
  header_rows
    ~compare_state_root
    ~state_root
    ~others
    ~hash:(field Block_hash (fun b -> block_hash_s b.hash))

let blob_s bytes =
  Format.sprintf
    "%d bytes (md5 %s)"
    (Bytes.length bytes)
    (Digest.to_hex (Digest.bytes bytes))

let compare_tezos_blocks ~compare_state_root ~level
    (reference : L2_types.Tezos_block.t option)
    (candidate : L2_types.Tezos_block.t option) =
  match (reference, candidate) with
  | None, None -> []
  | Some reference, None ->
      [
        block_row
          ~level
          Tezos_block_missing_in_candidate
          (block_hash_s reference.hash)
          "";
      ]
  | None, Some candidate ->
      [
        block_row
          ~level
          Tezos_block_missing_in_reference
          ""
          (block_hash_s candidate.hash);
      ]
  | Some reference, Some candidate when reference.hash = candidate.hash -> []
  | Some reference, Some candidate ->
      let field kind to_string =
        block_field ~level kind to_string reference candidate
      in
      let protocol_s = L2_types.Tezos_block.Protocol.to_string in
      let state_root =
        field Tezos_state_root (fun b -> Hex.show (Hex.of_bytes b.state_root))
      in
      (* The other fields the block hash is computed from. *)
      let others =
        field Tezos_level (fun b -> Int32.to_string b.level)
        @ field Tezos_parent_hash (fun b ->
              (* The first block is its own parent. *)
              if b.parent_hash = b.hash then "" else block_hash_s b.parent_hash)
        @ field Tezos_timestamp (fun b -> Time.Protocol.to_notation b.timestamp)
        @ field Tezos_protocol (fun b -> protocol_s b.protocol)
        @ field Tezos_next_protocol (fun b -> protocol_s b.next_protocol)
        @ field Tezos_operations (fun b -> blob_s b.operations)
      in
      header_rows
        ~compare_state_root
        ~state_root
        ~others
        ~hash:(field Tezos_block_hash (fun b -> block_hash_s b.hash))
