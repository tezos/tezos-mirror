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
  | Receipt_tx_hash
  | Receipt_status
  | Receipt_gas_used
  | Receipt_cumulative_gas_used
  | Receipt_effective_gas_price
  | Receipt_type
  | Receipt_from
  | Receipt_to
  | Receipt_contract_address
  | Receipt_logs
  | Receipt_missing_in_reference
  | Receipt_missing_in_candidate
  | Receipts_unreadable
  | Tezos_block_missing_in_candidate
  | Tezos_block_missing_in_reference
  | Tezos_state_root
  | Tezos_level
  | Tezos_parent_hash
  | Tezos_timestamp
  | Tezos_protocol
  | Tezos_next_protocol
  | Tezos_operations
  | Tezos_operations_undecodable
  | Tezos_operation_missing_in_candidate
  | Tezos_operation_missing_in_reference
  | Tezos_operation_hash
  | Tezos_operation_receipt
  | Tezos_milligas_top_level
  | Tezos_milligas_crac_from_evm
  | Tezos_nb_operations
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
  | Receipt_tx_hash -> "receipt_tx_hash"
  | Receipt_status -> "receipt_status"
  | Receipt_gas_used -> "receipt_gas_used"
  | Receipt_cumulative_gas_used -> "receipt_cumulative_gas_used"
  | Receipt_effective_gas_price -> "receipt_effective_gas_price"
  | Receipt_type -> "receipt_type"
  | Receipt_from -> "receipt_from"
  | Receipt_to -> "receipt_to"
  | Receipt_contract_address -> "receipt_contract_address"
  | Receipt_logs -> "receipt_logs"
  | Receipt_missing_in_reference -> "receipt_missing_in_reference"
  | Receipt_missing_in_candidate -> "receipt_missing_in_candidate"
  | Receipts_unreadable -> "receipts_unreadable"
  | Tezos_block_missing_in_candidate -> "tezos_block_missing_in_candidate"
  | Tezos_block_missing_in_reference -> "tezos_block_missing_in_reference"
  | Tezos_state_root -> "tezos_state_root"
  | Tezos_level -> "tezos_level"
  | Tezos_parent_hash -> "tezos_parent_hash"
  | Tezos_timestamp -> "tezos_timestamp"
  | Tezos_protocol -> "tezos_protocol"
  | Tezos_next_protocol -> "tezos_next_protocol"
  | Tezos_operations -> "tezos_operations"
  | Tezos_operations_undecodable -> "tezos_operations_undecodable"
  | Tezos_operation_missing_in_candidate ->
      "tezos_operation_missing_in_candidate"
  | Tezos_operation_missing_in_reference ->
      "tezos_operation_missing_in_reference"
  | Tezos_operation_hash -> "tezos_operation_hash"
  | Tezos_operation_receipt -> "tezos_operation_receipt"
  | Tezos_milligas_top_level -> "tezos_milligas_top_level"
  | Tezos_milligas_crac_from_evm -> "tezos_milligas_crac_from_evm"
  | Tezos_nb_operations -> "tezos_nb_operations"
  | Tezos_block_hash -> "tezos_block_hash"

type transaction_hash =
  | Evm_transaction of Ethereum_types.hash
  | Tezos_operation of Operation_hash.t

let transaction_hash_to_string = function
  | Evm_transaction (Hash h) -> hex_to_string h
  | Tezos_operation hash -> Operation_hash.to_b58check hash

type transaction = {index : int; hash : transaction_hash}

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

(** [transaction_row ~level ~index ~hash kind reference candidate] is a row
    about the transaction (or Tezos operation) of hash [hash], the [index]-th of
    the block of level [level]. *)
let transaction_row ~level ~index ~hash kind reference candidate =
  {level; transaction = Some {index; hash}; kind; reference; candidate}

let block_hash_s (Ethereum_types.Block_hash h) = hex_to_string h

let quantity_s (Qty q) = Z.to_string q

let option_s to_string = Option.fold ~none:"" ~some:to_string

(** [error_s result] renders the error of [result], and is empty if [result] is
    [Ok]. *)
let error_s = function
  | Ok _ -> ""
  | Error trace -> Format.asprintf "%a" pp_print_trace trace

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

let logs_s (logs : transaction_log list) =
  let content =
    String.concat
      "|"
      (List.map
         (fun ({address; topics; data; _} : transaction_log) ->
           String.concat
             ":"
             (Address.to_string address :: hex_to_string data
             :: List.map hash_to_string topics))
         logs)
  in
  Format.sprintf
    "%d logs (md5 %s)"
    (List.length logs)
    (Digest.to_hex (Digest.string content))

(** Fields of a receipt which are compared, rendered as strings. The fields
    which only depend on the block (its hash and its number), on the position
    of the transaction or on the fields below (the logs bloom) are left out. *)
let receipt_fields (receipt : Transaction_receipt.t) =
  [
    (Receipt_tx_hash, hash_to_string receipt.transactionHash);
    (Receipt_status, quantity_s receipt.status);
    (Receipt_gas_used, quantity_s receipt.gasUsed);
    (Receipt_cumulative_gas_used, quantity_s receipt.cumulativeGasUsed);
    (Receipt_effective_gas_price, quantity_s receipt.effectiveGasPrice);
    (Receipt_type, quantity_s receipt.type_);
    (Receipt_from, Address.to_string receipt.from);
    (Receipt_to, option_s Address.to_string receipt.to_);
    ( Receipt_contract_address,
      option_s Address.to_string receipt.contractAddress );
    (Receipt_logs, logs_s receipt.logs);
  ]

let compare_receipts ~level ~index (reference : Transaction_receipt.t)
    (candidate : Transaction_receipt.t) =
  let hash = Evm_transaction reference.transactionHash in
  List.filter_map
    (fun ((kind, reference), (_, candidate)) ->
      if String.equal reference candidate then None
      else Some (transaction_row ~level ~index ~hash kind reference candidate))
    (Stdlib.List.combine (receipt_fields reference) (receipt_fields candidate))

let compare_all_receipts ~level reference_receipts candidate_receipts =
  let missing ~index kind (receipt : Transaction_receipt.t) =
    transaction_row
      ~level
      ~index
      ~hash:(Evm_transaction receipt.transactionHash)
      kind
      ""
      ""
  in
  let rec loop index reference candidate =
    match (reference, candidate) with
    | [], [] -> []
    | reference_receipt :: reference, candidate_receipt :: candidate ->
        compare_receipts ~level ~index reference_receipt candidate_receipt
        @ loop (index + 1) reference candidate
    | [], candidate_receipt :: candidate ->
        missing ~index Receipt_missing_in_reference candidate_receipt
        :: loop (index + 1) [] candidate
    | reference_receipt :: reference, [] ->
        missing ~index Receipt_missing_in_candidate reference_receipt
        :: loop (index + 1) reference []
  in
  match (reference_receipts, candidate_receipts) with
  | Ok reference_receipts, Ok candidate_receipts ->
      loop 0 reference_receipts candidate_receipts
  | reference, candidate ->
      [
        block_row
          ~level
          Receipts_unreadable
          (error_s reference)
          (error_s candidate);
      ]

let diverged_transactions rows =
  List.filter_map
    (fun {transaction; _} ->
      Option.map (fun {hash; _} -> transaction_hash_to_string hash) transaction)
    rows
  |> List.sort_uniq String.compare
  |> List.length

let blob_s bytes =
  Format.sprintf
    "%d bytes (md5 %s)"
    (Bytes.length bytes)
    (Digest.to_hex (Digest.bytes bytes))

(** Operations (with their receipts) of a Tezos block, decoded as the node does
    when it indexes the block, and the gas breakdown of their receipts. *)
let decode_tezos_operations (block : L2_types.Tezos_block.t) =
  let open Result_syntax in
  let open Tezos_services in
  let (module Proto : Tezlink_protocol), (module Next_proto : Tezlink_protocol)
      =
    Tezlink_directory.protocol_for_block_or_level (Ok block)
  in
  let module Block_services = Make_block_service (Proto) (Next_proto) in
  let+ operations =
    Block_services.deserialize_operations_header block.operations
  in
  (operations, Block_services.consumed_milligas_breakdown block.operations)

(** Differences between the operations of two Tezos blocks: one row per
    operation whose hash or receipt (compared as a blob) differs, the
    transaction being the operation, then one row per differing gas figure, or
    one row if the receipts cannot be decoded. *)
let compare_tezos_operations ~level (reference : L2_types.Tezos_block.t)
    (candidate : L2_types.Tezos_block.t) =
  match
    (decode_tezos_operations reference, decode_tezos_operations candidate)
  with
  | (Error _ as reference), candidate | reference, (Error _ as candidate) ->
      [
        block_row
          ~level
          Tezos_operations_undecodable
          (error_s reference)
          (error_s candidate);
      ]
  | ( Ok (reference_operations, reference_breakdown),
      Ok (candidate_operations, candidate_breakdown) ) ->
      let operation_row ~index ~hash =
        transaction_row ~level ~index ~hash:(Tezos_operation hash)
      in
      let rec operations index reference candidate =
        match (reference, candidate) with
        | [], [] -> []
        | (hash, _, _) :: reference, [] ->
            operation_row
              ~index
              ~hash
              Tezos_operation_missing_in_candidate
              ""
              ""
            :: operations (index + 1) reference []
        | [], (hash, _, _) :: candidate ->
            operation_row
              ~index
              ~hash
              Tezos_operation_missing_in_reference
              ""
              ""
            :: operations (index + 1) [] candidate
        | ( (reference_hash, _, reference_receipt) :: reference,
            (candidate_hash, _, candidate_receipt) :: candidate ) ->
            let rows =
              if not (Operation_hash.equal reference_hash candidate_hash) then
                [
                  operation_row
                    ~index
                    ~hash:reference_hash
                    Tezos_operation_hash
                    (Operation_hash.to_b58check reference_hash)
                    (Operation_hash.to_b58check candidate_hash);
                ]
              else if not (Bytes.equal reference_receipt candidate_receipt) then
                [
                  operation_row
                    ~index
                    ~hash:reference_hash
                    Tezos_operation_receipt
                    (blob_s reference_receipt)
                    (blob_s candidate_receipt);
                ]
              else []
            in
            rows @ operations (index + 1) reference candidate
      in
      let gas =
        match (reference_breakdown, candidate_breakdown) with
        | Ok reference_breakdown, Ok candidate_breakdown ->
            let gas kind to_string
                (get : Tezos_services.consumed_milligas_breakdown -> _) =
              block_field
                ~level
                kind
                (fun breakdown -> to_string (get breakdown))
                reference_breakdown
                candidate_breakdown
            in
            gas Tezos_milligas_top_level Z.to_string (fun b -> b.top_level)
            @ gas Tezos_milligas_crac_from_evm Z.to_string (fun b ->
                  b.crac_from_evm)
            @ gas Tezos_nb_operations string_of_int (fun b -> b.nb_operations)
        | reference, candidate ->
            [
              block_row
                ~level
                Tezos_operations_undecodable
                (error_s reference)
                (error_s candidate);
            ]
      in
      operations 0 reference_operations candidate_operations @ gas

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
      let operations =
        if Bytes.equal reference.operations candidate.operations then []
        else
          match compare_tezos_operations ~level reference candidate with
          | [] ->
              (* They differ by something that decoding them does not
                 expose. *)
              field Tezos_operations (fun b -> blob_s b.operations)
          | rows -> rows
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
        @ operations
      in
      header_rows
        ~compare_state_root
        ~state_root
        ~others
        ~hash:(field Tezos_block_hash (fun b -> block_hash_s b.hash))
