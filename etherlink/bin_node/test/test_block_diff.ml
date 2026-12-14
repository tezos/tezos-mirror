(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Bin_evm_node
    Invocation:   dune exec etherlink/bin_node/test/test_block_diff.exe
    Subject:      Check which differences [Block_diff] reports between the
                  blocks and the receipts two kernels produced, in particular
                  that an ignored state root neither is reported nor hides
                  another difference.
*)

open Evm_node_lib_dev
open Evm_node_lib_dev_encoding
open Ethereum_types

let level = Z.of_int 7

let hash c = Hash (Hex (String.make 64 c))

let block_hash c = Block_hash (Hex (String.make 64 c))

let hash_s c = "0x" ^ String.make 64 c

(* The rows are checked as comma-separated lines. *)
let line {Block_diff.level; transaction; kind; reference; candidate} =
  let index, tx_hash =
    match transaction with
    | None -> ("", "")
    | Some {index; hash = Hash h} -> (string_of_int index, hex_to_string h)
  in
  String.concat
    ","
    [
      Z.to_string level;
      index;
      tx_hash;
      Block_diff.kind_to_string kind;
      reference;
      candidate;
    ]

let check_rows ~__LOC__ rows expected =
  Check.(
    (List.map line rows = expected)
      (list string)
      ~__LOC__
      ~error_msg:"Expected the rows %R, got %L")

let block : legacy_transaction_object block =
  {
    number = Qty level;
    hash = block_hash 'a';
    parent = block_hash 'b';
    nonce = Hex "0000000000000000";
    sha3Uncles = hash '0';
    logsBloom = Hex (String.make 512 '0');
    transactionRoot = hash 'c';
    stateRoot = hash 'd';
    receiptRoot = hash 'e';
    miner = Hex (String.make 40 '1');
    difficulty = Qty Z.zero;
    totalDifficulty = Qty Z.zero;
    extraData = Hex "";
    size = Qty Z.zero;
    gasLimit = Qty (Z.of_int 30_000_000);
    gasUsed = Qty (Z.of_int 21_000);
    timestamp = Qty (Z.of_int 1_000);
    transactions = TxHash [];
    uncles = [];
    baseFeePerGas = Some (Qty (Z.of_int 1_000_000_000));
    prevRandao = None;
    withdrawals = None;
    withdrawalsRoot = None;
    blobGasUsed = None;
    excessBlobGas = None;
    parentBeaconBlockRoot = None;
    slotNumber = None;
    blockAccessListHash = None;
    requestsHash = None;
  }

(* A kernel computing another state root yields another block hash. *)
let block_with_other_state_root =
  {block with hash = block_hash 'f'; stateRoot = hash '9'}

let test_identical_blocks () =
  check_rows
    ~__LOC__
    (Block_diff.compare_blocks ~compare_state_root:true ~level block block)
    []

let test_state_root () =
  check_rows
    ~__LOC__
    (Block_diff.compare_blocks
       ~compare_state_root:false
       ~level
       block
       block_with_other_state_root)
    [] ;
  check_rows
    ~__LOC__
    (Block_diff.compare_blocks
       ~compare_state_root:true
       ~level
       block
       block_with_other_state_root)
    [sf "7,,,block_state_root,%s,%s" (hash_s 'd') (hash_s '9')]

let test_state_root_hides_no_field () =
  check_rows
    ~__LOC__
    (Block_diff.compare_blocks
       ~compare_state_root:false
       ~level
       block
       {block_with_other_state_root with gasLimit = Qty (Z.of_int 40_000_000)})
    ["7,,,block_gas_limit,30000000,40000000"]

let test_unexplained_block_hash () =
  check_rows
    ~__LOC__
    (Block_diff.compare_blocks
       ~compare_state_root:true
       ~level
       block
       {block with hash = block_hash 'f'})
    [sf "7,,,block_hash,%s,%s" (hash_s 'a') (hash_s 'f')]

let tezos_block : L2_types.Tezos_block.t =
  {
    hash = block_hash 'a';
    level = 7l;
    timestamp = Time.Protocol.of_seconds 1_000L;
    parent_hash = block_hash 'b';
    protocol = T024;
    next_protocol = T024;
    operations = Bytes.empty;
    state_root = Bytes.make 32 '\000';
  }

let tezos_block_with_other_state_root =
  {tezos_block with hash = block_hash 'f'; state_root = Bytes.make 32 '\x11'}

let compare_tezos_blocks ?(compare_state_root = false) node shadow =
  Block_diff.compare_tezos_blocks
    ~compare_state_root
    ~level
    (Some node)
    (Some shadow)

let test_tezos_block_missing () =
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks
       ~compare_state_root:true
       ~level
       (Some tezos_block)
       None)
    [sf "7,,,tezos_block_missing_in_candidate,%s," (hash_s 'a')] ;
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks
       ~compare_state_root:true
       ~level
       None
       (Some tezos_block))
    [sf "7,,,tezos_block_missing_in_reference,,%s" (hash_s 'a')] ;
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks ~compare_state_root:true ~level None None)
    []

let test_tezos_state_root () =
  check_rows
    ~__LOC__
    (compare_tezos_blocks tezos_block tezos_block_with_other_state_root)
    [] ;
  check_rows
    ~__LOC__
    (compare_tezos_blocks
       ~compare_state_root:true
       tezos_block
       tezos_block_with_other_state_root)
    [sf "7,,,tezos_state_root,%s,%s" (String.make 64 '0') (String.make 64 '1')]

let test_tezos_state_root_hides_no_field () =
  let timestamp = Time.Protocol.of_seconds 1_001L in
  check_rows
    ~__LOC__
    (compare_tezos_blocks
       tezos_block
       {tezos_block_with_other_state_root with timestamp})
    [
      sf
        "7,,,tezos_timestamp,%s,%s"
        (Time.Protocol.to_notation tezos_block.timestamp)
        (Time.Protocol.to_notation timestamp);
    ]

let test_tezos_unexplained_block_hash () =
  check_rows
    ~__LOC__
    (compare_tezos_blocks
       ~compare_state_root:true
       tezos_block
       {tezos_block with hash = block_hash 'f'})
    [sf "7,,,tezos_block_hash,%s,%s" (hash_s 'a') (hash_s 'f')]

(* The first Tezos block is its own parent. *)
let test_tezos_first_block () =
  let first (b : L2_types.Tezos_block.t) = {b with parent_hash = b.hash} in
  check_rows
    ~__LOC__
    (compare_tezos_blocks
       (first tezos_block)
       (first tezos_block_with_other_state_root))
    []

let tests =
  [
    ( "EVM blocks",
      [
        ("identical blocks", `Quick, test_identical_blocks);
        ("the state root is compared on demand", `Quick, test_state_root);
        ( "an ignored state root hides no other field",
          `Quick,
          test_state_root_hides_no_field );
        ( "an unexplained block hash is reported",
          `Quick,
          test_unexplained_block_hash );
      ] );
    ( "Tezos blocks",
      [
        ("a missing block is reported", `Quick, test_tezos_block_missing);
        ("the state root is compared on demand", `Quick, test_tezos_state_root);
        ( "an ignored state root hides no other field",
          `Quick,
          test_tezos_state_root_hides_no_field );
        ( "an unexplained block hash is reported",
          `Quick,
          test_tezos_unexplained_block_hash );
        ( "the first block being its own parent is no difference",
          `Quick,
          test_tezos_first_block );
      ] );
  ]

let () = Alcotest.run ~__FILE__ "Block diff" tests

let () = Test.run ()
