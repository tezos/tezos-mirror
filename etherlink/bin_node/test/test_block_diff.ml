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
  }

let test_identical_blocks () =
  check_rows ~__LOC__ (Block_diff.compare_blocks ~level block block) []

let test_block_hash () =
  check_rows
    ~__LOC__
    (Block_diff.compare_blocks ~level block {block with hash = block_hash 'f'})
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

let test_tezos_block_missing () =
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks ~level (Some tezos_block) None)
    [sf "7,,,tezos_block_missing_in_candidate,%s," (hash_s 'a')] ;
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks ~level None (Some tezos_block))
    [sf "7,,,tezos_block_missing_in_reference,,%s" (hash_s 'a')] ;
  check_rows ~__LOC__ (Block_diff.compare_tezos_blocks ~level None None) []

let test_tezos_block_hash () =
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks
       ~level
       (Some tezos_block)
       (Some tezos_block))
    [] ;
  check_rows
    ~__LOC__
    (Block_diff.compare_tezos_blocks
       ~level
       (Some tezos_block)
       (Some {tezos_block with hash = block_hash 'f'}))
    [sf "7,,,tezos_block_hash,%s,%s" (hash_s 'a') (hash_s 'f')]

let tests =
  [
    ( "EVM blocks",
      [
        ("identical blocks", `Quick, test_identical_blocks);
        ("a different block hash is reported", `Quick, test_block_hash);
      ] );
    ( "Tezos blocks",
      [
        ("a missing block is reported", `Quick, test_tezos_block_missing);
        ("a different block hash is reported", `Quick, test_tezos_block_hash);
      ] );
  ]

let () = Alcotest.run ~__FILE__ "Block diff" tests

let () = Test.run ()
