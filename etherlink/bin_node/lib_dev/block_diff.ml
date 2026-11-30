(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Ethereum_types

type kind =
  | Candidate_failure
  | Block_hash
  | Tezos_block_missing_in_candidate
  | Tezos_block_missing_in_reference
  | Tezos_block_hash

let kind_to_string = function
  | Candidate_failure -> "candidate_failure"
  | Block_hash -> "block_hash"
  | Tezos_block_missing_in_candidate -> "tezos_block_missing_in_candidate"
  | Tezos_block_missing_in_reference -> "tezos_block_missing_in_reference"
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

let compare_blocks ~level (reference : _ block) (candidate : _ block) =
  if reference.hash = candidate.hash then []
  else
    [
      block_row
        ~level
        Block_hash
        (block_hash_s reference.hash)
        (block_hash_s candidate.hash);
    ]

let compare_tezos_blocks ~level (reference : L2_types.Tezos_block.t option)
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
      [
        block_row
          ~level
          Tezos_block_hash
          (block_hash_s reference.hash)
          (block_hash_s candidate.hash);
      ]
