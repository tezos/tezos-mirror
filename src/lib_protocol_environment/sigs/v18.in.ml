module type T = sig
  module CamlinternalFormatBasics : module type of struct
    include Tezos_protocol_environment_sigs_internals.CamlinternalFormatBasics
  end

  module Pervasives : [%sig "v18/pervasives.mli"]

  open Pervasives

  module Either : [%sig "v18/either.mli"]

  module String : [%sig "v18/string.mli"]

  module Char : [%sig "v18/char.mli"]

  module Bytes : [%sig "v18/bytes.mli"]

  module Int32 : [%sig "v18/int32.mli"]

  module Int64 : [%sig "v18/int64.mli"]

  module Format : [%sig "v18/format.mli"]

  module Logging : [%sig "v18/logging.mli"]

  module Hex : [%sig "v18/hex.mli"]

  module Z : [%sig "v18/z.mli"]

  module Q : [%sig "v18/q.mli"]

  module Lwt : [%sig "v18/lwt.mli"]

  module Data_encoding : [%sig "v18/data_encoding.mli"]

  module Raw_hashes : [%sig "v18/raw_hashes.mli"]

  module Compare : [%sig "v18/compare.mli"]

  module Time : [%sig "v18/time.mli"]

  module TzEndian : [%sig "v18/tzEndian.mli"]

  module Bits : [%sig "v18/bits.mli"]

  module Equality_witness : [%sig "v18/equality_witness.mli"]

  module FallbackArray : [%sig "v18/fallbackArray.mli"]

  module Error_monad : [%sig "v18/error_monad.mli"]

  open Error_monad

  module Seq : [%sig "v18/seq.mli"]

  module List : [%sig "v18/list.mli"]

  module Array : [%sig "v18/array.mli"]

  module Set : [%sig "v18/set.mli"]

  module Map : [%sig "v18/map.mli"]

  module Bitset : [%sig "v18/bitset.mli"]

  module Option : [%sig "v18/option.mli"]

  module Result : [%sig "v18/result.mli"]

  module RPC_arg : [%sig "v18/RPC_arg.mli"]

  module RPC_path : [%sig "v18/RPC_path.mli"]

  module RPC_query : [%sig "v18/RPC_query.mli"]

  module RPC_service : [%sig "v18/RPC_service.mli"]

  module RPC_answer : [%sig "v18/RPC_answer.mli"]

  module RPC_directory : [%sig "v18/RPC_directory.mli"]

  module Base58 : [%sig "v18/base58.mli"]

  module S : [%sig "v18/s.mli"]

  module Blake2B : [%sig "v18/blake2B.mli"]

  module Mldsa44 : [%sig "v18/mldsa44.mli"]

  module Slhdsa : [%sig "v18/slhdsa.mli"]

  module Bls : [%sig "v18/bls.mli"]

  module Bls48 : [%sig "v18/bls48.mli"]

  module Ed25519 : [%sig "v18/ed25519.mli"]

  module Secp256k1 : [%sig "v18/secp256k1.mli"]

  module P256 : [%sig "v18/p256.mli"]

  module Chain_id : [%sig "v18/chain_id.mli"]

  module Signature : [%sig "v18/signature.mli"]

  module Block_hash : [%sig "v18/block_hash.mli"]

  module Operation_hash : [%sig "v18/operation_hash.mli"]

  module Operation_list_hash : [%sig "v18/operation_list_hash.mli"]

  module Operation_list_list_hash : [%sig "v18/operation_list_list_hash.mli"]

  module Protocol_hash : [%sig "v18/protocol_hash.mli"]

  module Context_hash : [%sig "v18/context_hash.mli"]

  module Account_hash : [%sig "v18/account_hash.mli"]

  module Sapling : [%sig "v18/sapling.mli"]

  module Timelock : [%sig "v18/timelock.mli"]

  module Vdf : [%sig "v18/vdf.mli"]

  module Micheline : [%sig "v18/micheline.mli"]

  module Block_header : [%sig "v18/block_header.mli"]

  module Bounded : [%sig "v18/bounded.mli"]

  module Fitness : [%sig "v18/fitness.mli"]

  module Operation : [%sig "v18/operation.mli"]

  module Context : [%sig "v18/context.mli"]

  module Updater : [%sig "v18/updater.mli"]

  module RPC_context : [%sig "v18/RPC_context.mli"]

  module Context_binary : [%sig "v18/context_binary.mli"]

  module Plonk : [%sig "v18/plonk.mli"]

  module Dal : [%sig "v18/dal.mli"]

  module Skip_list : [%sig "v18/skip_list.mli"]

  module Smart_rollup : [%sig "v18/smart_rollup.mli"]

  module Wasm_2_0_0 : [%sig "v18/wasm_2_0_0.mli"]

  module Riscv : [%sig "v18/riscv.mli"]
end
