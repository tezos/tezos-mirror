(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2023 Marigold <contact@marigold.dev>                        *)
(* Copyright (c) 2024-2025 Functori <contact@functori.com>                   *)
(*                                                                           *)
(*****************************************************************************)

type chain_id = Chain_id of Z.t [@@ocaml.unboxed]

module Chain_id = struct
  let of_string_exn s = Chain_id (Z.of_string s)

  let to_string (Chain_id s) = Z.to_string s

  let encoding =
    Data_encoding.conv
      (fun (Chain_id c) -> Helpers.z_to_hexa c)
      of_string_exn
      Data_encoding.string

  let decode_le bytes = Chain_id (Helpers.decode_z_le bytes)

  let encode_le (Chain_id z) = Z.to_bits z

  let decode_be bytes = Chain_id (Helpers.decode_z_be bytes)

  let encode_be (Chain_id z) = Helpers.encode_z_be z

  let compare (Chain_id c1) (Chain_id c2) = Z.compare c1 c2

  let equal (Chain_id c1) (Chain_id c2) = Z.compare c1 c2 = 0

  let pp fmt (Chain_id cid) =
    Format.fprintf fmt "Chain_id (%s)" (Z.to_string cid)
end

type evm_chain_family = Evm_chain_family

type michelson_chain_family = Michelson_chain_family

type _ chain_family =
  | EVM : evm_chain_family chain_family
  | Michelson : michelson_chain_family chain_family

type ex_chain_family = Ex_chain_family : _ chain_family -> ex_chain_family

module Chain_family = struct
  let to_string (type f) : f chain_family -> string = function
    | EVM -> "EVM"
    | Michelson -> "Michelson"

  let of_string_exn s =
    match String.lowercase_ascii s with
    | "evm" -> Ex_chain_family EVM
    | "michelson" -> Ex_chain_family Michelson
    | _ -> invalid_arg "Chain_family.of_string"

  let of_bytes bytes =
    match String.lowercase_ascii (Bytes.to_string bytes) with
    | "evm" -> Ok (Ex_chain_family EVM)
    | "michelson" -> Ok (Ex_chain_family Michelson)
    | s -> error_with "Chain_family.of_bytes: invalid chain family %s" s

  let encoding =
    Data_encoding.string_enum
      [("EVM", Ex_chain_family EVM); ("Michelson", Ex_chain_family Michelson)]

  let pp fmt cf = Format.fprintf fmt "%s" (to_string cf)
end

module Tezos_block = struct
  module Version = struct
    type t = V0 | V1 | V2

    let from_bytes (bytes : bytes) : t =
      match Rlp.decode_int bytes with
      | Ok 0 -> V0
      | Ok 1 -> V1
      | Ok 2 -> V2
      | Ok _ -> raise (Invalid_argument "Expected a valid version")
      | Error _ ->
          (* TODO: Instead of raising an exception, return the Result *)
          raise
            (Invalid_argument "Unexpected version read for a L2 Tezos block")

    let to_bytes (version : t) : bytes =
      let version = match version with V0 -> 0 | V1 -> 1 | V2 -> 2 in
      Rlp.encode_int version
  end

  module Protocol = struct
    type t = T024 | U025

    let from_bytes (bytes : bytes) : t =
      match Rlp.decode_int bytes with
      | Ok 24 -> T024
      | Ok 25 -> U025
      | Ok _ -> raise (Invalid_argument "Expected a valid protocol")
      | Error _ ->
          (* TODO: Instead of raising an exception, return the Result *)
          raise (Invalid_argument "Unexpected protocol read")

    let to_bytes (protocol : t) : bytes =
      let protocol = match protocol with T024 -> 24 | U025 -> 25 in
      Rlp.encode_int protocol

    let to_string = function T024 -> "T024" | U025 -> "U025"
  end

  let decode_block_hash = Ethereum_types.decode_block_hash

  let genesis_parent_hash =
    (* This Hex comes from this b58 hash 'BLockGenesisGenesisGenesisGenesisGenesis1db77eJNeJ9' *)
    (* That is the ghostnet genesis hash according to 'devtools/get_contracts/config.ml' *)
    Ethereum_types.Block_hash
      (Hex "8fcf233671b6a04fcf679d2a381c2544ea6c1ea29ba6157776ed8423e7c02934")

  module V1 = struct
    type t = {
      hash : Ethereum_types.block_hash;
      level : int32;
      timestamp : Time.Protocol.t;
      parent_hash : Ethereum_types.block_hash;
      protocol : Protocol.t;
      next_protocol : Protocol.t;
          (* Deserialization of operation and receipts is delayed to
             avoid introducing a dependency from this lib_encodings to
             the protocol. *)
      operations : bytes;
    }

    let from_rlp (block_rlp : Rlp.item list) : t =
      let open Rlp in
      match block_rlp with
      | [
       Value hash;
       Value level;
       Value previous_hash;
       Value timestamp;
       Value protocol;
       Value next_protocol;
       Value operations;
      ] ->
          let level = Bytes.get_int32_le level 0 in
          let hash = decode_block_hash hash in
          let parent_hash = decode_block_hash previous_hash in
          let timestamp =
            Time.Protocol.of_seconds @@ Bytes.get_int64_le timestamp 0
          in
          let protocol = Protocol.from_bytes protocol in
          let next_protocol = Protocol.from_bytes next_protocol in
          {
            hash;
            level;
            timestamp;
            parent_hash;
            protocol;
            next_protocol;
            operations;
          }
      | _ ->
          raise
            (Invalid_argument
               "Expected a RLP list of 8 elements (including the version field)")

    (* V1 -> V2 upgrade lives in `V2.of_v1` since it needs the V2 type
       which is defined below. V1 is kept as a decode-only stepping
       stone: a post-V2 node must still be able to read store entries
       written by a pre-V2 kernel during a cut-over, but never emits
       V1-shaped blocks. *)
  end

  module V2 = struct
    let version = Version.V2

    type t = {
      hash : Ethereum_types.block_hash;
      level : int32;
      timestamp : Time.Protocol.t;
      parent_hash : Ethereum_types.block_hash;
      protocol : Protocol.t;
      next_protocol : Protocol.t;
          (* Deserialization of operation and receipts is delayed to
             avoid introducing a dependency from this lib_encodings to
             the protocol. *)
      operations : bytes;
          (* Fixed 32 bytes:
             keccak256(h(/tez/tez_accounts) || h(/tez/big_maps)
             || blueprint_hash), with 32 zero bytes for h(/tez/big_maps)
             while it does not exist. Blocks before storage version 80
             omit h(/tez/big_maps). A block with an all-zero state_root
             pre-dates the feature (V0/V1 upgrades fill zeros). *)
      state_root : bytes;
    }

    let from_rlp (block_rlp : Rlp.item list) : t =
      let open Rlp in
      match block_rlp with
      | [
       Value hash;
       Value level;
       Value previous_hash;
       Value timestamp;
       Value protocol;
       Value next_protocol;
       Value operations;
       Value state_root;
      ] ->
          let level = Bytes.get_int32_le level 0 in
          let hash = decode_block_hash hash in
          let parent_hash = decode_block_hash previous_hash in
          let timestamp =
            Time.Protocol.of_seconds @@ Bytes.get_int64_le timestamp 0
          in
          let protocol = Protocol.from_bytes protocol in
          let next_protocol = Protocol.from_bytes next_protocol in
          {
            hash;
            level;
            timestamp;
            parent_hash;
            protocol;
            next_protocol;
            operations;
            state_root;
          }
      | _ ->
          raise
            (Invalid_argument
               "Expected a RLP list of 9 elements (including the version field)")

    let to_latest = Fun.id

    (* Upgrade a V1 block to V2 by zero-filling `state_root`. V1 blocks
       pre-date the state_root feature; no Michelson chain ever produced
       such a block in production, but we still decode them because the
       node must be able to read store entries written by a pre-V2
       kernel during a cut-over. *)
    let of_v1 (v : V1.t) : t =
      let {
        V1.hash;
        level;
        timestamp;
        parent_hash;
        protocol;
        next_protocol;
        operations;
      } =
        v
      in
      {
        hash;
        level;
        timestamp;
        parent_hash;
        protocol;
        next_protocol;
        operations;
        state_root = Bytes.make 32 '\x00';
      }

    (* Serialize a block using the V2 version of the block RLP format. *)
    let block_to_rlp
        {
          hash;
          level;
          timestamp;
          parent_hash;
          protocol;
          next_protocol;
          operations;
          state_root;
        } =
      let open Rlp in
      let level = Helpers.encode_i32_le level in
      let version = Version.to_bytes version in
      let hash = Ethereum_types.encode_block_hash hash in
      let previous_hash = Ethereum_types.encode_block_hash parent_hash in
      let timestamp = Ethereum_types.timestamp_to_bytes timestamp in
      let protocol = Protocol.to_bytes protocol in
      let next_protocol = Protocol.to_bytes next_protocol in
      let item =
        List
          [
            Value version;
            Value hash;
            Value level;
            Value previous_hash;
            Value timestamp;
            Value protocol;
            Value next_protocol;
            Value operations;
            Value state_root;
          ]
      in
      encode item

    let encode_block_for_store (block : t) : (string, string) result =
      Ok (Bytes.to_string (block_to_rlp block))
  end

  module Latest = V2

  module V0 = struct
    let version = Version.V0

    type t = {
      hash : Ethereum_types.block_hash;
      level : int32;
      timestamp : Time.Protocol.t;
      parent_hash : Ethereum_types.block_hash;
          (* Deserialization of operation and receipts is delayed to
             avoid introducing a dependency from this lib_encodings to
             the protocol. *)
      operations : bytes;
    }

    let from_rlp (block_rlp : Rlp.item list) : t =
      let open Rlp in
      match block_rlp with
      | [
       Value hash;
       Value level;
       Value previous_hash;
       Value timestamp;
       Value operations;
      ] ->
          let level = Bytes.get_int32_le level 0 in
          let hash = decode_block_hash hash in
          let parent_hash = decode_block_hash previous_hash in
          let timestamp = Ethereum_types.timestamp_of_bytes timestamp in
          {hash; level; timestamp; parent_hash; operations}
      | _ ->
          raise
            (Invalid_argument
               "Expected a RLP list of 6 elements (including the version field)")

    (* Upgrade a V0 block to V1. V0 lacked the protocol fields added
       in V1; fill them with the oldest protocol the Michelson runtime
       still supports (T024), since S023 support has been dropped. *)
    let to_v1 ({hash; level; timestamp; parent_hash; operations} : t) : V1.t =
      {
        hash;
        level;
        timestamp;
        parent_hash;
        operations;
        protocol = Protocol.T024;
        next_protocol = Protocol.T024;
      }

    let to_latest (v : t) : Latest.t = V2.of_v1 (to_v1 v)

    (* Serialize a block using the V0 version of the block RLP format. *)
    let block_to_rlp {hash; level; timestamp; parent_hash; operations} =
      let open Rlp in
      let level = Helpers.encode_i32_le level in
      let version = Version.to_bytes version in
      let hash = Ethereum_types.encode_block_hash hash in
      let previous_hash = Ethereum_types.encode_block_hash parent_hash in
      let timestamp = Ethereum_types.timestamp_to_bytes timestamp in
      let item =
        List
          [
            Value version;
            Value hash;
            Value level;
            Value previous_hash;
            Value timestamp;
            Value operations;
          ]
      in
      encode item

    let encode_block_for_store (block : t) : (string, string) result =
      Ok (Bytes.to_string (block_to_rlp block))
  end

  module Legacy = struct
    type t = V0.t = {
      hash : Ethereum_types.block_hash;
      level : int32;
      timestamp : Time.Protocol.t;
      parent_hash : Ethereum_types.block_hash;
          (* Deserialization of operation and receipts is delayed to
           avoid introducing a dependency from this lib_encodings to
           the protocol. *)
      operations : bytes;
    }

    let encoding : t Data_encoding.t =
      let open Data_encoding in
      let timestamp_encoding = Time.Protocol.encoding in
      let block_hash_encoding =
        let open Ethereum_types in
        conv
          (fun (Block_hash (Hex s)) -> Hex.to_bytes_exn (`Hex s))
          (fun b ->
            let (`Hex s) = Hex.of_bytes b in
            Block_hash (Hex s))
          (Fixed.bytes 32)
      in
      def "legacy_tezlink_block"
      @@ conv
           (fun {hash; level; parent_hash; timestamp; operations} ->
             (hash, level, parent_hash, timestamp, operations))
           (fun (hash, level, parent_hash, timestamp, operations) ->
             {hash; level; parent_hash; timestamp; operations})
           (obj5
              (req "hash" block_hash_encoding)
              (req "level" int32)
              (req "parent_hash" block_hash_encoding)
              (req "timestamp" timestamp_encoding)
              (req "operations" bytes))

    let () = Data_encoding.Registration.register encoding

    let to_latest : t -> Latest.t = V0.to_latest

    let encode_block_for_store (block : t) : (string, string) result =
      Result.map_error
        (Format.asprintf
           "Not a valid block: %a"
           Data_encoding.Binary.pp_write_error)
        (Data_encoding.Binary.to_string encoding block)
  end

  include Latest

  let block_from_kernel bytes =
    match Rlp.decode bytes with
    | Ok (Rlp.List (Value version :: block_rlp)) -> (
        let version = Version.from_bytes version in
        match version with
        | V0 -> V0.to_latest @@ V0.from_rlp block_rlp
        | V1 -> V2.of_v1 @@ V1.from_rlp block_rlp
        | V2 -> V2.to_latest @@ V2.from_rlp block_rlp)
    | _ ->
        (* The octez-evm-node needs to be retro compatible with legacy Data_encoding *)
        Legacy.to_latest
        @@ Data_encoding.Binary.of_bytes_exn Legacy.encoding bytes

  let decode_block_for_store (block : string) : (t, string) result =
    try Ok (block_from_kernel (Bytes.of_string block))
    with exn -> Error (Printexc.to_string exn)

  module Internal_for_test = struct
    module V0 = V0
    module Legacy = Legacy
  end
end

type 'a block = Eth of 'a Ethereum_types.block | Tez of Tezos_block.t

let block_hash block =
  match block with Eth block -> block.hash | Tez block -> block.hash

let block_number block =
  match block with
  | Eth block -> block.number
  | Tez block -> Ethereum_types.Qty (Z.of_int32 block.level)

let block_number_of_transactions block =
  match block with
  | Eth block ->
      let number_of_transactions =
        match block.transactions with
        | TxHash l -> List.length l
        | TxFull l -> List.length l
      in
      number_of_transactions
  | Tez _ -> 0

let block_parent block =
  match block with Eth block -> block.parent | Tez block -> block.parent_hash

let decode_block_hash (type f) ~(chain_family : f chain_family) bytes =
  match chain_family with
  | EVM -> Ethereum_types.decode_block_hash bytes
  | Michelson -> Tezos_block.decode_block_hash bytes

let genesis_parent_hash (type f) ~(chain_family : f chain_family) =
  match chain_family with
  | EVM -> Ethereum_types.genesis_parent_hash
  | Michelson -> Tezos_block.genesis_parent_hash

let block_from_bytes (type f) ~(chain_family : f chain_family) bytes =
  match chain_family with
  | EVM ->
      let eth_block = Ethereum_types.block_from_rlp bytes in
      Eth eth_block
  | Michelson ->
      let tez_block = Tezos_block.block_from_kernel bytes in
      Tez tez_block
