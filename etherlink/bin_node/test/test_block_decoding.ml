(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Bin_evm_node
    Invocation:   dune exec etherlink/bin_node/test/test_block_decoding.exe
    Subject:      Check how the kernel blocks are decoded according to their
                  version tag, and that the Amsterdam header fields are only
                  returned for the blocks that have them.
*)

open Evm_node_lib_dev
open Evm_node_lib_dev_encoding
open Ethereum_types

let number = 42

let value_of_int i = Rlp.Value (Bytes.make 1 (Char.chr i))

let value_of_hash c = Rlp.Value (Bytes.make 32 c)

(* The payload shared by the versions 1, 2 and 3 of the kernel blocks. *)
let payload =
  Rlp.encode
    (Rlp.List
       [
         value_of_int number;
         value_of_hash 'a';
         value_of_hash 'b';
         Value Bytes.empty;
         Value Bytes.empty;
         Value Bytes.empty;
         Value Bytes.empty;
         Value Bytes.empty;
         Value Bytes.empty;
         value_of_int 1;
         List [];
         value_of_int 0;
         value_of_int 10;
         value_of_int 7;
         value_of_hash 'c';
       ])

let tagged tag = Bytes.cat (Bytes.make 1 (Char.chr tag)) payload

let check_amsterdam_fields ~__LOC__ block ~slot_number ~access_list ~requests =
  Alcotest.(check bool)
    (__LOC__ ^ ": slotNumber")
    true
    (block.slotNumber = slot_number) ;
  Alcotest.(check bool)
    (__LOC__ ^ ": blockAccessListHash")
    true
    (block.blockAccessListHash = access_list) ;
  Alcotest.(check bool)
    (__LOC__ ^ ": requestsHash")
    true
    (block.requestsHash = requests)

let json_fields block =
  match
    Data_encoding.Json.construct
      (block_encoding legacy_transaction_object_encoding)
      block
  with
  | `O fields -> List.map fst fields
  | _ -> Alcotest.fail "a block is a JSON object"

let amsterdam_json_fields =
  ["slotNumber"; "blockAccessListHash"; "requestsHash"]

let test_version_2 () =
  let block = block_from_rlp (tagged 2) in
  check_amsterdam_fields
    ~__LOC__
    block
    ~slot_number:None
    ~access_list:None
    ~requests:None ;
  let fields = json_fields block in
  List.iter
    (fun field ->
      Alcotest.(check bool)
        field
        false
        (List.mem ~equal:String.equal field fields))
    amsterdam_json_fields

let test_version_3 () =
  let block = block_from_rlp (tagged 3) in
  check_amsterdam_fields
    ~__LOC__
    block
    ~slot_number:(Some (Qty (Z.of_int number)))
    ~access_list:(Some empty_block_access_list_hash)
    ~requests:(Some empty_requests_hash) ;
  let fields = json_fields block in
  List.iter
    (fun field ->
      Alcotest.(check bool)
        field
        true
        (List.mem ~equal:String.equal field fields))
    amsterdam_json_fields ;
  (* Same payload as the version 2: nothing else changes. *)
  let v2 = block_from_rlp (tagged 2) in
  Alcotest.(check bool)
    "same block but the Amsterdam fields"
    true
    ({
       block with
       slotNumber = None;
       blockAccessListHash = None;
       requestsHash = None;
     }
    = v2)

let test_binary_roundtrip () =
  let encoding = block_encoding legacy_transaction_object_encoding in
  List.iter
    (fun tag ->
      let block = block_from_rlp (tagged tag) in
      let bytes = Data_encoding.Binary.to_bytes_exn encoding block in
      Alcotest.(check bool)
        "binary roundtrip"
        true
        (Data_encoding.Binary.of_bytes_exn encoding bytes = block))
    [1; 2; 3]

(* Rows stored without the Amsterdam fields must still be readable. *)
let test_stored_rows_without_amsterdam_fields () =
  let old_encoding =
    block_encoding_without_amsterdam_fields legacy_transaction_object_encoding
  in
  let block = block_from_rlp (tagged 2) in
  let bytes = Data_encoding.Binary.to_bytes_exn old_encoding block in
  match
    Data_encoding.Binary.of_bytes
      (block_encoding legacy_transaction_object_encoding)
      bytes
  with
  | Ok _ -> Alcotest.fail "the new encoding must not read an old row"
  | Error _ ->
      Alcotest.(check bool)
        "old row"
        true
        (Data_encoding.Binary.of_bytes_exn old_encoding bytes = block)

let legacy_encoding = legacy_transaction_object_encoding

let register_store ~title f =
  Test.register
    ~__FILE__
    ~title
    ~tags:["evm_store"; "block"; "decoding"]
    ~uses_node:false
    ~uses_client:false
    ~uses_admin_client:false
    f

(* The query mirrors the layout of the store's [blocks] table. *)
let raw_block_query =
  Evm_store.Request.(
    (Caqti_type.Std.int ->? Caqti_type.Std.octets)
      ~name:"test_raw_block"
      ~table:"blocks"
      "SELECT zstd_decompress(CAST(block AS BLOB)) FROM blocks WHERE level = ?")

let expect_ok = function
  | Ok x -> x
  | Error err -> Test.fail "%a" pp_print_trace err

(* Stores [block] and returns it as read back by the store, with the bytes of
   its row. *)
let store_and_read store block =
  let open Lwt_result_syntax in
  Evm_store.use store @@ fun conn ->
  let* () = Evm_store.Blocks.store conn block in
  let* read =
    Evm_store.Blocks.find_with_level
      ~full_transaction_object:false
      conn
      block.number
  in
  let* raw =
    Evm_store.with_connection conn @@ fun db ->
    let (Qty n) = block.number in
    Evm_store.Db.find_opt db raw_block_query (Z.to_int n)
  in
  return (read, raw)

let init_store name =
  Lwt.map expect_ok
  @@ Evm_store.init
       ~chain_family:L2_types.EVM
       ~data_dir:(Temp.dir name)
       ~perm:Read_write
       ()

let test_store_pre_amsterdam () =
  register_store ~title:"Pre-Amsterdam blocks are stored as before" @@ fun () ->
  let open Lwt_syntax in
  let* store = init_store "block_store_v2" in
  let block = block_from_rlp (tagged 2) in
  let* result = store_and_read store block in
  let read, raw = expect_ok result in
  let expected =
    Data_encoding.Binary.to_string_exn
      (block_encoding_without_amsterdam_fields legacy_encoding)
      block
  in
  Check.((raw = Some expected) (option string))
    ~error_msg:"stored bytes: expected %R, got %L" ;
  (match read with
  | None -> Test.fail "the block is not found"
  | Some read ->
      check_amsterdam_fields
        ~__LOC__
        read
        ~slot_number:None
        ~access_list:None
        ~requests:None) ;
  unit

let test_store_amsterdam () =
  register_store ~title:"Amsterdam blocks roundtrip through the store"
  @@ fun () ->
  let open Lwt_syntax in
  let* store = init_store "block_store_v3" in
  let block = block_from_rlp (tagged 3) in
  let* result = store_and_read store block in
  let read, raw = expect_ok result in
  let expected =
    Data_encoding.Binary.to_string_exn (block_encoding legacy_encoding) block
  in
  Check.((raw = Some expected) (option string))
    ~error_msg:"stored bytes: expected %R, got %L" ;
  (match read with
  | None -> Test.fail "the block is not found"
  | Some read ->
      check_amsterdam_fields
        ~__LOC__
        read
        ~slot_number:block.slotNumber
        ~access_list:block.blockAccessListHash
        ~requests:block.requestsHash) ;
  unit

let () =
  test_store_pre_amsterdam () ;
  test_store_amsterdam ()

(* A tag this node does not know is not an RLP list, so the legacy decoder
   rejects it instead of reading a block of a newer format as a legacy one. *)
let test_unknown_version () =
  List.iter
    (fun tag ->
      match block_from_rlp (tagged tag) with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.failf "tag %d must be rejected" tag)
    [0; 4; 5; 0x7f]

let tests =
  [
    ( "Block versions",
      [
        ("version 2 has no Amsterdam fields", `Quick, test_version_2);
        ("version 3 has the Amsterdam fields", `Quick, test_version_3);
        ("unknown versions are rejected", `Quick, test_unknown_version);
      ] );
    ( "Stored blocks",
      [
        ("binary roundtrip", `Quick, test_binary_roundtrip);
        ( "rows without the Amsterdam fields",
          `Quick,
          test_stored_rows_without_amsterdam_fields );
      ] );
  ]

let () = Alcotest.run ~__FILE__ "Block decoding" tests

let () = Test.run ()
