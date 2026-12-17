(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Protocol (operation encoding, named-key signatures)
    Invocation:   dune exec src/proto_027_PsVienna/lib_protocol/test/pbt/main.exe \
                  -- --file test_authenticator_encoding.ml
    Subject:      Binary and JSON round-trips of operations signed with a
                  [For_auth] (named key) signature, for every signature
                  scheme, including those whose signatures are longer than
                  the 64-byte signature suffix of operations.
*)

open Protocol
open QCheck2

let signature_pool : Signature.t list =
  let payload = Bytes.of_string "round-trip-test-payload" in
  let sign_with algo =
    let _pkh, _pk, sk = Signature.generate_key ~algo () in
    Signature.sign sk payload
  in
  List.map sign_with [Ed25519; Secp256k1; P256; Bls; Mldsa44]

let gen_signature : Signature.t Gen.t = Gen.oneofl signature_pool

(* The encoding takes any name of at most 255 bytes: which names are
   valid is decided against the keyring of the source. *)
let gen_name : string Gen.t = Gen.(string_size (int_range 0 255))

let operation signature =
  let source =
    let pkh, _, _ = Signature.generate_key ~algo:Ed25519 () in
    Implicit_account_repr.of_pkh pkh
  in
  let contents =
    Operation_repr.Single
      (Manager_operation
         {
           source;
           fee = Tez_repr.zero;
           counter = Manager_counter_repr.init;
           operation = Delegation None;
           gas_limit = Gas_limit_repr.Arith.zero;
           storage_limit = Z.zero;
         })
  in
  Operation_repr.Operation_data {contents; signature = Some signature}

let signature_of (Operation_repr.Operation_data {signature; _}) = signature

let same_signature a b =
  match (a, b) with
  | Some a, Some b -> Operation_repr.Op_signature.equal a b
  | _ -> false

let gen_hash =
  QCheck2.Gen.(
    map Bytes.of_string (string_size (return Authenticator_repr.Hash.size)))

let roundtrip ~name ~f =
  QCheck_alcotest.to_alcotest
  @@ Test.make
       ~name
       ~count:300
       Gen.(triple gen_hash gen_name gen_signature)
       (fun (authenticator_hash, key_name, signature) ->
         let op_signature =
           Operation_repr.For_auth {authenticator_hash; key_name; signature}
         in
         let data = operation op_signature in
         same_signature (Some op_signature) (signature_of (f data)))

let binary_roundtrip =
  roundtrip ~name:"For_auth binary round-trip" ~f:(fun data ->
      Data_encoding.Binary.(
        of_bytes_exn
          Operation_repr.protocol_data_encoding
          (to_bytes_exn Operation_repr.protocol_data_encoding data)))

let json_roundtrip =
  roundtrip ~name:"For_auth JSON round-trip" ~f:(fun data ->
      Data_encoding.Json.(
        destruct
          Operation_repr.protocol_data_encoding
          (construct Operation_repr.protocol_data_encoding data)))

(* The JSON form of a plain signature is still a Base58Check string. *)
let signature_alone_json =
  QCheck_alcotest.to_alcotest
  @@ Test.make
       ~name:"Signature_alone JSON form is unchanged"
       ~count:50
       gen_signature
       (fun signature ->
         let json =
           Data_encoding.Json.construct
             Operation_repr.protocol_data_encoding
             (operation (Signature_alone signature))
         in
         match json with
         | `O fields -> (
             match List.assoc_opt ~equal:String.equal "signature" fields with
             | Some (`String s) ->
                 String.equal s (Signature.to_b58check signature)
             | _ -> false)
         | _ -> false)

(* The last occurrence of [pattern] in [bytes]. *)
let rec rindex ~pattern bytes i =
  if i < 0 then None
  else if Bytes.equal (Bytes.sub bytes i (Bytes.length pattern)) pattern then
    Some i
  else rindex ~pattern bytes (i - 1)

(* In binary, the tag [0xfe] of a named-key signature is followed by its
   case byte, [0x00] (a key of a keyring), then by its authenticator hash.
   The other values of the case byte are refused: they are reserved for
   other kinds of authenticators. *)
let case_byte =
  QCheck_alcotest.to_alcotest
  @@ Test.make
       ~name:"For_auth case byte"
       ~count:100
       Gen.(quad gen_hash gen_name gen_signature (int_range 1 255))
       (fun (authenticator_hash, key_name, signature, case) ->
         let bytes =
           Data_encoding.Binary.to_bytes_exn
             Operation_repr.protocol_data_encoding
             (operation (For_auth {authenticator_hash; key_name; signature}))
         in
         let pattern =
           Bytes.cat (Bytes.of_string "\xfe\x00") authenticator_hash
         in
         match
           rindex ~pattern bytes (Bytes.length bytes - Bytes.length pattern)
         with
         | None -> false
         | Some i ->
             let other_case = Bytes.copy bytes in
             Bytes.set_uint8 other_case (i + 1) case ;
             Option.is_none
               (Data_encoding.Binary.of_bytes_opt
                  Operation_repr.protocol_data_encoding
                  other_case))

(* The signed suffix of a named-key signature starts with the tag and the
   case byte of its binary encoding. *)
let signed_suffix_header =
  QCheck_alcotest.to_alcotest
  @@ Test.make
       ~name:"For_auth signed suffix"
       ~count:50
       Gen.(pair gen_hash gen_name)
       (fun (authenticator_hash, key_name) ->
         let suffix =
           Operation_repr.for_auth_signed_suffix
             ~chain_id:Chain_id.zero
             ~authenticator_hash
             ~key_name
         in
         Bytes.length suffix
         = Operation_repr.for_auth_signed_suffix_length ~key_name
         && Bytes.equal (Bytes.sub suffix 0 2) (Bytes.of_string "\xfe\x00"))

let tests =
  [
    ( "For_auth encoding",
      [
        binary_roundtrip;
        json_roundtrip;
        signature_alone_json;
        case_byte;
        signed_suffix_header;
      ] );
  ]

let () =
  Alcotest.run
    ~__FILE__
    (Protocol.name ^ ": authenticator wire-format encoding")
    tests
