(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2021 Marigold <contact@marigold.dev>                        *)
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

(** Testing
    -------
    Component:    Operation_repr
    Invocation:   dune exec src/proto_027_PtVienna/lib_protocol/test/unit/main.exe \
                  -- --file test_operation_repr.ml
    Dependencies: --
    Subject:      To test the modules (including the top-level)
                  in operation_repr.ml as individual units, particularly
                  failure cases. Superficial goal: increase coverage percentage.
*)
open Protocol

open Tztest

module Test_operation_repr = struct
  open Operation_repr

  let test_of_list_single_case () =
    let open Lwt_result_wrap_syntax in
    let op =
      Manager_operation
        {
          fee = Obj.magic 0;
          operation = Obj.magic 0;
          gas_limit = Obj.magic 0;
          storage_limit = Obj.magic 0;
          counter = Obj.magic 0;
          source = Obj.magic 0;
        }
    in
    let*?@ contents_list = of_list [Contents op] in
    match contents_list with
    | Contents_list (Single op') when Obj.repr op == Obj.repr op' -> return_unit
    | _ -> failwith "Unexpected value"

  let test_of_list_multiple_case () =
    let open Lwt_result_wrap_syntax in
    let op1 =
      Manager_operation
        {
          fee = Obj.magic 0;
          operation = Obj.magic 0;
          gas_limit = Obj.magic 0;
          storage_limit = Obj.magic 0;
          counter = Obj.magic 0;
          source = Obj.magic 0;
        }
    in
    let op2 =
      Manager_operation
        {
          fee = Obj.magic 1;
          operation = Obj.magic 0;
          gas_limit = Obj.magic 0;
          storage_limit = Obj.magic 0;
          counter = Obj.magic 0;
          source = Obj.magic 0;
        }
    in
    let*?@ contents_list = of_list [Contents op1; Contents op2] in
    match contents_list with
    | Contents_list (Cons (op1', Single op2'))
      when Obj.repr op1 == Obj.repr op1' && Obj.repr op2 == Obj.repr op2' ->
        return_unit
    | _ -> failwith "Unexpected value"

  let test_of_list_empty_case () =
    let open Lwt_result_syntax in
    match of_list [] with
    | Ok _ -> failwith "of_list of an empty list was expected to fail"
    | Error _ -> return_unit

  let zero_bls =
    match Signature.(split_signature (Bls Signature.Bls.zero)) with
    | {prefix = None; _} -> assert false
    | {prefix = Some prefix; suffix} ->
        let prefix =
          Data_encoding.Binary.to_bytes_exn Signature.prefix_encoding prefix
        in
        (Bytes.cat (Bytes.of_string "\255") prefix, suffix)

  let test_split_signatures error assemble =
    let open Lwt_result_syntax in
    let op_bytes =
      Data_encoding.Binary.to_bytes_exn
        Operation_repr.contents_encoding
        (Contents (Failing_noop ""))
    in
    let prefix, suffix = zero_bls in
    let protocol_data_bytes =
      Bytes.(concat empty) (assemble op_bytes prefix suffix)
    in
    match
      Data_encoding.Binary.of_bytes
        Operation_repr.protocol_data_encoding
        protocol_data_bytes
    with
    | Ok _ -> failwith "Should have failed with %s" error
    | Error (User_invariant_guard e) when e = error -> return_unit
    | Error e ->
        failwith
          "Unexpected error: %a instead of %s"
          Data_encoding.Binary.pp_read_error
          e
          error

  let test_only_signature_prefix () =
    test_split_signatures "Operation lists should not be empty."
    @@ fun _op_bytes prefix suffix -> [prefix; suffix]

  let test_decoding_empty_list () =
    test_split_signatures "Operation lists should not be empty."
    @@ fun _op_bytes _prefix suffix -> [suffix]

  let test_multiple_signature_prefix () =
    test_split_signatures "Signature prefix must appear last"
    @@ fun op_bytes prefix suffix -> [op_bytes; prefix; prefix; suffix]

  let test_signature_prefix_not_final () =
    test_split_signatures "Signature prefix must appear last"
    @@ fun op_bytes prefix suffix -> [prefix; op_bytes; suffix]

  let test_multiple_non_manager () =
    test_split_signatures
      "Operation list of length > 1 should only contain manager operations."
    @@ fun op_bytes prefix suffix -> [op_bytes; op_bytes; prefix; suffix]

  (* Read only the tag. A recognised case would either decode or ask for
     its payload. Only an unassigned outer tag fails with [Unexpected_tag 9]. *)
  let test_tag_of_drain_delegate_is_unused () =
    let open Lwt_result_syntax in
    match Data_encoding.Binary.of_string contents_encoding "\x09" with
    | Error (Unexpected_tag 9) -> return_unit
    | Error err ->
        failwith
          "Expected unknown operation tag 9, got %a"
          Data_encoding.Binary.pp_read_error
          err
    | Ok _ -> failwith "Operation tag 9 is assigned"

  (* The proof of possession of a consensus key is over
     "Tezos consensus key" || chain_id || delegate || public_key (see
     [consensus_key_proof_message]). The expected bytes below are written by
     hand, so that a change of the layout or of the label
     is visible. They use mainnet, the delegate
     tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx, an Ed25519 and a BLS key. *)
  let consensus_key_proof_label_hex = "54657a6f7320636f6e73656e737573206b6579"

  let mainnet_chain_id = Chain_id.of_b58check_exn "NetXdQprcVkpaWU"

  let mainnet_chain_id_hex = "7a06a770"

  let proof_delegate_hash_hex = "02298c03ed7d454a101eb7022bc95f7e5f41ac78"

  let proof_delegate =
    Implicit_account_repr.of_pkh
      (Signature.Public_key_hash.of_b58check_exn
         "tz1KqTpEZ7Yob7QbPE4Hy4Wo8fHG8LhKxZSx")

  (* [expected_message_hex public_key_hex] is the message for
     [proof_delegate] on mainnet, [public_key_hex] being the tag and the
     bytes of the key. *)
  let expected_message_hex public_key_hex =
    consensus_key_proof_label_hex ^ mainnet_chain_id_hex ^ "00"
    ^ proof_delegate_hash_hex ^ public_key_hex

  let test_consensus_key_proof_message () =
    List.iter_es
      (fun (public_key, public_key_hex) ->
        let message =
          consensus_key_proof_message
            ~chain_id:mainnet_chain_id
            ~delegate:proof_delegate
            ~public_key:(Signature.Public_key.of_b58check_exn public_key)
        in
        Assert.equal_string
          ~loc:__LOC__
          (expected_message_hex public_key_hex)
          Hex.(show (of_bytes message)))
      [
        ( "edpktzNbDAUjUk697W7gYg2CRuBQjyPxbEg8dLccYYwKSKvkPvjtV9",
          "00"
          ^ "2dc050925cf3a80c0d0fd4589e1d86e2a4e07118e29458a537ed6382cb697d97"
        );
        ( "BLpk1rciwAhpbenX3MCrA3ZbTVYmbrPW1NdKYBLP557NBemGHeQDoug6X7xEGVcgbznnjHaSQy61",
          "03"
          ^ "98e1de1ad777c350f5b3668aa18f5c97435fb23fa238561bf05cc75aa71436da"
          ^ "cd639401e41f622eac205ff701fed55c" );
      ]

  (* The length used to price the check of a proof is that of the message,
     for each scheme. *)
  let test_consensus_key_proof_message_length () =
    List.iter_es
      (fun algo ->
        let _pkh, public_key, _sk = Signature.generate_key ~algo () in
        Assert.equal_int
          ~loc:__LOC__
          (Bytes.length
             (consensus_key_proof_message
                ~chain_id:mainnet_chain_id
                ~delegate:proof_delegate
                ~public_key))
          (consensus_key_proof_message_length
             ~delegate:proof_delegate
             ~public_key))
      Signature.[Ed25519; Secp256k1; P256; Bls; Bls48]

  (* Sign the literal message directly. Both the typed signature and the
     generic signature decoded from the network must verify. *)
  let test_check_consensus_key_proof_of_literal_bytes () =
    let open Lwt_result_syntax in
    let _pkh, public_key, secret_key =
      Signature.generate_key ~algo:Ed25519 ()
    in
    let public_key_hex =
      Hex.(
        show
          (of_bytes
             (Data_encoding.Binary.to_bytes_exn
                Signature.Public_key.encoding
                public_key)))
    in
    let signed_bytes =
      Hex.to_bytes_exn (`Hex (expected_message_hex public_key_hex))
    in
    let proof = Signature.sign secret_key signed_bytes in
    let check proof =
      check_consensus_key_proof
        ~chain_id:mainnet_chain_id
        ~delegate:proof_delegate
        ~public_key
        proof
    in
    let* () = Assert.is_true ~loc:__LOC__ (check proof) in
    let generic_proof = Signature.of_bytes_exn (Signature.to_bytes proof) in
    let* () =
      Assert.is_true
        ~loc:__LOC__
        (match generic_proof with
        | Unknown _ -> true
        | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _
        | Bls48 _ ->
            false)
    in
    Assert.is_true ~loc:__LOC__ (check generic_proof)
end

let tests =
  [
    tztest
      "of_list: single element input list"
      `Quick
      Test_operation_repr.test_of_list_single_case;
    tztest
      "of_list: multiple element input list"
      `Quick
      Test_operation_repr.test_of_list_multiple_case;
    tztest
      "of_list: empty input list"
      `Quick
      Test_operation_repr.test_of_list_empty_case;
    tztest
      "protocol_data_encoding: only signature prefix"
      `Quick
      Test_operation_repr.test_only_signature_prefix;
    tztest
      "protocol_data_encoding: empty list"
      `Quick
      Test_operation_repr.test_decoding_empty_list;
    tztest
      "protocol_data_encoding: multiple signature prefix"
      `Quick
      Test_operation_repr.test_multiple_signature_prefix;
    tztest
      "protocol_data_encoding: signature prefix not final"
      `Quick
      Test_operation_repr.test_signature_prefix_not_final;
    tztest
      "protocol_data_encoding: multiple non manager"
      `Quick
      Test_operation_repr.test_multiple_non_manager;
    tztest
      "contents_encoding: the tag of Drain_delegate is unused"
      `Quick
      Test_operation_repr.test_tag_of_drain_delegate_is_unused;
    tztest
      "consensus_key_proof_message: bytes of the message"
      `Quick
      Test_operation_repr.test_consensus_key_proof_message;
    tztest
      "consensus_key_proof_message_length: length of the message"
      `Quick
      Test_operation_repr.test_consensus_key_proof_message_length;
    tztest
      "check_consensus_key_proof: signature of literal bytes"
      `Quick
      Test_operation_repr.test_check_consensus_key_proof_of_literal_bytes;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("Operation_repr.ml", tests)]
  |> Lwt_main.run
