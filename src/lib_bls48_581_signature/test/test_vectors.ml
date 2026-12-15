(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    BLS48-581 signature
    Invocation:   dune exec src/lib_bls48_581_signature/test/main.exe \
                  -- --file test_vectors.ml
    Subject:      Test vectors: RFC 9380 expand_message_xmd(SHA-512), and
                  vectors from the independent Python reference
                  implementation in reference/ (hash to G2, KeyGen, public
                  keys, Basic, Aug and Pop signatures, proofs of possession).
*)

open Bls48_581_signature

let hex b = Hex.(show (of_bytes b))

let check_bytes msg expected actual =
  Alcotest.(check string) msg (hex expected) (hex actual)

let check_bool msg expected actual = Alcotest.(check bool) msg expected actual

let test_expand_message_xmd () =
  let dst = Bytes.of_string "QUUX-V01-CS02-with-expander-SHA512-256" in
  List.iter
    (fun (msg, len, expected) ->
      check_bytes
        (Printf.sprintf "msg of %d bytes, len %d" (String.length msg) len)
        (Hex.to_bytes (`Hex expected))
        (Internal_for_tests.expand_message_xmd ~dst (Bytes.of_string msg) len))
    Rfc9380_vectors.expand_message_xmd_sha512

let test_hash_to_g2 () =
  List.iter
    (fun (dst, msg, expected) ->
      check_bytes
        (Printf.sprintf "msg of %d bytes" (String.length msg))
        (Bytes.of_string expected)
        (Primitive.hash_to_g2 ~dst:(Bytes.of_string dst) (Bytes.of_string msg)))
    Reference_vectors.hash_to_g2

let test_keygen () =
  List.iter
    (fun (ikm, key_info, sk, pk) ->
      let key_info = Bytes.of_string key_info in
      let computed = generate_sk ~key_info (Bytes.of_string ikm) in
      check_bytes "sk" (Bytes.of_string sk) (sk_to_bytes computed) ;
      check_bytes
        "pk"
        (Bytes.of_string pk)
        (MinPk.pk_to_bytes (MinPk.derive_pk computed)) ;
      check_bool
        "pk_of_bytes_opt accepts it"
        true
        (Option.is_some (MinPk.pk_of_bytes_opt (Bytes.of_string pk))))
    Reference_vectors.keygen

let test_signatures () =
  List.iter
    (fun (scheme, sk, msg, expected) ->
      let sk = sk_of_bytes_exn (Bytes.of_string sk) in
      let pk = MinPk.derive_pk sk in
      let msg = Bytes.of_string msg in
      let expected = Bytes.of_string expected in
      let signature, valid =
        match scheme with
        | "NUL" ->
            let s = MinPk.Basic.sign sk msg in
            (MinPk.signature_to_bytes s, MinPk.Basic.verify pk msg s)
        | "AUG" ->
            let s = MinPk.Aug.sign sk msg in
            (MinPk.signature_to_bytes s, MinPk.Aug.verify pk msg s)
        | "POP" ->
            let s = MinPk.Pop.sign sk msg in
            (MinPk.signature_to_bytes s, MinPk.Pop.verify pk msg s)
        | "POP_PROOF" ->
            let proof = MinPk.Pop.pop_prove sk in
            (proof, MinPk.Pop.pop_verify pk proof)
        | s -> Alcotest.failf "unknown scheme %s" s
      in
      check_bytes scheme expected signature ;
      check_bool (scheme ^ " verifies") true valid)
    Reference_vectors.signatures

let () =
  Alcotest.run
    ~__FILE__
    "BLS48-581 signature test vectors"
    [
      ( "RFC 9380",
        [Alcotest.test_case "expand_message_xmd" `Quick test_expand_message_xmd]
      );
      ( "reference implementation",
        [
          Alcotest.test_case "hash to G2" `Quick test_hash_to_g2;
          Alcotest.test_case "KeyGen and public keys" `Quick test_keygen;
          Alcotest.test_case "signatures" `Quick test_signatures;
        ] );
    ]
