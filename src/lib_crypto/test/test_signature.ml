(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2019-2022 Nomadic Labs <contact@nomadic-labs.com>           *)
(* Copyright (c) 2023 Functori <contact@functori.com>                        *)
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

let test_size () =
  let open Signature in
  let length =
    let _pkh, pk, _sk = generate_key ~algo:Ed25519 () in
    Public_key.size pk
  in
  let expected =
    (* add 1 for the tag of union encoding *)
    (WithExceptions.Option.get ~loc:__LOC__
    @@ Data_encoding.Binary.fixed_length Signature.Ed25519.Public_key.encoding)
    + 1
  in
  assert (Compare.Int.(expected = length)) ;
  let length =
    let _pkh, pk, _sk = generate_key ~algo:P256 () in
    Public_key.size pk
  in
  let expected =
    (* add 1 for the tag of union encoding *)
    (WithExceptions.Option.get ~loc:__LOC__
    @@ Data_encoding.Binary.fixed_length Signature.P256.Public_key.encoding)
    + 1
  in
  assert (Compare.Int.(expected = length)) ;
  let length =
    let _pkh, pk, _sk = generate_key ~algo:Secp256k1 () in
    Public_key.size pk
  in
  let expected =
    (* add 1 for the tag of union encoding *)
    (WithExceptions.Option.get ~loc:__LOC__
    @@ Data_encoding.Binary.fixed_length Signature.Secp256k1.Public_key.encoding
    )
    + 1
  in
  assert (Compare.Int.(expected = length)) ;
  let length =
    let _pkh, pk, _sk = generate_key ~algo:Bls () in
    Public_key.size pk
  in
  let expected =
    (* add 1 for the tag of union encoding *)
    (WithExceptions.Option.get ~loc:__LOC__
    @@ Data_encoding.Binary.fixed_length Bls.Public_key.encoding)
    + 1
  in
  assert (Compare.Int.(expected = length))

let test_of_bytes_without_validation () =
  List.iter
    (fun algo ->
      let _pkh, pk, _sk = Signature.generate_key ~algo () in
      let bytes =
        Data_encoding.Binary.to_bytes_exn Signature.Public_key.encoding pk
      in
      let pk2 = Signature.Public_key.of_bytes_without_validation bytes in
      assert (Some pk = pk2))
    [Ed25519; Secp256k1; P256; Bls; Slhdsa; Bls48]

(* An empty byte sequence has no tag: it is not a public key, and decoding
   it does not raise. *)
let test_of_bytes_without_validation_empty () =
  Alcotest.(check bool)
    "empty bytes"
    true
    (Option.is_none
       (Signature.Public_key.of_bytes_without_validation Bytes.empty))

let secp256k1_sig_to_hex signature =
  Hex.show @@ Hex.of_string
  @@ Data_encoding.Binary.to_string_exn Signature.Secp256k1.encoding signature

let get_secp256k1_secret_key sk =
  Option.value_f ~default:(fun () -> failwith "Invalid secret key.")
  @@ Option.bind
       (Hex.to_string (`Hex sk))
       (Data_encoding.Binary.of_string_opt
          Signature.Secp256k1.Secret_key.encoding)

let test_secp256k1_keccak256 () =
  let get_signed_msgs secret_key =
    List.map
      (fun msg ->
        Signature.Secp256k1.sign_keccak256 secret_key (String.to_bytes msg))
      Vectors_secp256k1_keccak256.msgs
  in
  let verify_signatures ~pk ~sigs =
    Result.value_f ~default:(fun () ->
        failwith "Signature verification failed.")
    @@ List.iter2
         ~when_different_lengths:(fun () ->
           failwith "Different lengths in the given signatures.")
         (fun msg expected_sig ->
           let check_outcome =
             Signature.Secp256k1.check_keccak256
               pk
               expected_sig
               (String.to_bytes msg)
           in
           Alcotest.(
             check bool "verify secp256k1-keccak256 sigs" check_outcome true))
         Vectors_secp256k1_keccak256.msgs
         sigs
  in
  List.iteri
    (fun i key ->
      let sk = get_secp256k1_secret_key key in
      let pk = Signature.Secp256k1.Secret_key.to_public_key sk in
      let sigs = get_signed_msgs sk in
      let hex_sigs = List.map secp256k1_sig_to_hex sigs in
      let expected_sigs = Vectors_secp256k1_keccak256.sigs.(i) in
      verify_signatures ~pk ~sigs ;
      Alcotest.(
        check
          (list string)
          "equal secp256k1-keccak256 sigs"
          hex_sigs
          expected_sigs))
    Vectors_secp256k1_keccak256.keys

let test_v4_encodes_the_schemes_of_v3_alike () =
  (* Historical Ed25519 tag and RFC 8032 section 7.1, test vector 1. *)
  let seed =
    Hex.to_bytes_exn
      (`Hex "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60")
  in
  let _, pk, _ = Signature.V4.generate_key ~seed ~algo:Ed25519 () in
  Alcotest.(check bytes)
    "pre-V4 tagged Ed25519 public key"
    (Hex.to_bytes_exn
       (`Hex
          "00d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"))
    (Data_encoding.Binary.to_bytes_exn Signature.V4.Public_key.encoding pk) ;
  let same name v3 v4 value =
    let bytes = Data_encoding.Binary.to_bytes_exn v4 value in
    match Data_encoding.Binary.of_bytes_opt v3 bytes with
    | None -> Alcotest.failf "%s: version 3 does not decode" name
    | Some value3 ->
        Alcotest.(check bytes)
          name
          bytes
          (Data_encoding.Binary.to_bytes_exn v3 value3)
  in
  List.iter
    (fun (name, algo) ->
      let pkh, pk, sk = Signature.V4.generate_key ~algo () in
      let signature = Signature.V4.sign sk (Bytes.of_string "message") in
      same
        (name ^ ": key hash")
        Signature.V3.Public_key_hash.encoding
        Signature.V4.Public_key_hash.encoding
        pkh ;
      same
        (name ^ ": public key")
        Signature.V3.Public_key.encoding
        Signature.V4.Public_key.encoding
        pk ;
      same
        (name ^ ": secret key")
        Signature.V3.Secret_key.encoding
        Signature.V4.Secret_key.encoding
        sk ;
      same
        (name ^ ": signature")
        Signature.V3.encoding
        Signature.V4.encoding
        signature)
    [
      ("ed25519", Signature.V4.Ed25519);
      ("secp256k1", Signature.V4.Secp256k1);
      ("p256", Signature.V4.P256);
      ("bls", Signature.V4.Bls);
      ("mldsa44", Signature.V4.Mldsa44);
    ]

(* Every signature version has a string, including the latest ones: the
   test overrides of the signing version once mapped "3" to the latest
   version silently. *)
let test_version_of_string () =
  List.iter
    (fun (s, v) ->
      match Signature.version_of_string s with
      | Ok v' when v' = v -> ()
      | _ -> Alcotest.failf "version %S not parsed" s)
    Signature.
      [
        ("0", Version_0);
        ("1", Version_1);
        ("2", Version_2);
        ("3", Version_3);
        ("4", Version_4);
      ] ;
  match Signature.version_of_string "5" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "version 5 accepted"

(* The signature does not share the buffer of its caller: mutating the
   bytes it was decoded from does not change it. *)
let test_mldsa44_of_bytes_copies () =
  let _, _, sk = Signature.generate_key ~algo:Signature.Mldsa44 () in
  let signature = Signature.sign sk (Bytes.of_string "message") in
  let bytes = Signature.to_bytes signature in
  let raw = Bytes.sub bytes 0 (Bytes.length bytes) in
  match Signature.of_bytes_opt raw with
  | None -> Alcotest.fail "the signature does not decode"
  | Some decoded ->
      Bytes.fill raw 0 (Bytes.length raw) '\000' ;
      Alcotest.(check bool)
        "the decoded signature is unchanged"
        true
        (Signature.equal decoded signature)

(* A secret key that fails to decode is not copied into the error, which a
   user may share. *)
let test_secret_key_error_has_no_secret () =
  let _, _, sk = Signature.generate_key ~algo:Signature.Slhdsa () in
  let b58 = Signature.Secret_key.to_b58check sk in
  let typo = String.sub b58 0 (String.length b58 - 1) ^ "1" in
  match Signature.Secret_key.of_b58check typo with
  | Ok _ -> Alcotest.fail "the mistyped secret key decodes"
  | Error trace ->
      let rendered =
        Format.asprintf "%a" Tezos_error_monad.Error_monad.pp_print_trace trace
      in
      let body = String.sub typo 4 (String.length typo - 8) in
      let contains s sub =
        let n = String.length s and m = String.length sub in
        let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
        go 0
      in
      Alcotest.(check bool)
        "the error does not contain the input"
        false
        (contains rendered body)

(* The comparison of large signatures (ML-DSA-44, SLH-DSA) does not
   copy them, whatever the other signature: Michelson charges [COMPARE] on
   signatures for a scan of their bytes, not for copies. *)
let test_compare_does_not_copy () =
  let sign algo =
    let _, _, sk = Signature.generate_key ~algo () in
    Signature.sign sk (Bytes.of_string "message")
  in
  let ed25519 = sign Signature.Ed25519
  and mldsa44 = sign Signature.Mldsa44
  and slhdsa = sign Signature.Slhdsa in
  List.iter
    (fun (name, a, b) ->
      (* All the allocation, on the minor and the major heap: copies of
         large signatures go to the major heap directly. *)
      let before = Gc.allocated_bytes () in
      let c = Signature.compare a b in
      let allocated = Gc.allocated_bytes () -. before in
      (* The copy of a signature of at most 96 bytes. *)
      if allocated > 512. then
        Alcotest.failf "comparison %s allocated %.0f bytes" name allocated ;
      (* The order is that of the bytes of the signatures. *)
      let expected =
        Bytes.compare (Signature.to_bytes a) (Signature.to_bytes b)
      in
      if Int.compare c 0 <> Int.compare expected 0 then
        Alcotest.failf "comparison %s is not the order of the bytes" name)
    [
      ("ML-DSA-44/Ed25519", mldsa44, ed25519);
      ("Ed25519/ML-DSA-44", ed25519, mldsa44);
      ("ML-DSA-44/ML-DSA-44", mldsa44, mldsa44);
      ("ML-DSA-44/ML-DSA-44 (distinct)", mldsa44, sign Signature.Mldsa44);
      ("SLH-DSA/Ed25519", slhdsa, ed25519);
      ("ML-DSA-44/SLH-DSA", mldsa44, slhdsa);
      ("SLH-DSA/SLH-DSA", slhdsa, slhdsa);
      ("SLH-DSA/SLH-DSA (distinct)", slhdsa, sign Signature.Slhdsa);
    ]

(* The comparison of long signatures which agree on a long prefix (equal
   ML-DSA-44 or SLH-DSA signatures, or an SLH-DSA signature which starts
   with the bytes of an ML-DSA-44 one) runs at the speed of the comparison of
   bytes, which Michelson charges for [COMPARE] on signatures. *)
let test_compare_long_prefix_speed () =
  let sign algo =
    let _, _, sk = Signature.generate_key ~algo () in
    Signature.sign sk (Bytes.of_string "message")
  in
  let mldsa44 = sign Signature.Mldsa44 in
  let raw = Signature.to_bytes mldsa44 in
  let decode raw =
    match Signature.of_bytes_opt raw with
    | Some s -> s
    | None -> Alcotest.fail "the signature does not decode"
  in
  let mldsa44' = decode (Bytes.copy raw) in
  let long_size = Signature.Slhdsa.size in
  let long =
    decode (Bytes.cat raw (Bytes.make (long_size - Bytes.length raw) '\000'))
  in
  let slhdsa = sign Signature.Slhdsa in
  let slhdsa' = decode (Bytes.copy (Signature.to_bytes slhdsa)) in
  let n = 50_000 in
  (* The best of 3 runs, so that a loaded machine does not fail the test. *)
  let time f =
    let run () =
      let start = Sys.time () in
      for _ = 1 to n do
        ignore (Sys.opaque_identity (f ()))
      done ;
      Sys.time () -. start
    in
    Float.min (run ()) (Float.min (run ()) (run ()))
  in
  (* The comparison of equal bytes of [size] bytes. *)
  let bytes_time size =
    let b1 = Bytes.make size 'x' and b2 = Bytes.make size 'x' in
    Float.max 0.005 (time (fun () -> Bytes.compare b1 b2))
  in
  let long_time = bytes_time long_size in
  let slhdsa_time = bytes_time (Bytes.length (Signature.to_bytes slhdsa)) in
  List.iter
    (fun (name, a, b, bytes_time) ->
      let t = time (fun () -> Signature.compare a b) in
      if t > 10. *. bytes_time then
        Alcotest.failf
          "%d comparisons %s took %.3f s, %d comparisons of bytes %.3f s"
          n
          name
          t
          n
          bytes_time)
    [
      ("of equal ML-DSA-44 signatures", mldsa44, mldsa44', long_time);
      ("of an SLH-DSA and an ML-DSA-44 signature", long, mldsa44, long_time);
      ("of equal SLH-DSA signatures", slhdsa, slhdsa', slhdsa_time);
    ]

(* [size] is the length of the binary encoding, for every scheme. *)
let test_size_is_encoding_length () =
  List.iter
    (fun algo ->
      let _, _, sk = Signature.generate_key ~algo () in
      let s = Signature.sign sk (Bytes.of_string "message") in
      let before = Gc.allocated_bytes () in
      let size = Signature.size s in
      let allocated = Gc.allocated_bytes () -. before in
      (* [size] does not encode (copy) the signature: an encoding of an
         ML-DSA-44 or SLH-DSA signature would allocate thousands of bytes (the
         measure itself allocates a little). *)
      if allocated > 512. then
        Alcotest.failf "size allocated %.0f bytes" allocated ;
      Alcotest.(check int)
        "size"
        (Data_encoding.Binary.length Signature.encoding s)
        size)
    Signature.[Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa]

(* SLH-DSA through Signature (V4): binary and Base58Check round trips of
   keys, tz6 key hashes, signatures recognised by their length (binary, in
   operations as a prefix and a suffix, and multipart Base58Check), checked
   against their key only. *)
let test_slhdsa () =
  let msg = Bytes.of_string "post-quantum" in
  let seed = Bytes.make 48 'k' in
  let pkh, pk, sk = Signature.generate_key ~algo:Slhdsa ~seed () in
  let pkh', pk', _ = Signature.generate_key ~algo:Slhdsa ~seed () in
  Alcotest.(check bool)
    "deterministic key generation"
    true
    (Signature.Public_key.equal pk pk'
    && Signature.Public_key_hash.equal pkh pkh') ;
  Alcotest.(check string)
    "tz6 address"
    "tz6"
    (String.sub (Signature.Public_key_hash.to_b58check pkh) 0 3) ;
  Alcotest.(check bool)
    "public key binary round trip"
    true
    (Signature.Public_key.equal
       pk
       (Data_encoding.Binary.of_bytes_exn
          Signature.Public_key.encoding
          (Data_encoding.Binary.to_bytes_exn Signature.Public_key.encoding pk))) ;
  Alcotest.(check bool)
    "public key Base58Check round trip"
    true
    (Signature.Public_key.equal
       pk
       (Signature.Public_key.of_b58check_exn
          (Signature.Public_key.to_b58check pk))) ;
  Alcotest.(check bool)
    "secret key Base58Check round trip"
    true
    (Signature.Secret_key.equal
       sk
       (Signature.Secret_key.of_b58check_exn
          (Signature.Secret_key.to_b58check sk))) ;
  let signature = Signature.sign ~watermark:Generic_operation sk msg in
  Alcotest.(check int)
    "signature size"
    Signature.Slhdsa.size
    (Signature.size signature) ;
  Alcotest.(check bool)
    "verifies"
    true
    (Signature.check ~watermark:Generic_operation pk signature msg) ;
  Alcotest.(check bool)
    "watermark is signed"
    false
    (Signature.check ~watermark:(Custom Bytes.empty) pk signature msg) ;
  Alcotest.(check bool)
    "binary round trip"
    true
    (Signature.equal
       signature
       (Data_encoding.Binary.of_bytes_exn
          Signature.encoding
          (Data_encoding.Binary.to_bytes_exn Signature.encoding signature))) ;
  Alcotest.(check bool)
    "prefix and suffix round trip"
    true
    (Option.equal
       Signature.equal
       (Some signature)
       (Signature.of_splitted (Signature.split_signature signature))) ;
  let b58 = Signature.to_b58check signature in
  Alcotest.(check string) "SLsig prefix" "SLsig" (String.sub b58 0 5) ;
  Alcotest.(check bool)
    "Base58Check round trip"
    true
    (Signature.equal signature (Signature.of_b58check_exn b58)) ;
  let _, other_pk, _ = Signature.generate_key ~algo:Slhdsa () in
  Alcotest.(check bool)
    "signature against another key"
    false
    (Signature.check ~watermark:Generic_operation other_pk signature msg) ;
  (* A 64-byte signature is never an SLH-DSA one. *)
  let _, _, sk_ed = Signature.generate_key ~algo:Ed25519 () in
  Alcotest.(check bool)
    "Ed25519-sized signature against an SLH-DSA key"
    false
    (Signature.check pk (Signature.sign sk_ed msg) msg)

let tests =
  [
    ( "signature",
      [
        ( "V4 preserves V3 wire encodings",
          `Quick,
          test_v4_encodes_the_schemes_of_v3_alike );
        ("version_of_string", `Quick, test_version_of_string);
        ("compare does not copy", `Quick, test_compare_does_not_copy);
        ( "compare scans long prefixes natively",
          `Quick,
          test_compare_long_prefix_speed );
        ("ML-DSA-44 decoding copies", `Quick, test_mldsa44_of_bytes_copies);
        ( "secret key errors do not contain the key",
          `Quick,
          test_secret_key_error_has_no_secret );
        ("size is the encoding length", `Quick, test_size_is_encoding_length);
        ("size", `Quick, test_size);
        ( "test_of_bytes_without_validation",
          `Quick,
          test_of_bytes_without_validation );
        ( "secp256k1-keccak256 scheme implementation integrity",
          `Quick,
          test_secp256k1_keccak256 );
        ( "of_bytes_without_validation of empty bytes",
          `Quick,
          test_of_bytes_without_validation_empty );
        ("slh-dsa", `Slow, test_slhdsa);
      ] );
  ]
