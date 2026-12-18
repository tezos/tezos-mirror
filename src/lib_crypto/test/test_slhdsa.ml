(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Crypto (SLH-DSA)
    Invocation:   dune exec src/lib_crypto/test/main.exe -- --file test_slhdsa.ml
    Subject:      The SLH-DSA-SHA2-128s signature module: keys, Base58Check
                  and binary encodings, deterministic key generation, signing
                  with watermarks, interoperability with FIPS 205.
*)

open Tezos_crypto
module S = Signature.Slhdsa

let seed i = Bytes.make 32 (Char.chr i)

let test_keys_and_signatures () =
  let pkh, pk, sk = S.generate_key ~seed:(seed 1) () in
  let _, pk', sk' = S.generate_key ~seed:(seed 1) () in
  Alcotest.(check bool)
    "deterministic"
    true
    (S.Public_key.equal pk pk' && S.Secret_key.equal sk sk') ;
  Alcotest.(check bool)
    "public key of the secret key"
    true
    (S.Public_key.equal pk (S.Secret_key.to_public_key sk)) ;
  Alcotest.(check bool)
    "hash"
    true
    (S.Public_key_hash.equal pkh (S.Public_key.hash pk)) ;
  Alcotest.(check string)
    "tz6"
    "tz6"
    (String.sub (S.Public_key_hash.to_b58check pkh) 0 3) ;
  let pk_b58 = S.Public_key.to_b58check pk in
  Alcotest.(check bool)
    "public key Base58"
    true
    (Option.equal
       S.Public_key.equal
       (Some pk)
       (S.Public_key.of_b58check_opt pk_b58)) ;
  Alcotest.(check string) "public key prefix" "SLpk" (String.sub pk_b58 0 4) ;
  let sk_b58 = S.Secret_key.to_b58check sk in
  Alcotest.(check bool)
    "secret key Base58"
    true
    (Option.equal
       S.Secret_key.equal
       (Some sk)
       (S.Secret_key.of_b58check_opt sk_b58)) ;
  Alcotest.(check string) "secret key prefix" "SLsk" (String.sub sk_b58 0 4) ;
  let pk_bin = Data_encoding.Binary.to_bytes_exn S.Public_key.encoding pk in
  Alcotest.(check int) "binary public key" 32 (Bytes.length pk_bin) ;
  Alcotest.(check bool)
    "binary public key round trip"
    true
    (Option.equal
       S.Public_key.equal
       (Some pk)
       (Data_encoding.Binary.of_bytes_opt S.Public_key.encoding pk_bin)) ;
  let sk_bin = Data_encoding.Binary.to_bytes_exn S.Secret_key.encoding sk in
  Alcotest.(check int) "binary secret key" 64 (Bytes.length sk_bin) ;
  let msg = Bytes.of_string "tezos" and watermark = Bytes.of_string "\003" in
  let signature = S.sign ~watermark sk msg in
  Alcotest.(check int)
    "signature size"
    7856
    (Bytes.length (S.to_bytes signature)) ;
  Alcotest.(check bool) "check" true (S.check ~watermark pk signature msg) ;
  (* One bit flipped in the randomiser, in the middle and in the last node. *)
  List.iter
    (fun i ->
      let corrupted = S.to_bytes signature in
      Bytes.set
        corrupted
        i
        (Char.chr (Char.code (Bytes.get corrupted i) lxor 1)) ;
      match S.of_bytes_opt corrupted with
      | None -> Alcotest.fail "corrupted signature not decoded"
      | Some corrupted ->
          Alcotest.(check bool)
            (Printf.sprintf "corrupted signature (byte %d)" i)
            false
            (S.check ~watermark pk corrupted msg))
    [0; S.size / 2; S.size - 1] ;
  let signature' = S.sign ~watermark sk msg in
  Alcotest.(check bool) "hedged" false (S.equal signature signature') ;
  Alcotest.(check bool)
    "check of a second signature"
    true
    (S.check ~watermark pk signature' msg) ;
  Alcotest.(check bool) "other watermark" false (S.check pk signature msg) ;
  let _, other_pk, _ = S.generate_key ~seed:(seed 2) () in
  Alcotest.(check bool)
    "other key"
    false
    (S.check ~watermark other_pk signature msg) ;
  let sig_b58 = S.to_b58check signature in
  Alcotest.(check string) "signature prefix" "SLsig" (String.sub sig_b58 0 5) ;
  Alcotest.(check bool)
    "signature Base58"
    true
    (Option.equal S.equal (Some signature) (S.of_b58check_opt sig_b58)) ;
  Alcotest.(check bool)
    "signature binary"
    true
    (Option.equal
       S.equal
       (Some signature)
       (Data_encoding.Binary.of_bytes_opt
          S.encoding
          (Data_encoding.Binary.to_bytes_exn S.encoding signature)))

let test_invalid () =
  Alcotest.(check bool)
    "short seed"
    true
    (match S.generate_key ~seed:(Bytes.make 31 'a') () with
    | _ -> false
    | exception Invalid_argument _ -> true) ;
  Alcotest.(check bool)
    "public key length"
    true
    (Option.is_none
       (Data_encoding.Binary.of_bytes_opt
          S.Public_key.encoding
          (Bytes.make 33 '\000'))) ;
  Alcotest.(check bool)
    "secret key length"
    true
    (Option.is_none
       (Data_encoding.Binary.of_bytes_opt
          S.Secret_key.encoding
          (Bytes.make 65 '\000'))) ;
  Alcotest.(check bool)
    "signature length"
    true
    (Option.is_none (S.of_bytes_opt (Bytes.make 7855 '\000')))

(* A secret key whose public key is not the one of its seeds is rejected. *)
let test_inconsistent_secret_key () =
  let _, _, sk = S.generate_key ~seed:(seed 3) () in
  let sk_bin = Data_encoding.Binary.to_bytes_exn S.Secret_key.encoding sk in
  Alcotest.(check bool)
    "secret key round trip"
    true
    (Option.equal
       S.Secret_key.equal
       (Some sk)
       (Data_encoding.Binary.of_bytes_opt S.Secret_key.encoding sk_bin)) ;
  (* SK.seed, SK.prf, PK.seed and PK.root, of 16 bytes each. SK.prf is not
     an input of the public key. *)
  List.iter
    (fun (name, i) ->
      let corrupted = Bytes.copy sk_bin in
      Bytes.set
        corrupted
        i
        (Char.chr (Char.code (Bytes.get corrupted i) lxor 1)) ;
      Alcotest.(check bool)
        name
        true
        (Option.is_none
           (Data_encoding.Binary.of_bytes_opt S.Secret_key.encoding corrupted)) ;
      let b58 =
        Base58.safe_encode
          (Base58.Prefix.slhdsa_secret_key ^ Bytes.to_string corrupted)
      in
      Alcotest.(check bool)
        (name ^ ", Base58")
        true
        (Option.is_none (S.Secret_key.of_b58check_opt b58)))
    [("other SK.seed", 0); ("other PK.seed", 32); ("other PK.root", 48)]

let contains ~sub s =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
  in
  go 0

(* The error of a mistyped secret key must not echo it. *)
let test_secret_key_error_does_not_leak () =
  let _, _, sk = S.generate_key ~seed:(seed 2) () in
  let b58 = S.Secret_key.to_b58check sk in
  (* Change one character in the middle: the checksum fails. *)
  let i = String.length b58 / 2 in
  let corrupted =
    String.mapi
      (fun j c -> if j = i then if c = 'a' then 'b' else 'a' else c)
      b58
  in
  (match (Resto.Internal.to_arg S.Secret_key.rpc_arg).destruct corrupted with
  | Ok _ -> Alcotest.fail "corrupted secret key accepted as an RPC argument"
  | Error msg ->
      Alcotest.(check bool)
        "the error of the RPC argument does not contain the input"
        false
        (contains ~sub:(String.sub corrupted 5 20) msg)) ;
  (* The same through [Signature]. *)
  (match
     (Resto.Internal.to_arg Signature.Secret_key.rpc_arg).destruct corrupted
   with
  | Ok _ -> Alcotest.fail "corrupted secret key accepted as an RPC argument"
  | Error msg ->
      Alcotest.(check bool)
        "the error of the RPC argument of Signature does not contain the input"
        false
        (contains ~sub:(String.sub corrupted 5 20) msg)) ;
  (match Signature.Secret_key.of_b58check corrupted with
  | Ok _ -> Alcotest.fail "corrupted secret key accepted"
  | Error trace ->
      let msg =
        Format.asprintf "%a" Tezos_error_monad.Error_monad.pp_print_trace trace
      in
      Alcotest.(check bool)
        "the error of Signature does not contain the input"
        false
        (contains ~sub:(String.sub corrupted 5 20) msg)) ;
  match S.Secret_key.of_b58check corrupted with
  | Ok _ -> Alcotest.fail "corrupted secret key accepted"
  | Error trace ->
      let msg =
        Format.asprintf "%a" Tezos_error_monad.Error_monad.pp_print_trace trace
      in
      Alcotest.(check bool)
        "the error does not contain the input"
        false
        (contains ~sub:(String.sub corrupted 5 20) msg)

(* The first NIST ACVP keyGen test of SLH-DSA-SHA2-128s (see
   src/rust_slh_dsa/test/acvp_vectors.ml): the secret key and its public
   key. *)
let acvp_secret_key =
  "1010A04FBDBBE331EF54E52B4E58BCB00A7334AC5998AF386CD155D989D6246C50DB57E8F03F02B7C670E4611F07C8CF3C91E93CD3E8586312337465D64B2056"

let acvp_public_key =
  "50DB57E8F03F02B7C670E4611F07C8CF3C91E93CD3E8586312337465D64B2056"

(* What this module adds to FIPS 205, on a key of FIPS 205: keys are encoded
   as in FIPS 205, and the signature of a payload is the pure FIPS 205
   signature, with an empty context, of the Blake2b digest of the watermark
   and the payload. Signatures are hedged, so they are not compared: each
   implementation verifies those of the other. *)
let test_interoperability () =
  let module B = Octez_slh_dsa.Slh_dsa in
  let p = B.Sha2_128s in
  let raw_sk = Hex.to_bytes_exn (`Hex acvp_secret_key) in
  let raw_pk = Hex.to_bytes_exn (`Hex acvp_public_key) in
  let decode encoding raw =
    match Data_encoding.Binary.of_bytes_opt encoding raw with
    | Some v -> v
    | None -> Alcotest.fail "ACVP key refused"
  in
  let sk = decode S.Secret_key.encoding raw_sk in
  let pk = decode S.Public_key.encoding raw_pk in
  Alcotest.(check bool)
    "public key of the ACVP secret key"
    true
    (S.Public_key.equal pk (S.Secret_key.to_public_key sk)) ;
  let payload = Bytes.of_string "tezos"
  and watermark = Bytes.of_string "\003" in
  let digest = Blake2B.to_bytes (Blake2B.hash_bytes [watermark; payload]) in
  let signature = S.to_bytes (S.sign ~watermark sk payload) in
  Alcotest.(check bool)
    "FIPS 205 verifies the signature of this module"
    true
    (B.verify p ~public_key:raw_pk ~msg:digest signature) ;
  Alcotest.(check bool)
    "over the digest, not the payload"
    false
    (B.verify p ~public_key:raw_pk ~msg:(Bytes.cat watermark payload) signature) ;
  let secret_key =
    match B.secret_key_of_bytes_opt p raw_sk with
    | Some secret_key -> secret_key
    | None -> Alcotest.fail "ACVP secret key refused by the bindings"
  in
  let randomness = Bytes.make (B.seed_size p) '\042' in
  match S.of_bytes_opt (B.sign ~randomness ~secret_key digest) with
  | None -> Alcotest.fail "FIPS 205 signature refused"
  | Some signature ->
      Alcotest.(check bool)
        "this module verifies the signature of FIPS 205"
        true
        (S.check ~watermark pk signature payload)

let tests =
  [
    ("interoperability with FIPS 205", `Quick, test_interoperability);
    ("keys and signatures", `Quick, test_keys_and_signatures);
    ("invalid inputs", `Quick, test_invalid);
    ("inconsistent secret key", `Quick, test_inconsistent_secret_key);
    ( "secret key errors do not leak the key",
      `Quick,
      test_secret_key_error_does_not_leak );
  ]

let () = Alcotest.run ~__FILE__ "slhdsa" [("slhdsa", tests)]
