(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Crypto (BLS48-581, tz7)
    Invocation:   dune exec src/lib_crypto/test/main.exe -- --file test_bls48.ml
    Subject:      The BLS48-581 signature module: BLS48-581 sizes and
                  Base58Check prefixes, signing, and the aggregation surface the
                  consensus path needs -- plain and weighted aggregation of both
                  signatures and public keys, the latter being what DAL
                  attestations use.
*)

open Tezos_crypto
module B = Signature.Bls48

(* [S.SIGNATURE] exposes raw bytes for signatures but not for keys, so key bytes
   go through the binary encoding -- which is what operations use anyway. *)
let pk_bytes = Data_encoding.Binary.to_bytes_exn B.Public_key.encoding

let sk_bytes = Data_encoding.Binary.to_bytes_exn B.Secret_key.encoding

let pk_of_bytes = Data_encoding.Binary.of_bytes_opt B.Public_key.encoding

let sk_of_bytes = Data_encoding.Binary.of_bytes_opt B.Secret_key.encoding

let msg = Bytes.of_string "tezos consensus attestation payload"

let key i =
  let seed = Bytes.make 32 (Char.chr i) in
  B.generate_key ~seed ()

(* The BLS48-581 sizes. Operation and block sizes derive from them. *)
let test_sizes () =
  let _pkh, pk, sk = key 1 in
  Alcotest.(check int) "public key reports 73 bytes" 73 (B.Public_key.size pk) ;
  Alcotest.(check int)
    "public key encodes to 73 bytes"
    73
    (Bytes.length (pk_bytes pk)) ;
  Alcotest.(check int)
    "secret key encodes to 65 bytes"
    65
    (Bytes.length (sk_bytes sk)) ;
  Alcotest.(check int)
    "signature is 584 bytes"
    584
    (Bytes.length (B.to_bytes (B.sign sk msg)))

let test_b58_prefixes () =
  let pkh, pk, sk = key 3 in
  let starts_with prefix s =
    String.length s >= String.length prefix
    && String.sub s 0 (String.length prefix) = prefix
  in
  let check name prefix s =
    Alcotest.(check bool)
      (name ^ " is " ^ prefix ^ "...")
      true
      (starts_with prefix s)
  in
  check "public key hash" "tz7" (B.Public_key_hash.to_b58check pkh) ;
  check "public key" "B8pk" (B.Public_key.to_b58check pk) ;
  check "secret key" "B8sk" (B.Secret_key.to_b58check sk) ;
  check "signature" "B8sig" (B.to_b58check (B.sign sk msg))

let test_roundtrips () =
  let pkh, pk, sk = key 4 in
  let signature = B.sign sk msg in
  let roundtrip name to_b of_b v eq =
    match of_b (to_b v) with
    | Some v' -> Alcotest.(check bool) (name ^ " round trip") true (eq v v')
    | None -> Alcotest.fail (name ^ ": deserialization failed")
  in
  roundtrip "public key" pk_bytes pk_of_bytes pk B.Public_key.equal ;
  roundtrip "secret key" sk_bytes sk_of_bytes sk B.Secret_key.equal ;
  roundtrip "signature" B.to_bytes B.of_bytes_opt signature ( = ) ;
  roundtrip
    "public key hash"
    B.Public_key_hash.to_bytes
    B.Public_key_hash.of_bytes_opt
    pkh
    B.Public_key_hash.equal

(* Public keys are checked when decoded from raw bytes, Base58Check or JSON:
   a point must be on the curve and in the subgroup. Their binary encoding,
   which operations use, decodes them lazily: a tampered key decodes, keeps
   its bytes, fails [check_public_key], and verifies nothing. Signatures are
   decoded lazily, and checked when used: a
   tampered signature decodes, keeps its bytes (one encoding per value, so
   operation hashes stay canonical), and does not verify. Flipping a bit of x
   gives a point outside the subgroup, or no point at all. *)
let test_encodings_are_checked () =
  let _pkh, pk, sk = key 5 in
  let tamper bytes =
    let b = Bytes.copy bytes in
    let i = Bytes.length b - 1 in
    Bytes.set b i (Char.chr (Char.code (Bytes.get b i) lxor 1)) ;
    b
  in
  Alcotest.(check bool)
    "tampered public key is rejected"
    true
    (B.Public_key.of_bytes_without_validation (tamper (pk_bytes pk)) = None) ;
  Alcotest.(check bool)
    "a valid public key passes check_public_key"
    true
    (B.check_public_key pk) ;
  let tampered_pk = tamper (pk_bytes pk) in
  (match pk_of_bytes tampered_pk with
  | None -> Alcotest.fail "a 73-byte public key must decode in binary"
  | Some tampered -> (
      Alcotest.(check bool)
        "a tampered public key keeps its bytes"
        true
        (Bytes.equal (pk_bytes tampered) tampered_pk) ;
      Alcotest.(check bool)
        "a tampered public key fails check_public_key"
        false
        (B.check_public_key tampered) ;
      Alcotest.(check bool)
        "nothing verifies under a tampered public key"
        false
        (B.check tampered (B.sign sk msg) msg) ;
      Alcotest.(check bool)
        "a tampered public key has no Base58Check decoding"
        true
        (B.Public_key.of_b58check_opt (B.Public_key.to_b58check tampered) = None) ;
      let json = Data_encoding.Json.construct B.Public_key.encoding tampered in
      match Data_encoding.Json.destruct B.Public_key.encoding json with
      | (_ : B.Public_key.t) ->
          Alcotest.fail "a tampered public key must not decode from JSON"
      | exception Data_encoding.Json.Cannot_destruct _ -> ())) ;
  let tampered = tamper (B.to_bytes (B.sign sk msg)) in
  (match B.of_bytes_opt tampered with
  | None -> Alcotest.fail "a 584-byte signature must decode"
  | Some s ->
      Alcotest.(check bool)
        "a tampered signature keeps its bytes"
        true
        (Bytes.equal (B.to_bytes s) tampered) ;
      Alcotest.(check bool)
        "a tampered signature does not verify"
        false
        (B.check pk s msg) ;
      Alcotest.(check bool)
        "nor does it aggregate"
        true
        (B.aggregate_signature_opt [s] = None)) ;
  Alcotest.(check bool)
    "a signature of the wrong length is rejected"
    true
    (B.of_bytes_opt (Bytes.make (B.size - 1) '\000') = None) ;
  Alcotest.(check bool)
    "a short public key is rejected"
    true
    (B.Public_key.of_bytes_without_validation (Bytes.make 48 '\000') = None)

let test_sign_check () =
  let _pkh, pk, sk = key 6 in
  let signature = B.sign sk msg in
  Alcotest.(check bool) "signature verifies" true (B.check pk signature msg) ;
  Alcotest.(check bool)
    "signature does not verify against another message"
    false
    (B.check pk signature (Bytes.of_string "another payload")) ;
  let _, other_pk, _ = key 7 in
  Alcotest.(check bool)
    "signature does not verify against another key"
    false
    (B.check other_pk signature msg)

(* This is the shape an attestations aggregate has: every delegate signs the
   same consensus payload, the signatures are summed, the public keys are
   summed, and one check covers the lot. [check_attestations_aggregate_signature]
   in the protocol aggregates the public keys and then calls the ordinary
   signature check, so this exercises the proof-of-possession ciphersuite that
   [sign]/[check] use. *)
let test_aggregate_same_message () =
  let keys = List.map key [10; 11; 12; 13; 14] in
  let signatures = List.map (fun (_, _, sk) -> B.sign sk msg) keys in
  let pks = List.map (fun (_, pk, _) -> pk) keys in
  match
    (B.aggregate_signature_opt signatures, B.aggregate_public_key_opt pks)
  with
  | None, _ -> Alcotest.fail "signature aggregation failed"
  | _, None -> Alcotest.fail "public key aggregation failed"
  | Some aggregated, Some aggregated_pk ->
      Alcotest.(check int)
        "the aggregate is still 584 bytes"
        584
        (Bytes.length (B.to_bytes aggregated)) ;
      Alcotest.(check bool)
        "the aggregate verifies against the aggregated public key"
        true
        (B.check aggregated_pk aggregated msg) ;
      Alcotest.(check bool)
        "the aggregate does not verify against another payload"
        false
        (B.check aggregated_pk aggregated (Bytes.of_string "another payload")) ;
      let _, outsider_pk, _ = key 15 in
      let with_outsider =
        match B.aggregate_public_key_opt (outsider_pk :: pks) with
        | None -> Alcotest.fail "public key aggregation failed"
        | Some pk -> pk
      in
      Alcotest.(check bool)
        "the aggregate does not verify once an extra signer is folded in"
        false
        (B.check with_outsider aggregated msg)

(* [aggregate_check] uses the message-augmentation ciphersuite, so it pairs with
   [sign_aug] rather than with [sign]. Keeping both covered documents which
   entry points go together. *)
let test_aggregate_check_augmented () =
  let keys = List.map key [16; 17; 18] in
  let signatures = List.map (fun (_, _, sk) -> B.sign_aug sk msg) keys in
  let pks = List.map (fun (_, pk, _) -> pk) keys in
  match B.aggregate_signature_opt signatures with
  | None -> Alcotest.fail "signature aggregation failed"
  | Some aggregated ->
      Alcotest.(check bool)
        "the augmented aggregate verifies against every signer"
        true
        (B.aggregate_check
           (List.map (fun pk -> (pk, None, msg)) pks)
           aggregated) ;
      let _, outsider_pk, _ = key 19 in
      Alcotest.(check bool)
        "the augmented aggregate does not verify with an extra signer"
        false
        (B.aggregate_check
           (List.map (fun pk -> (pk, None, msg)) (outsider_pk :: pks))
           aggregated)

(* The weighted variants are what DAL attestations rely on: the validator
   rebuilds [weight * companion_pk + consensus_pk] while the attester builds the
   matching [weight * companion_sig + consensus_sig]. The two must agree. *)
let test_weighted_aggregate () =
  let _, consensus_pk, consensus_sk = key 20 in
  let _, companion_pk, companion_sk = key 21 in
  let weight = Z.of_string "982451653098765432109876543210" in
  let consensus_sig = B.sign consensus_sk msg in
  let companion_sig = B.sign companion_sk msg in
  let combined_sig =
    match B.aggregate_signature_weighted_opt [(weight, companion_sig)] with
    | None -> Alcotest.fail "weighted signature aggregation failed"
    | Some weighted -> (
        match B.aggregate_signature_opt [weighted; consensus_sig] with
        | None -> Alcotest.fail "signature aggregation failed"
        | Some s -> s)
  in
  let combined_pk =
    match B.aggregate_public_key_weighted_opt [(weight, companion_pk)] with
    | None -> Alcotest.fail "weighted public key aggregation failed"
    | Some weighted -> (
        match B.aggregate_public_key_opt [weighted; consensus_pk] with
        | None -> Alcotest.fail "public key aggregation failed"
        | Some pk -> pk)
  in
  Alcotest.(check bool)
    "weighted signature verifies against the matching weighted public key"
    true
    (B.check combined_pk combined_sig msg) ;
  let other_weight = Z.succ weight in
  let mismatched_pk =
    match
      B.aggregate_public_key_weighted_opt [(other_weight, companion_pk)]
    with
    | None -> Alcotest.fail "weighted public key aggregation failed"
    | Some weighted -> (
        match B.aggregate_public_key_opt [weighted; consensus_pk] with
        | None -> Alcotest.fail "public key aggregation failed"
        | Some pk -> pk)
  in
  Alcotest.(check bool)
    "a different weight does not verify"
    false
    (B.check mismatched_pk combined_sig msg)

(* Ties tz7 to the independent reference implementation of the ciphersuite,
   src/lib_bls48_581_signature/test/reference/bls48_581_reference.py: KeyGen
   with IKM 0x00..0x1f, then a signature of "Tezos tz8" without watermark,
   which is a signature of the proof-of-possession scheme. The message is
   that of the reference vector, which predates the tz7 prefix. *)
let of_hex h =
  Bytes.init
    (String.length h / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let reference_pk =
  of_hex
    ("abe36786ff8868d43912c31c4fc0102c352d0bd004aed52018e13855fadc6383"
   ^ "d74e1f113a242b27585f47297f66edb34c1250df59b53cdfac9526be2e731b7d"
   ^ "c0cc1674403b1eb18d")

let reference_signature =
  of_hex
    ("a65e88c01c2ad2fba7a6f9b22e39c8e0cee84f9360516886bace1d878e63b621"
   ^ "778d61e4ee74b8ef45d6871ee36ceef80bbaf40615a7ababdf24a11432e46772"
   ^ "157a0315870a34acf110e9219f526c7d1d3ab9d1cd74c37a35fc772747c02c12"
   ^ "815df5fb19cc044c71845c1738109660cc8baa1e0bb96fe752e5f10b20700a74"
   ^ "9f5efa87a514e13d235eb11cf4cd4788ae59106c1d84cb87160220414cc763a9"
   ^ "de15e405d41837f0345c1c796f16cbd2d9e364da686ac85cf7a832e215529dc3"
   ^ "89bb9f1c20537d62513fe53ab827214a6752e4f84bcbb9fc449efc047d9f15ef"
   ^ "6b20b1da653611106d83a2d6a8c9a96015d0087fb85414441472cdda1314d783"
   ^ "d53155bd94ba57f56eec232eaad649d9cd8f794173651d2fc74c24222e688a2b"
   ^ "8a8d3344040d3691c99a973d48d07291f9954d78db9244b066b741d0ca157a58"
   ^ "aac924ab711de7eee18f4f0a17eb64ce0b48db1d1f9d12abba86ce0abe14e0c1"
   ^ "13a55e04a00d511751d80952d009b13c0ee11438623def418095a8ca577ac090"
   ^ "bbd570b054dc077283c86fd22a1aea9f640a473988b4a99432ac2948f137ea4d"
   ^ "a20190be64d51060d01af46f5a57fc6ba56843aa506109a71da71585656db4de"
   ^ "d72728328b56e3c7d74d20efa49d7efd4b8682407810e6a79797202b74d56caf"
   ^ "53d89bed5a9e11acff0ece5348de7e3bcfa3404e53328ba7721a68fe261d050b"
   ^ "433d1e0ba201f3fd1dd931bb204120292ca1725c9214c71926af530f66456c97"
   ^ "e3a9aab293efc095a4b78280b9e3d5b5df077f61530bfa84052e97992b7d3b43"
   ^ "f8cad6087255777d")

let test_reference_vectors () =
  let _pkh, pk, sk = B.generate_key ~seed:(Bytes.init 32 Char.chr) () in
  Alcotest.(check string)
    "public key"
    (Bytes.to_string reference_pk)
    (Bytes.to_string (pk_bytes pk)) ;
  let signature = B.sign sk (Bytes.of_string "Tezos tz8") in
  Alcotest.(check string)
    "signature"
    (Bytes.to_string reference_signature)
    (Bytes.to_string (B.to_bytes signature))

let test_proof_of_possession () =
  let _, pk, sk = key 30 in
  let proof = B.pop_prove sk in
  Alcotest.(check int)
    "a proof of possession has the size of a signature"
    B.size
    (Bytes.length proof) ;
  Alcotest.(check bool)
    "a proof of possession decodes as a signature"
    true
    (Option.is_some (B.of_bytes_opt proof)) ;
  Alcotest.(check bool)
    "proof of possession verifies"
    true
    (B.pop_verify pk proof) ;
  let _, other_pk, _ = key 31 in
  Alcotest.(check bool)
    "proof of possession does not verify for another key"
    false
    (B.pop_verify other_pk proof)

(* BLS48-581 through [Signature] (V4): the [Bls48] constructor of keys, key
   hashes and signatures, their tags, and the prefix of signatures in
   operations. *)
let test_signature_v4 () =
  (* 584 bytes decode as a tz7 signature, whether or not they encode a point
     (signatures are decoded lazily), and do not verify. *)
  (match Signature.of_bytes_opt (Bytes.make B.size '\000') with
  | Some (Bls48 _ as s) ->
      let _, pk, _ = Signature.generate_key ~algo:Bls48 () in
      Alcotest.(check bool)
        "584 zero bytes do not verify"
        false
        (Signature.check pk s (Bytes.of_string "m"))
  | _ -> Alcotest.fail "584 bytes must decode as a tz7 signature") ;
  let seed = Bytes.make 32 'k' in
  let pkh, pk, sk = Signature.generate_key ~algo:Bls48 ~seed () in
  (match (pkh, pk, sk) with
  | Bls48 _, Bls48 _, Bls48 _ -> ()
  | _ -> Alcotest.fail "expected BLS48-581 keys") ;
  Alcotest.(check string)
    "tz7"
    "tz7"
    (String.sub (Signature.Public_key_hash.to_b58check pkh) 0 3) ;
  let roundtrip name encoding eq v =
    let b = Data_encoding.Binary.to_bytes_exn encoding v in
    Alcotest.(check bool)
      (name ^ ", binary")
      true
      (eq v (Data_encoding.Binary.of_bytes_exn encoding b)) ;
    b
  in
  let pkh_b =
    roundtrip
      "key hash"
      Signature.Public_key_hash.encoding
      Signature.Public_key_hash.equal
      pkh
  in
  let pk_b =
    roundtrip
      "public key"
      Signature.Public_key.encoding
      Signature.Public_key.equal
      pk
  in
  let sk_b =
    roundtrip
      "secret key"
      Signature.Secret_key.encoding
      Signature.Secret_key.equal
      sk
  in
  Alcotest.(check (list int))
    "tags"
    [7; 7; 7]
    (List.map (fun b -> Bytes.get_uint8 b 0) [pkh_b; pk_b; sk_b]) ;
  Alcotest.(check int) "public key size" (1 + 73) (Bytes.length pk_b) ;
  Alcotest.(check bool)
    "public key, Base58Check"
    true
    (Signature.Public_key.equal
       pk
       (Signature.Public_key.of_b58check_exn
          (Signature.Public_key.to_b58check pk))) ;
  Alcotest.(check bool)
    "secret key, Base58Check"
    true
    (Signature.Secret_key.equal
       sk
       (Signature.Secret_key.of_b58check_exn
          (Signature.Secret_key.to_b58check sk))) ;
  let msg = Bytes.of_string "a message" in
  let s = Signature.sign sk msg in
  (match s with Bls48 _ -> () | _ -> Alcotest.fail "expected BLS48-581") ;
  Alcotest.(check int) "signature size" 584 (Signature.size s) ;
  Alcotest.(check bool) "check" true (Signature.check pk s msg) ;
  Alcotest.(check bool)
    "check, other message"
    false
    (Signature.check pk s (Bytes.of_string "another message")) ;
  let _, bls_pk, bls_sk = Signature.generate_key ~algo:Bls ~seed () in
  Alcotest.(check bool)
    "a tz4 key does not check a tz7 signature"
    false
    (Signature.check bls_pk s msg) ;
  Alcotest.(check bool)
    "a tz7 key does not check a tz4 signature"
    false
    (Signature.check pk (Signature.sign bls_sk msg) msg) ;
  (* Recognised by its length, in binary and in Base58Check. *)
  Alcotest.(check bool)
    "signature, binary"
    true
    (Signature.equal
       s
       (Data_encoding.Binary.of_bytes_exn
          Signature.encoding
          (Data_encoding.Binary.to_bytes_exn Signature.encoding s))) ;
  Alcotest.(check bool)
    "signature, Base58Check"
    true
    (Signature.equal s (Signature.of_b58check_exn (Signature.to_b58check s))) ;
  (* Proofs of possession. The [?msg] of [Signature.pop_verify] is a
     BLS12-381 key, so it can never contain the tz7 key whose proof it
     checks: it is refused, even under a proof over these very bytes. *)
  (match (pk, sk, bls_pk) with
  | Bls48 _, Bls48 b48_sk, Bls bls_pk ->
      Alcotest.(check bool)
        "proof of possession"
        true
        (Signature.pop_verify pk (B.pop_prove b48_sk)) ;
      let msg = Bls12_381_signature.MinPk.pk_to_bytes bls_pk in
      Alcotest.(check bool)
        "proof of possession over a BLS12-381 key is refused"
        false
        (Signature.pop_verify pk ~msg:bls_pk (B.pop_prove ~msg b48_sk))
  | _ -> Alcotest.fail "expected a tz7 and a tz4 key") ;
  (* In operations: a prefix of 520 bytes, tagged 13, then 64 bytes. *)
  let ({prefix; suffix} : Signature.splitted) = Signature.split_signature s in
  Alcotest.(check int) "suffix" 64 (Bytes.length suffix) ;
  (match prefix with
  | Some (Bls48_prefix p as prefix) ->
      Alcotest.(check int) "prefix" 520 (Bytes.length p) ;
      let b =
        Data_encoding.Binary.to_bytes_exn Signature.prefix_encoding prefix
      in
      Alcotest.(check int) "prefix tag" 13 (Bytes.get_uint8 b 0) ;
      Alcotest.(check int) "encoded prefix" 521 (Bytes.length b)
  | _ -> Alcotest.fail "expected a BLS48-581 prefix") ;
  match Signature.of_splitted {prefix; suffix} with
  | Some s' -> Alcotest.(check bool) "of_splitted" true (Signature.equal s s')
  | None -> Alcotest.fail "of_splitted"

let tests =
  [
    ("BLS48-581 sizes", `Quick, test_sizes);
    ("base58 prefixes", `Quick, test_b58_prefixes);
    ("round trips", `Quick, test_roundtrips);
    ("encodings are checked", `Quick, test_encodings_are_checked);
    ("reference vectors", `Quick, test_reference_vectors);
    ("sign and check", `Quick, test_sign_check);
    ("aggregate over one message", `Quick, test_aggregate_same_message);
    ("aggregate check, augmented", `Quick, test_aggregate_check_augmented);
    ("weighted aggregate", `Quick, test_weighted_aggregate);
    ("proof of possession", `Quick, test_proof_of_possession);
    ("through Signature V4", `Quick, test_signature_v4);
  ]

let () = Alcotest.run ~__FILE__ "bls48" [("bls48", tests)]
