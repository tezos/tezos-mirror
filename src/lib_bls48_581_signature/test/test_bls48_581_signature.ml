(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    BLS48-581 signature
    Invocation:   dune exec src/lib_bls48_581_signature/test/main.exe
    Subject:      Curve arithmetic, encodings, KeyGen and the Basic, Aug and
                  Pop schemes of BLS signatures over BLS48-581 (MIRACL Core).
*)

open Bls48_581_signature
module P = Primitive

let rand_bytes n = Bytes.init n (fun _ -> Char.chr (Random.int 256))

let fresh_sk () = generate_sk (rand_bytes 32)

let hex b = Hex.(show (of_bytes b))

let of_hex s = Hex.to_bytes (`Hex s)

let check_bool msg expected actual = Alcotest.(check bool) msg expected actual

let check_bytes msg expected actual =
  Alcotest.(check string) msg (hex expected) (hex actual)

let get = function Some x -> x | None -> Alcotest.fail "unexpected None"

(* p, from the BLS48-581 parameter u. *)
let modulus =
  let open Z in
  let u = ~$(-1) + (one lsl 7) - (one lsl 10) - (one lsl 30) - (one lsl 32) in
  (pow (u - one) 2 * (pow u 16 - pow u 8 + one) / ~$3) + u

let be_bytes_of_z ~size z =
  let bits = Z.to_bits z in
  Bytes.init size (fun i ->
      let j = size - 1 - i in
      if j < String.length bits then bits.[j] else '\000')

(* A point of the curve outside G1: a random x whose curve equation has a
   solution. The cofactor is huge, so such a point is almost never in G1. *)
let rec point_not_in_g1 () =
  let b = rand_bytes P.g1_size_in_bytes in
  (* Stay below p: its first byte is 0x12. *)
  Bytes.set b 0 (Char.chr (0x80 lor Random.int 0x12)) ;
  if P.g1_check ~subgroup_check:false b && not (P.g1_check b) then b
  else point_not_in_g1 ()

let rec point_not_in_g2 () =
  let b = rand_bytes P.g2_size_in_bytes in
  for i = 0 to 7 do
    Bytes.set b (73 * i) (Char.chr (Random.int 0x12))
  done ;
  Bytes.set b 0 (Char.chr (0x80 lor Char.code (Bytes.get b 0))) ;
  if P.g2_check ~subgroup_check:false b && not (P.g2_check b) then b
  else point_not_in_g2 ()

(* ------------------------------------------------------------------------ *)
(* Curve                                                                    *)
(* ------------------------------------------------------------------------ *)

let test_order () =
  Alcotest.(check string)
    "r = u^16 - u^8 + 1 matches MIRACL"
    (Z.to_string (Internal_for_tests.miracl_order ()))
    (Z.to_string P.order) ;
  Alcotest.(check int) "r has 518 bits" 518 (Z.numbits P.order) ;
  Alcotest.(check int) "p has 581 bits" 581 (Z.numbits modulus) ;
  check_bool "r is prime" true (Z.probab_prime P.order 25 > 0) ;
  check_bool "p is prime" true (Z.probab_prime modulus 25 > 0)

let test_sizes () =
  Alcotest.(check int) "sk" 65 sk_size_in_bytes ;
  Alcotest.(check int) "pk" 73 MinPk.pk_size_in_bytes ;
  Alcotest.(check int) "signature" 584 MinPk.signature_size_in_bytes ;
  let sk = fresh_sk () in
  Alcotest.(check int) "sk bytes" 65 (Bytes.length (sk_to_bytes sk)) ;
  Alcotest.(check int)
    "pk bytes"
    73
    (Bytes.length (MinPk.pk_to_bytes (MinPk.derive_pk sk))) ;
  Alcotest.(check int)
    "signature bytes"
    584
    (Bytes.length
       (MinPk.signature_to_bytes (MinPk.Basic.sign sk (Bytes.of_string "m"))))

let test_generators () =
  check_bool "G1 generator in G1" true (P.g1_check P.g1_generator) ;
  check_bool "G2 generator in G2" true (P.g2_check P.g2_generator) ;
  check_bool "G1 zero valid" true (P.g1_check P.g1_zero) ;
  check_bool "G2 zero valid" true (P.g2_check P.g2_zero) ;
  check_bytes "r * G1 = 0" P.g1_zero (get (P.g1_mul P.g1_generator P.order)) ;
  check_bytes "r * G2 = 0" P.g2_zero (get (P.g2_mul P.g2_generator P.order)) ;
  check_bytes
    "G1 + 0 = G1"
    P.g1_generator
    (get (P.g1_add P.g1_generator P.g1_zero)) ;
  check_bytes
    "G2 + G2 = 2 G2"
    (get (P.g2_mul P.g2_generator (Z.of_int 2)))
    (get (P.g2_add P.g2_generator P.g2_generator))

(* x coordinates of the generators in draft-irtf-cfrg-pairing-friendly-curves,
   section 4.4.3 (x'_7 first, as in the encoding). *)
let draft_g1_x =
  "02af59b7ac340f2baf2b73df1e93f860de3f257e0e86868cf61abdbaedffb9f7544550546a9df6f9645847665d859236ebdbc57db368b11786cb74da5d3a1e6d8c3bce8732315af640"

let draft_g2_x =
  String.concat
    ""
    [
      "0827d5c22fb2bdec5282624c4f4aaa2b1e5d7a9defaf47b5211cf741719728a7f9f8cfca93f29cff364a7190b7e2b0d4585479bd6aebf9fc44e56af2fc9e97c3f84e19da00fbc6ae34";
      "0b9b7951c6061ee3f0197a498908aee660dea41b39d13852b6db908ba2c0b7a449cef11f293b13ced0fd0caa5efcf3432aad1cbe4324c22d63334b5b0e205c3354e41607e60750e057";
      "0c96c7797eb0738603f1311e4ecda088f7b8f35dcef0977a3d1a58677bb037418181df63835d28997eb57b40b9c0b15dd7595a9f177612f097fc7960910fce3370f2004d914a3c093a";
      "038b91c600b35913a3c598e4caa9dd63007c675d0b1642b5675ff0e7c5805386699981f9e48199d5ac10b2ef492ae589274fad55fc1889aa80c65b5f746c9d4cbb739c3a1c53f8cce5";
      "0be2218c25ceb6185c78d8012954d4bfe8f5985ac62f3e5821b7b92a393f8be0cc218a95f63e1c776e6ec143b1b279b9468c31c5257c200ca52310b8cb4e80bc3f09a7033cbb7feafe";
      "01fccc70198f1334e1b2ea1853ad83bc73a8a6ca9ae237ca7a6d6957ccbab5ab6860161c1dbd19242ffae766f0d2a6d55f028cbdfbb879d5fea8ef4cded6b3f0b46488156ca55a3e6a";
      "07c4973ece2258512069b0e86abc07e8b22bb6d980e1623e9526f6da12307f4e1c3943a00abfedf16214a76affa62504f0c3c7630d979630ffd75556a01afa143f1669b36676b47c57";
      "05d615d9a7871e4a38237fa45a2775debabbefc70344dbccb7de64db3a2ef156c46ff79baad1a8c42281a63ca0612f400503004d80491f510317b79766322154dec34fd0b4ace8bfab";
    ]

let test_generators_match_draft () =
  let strip_flags b =
    let b = Bytes.copy b in
    Bytes.set b 0 (Char.chr (Char.code (Bytes.get b 0) land 0x1f)) ;
    b
  in
  check_bytes "G1" (of_hex draft_g1_x) (strip_flags P.g1_generator) ;
  check_bytes "G2" (of_hex draft_g2_x) (strip_flags P.g2_generator)

let random_scalar () =
  Z.erem (Z.of_bits (Bytes.to_string (rand_bytes 80))) P.order

let test_bilinearity () =
  let a = random_scalar () and b = random_scalar () in
  let ab = Z.erem (Z.mul a b) P.order in
  let neg x = Z.erem (Z.neg x) P.order in
  let aP = get (P.g1_mul P.g1_generator a) in
  let bQ = get (P.g2_mul P.g2_generator b) in
  let minus_abQ = get (P.g2_mul P.g2_generator (neg ab)) in
  (* e(aP, bQ) * e(P, -abQ) = 1 *)
  check_bool
    "e(aP, bQ) = e(P, Q)^ab"
    true
    (P.pairing_check [(aP, bQ); (P.g1_generator, minus_abQ)]) ;
  check_bool
    "non-degenerate"
    false
    (P.pairing_check [(P.g1_generator, P.g2_generator)]) ;
  check_bool "empty product is 1" true (P.pairing_check []) ;
  check_bool
    "pairs with the identity are 1"
    true
    (P.pairing_check [(P.g1_zero, P.g2_generator); (P.g1_generator, P.g2_zero)])

(* ------------------------------------------------------------------------ *)
(* Encodings                                                                *)
(* ------------------------------------------------------------------------ *)

let test_encoding_roundtrip () =
  for _ = 1 to 5 do
    let pk = MinPk.derive_pk (fresh_sk ()) in
    let b = MinPk.pk_to_bytes pk in
    check_bytes
      "pk roundtrip"
      b
      (MinPk.pk_to_bytes (get (MinPk.pk_of_bytes_opt b))) ;
    let s = MinPk.Basic.sign (fresh_sk ()) (rand_bytes 32) in
    let b = MinPk.signature_to_bytes s in
    check_bytes
      "signature roundtrip"
      b
      (MinPk.signature_to_bytes (get (MinPk.signature_of_bytes_opt b)))
  done

let test_encoding_flags () =
  let pk = MinPk.pk_to_bytes (MinPk.derive_pk (fresh_sk ())) in
  check_bool
    "compressed flag set"
    true
    (Char.code (Bytes.get pk 0) land 0x80 <> 0) ;
  check_bool
    "infinity flag unset"
    true
    (Char.code (Bytes.get pk 0) land 0x40 = 0) ;
  let flip mask b =
    let b = Bytes.copy b in
    Bytes.set b 0 (Char.chr (Char.code (Bytes.get b 0) lxor mask)) ;
    b
  in
  check_bool
    "no compressed flag"
    true
    (Option.is_none (MinPk.pk_of_bytes_opt (flip 0x80 pk))) ;
  check_bool
    "infinity flag on a non-zero x"
    true
    (Option.is_none (MinPk.pk_of_bytes_opt (flip 0x40 pk))) ;
  (* Flipping the sign flag gives the opposite point, also in G1. *)
  let neg_pk = flip 0x20 pk in
  check_bool "opposite point valid" true (P.g1_check neg_pk) ;
  check_bytes "pk + (-pk) = 0" P.g1_zero (get (P.g1_add pk neg_pk)) ;
  let sg =
    MinPk.signature_to_bytes (MinPk.Basic.sign (fresh_sk ()) (rand_bytes 8))
  in
  let neg_sg = flip 0x20 sg in
  check_bool "opposite signature valid" true (P.g2_check neg_sg) ;
  check_bytes "s + (-s) = 0" P.g2_zero (get (P.g2_add sg neg_sg))

let test_encoding_rejections () =
  let bad_g1 b =
    check_bool (hex b) false (P.g1_check ~subgroup_check:false b)
  in
  let bad_g2 b =
    check_bool "bad G2" false (P.g2_check ~subgroup_check:false b)
  in
  (* Lengths *)
  bad_g1 Bytes.empty ;
  bad_g1 (Bytes.make 72 '\000') ;
  bad_g1 (Bytes.cat P.g1_generator (Bytes.make 1 '\000')) ;
  bad_g2 (Bytes.sub P.g2_generator 0 583) ;
  (* Infinity: unique encoding *)
  let z = Bytes.copy P.g1_zero in
  Bytes.set z 72 '\001' ;
  bad_g1 z ;
  let z = Bytes.copy P.g1_zero in
  Bytes.set z 0 '\xe0' ;
  bad_g1 z ;
  let z = Bytes.copy P.g2_zero in
  Bytes.set z 583 '\001' ;
  bad_g2 z ;
  bad_g1 (Bytes.make 73 '\000') ;
  (* Non-canonical x: p itself, and x + p would not fit. *)
  let x_eq_p = be_bytes_of_z ~size:73 modulus in
  Bytes.set x_eq_p 0 (Char.chr (Char.code (Bytes.get x_eq_p 0) lor 0x80)) ;
  bad_g1 x_eq_p ;
  let all_ones = Bytes.make 73 '\xff' in
  Bytes.set all_ones 0 '\x9f' ;
  bad_g1 all_ones ;
  (* Same for the last coefficient of a G2 x. *)
  let g2 = Bytes.copy P.g2_generator in
  Bytes.blit (be_bytes_of_z ~size:73 modulus) 0 g2 (7 * 73) 73 ;
  bad_g2 g2

(* [r * p], computed as (r - 1) p + p with a plain scalar multiplication, so
   that it does not rely on MIRACL's fast subgroup tests (they use an
   endomorphism and are what this checks). *)
let times_r_g1 p =
  get
    (MinPk.aggregate_public_key_weighted_opt
       ~subgroup_check:false
       [
         (Z.pred P.order, MinPk.unsafe_pk_of_bytes p);
         (Z.one, MinPk.unsafe_pk_of_bytes p);
       ])
  |> MinPk.pk_to_bytes

let times_r_g2 q =
  get
    (MinPk.aggregate_signature_weighted_opt
       ~subgroup_check:false
       [
         (Z.pred P.order, MinPk.unsafe_signature_of_bytes q);
         (Z.one, MinPk.unsafe_signature_of_bytes q);
       ])
  |> MinPk.signature_to_bytes

let test_subgroup_checks_agree () =
  for _ = 1 to 3 do
    let p = point_not_in_g1 () in
    check_bool
      "G1: r p <> 0 outside G1"
      false
      (Bytes.equal (times_r_g1 p) P.g1_zero) ;
    let p = MinPk.pk_to_bytes (MinPk.derive_pk (fresh_sk ())) in
    check_bytes "G1: r p = 0 in G1" P.g1_zero (times_r_g1 p) ;
    let q = point_not_in_g2 () in
    check_bool
      "G2: r q <> 0 outside G2"
      false
      (Bytes.equal (times_r_g2 q) P.g2_zero) ;
    let q = P.hash_to_g2 ~dst:(Bytes.of_string "DST") (rand_bytes 8) in
    check_bytes "G2: r q = 0 in G2" P.g2_zero (times_r_g2 q)
  done

(* [share_secret_key] checks its precondition 1 < m <= n. *)
let test_share_secret_key_arguments () =
  let sk () = fresh_sk () in
  List.iter
    (fun (name, poly, n) ->
      match share_secret_key poly ~n with
      | _ -> Alcotest.failf "%s: accepted" name
      | exception Invalid_argument _ -> ())
    [
      ("no coefficient", [], 3);
      ("one coefficient", [sk ()], 3);
      ("negative n", [sk (); sk ()], -1);
      ("n < m", [sk (); sk (); sk ()], 2);
    ] ;
  Alcotest.(check int)
    "m = n"
    3
    (List.length (share_secret_key [sk (); sk (); sk ()] ~n:3))

(* Affine points of the curve y^2 = x^3 + 1 over Fp, to build points outside
   G1 with a known structure. *)
module Affine = struct
  let p = modulus

  let md a = Z.erem a p

  let add (x1, y1) (x2, y2) =
    let l = Z.(md ((y2 - y1) * Z.invert (x2 - x1) p)) in
    let x3 = Z.(md ((l * l) - x1 - x2)) in
    (x3, Z.(md ((l * (x1 - x3)) - y1)))

  (* MIRACL's "larger" flag: y > p - y. *)
  let larger y = Z.(gt y (p - y))

  let encode ?larger:(flag = None) (x, y) =
    let b = be_bytes_of_z ~size:P.g1_size_in_bytes x in
    let larger = Option.value flag ~default:(larger y) in
    Bytes.set
      b
      0
      (Char.chr
         (Char.code (Bytes.get b 0) lor 0x80 lor if larger then 0x20 else 0)) ;
    b

  (* p = 3 mod 4: a square root is one exponentiation. *)
  let decode b =
    let flags = Char.code (Bytes.get b 0) in
    let b = Bytes.copy b in
    Bytes.set b 0 (Char.chr (flags land 0x1f)) ;
    let x =
      Z.of_bits
        (String.init (Bytes.length b) (fun i ->
             Bytes.get b (Bytes.length b - 1 - i)))
    in
    let y = Z.powm Z.(md ((x * x * x) + one)) Z.((p + one) / ~$4) p in
    let y = if larger y = (flags land 0x20 <> 0) then y else Z.(md (neg y)) in
    (x, y)

  (* The points of order 3: (0, 1) and (0, -1). *)
  let t3 = (Z.zero, Z.one)

  let t3' = (Z.zero, Z.(p - one))

  (* The points of order 2: y = 0, x a cube root of -1 (p = 1 mod 3). *)
  let order_2_xs =
    let rec cube_root_of_unity g =
      let w = Z.powm (Z.of_int g) Z.((p - one) / ~$3) p in
      if Z.equal w Z.one then cube_root_of_unity (g + 1) else w
    in
    let w = cube_root_of_unity 2 in
    [Z.(p - one); Z.(md (neg w)); Z.(md (neg (w * w)))]
end

(* Points of the curve outside G1 with a known structure: the points of
   order 3, the generator plus one of them, and a public key with a component
   of order 3, which signatures under the key must not verify against. The
   points of order 2 (y = 0) are not even accepted as points of the curve. *)
let test_structured_points_outside_g1 () =
  let on_curve_not_in_g1 name b =
    check_bool
      (name ^ ": on the curve")
      true
      (P.g1_check ~subgroup_check:false b) ;
    check_bool (name ^ ": not in G1") false (P.g1_check b) ;
    check_bool
      (name ^ ": not a public key")
      true
      (Option.is_none (MinPk.pk_of_bytes_opt b))
  in
  check_bool
    "x^3 = -1"
    true
    (List.for_all
       (fun x -> Z.(equal (Affine.md ((x * x * x) + one)) zero))
       Affine.order_2_xs) ;
  on_curve_not_in_g1 "(0, 1)" (Affine.encode Affine.t3) ;
  on_curve_not_in_g1 "(0, -1)" (Affine.encode Affine.t3') ;
  let g = Affine.decode P.g1_generator in
  check_bytes "generator re-encoded" P.g1_generator (Affine.encode g) ;
  on_curve_not_in_g1 "G + (0, 1)" (Affine.encode (Affine.add g Affine.t3)) ;
  List.iter
    (fun x ->
      List.iter
        (fun larger ->
          check_bool
            "y = 0: not a point"
            false
            (P.g1_check
               ~subgroup_check:false
               (Affine.encode ~larger:(Some larger) (x, Z.zero))))
        [false; true])
    Affine.order_2_xs ;
  let sk = fresh_sk () in
  let pk = MinPk.pk_to_bytes (MinPk.derive_pk sk) in
  let pk_t3 = Affine.encode (Affine.add (Affine.decode pk) Affine.t3) in
  on_curve_not_in_g1 "pk + (0, 1)" pk_t3 ;
  let msg = Bytes.of_string "message" in
  check_bool
    "pk verifies"
    true
    (MinPk.Basic.verify (MinPk.derive_pk sk) msg (MinPk.Basic.sign sk msg)) ;
  check_bool
    "pk + (0, 1) does not"
    false
    (MinPk.Basic.verify
       (MinPk.unsafe_pk_of_bytes pk_t3)
       msg
       (MinPk.Basic.sign sk msg))

let test_not_in_subgroup () =
  let p = point_not_in_g1 () in
  check_bool "on the curve" true (P.g1_check ~subgroup_check:false p) ;
  check_bool
    "pk_of_bytes rejects"
    true
    (Option.is_none (MinPk.pk_of_bytes_opt p)) ;
  check_bool
    "aggregation with subgroup check rejects"
    true
    (Option.is_none
       (MinPk.aggregate_public_key_opt [MinPk.unsafe_pk_of_bytes p])) ;
  check_bool
    "aggregation without subgroup check accepts"
    true
    (Option.is_some
       (MinPk.aggregate_public_key_opt
          ~subgroup_check:false
          [MinPk.unsafe_pk_of_bytes p])) ;
  let msg = Bytes.of_string "message" in
  let s = MinPk.Basic.sign (fresh_sk ()) msg in
  check_bool
    "verify with such a pk fails"
    false
    (MinPk.Basic.verify (MinPk.unsafe_pk_of_bytes p) msg s) ;
  let q = point_not_in_g2 () in
  check_bool "G2: on the twist" true (P.g2_check ~subgroup_check:false q) ;
  check_bool
    "signature_of_bytes rejects"
    true
    (Option.is_none (MinPk.signature_of_bytes_opt q)) ;
  check_bool
    "verify with such a signature fails"
    false
    (MinPk.Basic.verify
       (MinPk.derive_pk (fresh_sk ()))
       msg
       (MinPk.unsafe_signature_of_bytes q))

(* ------------------------------------------------------------------------ *)
(* Secret keys                                                              *)
(* ------------------------------------------------------------------------ *)

let test_sk_encoding () =
  let sk = fresh_sk () in
  let b = sk_to_bytes sk in
  check_bytes "roundtrip" b (sk_to_bytes (sk_of_bytes_exn b)) ;
  let r_bytes =
    let bits = Z.to_bits P.order in
    Bytes.init 65 (fun i -> if i < String.length bits then bits.[i] else '\000')
  in
  check_bool "r rejected" true (Option.is_none (sk_of_bytes_opt r_bytes)) ;
  check_bool
    "66 bytes rejected"
    true
    (Option.is_none (sk_of_bytes_opt (Bytes.make 66 '\000'))) ;
  let short = sk_of_bytes_exn (Bytes.of_string "\001") in
  check_bytes
    "1 * G1 = G1"
    P.g1_generator
    (MinPk.pk_to_bytes (MinPk.derive_pk short)) ;
  Alcotest.check_raises
    "exn variant"
    (Invalid_argument "Bls48_581_signature: invalid secret key")
    (fun () -> ignore (sk_of_bytes_exn r_bytes))

let test_keygen () =
  let ikm = rand_bytes 32 in
  check_bytes
    "deterministic"
    (sk_to_bytes (generate_sk ikm))
    (sk_to_bytes (generate_sk ikm)) ;
  check_bool
    "key_info separates"
    false
    (Bytes.equal
       (sk_to_bytes (generate_sk ikm))
       (sk_to_bytes (generate_sk ~key_info:(Bytes.of_string "x") ikm))) ;
  Alcotest.check_raises
    "short ikm"
    (Invalid_argument "generate_sk: ikm argument must be at least 32 bytes")
    (fun () -> ignore (generate_sk (rand_bytes 31))) ;
  Alcotest.check_raises
    "long key_info"
    (Invalid_argument "generate_sk: key_info must be at most 512 bytes long")
    (fun () -> ignore (generate_sk ~key_info:(rand_bytes 513) ikm)) ;
  (* Keys span the whole 518-bit range, not 255 bits. *)
  let big =
    List.exists
      (fun _ ->
        Z.numbits (Z.of_bits (Bytes.to_string (sk_to_bytes (fresh_sk ()))))
        > 500)
      (List.init 8 Fun.id)
  in
  check_bool "keys use the full scalar range" true big

(* Known-answer values: they pin the ciphersuite, so that any change to
   KeyGen, hash to G2, encodings or tags is noticed. They were produced by this
   implementation and are not independent test vectors: none exist for
   BLS48-581. *)
let kat_ikm = Bytes.of_string "Tezos BLS48-581 known answer test - ikm 0001"

let kat_sk =
  "35a0f27326a854f41dd7bc319367a30c29435df3e2c8cdfe994b505676adf39a39884d0a87cce668cd2b359d0e1c853b47514347d74aae702d091d4b4b723a621c"

let kat_pk =
  "b1395f6e7b4855ca56d489c2093bb8de5a2e13fbf29d150bddf4b756ad09921da859efbbb74455664e7b3bea28a6a9c0631c61d5856d04efba3d40270748bf204a7baab1910bc2cc87"

let kat_sig =
  "87bd94594a20cd906ebad2d069498a8b547c8095f4d7e6bd8c59485f49aedbb9109e3be14cea69ae4723029ff26a40d77f2c3eccba20e80ba2c12d225c45446554d19726c09264988c0a128e93dce6de625bbb948c8f5f964a1a360310aeb90a07feea08f624705d1fcec8eb1f7a8af6a3e971f79ece740217deb4791f7774f31f448481725ee4e96af987b9b6bdd0e823f5032669e80d1b1dcb5d92fecdde626af168f640ddc68c910d7e07d4f808ee1c678b7271c9b4fd7a2291e8af208c3fdfc721578b17abb5988491da4b256aedd54b84d1d21e41aedc5f5a04c0aba03705fa7bfe2da7e9cbb3a1d9718e6b7f6cc83f5dfe73dbf82de51ef3a26565db2a3dbdafa85c6ce35ba637bcdd4551de71859b7b6c1351f572e8eba8338f5b36e83544e29c0dc4145769d0c26d6271fb9af47717d18fb284259bb0b688b71557972e9d409eaac1aa9374f506b73e973cb9289234622afc87e09d3e195ec49c35a73fce1afce22a0cb383c3a7e0450fcf24667464e81b15a4fd72f582a9c0fc119d7be5afafbf102c464f3956a5c9f5278d4238ba855ea49154c4c42a880cba97efda49468c07ab9ed4f4f50339763afcfdb509593538b306bbabe4cbea4b04b831f89d347445c49e6a6fb5c9486123c88003011ac9be4a9156d363d5dc5de64a3073d05239689b965ad2259eea78ca6341a9372267abc647352e25e40fd777170074dd67765c913c62c1794c6bb80057c4fda12533cd269aba2e929778de023d9246c83e160a55d13cdf176a4f1df696ee6e9ad8edac92bb35ad6b0d2012c614e8a5141a8faaae81a5"

let kat_h2c_dst =
  Bytes.of_string "QUUX-V01-CS02-with-BLS48581G2_XMD:SHA-512_SVDW_RO_"

let kat_h2c =
  "a56341b90cd27d1a3c4db9d538b51380a36fa81b5524f339361e58860a40c818b6d9c3d447c383190315220a722df1fce66e3b227249e7e9c9c6204d05f8c212f5318315b0bca954390da2d33e4e80c4b323773bb40aa78f7627ccc7dc7720865f90f32bc5577d0c82cf0e861ff4f408073072e6e5a2efc668c06fcaecd001d34f041b81d2db1aa84bdbf3e1733c2a4cfb7e07c951733a71c2274ea1e69978dd9ac8f694c41fc1521366f581397ee4eb387e918de11fd3f28db9cd27ac76f6ed2cc9bfec2c1d2b04216bfa0423958223120643c80d4c8ac75dd5d40b9c0e7ee81aeb022624a4192724e2e395c9b455ac10f767de64ba9993174a415fbfd113d895a02e60d84e6b1d6819ef2ae76ceb4e1e6e9c3f7470b3980ab351d91b09c518417cec6310134df449adea456d6d9e2bcef1724bdb23c2933ec2f7e582d820fcc3b36ff530f7793e46785bfe0456e035149d63b73ac8b8463cfe9573183a7478a24650cfd554a4c2a9bf4265f8022f2ef8c2f767179acdac7e7769c10c8c8256223f0dd0d35a3706a4d51ceb9a03eee6303489e65d0851ea5755bed77a1139844971d9d0e09b5ddfa288ee96b013c6980a3862ab294900cd0f1d4296047d575394e9693d0394c2175694affd091982aaa4142cafb6161d7dc6481f36113c6d7b91648dc6636a0be4d2a708bd6413494ad25a08b69a932d034fe4b497939b370c15888f8fb8edaa0eb4339846085cbdcc117ab0c7d810742a1d5eda01d44cc2b9175255f433bdb460137a56cb802be04cd8551968e9a18df1aadec593ff78c84fd049a5edd55bdf06"

let test_kat () =
  let sk = generate_sk kat_ikm in
  let pk = MinPk.derive_pk sk in
  let msg = Bytes.of_string "abc" in
  let s = MinPk.Basic.sign sk msg in
  check_bytes "KeyGen" (of_hex kat_sk) (sk_to_bytes sk) ;
  check_bytes "public key" (of_hex kat_pk) (MinPk.pk_to_bytes pk) ;
  check_bytes "Basic signature" (of_hex kat_sig) (MinPk.signature_to_bytes s) ;
  check_bytes "hash to G2" (of_hex kat_h2c) (P.hash_to_g2 ~dst:kat_h2c_dst msg) ;
  check_bool "verifies" true (MinPk.Basic.verify pk msg s)

(* ------------------------------------------------------------------------ *)
(* Schemes                                                                  *)
(* ------------------------------------------------------------------------ *)

let test_hash_to_g2 () =
  let dst = Bytes.of_string "DST" in
  let msg = rand_bytes 17 in
  let h = P.hash_to_g2 ~dst msg in
  check_bool "in G2" true (P.g2_check h) ;
  check_bool "not the identity" false (Bytes.equal h P.g2_zero) ;
  check_bytes "deterministic" h (P.hash_to_g2 ~dst msg) ;
  check_bool
    "dst separates"
    false
    (Bytes.equal h (P.hash_to_g2 ~dst:(Bytes.of_string "DST2") msg)) ;
  check_bool
    "long dst (> 255 bytes) works"
    true
    (P.g2_check (P.hash_to_g2 ~dst:(rand_bytes 300) msg)) ;
  check_bool "empty message" true (P.g2_check (P.hash_to_g2 ~dst Bytes.empty)) ;
  check_bool
    "long message"
    true
    (P.g2_check (P.hash_to_g2 ~dst (rand_bytes 10_000)))

let test_sign_verify () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let msg = rand_bytes 32 in
  let other = rand_bytes 32 in
  let pk' = MinPk.derive_pk (fresh_sk ()) in
  let check_scheme name sign verify =
    let s = sign sk msg in
    check_bool (name ^ " verifies") true (verify pk msg s) ;
    check_bool (name ^ " other message") false (verify pk other s) ;
    check_bool (name ^ " other key") false (verify pk' msg s) ;
    check_bool
      (name ^ " deterministic")
      true
      (Bytes.equal
         (MinPk.signature_to_bytes s)
         (MinPk.signature_to_bytes (sign sk msg)))
  in
  check_scheme "Basic" MinPk.Basic.sign MinPk.Basic.verify ;
  check_scheme "Aug" MinPk.Aug.sign MinPk.Aug.verify ;
  check_scheme "Pop" MinPk.Pop.sign MinPk.Pop.verify ;
  (* Tags separate the schemes. *)
  check_bool
    "Basic signature is not a Pop signature"
    false
    (MinPk.Pop.verify pk msg (MinPk.Basic.sign sk msg)) ;
  check_bool
    "Pop signature is not an Aug signature"
    false
    (MinPk.Aug.verify pk msg (MinPk.Pop.sign sk msg)) ;
  (* The identity public key (sk = 0) is rejected, as is the identity
     signature. *)
  let zero_sk = sk_of_bytes_exn (Bytes.make 65 '\000') in
  let zero_pk = MinPk.derive_pk zero_sk in
  check_bytes "0 * G1" P.g1_zero (MinPk.pk_to_bytes zero_pk) ;
  check_bool
    "identity pk rejected"
    false
    (MinPk.Basic.verify zero_pk msg (MinPk.Basic.sign zero_sk msg)) ;
  check_bool
    "identity signature rejected"
    false
    (MinPk.Basic.verify pk msg (MinPk.unsafe_signature_of_bytes P.g2_zero)) ;
  check_bool
    "garbage signature rejected"
    false
    (MinPk.Basic.verify
       pk
       msg
       (MinPk.unsafe_signature_of_bytes (rand_bytes 584)))

let test_pop () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let proof = MinPk.Pop.pop_prove sk in
  check_bool "proof size" true (Bytes.length proof = 584) ;
  check_bool "pop verifies" true (MinPk.Pop.pop_verify pk proof) ;
  check_bool
    "pop of another key"
    false
    (MinPk.Pop.pop_verify (MinPk.derive_pk (fresh_sk ())) proof) ;
  check_bool
    "a signature on pk is not a pop"
    false
    (MinPk.Pop.pop_verify
       pk
       (MinPk.signature_to_bytes (MinPk.Pop.sign sk (MinPk.pk_to_bytes pk)))) ;
  let msg = MinPk.pk_to_bytes (MinPk.derive_pk (fresh_sk ())) in
  let proof = MinPk.Pop.pop_prove ~msg sk in
  check_bool "pop with msg" true (MinPk.Pop.pop_verify pk ~msg proof) ;
  check_bool "pop with msg, default msg" false (MinPk.Pop.pop_verify pk proof) ;
  (* Any bytes, not only a public key: a context the proof is bound to. *)
  let msg = Bytes.of_string "a context: chain, account, key" in
  let proof = MinPk.Pop.pop_prove ~msg sk in
  check_bool "pop with any msg" true (MinPk.Pop.pop_verify pk ~msg proof) ;
  check_bool
    "pop with any msg, other msg"
    false
    (MinPk.Pop.pop_verify pk ~msg:(Bytes.of_string "another context") proof) ;
  check_bool
    "pop with any msg, default msg"
    false
    (MinPk.Pop.pop_verify pk proof)

let keys n =
  List.init n (fun _ ->
      let sk = fresh_sk () in
      (sk, MinPk.derive_pk sk))

let test_aggregate_basic_aug () =
  let ks = keys 4 in
  let msgs = List.map (fun _ -> rand_bytes 20) ks in
  let aggregate sign =
    get
      (MinPk.aggregate_signature_opt
         (List.map2 (fun (sk, _) m -> sign sk m) ks msgs))
  in
  let pks_msgs = List.map2 (fun (_, pk) m -> (pk, m)) ks msgs in
  let s = aggregate MinPk.Basic.sign in
  check_bool "Basic aggregate" true (MinPk.Basic.aggregate_verify pks_msgs s) ;
  check_bool
    "Basic aggregate, one message changed"
    false
    (MinPk.Basic.aggregate_verify
       (match pks_msgs with
       | (pk, _) :: rest -> (pk, rand_bytes 20) :: rest
       | [] -> Alcotest.fail "no message")
       s) ;
  Alcotest.check_raises
    "Basic: repeated messages"
    (Invalid_argument "Messages must be distinct")
    (fun () ->
      ignore
        (MinPk.Basic.aggregate_verify
           (List.map (fun (pk, _) -> (pk, Bytes.of_string "same")) pks_msgs)
           s)) ;
  let s = aggregate MinPk.Aug.sign in
  check_bool "Aug aggregate" true (MinPk.Aug.aggregate_verify pks_msgs s) ;
  (* Aug allows repeated messages. *)
  let same = Bytes.of_string "same" in
  let s =
    get
      (MinPk.aggregate_signature_opt
         (List.map (fun (sk, _) -> MinPk.Aug.sign sk same) ks))
  in
  check_bool
    "Aug aggregate, same message"
    true
    (MinPk.Aug.aggregate_verify (List.map (fun (_, pk) -> (pk, same)) ks) s) ;
  check_bool
    "aggregate_verify of nothing"
    false
    (MinPk.Aug.aggregate_verify [] s)

let test_aggregate_pop () =
  let ks = keys 5 in
  let msg = rand_bytes 32 in
  let s =
    get
      (MinPk.aggregate_signature_opt
         (List.map (fun (sk, _) -> MinPk.Pop.sign sk msg) ks))
  in
  let with_pops = List.map (fun (sk, pk) -> (pk, MinPk.Pop.pop_prove sk)) ks in
  check_bool
    "fast aggregate verify"
    true
    (MinPk.Pop.aggregate_verify with_pops msg s) ;
  check_bool
    "a bad pop fails it"
    false
    (MinPk.Pop.aggregate_verify
       (match with_pops with
       | (pk, _) :: ((_, pop) :: _ as rest) -> (pk, pop) :: rest
       | _ -> Alcotest.fail "fewer than two keys")
       msg
       s) ;
  check_bool
    "a missing signer fails it"
    false
    (MinPk.Pop.aggregate_verify
       (match with_pops with _ :: rest -> rest | [] -> Alcotest.fail "no key")
       msg
       s) ;
  (* Same as verifying against the aggregated public key. *)
  let apk = get (MinPk.aggregate_public_key_opt (List.map snd ks)) in
  check_bool "aggregated pk" true (MinPk.Pop.verify apk msg s) ;
  check_bytes
    "empty aggregation is the identity"
    P.g2_zero
    (MinPk.signature_to_bytes (get (MinPk.aggregate_signature_opt [])))

(* The DAL attestation shape: sum_i w_i s_i verifies against sum_i w_i pk_i
   when every signer signed the same message. *)
let test_weighted () =
  let ks = keys 4 in
  let msg = rand_bytes 32 in
  let weights =
    [Z.of_int 3; Z.zero; Z.of_int (-7); Z.add P.order (Z.of_int 11)]
  in
  let s =
    get
      (MinPk.aggregate_signature_weighted_opt
         (List.map2 (fun w (sk, _) -> (w, MinPk.Pop.sign sk msg)) weights ks))
  in
  let pk =
    get
      (MinPk.aggregate_public_key_weighted_opt
         (List.map2 (fun w (_, pk) -> (w, pk)) weights ks))
  in
  check_bool "weighted aggregate verifies" true (MinPk.Pop.verify pk msg s) ;
  let unweighted = get (MinPk.aggregate_public_key_opt (List.map snd ks)) in
  check_bool
    "not against the unweighted pk"
    false
    (MinPk.Pop.verify unweighted msg s) ;
  check_bool
    "weights 1 = plain aggregation"
    true
    (Bytes.equal
       (MinPk.pk_to_bytes unweighted)
       (MinPk.pk_to_bytes
          (get
             (MinPk.aggregate_public_key_weighted_opt
                (List.map (fun (_, pk) -> (Z.one, pk)) ks)))))

let test_threshold () =
  let m = 3 and n = 5 in
  let master_sk = fresh_sk () in
  let secret = master_sk :: List.init (m - 1) (fun _ -> fresh_sk ()) in
  let shares = share_secret_key secret ~n in
  let pk = MinPk.derive_pk master_sk in
  let msg = rand_bytes 16 in
  let partial ids =
    List.map (fun id -> (id, MinPk.Basic.sign (List.assoc id shares) msg)) ids
  in
  List.iter
    (fun ids ->
      let s = get (MinPk.threshold_signature_opt (partial ids)) in
      check_bool
        (Printf.sprintf
           "threshold %s"
           (String.concat "," (List.map string_of_int ids)))
        true
        (MinPk.Basic.verify pk msg s))
    [[1; 2; 3]; [5; 3; 1]; [2; 4; 5]; [1; 2; 3; 4; 5]] ;
  let s = get (MinPk.threshold_signature_opt (partial [1; 2])) in
  check_bool "below threshold" false (MinPk.Basic.verify pk msg s) ;
  check_bool
    "one signature"
    true
    (Option.is_none (MinPk.threshold_signature_opt (partial [1]))) ;
  check_bool
    "repeated id"
    true
    (Option.is_none (MinPk.threshold_signature_opt (partial [1; 1; 2])))

(* The hash to G2 of recent messages is cached: results must not depend on
   whether a hash comes from the cache. *)

module C = Internal_for_tests

let test_hash_cache_hit () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let msg = rand_bytes 78 in
  C.clear_hash_cache () ;
  let s_miss = MinPk.Pop.sign sk msg in
  check_bool "cached" true (C.hash_cache_length () = 1) ;
  let s_hit = MinPk.Pop.sign sk msg in
  check_bytes
    "same signature, cached or not"
    (MinPk.signature_to_bytes s_miss)
    (MinPk.signature_to_bytes s_hit) ;
  check_bool "verifies, cached" true (MinPk.Pop.verify pk msg s_hit) ;
  C.clear_hash_cache () ;
  check_bool "verifies, not cached" true (MinPk.Pop.verify pk msg s_hit) ;
  check_bool "hash computed once" true (C.hash_cache_length () = 1)

(* Keys are copies: mutating the caller's message afterwards must not make
   the cache answer for the old message. *)
let test_hash_cache_key_copied () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let msg = rand_bytes 78 in
  let original = Bytes.copy msg in
  C.clear_hash_cache () ;
  let s = MinPk.Pop.sign sk msg in
  Bytes.set msg 0 (Char.chr (Char.code (Bytes.get msg 0) lxor 1)) ;
  check_bool "mutated message" false (MinPk.Pop.verify pk msg s) ;
  check_bool "original message" true (MinPk.Pop.verify pk original s)

(* The tag is part of the key: a cached hash of one scheme does not serve
   another. *)
let test_hash_cache_dst () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let msg = rand_bytes 78 in
  C.clear_hash_cache () ;
  let basic = MinPk.Basic.sign sk msg in
  let pop = MinPk.Pop.sign sk msg in
  check_bool "two entries" true (C.hash_cache_length () = 2) ;
  check_bool "Basic verifies" true (MinPk.Basic.verify pk msg basic) ;
  check_bool "Pop verifies" true (MinPk.Pop.verify pk msg pop) ;
  check_bool "Basic is not Pop" false (MinPk.Pop.verify pk msg basic) ;
  check_bool "Pop is not Basic" false (MinPk.Basic.verify pk msg pop)

let test_hash_cache_bounded () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  C.clear_hash_cache () ;
  for _ = 1 to 2 * C.hash_cache_capacity do
    let msg = rand_bytes 32 in
    check_bool "verifies" true (MinPk.Pop.verify pk msg (MinPk.Pop.sign sk msg))
  done ;
  check_bool
    "at most capacity entries"
    true
    (C.hash_cache_length () = C.hash_cache_capacity) ;
  (* Large messages are not kept. *)
  C.clear_hash_cache () ;
  let large = rand_bytes 5000 in
  check_bool
    "large message"
    true
    (MinPk.Pop.verify pk large (MinPk.Pop.sign sk large)) ;
  check_bool "large message not kept" true (C.hash_cache_length () = 0)

(* A hit moves its entry to the front: a message checked again and again is
   never evicted while new messages fill the cache; without hits, it is. (A
   miss would put it back at the front, hence the check before each use.) *)
let test_hash_cache_lru () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let hot = rand_bytes 78 in
  let s_hot = MinPk.Pop.sign sk hot in
  let still_cached ~touch =
    C.clear_hash_cache () ;
    check_bool "hot verifies" true (MinPk.Pop.verify pk hot s_hot) ;
    let always = ref true in
    for _ = 1 to 2 * C.hash_cache_capacity do
      let msg = rand_bytes 32 in
      check_bool
        "verifies"
        true
        (MinPk.Pop.verify pk msg (MinPk.Pop.sign sk msg)) ;
      always := !always && C.hash_cache_mem hot ;
      if touch then
        check_bool "hot verifies" true (MinPk.Pop.verify pk hot s_hot)
    done ;
    check_bool
      "at most capacity entries"
      true
      (C.hash_cache_length () <= C.hash_cache_capacity) ;
    !always
  in
  check_bool "kept while used" true (still_cached ~touch:true) ;
  check_bool "evicted when not used" false (still_cached ~touch:false)

let () =
  Random.self_init () ;
  Alcotest.run
    ~__FILE__
    "BLS48-581 signature"
    [
      ( "curve",
        [
          Alcotest.test_case "order" `Quick test_order;
          Alcotest.test_case "sizes" `Quick test_sizes;
          Alcotest.test_case "generators" `Quick test_generators;
          Alcotest.test_case
            "generators of the IETF draft"
            `Quick
            test_generators_match_draft;
          Alcotest.test_case "bilinearity" `Quick test_bilinearity;
        ] );
      ( "encodings",
        [
          Alcotest.test_case "roundtrip" `Quick test_encoding_roundtrip;
          Alcotest.test_case "flags" `Quick test_encoding_flags;
          Alcotest.test_case "rejections" `Quick test_encoding_rejections;
          Alcotest.test_case "not in subgroup" `Quick test_not_in_subgroup;
          Alcotest.test_case
            "structured points outside G1"
            `Quick
            test_structured_points_outside_g1;
          Alcotest.test_case
            "fast subgroup checks agree with r * P = 0"
            `Quick
            test_subgroup_checks_agree;
        ] );
      ( "secret keys",
        [
          Alcotest.test_case "encoding" `Quick test_sk_encoding;
          Alcotest.test_case "keygen" `Quick test_keygen;
          Alcotest.test_case "known answer" `Quick test_kat;
        ] );
      ( "schemes",
        [
          Alcotest.test_case "hash to G2" `Quick test_hash_to_g2;
          Alcotest.test_case "sign and verify" `Quick test_sign_verify;
          Alcotest.test_case "proof of possession" `Quick test_pop;
          Alcotest.test_case
            "aggregate Basic, Aug"
            `Quick
            test_aggregate_basic_aug;
          Alcotest.test_case "aggregate Pop" `Quick test_aggregate_pop;
          Alcotest.test_case "weighted aggregation" `Quick test_weighted;
          Alcotest.test_case "threshold" `Quick test_threshold;
          Alcotest.test_case
            "share_secret_key arguments"
            `Quick
            test_share_secret_key_arguments;
        ] );
      ( "hash cache",
        [
          Alcotest.test_case "hit" `Quick test_hash_cache_hit;
          Alcotest.test_case "keys are copies" `Quick test_hash_cache_key_copied;
          Alcotest.test_case "tags" `Quick test_hash_cache_dst;
          Alcotest.test_case "bounded" `Quick test_hash_cache_bounded;
          Alcotest.test_case
            "least recently used evicted"
            `Quick
            test_hash_cache_lru;
        ] );
    ]
