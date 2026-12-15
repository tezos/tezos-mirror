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
                  -- --file test_api.ml
    Subject:      The cases of the BLS12-381 signature tests
                  (src/lib_bls12_381_signature/test), for the MinPk
                  instantiation, ported to BLS48-581 and run on random inputs:
                  secret, public key and signature (de)serialisation,
                  sign/verify, proofs of possession, aggregation and threshold
                  signatures.
*)

open Bls48_581_signature
module P = Primitive

(* BLS48-581 operations take tens of milliseconds: fewer repetitions than the
   BLS12-381 tests. *)
let repeat n f () =
  for _ = 1 to n do
    f ()
  done

let rand_bytes n = Bytes.init n (fun _ -> Char.chr (Random.int 256))

let random_msg () = rand_bytes (1 + Random.int 512)

let fresh_sk () = generate_sk (rand_bytes 32)

let fresh_keys () =
  let sk = fresh_sk () in
  (sk, MinPk.derive_pk sk)

let check msg b = Alcotest.(check bool) msg true b

let get = function Some x -> x | None -> Alcotest.fail "unexpected None"

let raises_invalid_argument f =
  match f () with exception Invalid_argument _ -> true | _ -> false

let random_scalar () =
  Z.erem (Z.of_bits (Bytes.to_string (rand_bytes 80))) P.order

let le_bytes ~size z =
  let bits = Z.to_bits z in
  Bytes.init size (fun i -> if i < String.length bits then bits.[i] else '\000')

(* Points of the curves outside the prime-order subgroups. *)
let rec point_not_in_g1 () =
  let b = rand_bytes P.g1_size_in_bytes in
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
(* Secret keys                                                              *)
(* ------------------------------------------------------------------------ *)

let test_sk_inverse () =
  let sk = fresh_sk () in
  let b = sk_to_bytes sk in
  check "opt" (Bytes.equal b (sk_to_bytes (get (sk_of_bytes_opt b)))) ;
  check "exn" (Bytes.equal b (sk_to_bytes (sk_of_bytes_exn b)))

let test_sk_valid_values () =
  let b = le_bytes ~size:sk_size_in_bytes (random_scalar ()) in
  check "opt" (Option.is_some (sk_of_bytes_opt b)) ;
  check "exn" (Bytes.equal b (sk_to_bytes (sk_of_bytes_exn b)))

let test_sk_too_long () =
  let b = rand_bytes (sk_size_in_bytes + 1 + Random.int 32) in
  check "opt" (Option.is_none (sk_of_bytes_opt b)) ;
  check "exn" (raises_invalid_argument (fun () -> sk_of_bytes_exn b))

let test_sk_above_order () =
  (* A value in [r, 2^520), on 65 bytes. *)
  let range = Z.sub (Z.shift_left Z.one 520) P.order in
  let z =
    Z.add P.order (Z.erem (Z.of_bits (Bytes.to_string (rand_bytes 80))) range)
  in
  let b = le_bytes ~size:sk_size_in_bytes z in
  check "opt" (Option.is_none (sk_of_bytes_opt b)) ;
  check "exn" (raises_invalid_argument (fun () -> sk_of_bytes_exn b))

let test_keygen_short_ikm () =
  let ikm = rand_bytes (Random.int 32) in
  check "raises" (raises_invalid_argument (fun () -> generate_sk ikm))

let test_ikm_sizes () =
  let ikm = rand_bytes (32 + Random.int 1000) in
  let sk = generate_sk ikm in
  let pk = MinPk.derive_pk sk in
  let msg = random_msg () in
  check "Basic" (MinPk.Basic.verify pk msg (MinPk.Basic.sign sk msg))

(* ------------------------------------------------------------------------ *)
(* Public keys and signatures (de)serialisation                             *)
(* ------------------------------------------------------------------------ *)

(* The same cases for public keys and signatures. *)
module type POINT = sig
  type t

  val name : string

  val size : int

  val random : unit -> Bytes.t

  val not_in_subgroup : unit -> Bytes.t

  val zero : Bytes.t

  val of_bytes_opt : Bytes.t -> t option

  val of_bytes_exn : Bytes.t -> t

  val unsafe_of_bytes : Bytes.t -> t

  val to_bytes : t -> Bytes.t
end

module Serialisation (X : POINT) = struct
  let test_accepts_valid () =
    let b = X.random () in
    check "opt" (Option.is_some (X.of_bytes_opt b)) ;
    check "exn" (not (raises_invalid_argument (fun () -> X.of_bytes_exn b)))

  let test_inverse () =
    let b = X.random () in
    check "opt" (Bytes.equal b (X.to_bytes (get (X.of_bytes_opt b)))) ;
    check "exn" (Bytes.equal b (X.to_bytes (X.of_bytes_exn b))) ;
    check "unsafe" (Bytes.equal b (X.to_bytes (X.unsafe_of_bytes b)))

  let test_copies_input () =
    let b = X.random () in
    let original = Bytes.copy b in
    let values =
      [get (X.of_bytes_opt b); X.of_bytes_exn b; X.unsafe_of_bytes b]
    in
    Bytes.fill b 0 (Bytes.length b) '\000' ;
    List.iter
      (fun v -> check "unchanged" (Bytes.equal original (X.to_bytes v)))
      values

  let test_checks_input () =
    (* Random bytes are almost never a valid compressed point. *)
    let b = rand_bytes X.size in
    if not (P.g1_check b || P.g2_check b) then (
      check "opt" (Option.is_none (X.of_bytes_opt b)) ;
      check "exn" (raises_invalid_argument (fun () -> X.of_bytes_exn b)))

  let test_wrong_length () =
    let b = Bytes.cat (X.random ()) (rand_bytes (1 + Random.int 10)) in
    check "longer" (Option.is_none (X.of_bytes_opt b)) ;
    let b = Bytes.sub (X.random ()) 0 (Random.int X.size) in
    check "shorter" (Option.is_none (X.of_bytes_opt b))

  let test_not_in_subgroup () =
    let b = X.not_in_subgroup () in
    check "opt" (Option.is_none (X.of_bytes_opt b)) ;
    check "exn" (raises_invalid_argument (fun () -> X.of_bytes_exn b))

  let test_zero () =
    (* As with blst: the identity is a valid encoding of a group element. It
       is refused as a public key only when verifying. *)
    check "opt" (Option.is_some (X.of_bytes_opt X.zero)) ;
    check "exn" (Bytes.equal X.zero (X.to_bytes (X.of_bytes_exn X.zero)))

  let test_unsafe_no_check () =
    List.iter
      (fun b ->
        check "kept as is" (Bytes.equal b (X.to_bytes (X.unsafe_of_bytes b))))
      [rand_bytes X.size; rand_bytes (Random.int 1000); X.not_in_subgroup ()]

  let tests =
    let case name n f =
      Alcotest.test_case (X.name ^ ": " ^ name) `Quick (repeat n f)
    in
    [
      case "of_bytes accepts points of the subgroup" 5 test_accepts_valid;
      case "of_bytes and to_bytes are inverse functions" 5 test_inverse;
      case "of_bytes copies the input" 3 test_copies_input;
      case "of_bytes checks the input" 10 test_checks_input;
      case "of_bytes rejects wrong lengths" 5 test_wrong_length;
      case "of_bytes rejects points outside the subgroup" 3 test_not_in_subgroup;
      case "of_bytes accepts the identity, as blst does" 1 test_zero;
      case "unsafe_of_bytes does no check" 3 test_unsafe_no_check;
    ]
end

module Pk_serialisation = Serialisation (struct
  type t = MinPk.pk

  let name = "pk"

  let size = MinPk.pk_size_in_bytes

  let random () = MinPk.pk_to_bytes (MinPk.derive_pk (fresh_sk ()))

  let not_in_subgroup = point_not_in_g1

  let zero = P.g1_zero

  let of_bytes_opt = MinPk.pk_of_bytes_opt

  let of_bytes_exn = MinPk.pk_of_bytes_exn

  let unsafe_of_bytes = MinPk.unsafe_pk_of_bytes

  let to_bytes = MinPk.pk_to_bytes
end)

module Signature_serialisation = Serialisation (struct
  type t = MinPk.signature

  let name = "signature"

  let size = MinPk.signature_size_in_bytes

  let random () =
    MinPk.signature_to_bytes (MinPk.Basic.sign (fresh_sk ()) (random_msg ()))

  let not_in_subgroup = point_not_in_g2

  let zero = P.g2_zero

  let of_bytes_opt = MinPk.signature_of_bytes_opt

  let of_bytes_exn = MinPk.signature_of_bytes_exn

  let unsafe_of_bytes = MinPk.unsafe_signature_of_bytes

  let to_bytes = MinPk.signature_to_bytes
end)

(* ------------------------------------------------------------------------ *)
(* Sign and verify                                                          *)
(* ------------------------------------------------------------------------ *)

let schemes =
  [
    ("Basic", MinPk.Basic.sign, MinPk.Basic.verify);
    ("Aug", MinPk.Aug.sign, MinPk.Aug.verify);
    ("Pop", MinPk.Pop.sign, MinPk.Pop.verify);
  ]

let test_sign_verify () =
  List.iter
    (fun (name, sign, verify) ->
      let sk, pk = fresh_keys () in
      let _, pk' = fresh_keys () in
      let msg = random_msg () and msg' = random_msg () in
      let s = sign sk msg in
      check (name ^ ": same message, correct key") (verify pk msg s) ;
      check (name ^ ": different message") (not (verify pk msg' s)) ;
      check (name ^ ": different key") (not (verify pk' msg s)) ;
      check (name ^ ": different message and key") (not (verify pk' msg' s)))
    schemes

let test_schemes_separated () =
  let sk, pk = fresh_keys () in
  let msg = random_msg () in
  List.iter
    (fun (signer, sign, _) ->
      List.iter
        (fun (verifier, _, verify) ->
          if signer <> verifier then
            check
              (Printf.sprintf
                 "%s verify rejects a %s signature"
                 verifier
                 signer)
              (not (verify pk msg (sign sk msg))))
        schemes)
    schemes

let test_zero_pk_and_signature () =
  let zero_pk = MinPk.unsafe_pk_of_bytes P.g1_zero in
  let zero_sig = MinPk.unsafe_signature_of_bytes P.g2_zero in
  let msg = random_msg () in
  List.iter
    (fun (name, _, verify) ->
      check
        (name ^ ": zero pk and signature")
        (not (verify zero_pk msg zero_sig)))
    schemes

let test_pk_not_in_subgroup () =
  let sk, _ = fresh_keys () in
  let msg = random_msg () in
  let pk = MinPk.unsafe_pk_of_bytes (point_not_in_g1 ()) in
  List.iter
    (fun (name, sign, verify) ->
      check (name ^ ": rejected") (not (verify pk msg (sign sk msg))))
    schemes

let test_garbage_signature () =
  let _, pk = fresh_keys () in
  let msg = random_msg () in
  List.iter
    (fun b ->
      check
        "rejected"
        (not (MinPk.Basic.verify pk msg (MinPk.unsafe_signature_of_bytes b))))
    [rand_bytes 584; rand_bytes (Random.int 584); point_not_in_g2 ()]

(* ------------------------------------------------------------------------ *)
(* Proofs of possession                                                     *)
(* ------------------------------------------------------------------------ *)

let test_pop_correct () =
  let sk, pk = fresh_keys () in
  check "prove and verify" (MinPk.Pop.pop_verify pk (MinPk.Pop.pop_prove sk))

let test_pop_different_pk () =
  let sk, _ = fresh_keys () in
  let _, pk' = fresh_keys () in
  check "rejected" (not (MinPk.Pop.pop_verify pk' (MinPk.Pop.pop_prove sk)))

let test_pop_override () =
  let sk, pk = fresh_keys () in
  let _, msg = fresh_keys () in
  let _, other = fresh_keys () in
  let msg = MinPk.pk_to_bytes msg and other = MinPk.pk_to_bytes other in
  let proof = MinPk.Pop.pop_prove ~msg sk in
  check "override pk" (MinPk.Pop.pop_verify pk ~msg proof) ;
  check "incorrect override pk" (not (MinPk.Pop.pop_verify pk ~msg:other proof))

let test_pop_random_proof () =
  let _, pk = fresh_keys () in
  check "random proof" (not (MinPk.Pop.pop_verify pk (rand_bytes 584))) ;
  check
    "wrong length"
    (not (MinPk.Pop.pop_verify pk (rand_bytes (Random.int 584))))

let test_pop_is_not_a_signature_of_pk () =
  let sk, pk = fresh_keys () in
  let s = MinPk.Pop.sign sk (MinPk.pk_to_bytes pk) in
  check "rejected" (not (MinPk.Pop.pop_verify pk (MinPk.signature_to_bytes s)))

(* ------------------------------------------------------------------------ *)
(* Aggregation                                                              *)
(* ------------------------------------------------------------------------ *)

let signers () = List.init (2 + Random.int 4) (fun _ -> fresh_keys ())

let aggregate sigs = get (MinPk.aggregate_signature_opt sigs)

let replace_one l f =
  let i = Random.int (List.length l) in
  List.mapi (fun j x -> if i = j then f x else x) l

let test_aggregate (name, sign, aggregate_verify) () =
  let keys = signers () in
  let msgs = List.map (fun _ -> random_msg ()) keys in
  let s = aggregate (List.map2 (fun (sk, _) m -> sign sk m) keys msgs) in
  let pks_msgs = List.map2 (fun (_, pk) m -> (pk, m)) keys msgs in
  check (name ^ ": correct") (aggregate_verify pks_msgs s) ;
  check
    (name ^ ": some incorrect message")
    (not
       (aggregate_verify
          (replace_one pks_msgs (fun (pk, _) -> (pk, random_msg ())))
          s)) ;
  check
    (name ^ ": some incorrect pk")
    (not
       (aggregate_verify
          (replace_one pks_msgs (fun (_, m) -> (snd (fresh_keys ()), m)))
          s))

let test_basic_same_message () =
  let keys = signers () in
  let msg = random_msg () in
  let s = aggregate (List.map (fun (sk, _) -> MinPk.Basic.sign sk msg) keys) in
  check
    "raises"
    (raises_invalid_argument (fun () ->
         MinPk.Basic.aggregate_verify
           (List.map (fun (_, pk) -> (pk, msg)) keys)
           s))

let test_aug_same_message () =
  let keys = signers () in
  let msg = random_msg () in
  let s = aggregate (List.map (fun (sk, _) -> MinPk.Aug.sign sk msg) keys) in
  check
    "allowed"
    (MinPk.Aug.aggregate_verify (List.map (fun (_, pk) -> (pk, msg)) keys) s)

let test_pop_aggregate () =
  let keys = signers () in
  let msg = random_msg () in
  let s = aggregate (List.map (fun (sk, _) -> MinPk.Pop.sign sk msg) keys) in
  let with_pops =
    List.map (fun (sk, pk) -> (pk, MinPk.Pop.pop_prove sk)) keys
  in
  let verify = MinPk.Pop.aggregate_verify in
  check "correct pks, pops and msg" (verify with_pops msg s) ;
  check
    "incorrect signature"
    (not (verify with_pops msg (MinPk.Pop.sign (fresh_sk ()) msg))) ;
  check "incorrect msg" (not (verify with_pops (random_msg ()) s)) ;
  check
    "some incorrect pk, correct pops"
    (not
       (verify
          (replace_one with_pops (fun (_, pop) -> (snd (fresh_keys ()), pop)))
          msg
          s)) ;
  check
    "some incorrect pk and pop"
    (not
       (verify
          (replace_one with_pops (fun _ ->
               let sk, pk = fresh_keys () in
               (pk, MinPk.Pop.pop_prove sk)))
          msg
          s)) ;
  check
    "correct pks, some incorrect pop"
    (not
       (verify
          (replace_one with_pops (fun (pk, _) ->
               (pk, MinPk.Pop.pop_prove (fresh_sk ()))))
          msg
          s))

let test_aggregate_rejects () =
  let s = MinPk.Basic.sign (fresh_sk ()) (random_msg ()) in
  let bad =
    [
      MinPk.unsafe_signature_of_bytes (point_not_in_g2 ());
      MinPk.unsafe_signature_of_bytes (rand_bytes 584);
    ]
  in
  List.iter
    (fun b ->
      check "signatures" (Option.is_none (MinPk.aggregate_signature_opt [s; b])))
    bad ;
  let pk = MinPk.derive_pk (fresh_sk ()) in
  check
    "public keys"
    (Option.is_none
       (MinPk.aggregate_public_key_opt
          [pk; MinPk.unsafe_pk_of_bytes (point_not_in_g1 ())])) ;
  (* As with blst, the identity is accepted and is neutral. *)
  check
    "identity signature is neutral"
    (Option.equal
       Bytes.equal
       (Some (MinPk.signature_to_bytes s))
       (Option.map
          MinPk.signature_to_bytes
          (MinPk.aggregate_signature_opt
             [s; MinPk.unsafe_signature_of_bytes P.g2_zero]))) ;
  check
    "identity public key is neutral"
    (Option.equal
       Bytes.equal
       (Some (MinPk.pk_to_bytes pk))
       (Option.map
          MinPk.pk_to_bytes
          (MinPk.aggregate_public_key_opt
             [pk; MinPk.unsafe_pk_of_bytes P.g1_zero])))

(* ------------------------------------------------------------------------ *)
(* Threshold signatures                                                     *)
(* ------------------------------------------------------------------------ *)

(* [m]-of-[n] sharing of a fresh key. *)
let shared_key ~m ~n =
  let master_sk = fresh_sk () in
  let secret = master_sk :: List.init (m - 1) (fun _ -> fresh_sk ()) in
  (master_sk, MinPk.derive_pk master_sk, share_secret_key secret ~n)

let first_of = function
  | x :: _ -> x
  | [] -> Alcotest.fail "no partial signature"

let sign_shares shares msg =
  List.map (fun (id, sk) -> (id, MinPk.Pop.sign sk msg)) shares

(* A random [k]-subset of [shares]. *)
let pick k shares =
  let shuffled =
    List.map
      snd
      (List.sort compare (List.map (fun x -> (Random.bits (), x)) shares))
  in
  List.filteri (fun i _ -> i < k) shuffled

let random_threshold () =
  let n = 3 + Random.int 3 in
  let m = 2 + Random.int (n - 1) in
  (n, m)

let test_threshold_correct () =
  let n, m = random_threshold () in
  let k = m + Random.int (n - m + 1) in
  let master_sk, pk, shares = shared_key ~m ~n in
  let msg = random_msg () in
  let s =
    get (MinPk.threshold_signature_opt (sign_shares (pick k shares) msg))
  in
  check "verifies" (MinPk.Pop.verify pk msg s) ;
  check
    "equals the master signature"
    (Bytes.equal
       (MinPk.signature_to_bytes s)
       (MinPk.signature_to_bytes (MinPk.Pop.sign master_sk msg)))

let test_threshold_too_few () =
  let n, m = random_threshold () in
  if m > 2 then
    let k = 2 + Random.int (m - 2) in
    let _, pk, shares = shared_key ~m ~n in
    let msg = random_msg () in
    let s =
      get (MinPk.threshold_signature_opt (sign_shares (pick k shares) msg))
    in
    check "does not verify" (not (MinPk.Pop.verify pk msg s))

let test_threshold_malformed () =
  let n, m = random_threshold () in
  let _, _, shares = shared_key ~m ~n in
  let msg = random_msg () in
  let signed = sign_shares (pick m shares) msg in
  let ((first_id, _) as first) = first_of signed in
  check
    "repeated (id, signature)"
    (Option.is_none (MinPk.threshold_signature_opt (first :: signed))) ;
  check
    "identifier 0"
    (Option.is_none
       (MinPk.threshold_signature_opt
          (replace_one signed (fun (_, s) -> (0, s))))) ;
  check
    "repeated identifier"
    (Option.is_none
       (MinPk.threshold_signature_opt
          (List.mapi
             (fun i (id, s) -> if i = 1 then (first_id, s) else (id, s))
             signed)))

let test_threshold_wrong_shares () =
  let n, m = random_threshold () in
  let _, pk, shares = shared_key ~m ~n in
  let msg = random_msg () in
  let signed = sign_shares (pick m shares) msg in
  let used = List.map fst signed in
  let unused = List.filter (fun (id, _) -> not (List.mem id used)) shares in
  let fails name signed =
    match MinPk.threshold_signature_opt signed with
    | None -> ()
    | Some s -> check name (not (MinPk.Pop.verify pk msg s))
  in
  (match unused with
  | (id, _) :: _ ->
      fails
        "incorrect identifier in [1; n]"
        (replace_one signed (fun (_, s) -> (id, s)))
  | [] -> ()) ;
  fails
    "incorrect identifier not in [1; n]"
    (replace_one signed (fun (_, s) -> (n + 10, s))) ;
  fails
    "repeated partial signature"
    (List.mapi
       (fun i (id, s) -> if i = 1 then (id, snd (first_of signed)) else (id, s))
       signed) ;
  fails
    "incorrect partial signature"
    (replace_one signed (fun (id, _) ->
         (id, MinPk.Pop.sign (List.assoc id shares) (random_msg ()))))

let () =
  Random.self_init () ;
  let case name n f = Alcotest.test_case name `Quick (repeat n f) in
  Alcotest.run
    ~__FILE__
    "BLS48-581 signature API"
    [
      ( "secret keys",
        [
          case "of_bytes and to_bytes are inverse functions" 5 test_sk_inverse;
          case "of_bytes accepts valid values" 10 test_sk_valid_values;
          case "of_bytes rejects more than 65 bytes" 10 test_sk_too_long;
          case "of_bytes rejects values >= r on 65 bytes" 10 test_sk_above_order;
          case "generate_sk rejects ikm under 32 bytes" 10 test_keygen_short_ikm;
          case "sign and verify with ikm of any size" 3 test_ikm_sizes;
        ] );
      ("public keys", Pk_serialisation.tests);
      ("signatures", Signature_serialisation.tests);
      ( "sign and verify",
        [
          case "messages and keys" 3 test_sign_verify;
          case "schemes are separated" 2 test_schemes_separated;
          case "zero pk and signature" 1 test_zero_pk_and_signature;
          case "pk not in the subgroup" 2 test_pk_not_in_subgroup;
          case "garbage signatures" 2 test_garbage_signature;
        ] );
      ( "proof of possession",
        [
          case "correct keys" 3 test_pop_correct;
          case "different pk" 3 test_pop_different_pk;
          case "override pk" 3 test_pop_override;
          case "random proof and wrong length" 3 test_pop_random_proof;
          case
            "a signature of pk is not a proof"
            2
            test_pop_is_not_a_signature_of_pk;
        ] );
      ( "aggregation",
        [
          case
            "Basic"
            2
            (test_aggregate
               ("Basic", MinPk.Basic.sign, MinPk.Basic.aggregate_verify));
          case
            "Aug"
            2
            (test_aggregate ("Aug", MinPk.Aug.sign, MinPk.Aug.aggregate_verify));
          case "Basic rejects repeated messages" 2 test_basic_same_message;
          case "Aug allows repeated messages" 2 test_aug_same_message;
          case "Pop fast aggregate verify" 2 test_pop_aggregate;
          case "invalid inputs and the identity" 2 test_aggregate_rejects;
        ] );
      ( "threshold",
        [
          case "enough shares" 3 test_threshold_correct;
          case "too few shares" 3 test_threshold_too_few;
          case "malformed share lists" 3 test_threshold_malformed;
          case "wrong shares" 3 test_threshold_wrong_shares;
        ] );
    ]
