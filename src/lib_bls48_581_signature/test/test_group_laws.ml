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
                  -- --file test_group_laws.ml
    Subject:      Group laws of G1 and G2 and bilinearity of the pairing, on
                  random elements, through [Primitive].
*)

open Bls48_581_signature
module P = Primitive

let repeat n f () =
  for _ = 1 to n do
    f ()
  done

let get = function Some x -> x | None -> Alcotest.fail "unexpected None"

let hex b = Hex.(show (of_bytes b))

let check_bytes msg expected actual =
  Alcotest.(check string) msg (hex expected) (hex actual)

let random_scalar () =
  Z.erem
    (Z.of_bits (String.init 80 (fun _ -> Char.chr (Random.int 256))))
    P.order

(* One module per group, to run the same laws on both. *)
module type GROUP = sig
  val name : string

  val generator : Bytes.t

  val zero : Bytes.t

  val add : Bytes.t -> Bytes.t -> Bytes.t option

  val mul : Bytes.t -> Z.t -> Bytes.t option

  val check : ?subgroup_check:bool -> Bytes.t -> bool
end

module G1 : GROUP = struct
  let name = "G1"

  let generator = P.g1_generator

  let zero = P.g1_zero

  let add = P.g1_add

  let mul = P.g1_mul

  let check = P.g1_check
end

module G2 : GROUP = struct
  let name = "G2"

  let generator = P.g2_generator

  let zero = P.g2_zero

  let add = P.g2_add

  let mul = P.g2_mul

  let check = P.g2_check
end

module Laws (G : GROUP) = struct
  let random () = get (G.mul G.generator (random_scalar ()))

  let ( + ) a b = get (G.add a b)

  let ( * ) z a = get (G.mul a z)

  let neg a = Z.pred P.order * a

  let test_random_in_group () =
    let a = random () in
    Alcotest.(check bool) "in the group" true (G.check a)

  let test_commutativity () =
    let a = random () and b = random () in
    check_bytes "a + b = b + a" (a + b) (b + a)

  let test_associativity () =
    let a = random () and b = random () and c = random () in
    check_bytes "(a + b) + c = a + (b + c)" (a + b + c) (a + (b + c))

  let test_identity () =
    let a = random () in
    check_bytes "a + 0 = a" a (a + G.zero) ;
    check_bytes "0 + a = a" a (G.zero + a) ;
    check_bytes "0 + 0 = 0" G.zero (G.zero + G.zero)

  let test_inverse () =
    let a = random () in
    check_bytes "a + (-a) = 0" G.zero (a + neg a) ;
    check_bytes "-(-a) = a" a (neg (neg a)) ;
    (* The opposite only flips the sign flag of the encoding. *)
    let flipped = Bytes.copy a in
    Bytes.set flipped 0 (Char.chr (Char.code (Bytes.get flipped 0) lxor 0x20)) ;
    check_bytes "-a is a with the sign flag flipped" flipped (neg a)

  let test_doubling () =
    let a = random () in
    check_bytes "a + a = 2a" (Z.of_int 2 * a) (a + a)

  let test_scalar_laws () =
    let a = random () and b = random () in
    let x = random_scalar () and y = random_scalar () in
    check_bytes "(x + y) a = x a + y a" (Z.add x y * a) ((x * a) + (y * a)) ;
    check_bytes "x (a + b) = x a + x b" (x * (a + b)) ((x * a) + (x * b)) ;
    check_bytes "(x y) a = x (y a)" (Z.mul x y * a) (x * (y * a)) ;
    check_bytes "0 a = 0" G.zero (Z.zero * a) ;
    check_bytes "1 a = a" a (Z.one * a) ;
    check_bytes "r a = 0" G.zero (P.order * a) ;
    check_bytes "(r + x) a = x a" (x * a) (Z.add P.order x * a) ;
    check_bytes "(-x) a = -(x a)" (Z.neg x * a) (neg (x * a)) ;
    check_bytes "x 0 = 0" G.zero (x * G.zero)

  let test_invalid_inputs () =
    let a = random () in
    let garbage = Bytes.make (Bytes.length a) '\xff' in
    Alcotest.(check bool)
      "add rejects an invalid point"
      true
      (Option.is_none (G.add a garbage)) ;
    Alcotest.(check bool)
      "mul rejects an invalid point"
      true
      (Option.is_none (G.mul garbage Z.one))

  let tests =
    let case name f =
      Alcotest.test_case (G.name ^ ": " ^ name) `Quick (repeat 5 f)
    in
    [
      case "random elements are in the group" test_random_in_group;
      case "commutativity" test_commutativity;
      case "associativity" test_associativity;
      case "identity" test_identity;
      case "inverse" test_inverse;
      case "doubling" test_doubling;
      case "scalar multiplication" test_scalar_laws;
      case "invalid inputs" test_invalid_inputs;
    ]
end

module L1 = Laws (G1)
module L2 = Laws (G2)

(* e(a P, b Q) = e(P, Q)^(ab), checked as products equal to 1. *)
let test_bilinearity () =
  let p1 = L1.random () and p2 = L1.random () in
  let q1 = L2.random () and q2 = L2.random () in
  let x = random_scalar () in
  Alcotest.(check bool)
    "e(P1 + P2, Q) = e(P1, Q) e(P2, Q)"
    true
    (P.pairing_check [(p1, q1); (p2, q1); (L1.(neg (p1 + p2)), q1)]) ;
  Alcotest.(check bool)
    "e(P, Q1 + Q2) = e(P, Q1) e(P, Q2)"
    true
    (P.pairing_check [(p1, q1); (p1, q2); (p1, L2.neg L2.(q1 + q2))]) ;
  Alcotest.(check bool)
    "e(x P, Q) = e(P, x Q)"
    true
    (P.pairing_check [(L1.(x * p1), q1); (p1, L2.neg L2.(x * q1))]) ;
  Alcotest.(check bool)
    "e(P, Q) <> 1 for P, Q <> 0"
    false
    (P.pairing_check [(p1, q1)]) ;
  Alcotest.(check bool)
    "e(P1, Q1) <> e(P2, Q1) for P1 <> P2"
    false
    (P.pairing_check [(p1, q1); (L1.neg p2, q1)])

let () =
  Random.self_init () ;
  Alcotest.run
    ~__FILE__
    "BLS48-581 group laws"
    [
      ("G1", L1.tests);
      ("G2", L2.tests);
      ( "pairing",
        [Alcotest.test_case "bilinearity" `Quick (repeat 3 test_bilinearity)] );
    ]
