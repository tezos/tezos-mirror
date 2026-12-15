(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    BLS48-581 signature
    Invocation:   dune exec src/lib_bls48_581_signature/test/domains/test_domains.exe
    Subject:      The library used from several domains: the shared hash
                  cache, and the stubs which release the runtime lock.

    These tests spawn domains, after which a process can no longer fork. They
    are therefore not in the main Tezt executable, whose workers run tests
    that fork, but in this executable of their own, run by [runtest].
*)

open Bls48_581_signature
module P = Primitive
module C = Internal_for_tests

let rand_bytes n = Bytes.init n (fun _ -> Char.chr (Random.int 256))

let fresh_sk () = generate_sk (rand_bytes 32)

let check_bool msg expected actual = Alcotest.(check bool) msg expected actual

(* Domains sharing the cache: every check must give the right answer. *)
let test_hash_cache_domains () =
  let sk = fresh_sk () in
  let pk = MinPk.derive_pk sk in
  let shared = rand_bytes 78 in
  let s_shared = MinPk.Pop.sign sk shared in
  C.clear_hash_cache () ;
  let worker i () =
    let own = Bytes.make 32 (Char.chr i) in
    let s_own = MinPk.Pop.sign sk own in
    List.for_all
      Fun.id
      [
        MinPk.Pop.verify pk shared s_shared;
        MinPk.Pop.verify pk own s_own;
        not (MinPk.Pop.verify pk own s_shared);
        not (MinPk.Pop.verify pk shared s_own);
      ]
  in
  let domains = List.init 4 (fun i -> Domain.spawn (worker i)) in
  check_bool "every domain" true (List.for_all Domain.join domains) ;
  check_bool "bounded" true (C.hash_cache_length () <= C.hash_cache_capacity)

(* The long computations release the runtime lock: while one pairing check
   of 40 pairs runs (one C call, about 0.2 s), another domain which allocates
   keeps running. Were the lock held, it would stop at its next minor
   collection, which needs every domain, within about a thousand
   iterations. *)
let test_runtime_lock_released () =
  let pairs = List.init 40 (fun _ -> (P.g1_generator, P.g2_generator)) in
  let started = Atomic.make false in
  let stop = Atomic.make false in
  let in_call = Atomic.make false in
  let during_call = Atomic.make 0 in
  let worker () =
    Atomic.set started true ;
    while not (Atomic.get stop) do
      ignore (Sys.opaque_identity (List.init 100 Fun.id)) ;
      if Atomic.get in_call then Atomic.incr during_call
    done
  in
  let domain = Domain.spawn worker in
  while not (Atomic.get started) do
    Domain.cpu_relax ()
  done ;
  Atomic.set in_call true ;
  let (_ : bool) = P.pairing_check pairs in
  Atomic.set in_call false ;
  Atomic.set stop true ;
  Domain.join domain ;
  let n = Atomic.get during_call in
  if n < 20_000 then
    Alcotest.failf
      "another domain ran %d iterations during the pairing check: the runtime \
       lock was held"
      n

(* The stubs which write an output after releasing the runtime lock must
   write it where the value is when they take the lock back: a minor
   collection triggered meanwhile by another domain moves a young output.
   Each result is compared with the one computed without another domain. *)
let test_outputs_while_another_domain_allocates () =
  let dst = Bytes.of_string "TEST" in
  let sk = fresh_sk () in
  let msgs = List.init 20 (fun i -> Bytes.of_string (string_of_int i)) in
  let p = P.hash_to_g2 ~dst (rand_bytes 32)
  and q = P.hash_to_g2 ~dst (rand_bytes 32) in
  let run () =
    C.clear_hash_cache () ;
    ( List.map (P.hash_to_g2 ~dst) msgs,
      List.map
        (fun m ->
          try Some (MinPk.signature_to_bytes (MinPk.Basic.sign sk m))
          with Invalid_argument _ -> None)
        msgs,
      List.init 20 (fun _ -> P.g2_add p q) )
  in
  let expected = run () in
  let stop = Atomic.make false in
  let allocator () =
    while not (Atomic.get stop) do
      ignore (Sys.opaque_identity (List.init 100 Fun.id))
    done
  in
  let domain = Domain.spawn allocator in
  let hashes, signatures, sums = run () in
  Atomic.set stop true ;
  Domain.join domain ;
  let expected_hashes, expected_signatures, expected_sums = expected in
  check_bool "hash_to_g2" true (List.equal Bytes.equal hashes expected_hashes) ;
  check_bool
    "sign"
    true
    (List.equal (Option.equal Bytes.equal) signatures expected_signatures) ;
  check_bool
    "g2_add"
    true
    (List.equal (Option.equal Bytes.equal) sums expected_sums)

let () =
  Random.self_init () ;
  Alcotest.run
    ~__FILE__
    "BLS48-581 signature, domains"
    [
      ( "hash cache",
        [Alcotest.test_case "domains" `Quick test_hash_cache_domains] );
      ( "runtime lock",
        [
          Alcotest.test_case "released" `Quick test_runtime_lock_released;
          Alcotest.test_case
            "outputs while another domain allocates"
            `Quick
            test_outputs_while_another_domain_allocates;
        ] );
    ] ;
  Test.run ()
