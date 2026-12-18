(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Octez_slh_dsa.Slh_dsa

(* FIPS 205, Table 2: name, n, signature size. *)
let expected =
  [
    (Sha2_128s, "SLH-DSA-SHA2-128s", 16, 7856);
    (Shake_128s, "SLH-DSA-SHAKE-128s", 16, 7856);
    (Sha2_128f, "SLH-DSA-SHA2-128f", 16, 17088);
    (Shake_128f, "SLH-DSA-SHAKE-128f", 16, 17088);
    (Sha2_192s, "SLH-DSA-SHA2-192s", 24, 16224);
    (Shake_192s, "SLH-DSA-SHAKE-192s", 24, 16224);
    (Sha2_192f, "SLH-DSA-SHA2-192f", 24, 35664);
    (Shake_192f, "SLH-DSA-SHAKE-192f", 24, 35664);
    (Sha2_256s, "SLH-DSA-SHA2-256s", 32, 29792);
    (Shake_256s, "SLH-DSA-SHAKE-256s", 32, 29792);
    (Sha2_256f, "SLH-DSA-SHA2-256f", 32, 49856);
    (Shake_256f, "SLH-DSA-SHAKE-256f", 32, 49856);
  ]

(* The fast parameter sets of each hash family, cheap enough to sign with. *)
let fast = [Sha2_128f; Shake_128f]

let random_bytes size = Bytes.init size (fun _ -> Char.chr (Random.int 256))

let keygen p =
  let n = seed_size p in
  keygen_internal
    p
    ~sk_seed:(random_bytes n)
    ~sk_prf:(random_bytes n)
    ~pk_seed:(random_bytes n)

let randomness p = random_bytes (seed_size p)

let test_sizes () =
  Alcotest.(check int) "number of sets" 12 (List.length all) ;
  Stdlib.List.iter2
    (fun p (p', name', n, sig_size) ->
      Alcotest.(check bool) "order of FIPS 205, Table 2" true Stdlib.(p = p') ;
      Alcotest.(check string) "name" name' (name p) ;
      Alcotest.(check int) (name' ^ ": n") n (seed_size p) ;
      Alcotest.(check int) (name' ^ ": public key") (2 * n) (public_key_size p) ;
      Alcotest.(check int) (name' ^ ": secret key") (4 * n) (secret_key_size p) ;
      Alcotest.(check int) (name' ^ ": signature") sig_size (signature_size p))
    all
    expected

let test_keygen () =
  List.iter
    (fun p ->
      let n = seed_size p in
      let sk_seed = random_bytes n
      and sk_prf = random_bytes n
      and pk_seed = random_bytes n in
      let secret_key, pk = keygen_internal p ~sk_seed ~sk_prf ~pk_seed in
      let sk = secret_key_to_bytes secret_key in
      Alcotest.(check int)
        "secret key size"
        (secret_key_size p)
        (Bytes.length sk) ;
      Alcotest.(check int)
        "public key size"
        (public_key_size p)
        (Bytes.length pk) ;
      (* FIPS 205: SK = SK.seed || SK.prf || PK.seed || PK.root and
         PK = PK.seed || PK.root. *)
      Alcotest.(check bytes) "SK.seed" sk_seed (Bytes.sub sk 0 n) ;
      Alcotest.(check bytes) "SK.prf" sk_prf (Bytes.sub sk n n) ;
      Alcotest.(check bytes) "PK in SK" pk (Bytes.sub sk (2 * n) (2 * n)) ;
      Alcotest.(check bytes) "PK.seed" pk_seed (Bytes.sub pk 0 n) ;
      Alcotest.(check bytes) "PK of SK" pk (secret_key_to_public_key secret_key) ;
      Alcotest.(check string)
        "parameter set of SK"
        (name p)
        (name (secret_key_parameter_set secret_key)) ;
      Alcotest.(check (option bytes))
        "SK round trip"
        (Some sk)
        (Option.map secret_key_to_bytes (secret_key_of_bytes_opt p sk)) ;
      let secret_key', pk' = keygen_internal p ~sk_seed ~sk_prf ~pk_seed in
      Alcotest.(check bytes)
        "deterministic secret key"
        sk
        (secret_key_to_bytes secret_key') ;
      Alcotest.(check bytes) "deterministic public key" pk pk')
    fast ;
  (* Run the finalisers of the secret keys. *)
  Gc.full_major ()

let test_sign_verify () =
  List.iter
    (fun p ->
      let sk, pk = keygen p in
      let msg = random_bytes 32 in
      let signature = sign ~randomness:(randomness p) ~secret_key:sk msg in
      Alcotest.(check int)
        "signature size"
        (signature_size p)
        (Bytes.length signature) ;
      Alcotest.(check bool)
        "valid signature"
        true
        (verify p ~public_key:pk ~msg signature) ;
      let signature' = sign ~randomness:(randomness p) ~secret_key:sk msg in
      Alcotest.(check bool)
        "hedged signature"
        false
        (Bytes.equal signature signature') ;
      Alcotest.(check bool)
        "valid second signature"
        true
        (verify p ~public_key:pk ~msg signature') ;
      let tampered = Bytes.copy signature in
      Bytes.set
        tampered
        100
        (Char.chr (Char.code (Bytes.get tampered 100) lxor 1)) ;
      Alcotest.(check bool)
        "tampered signature"
        false
        (verify p ~public_key:pk ~msg tampered) ;
      let msg' = Bytes.copy msg in
      Bytes.set msg' 0 (Char.chr (Char.code (Bytes.get msg' 0) lxor 1)) ;
      Alcotest.(check bool)
        "other message"
        false
        (verify p ~public_key:pk ~msg:msg' signature) ;
      let _, pk' = keygen p in
      Alcotest.(check bool)
        "other key"
        false
        (verify p ~public_key:pk' ~msg signature))
    fast ;
  (* Same key and signature lengths, other hash family. *)
  let sk, pk = keygen Sha2_128f in
  let signature =
    sign ~randomness:(randomness Sha2_128f) ~secret_key:sk Bytes.empty
  in
  Alcotest.(check bool)
    "other parameter set"
    false
    (verify Shake_128f ~public_key:pk ~msg:Bytes.empty signature)

(* Another thread runs while [sign] signs: it releases the runtime lock. *)
let test_sign_releases_runtime_lock () =
  let p = Sha2_128s in
  let sk, pk = keygen p in
  let msg = random_bytes 32 and randomness = randomness p in
  let stop = Atomic.make false and ticks = Atomic.make [] in
  let ticker =
    Thread.create
      (fun () ->
        while not (Atomic.get stop) do
          Atomic.set ticks (Unix.gettimeofday () :: Atomic.get ticks) ;
          Thread.delay 0.001
        done)
      ()
  in
  let before = Unix.gettimeofday () in
  let signature = sign ~randomness ~secret_key:sk msg in
  let after = Unix.gettimeofday () in
  Atomic.set stop true ;
  Thread.join ticker ;
  Alcotest.(check bool)
    "ticks while signing"
    true
    (List.exists (fun t -> before < t && t < after) (Atomic.get ticks)) ;
  Alcotest.(check bool)
    "valid signature"
    true
    (verify p ~public_key:pk ~msg signature)

let test_invalid_inputs () =
  let p = Sha2_128f in
  let n = seed_size p in
  let sk, pk = keygen p in
  let signature = sign ~randomness:(randomness p) ~secret_key:sk Bytes.empty in
  let invalid name f =
    match f () with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.failf "%s: expected Invalid_argument" name
  in
  invalid "short seed" (fun () ->
      keygen_internal
        p
        ~sk_seed:(random_bytes (n - 1))
        ~sk_prf:(random_bytes n)
        ~pk_seed:(random_bytes n)) ;
  invalid "long seed" (fun () ->
      keygen_internal
        p
        ~sk_seed:(random_bytes n)
        ~sk_prf:(random_bytes n)
        ~pk_seed:(random_bytes (n + 1))) ;
  List.iter
    (fun size ->
      invalid (Printf.sprintf "randomness of %d bytes" size) (fun () ->
          sign ~randomness:(random_bytes size) ~secret_key:sk Bytes.empty))
    [0; n - 1; n + 1; 2 * n] ;
  let sk_bytes = secret_key_to_bytes sk in
  List.iter
    (fun (name, bytes) ->
      Alcotest.(check bool)
        name
        true
        (Option.is_none (secret_key_of_bytes_opt p bytes)))
    [
      ("short secret key", Bytes.sub sk_bytes 0 ((4 * n) - 1));
      ("long secret key", Bytes.cat sk_bytes (Bytes.make 1 '\000'));
      ("empty secret key", Bytes.empty);
    ] ;
  Alcotest.(check bool)
    "short public key"
    false
    (verify
       p
       ~public_key:(Bytes.sub pk 0 ((2 * n) - 1))
       ~msg:Bytes.empty
       signature) ;
  Alcotest.(check bool)
    "short signature"
    false
    (verify
       p
       ~public_key:pk
       ~msg:Bytes.empty
       (Bytes.sub signature 0 (Bytes.length signature - 1))) ;
  Alcotest.(check bool)
    "long signature"
    false
    (verify
       p
       ~public_key:pk
       ~msg:Bytes.empty
       (Bytes.cat signature (Bytes.make 1 '\000')))

let of_hex h =
  Bytes.init
    (String.length h / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let test_acvp_keygen () =
  List.iter
    (fun (p, sk_seed, sk_prf, pk_seed, pk) ->
      let sk_seed = of_hex sk_seed
      and sk_prf = of_hex sk_prf
      and pk_seed = of_hex pk_seed
      and pk = of_hex pk in
      let sk', pk' = keygen_internal p ~sk_seed ~sk_prf ~pk_seed in
      Alcotest.(check bytes) (name p ^ ": public key") pk pk' ;
      Alcotest.(check bytes)
        (name p ^ ": secret key")
        (Bytes.concat Bytes.empty [sk_seed; sk_prf; pk])
        (secret_key_to_bytes sk'))
    Acvp_vectors.keygen

let test_acvp_siggen () =
  List.iter
    (fun (p, sk, randomness, msg, digest) ->
      let n = seed_size p in
      let sk = of_hex sk in
      let secret_key =
        match secret_key_of_bytes_opt p sk with
        | Some secret_key -> secret_key
        | None -> Alcotest.failf "%s: invalid secret key" (name p)
      in
      let signature =
        sign ~randomness:(of_hex randomness) ~secret_key (of_hex msg)
      in
      Alcotest.(check bytes)
        (name p ^ ": signature")
        (of_hex digest)
        (Tezos_hacl.Hacl.Hash.SHA256.digest signature) ;
      Alcotest.(check bool)
        (name p ^ ": verification")
        true
        (verify
           p
           ~public_key:(Bytes.sub sk (2 * n) (2 * n))
           ~msg:(of_hex msg)
           signature))
    Acvp_vectors.siggen
