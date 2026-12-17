(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Octez_rust_slh_dsa

type parameter_set = Octez_rust_slh_dsa.parameter_set =
  | Sha2_128s
  | Shake_128s
  | Sha2_128f
  | Shake_128f
  | Sha2_192s
  | Shake_192s
  | Sha2_192f
  | Shake_192f
  | Sha2_256s
  | Shake_256s
  | Sha2_256f
  | Shake_256f

type secret_key = Octez_rust_slh_dsa.secret_key

let all =
  [
    Sha2_128s;
    Shake_128s;
    Sha2_128f;
    Shake_128f;
    Sha2_192s;
    Shake_192s;
    Sha2_192f;
    Shake_192f;
    Sha2_256s;
    Shake_256s;
    Sha2_256f;
    Shake_256f;
  ]

let index = function
  | Sha2_128s -> 0
  | Shake_128s -> 1
  | Sha2_128f -> 2
  | Shake_128f -> 3
  | Sha2_192s -> 4
  | Shake_192s -> 5
  | Sha2_192f -> 6
  | Shake_192f -> 7
  | Sha2_256s -> 8
  | Shake_256s -> 9
  | Sha2_256f -> 10
  | Shake_256f -> 11

(* The constants of the parameter sets, read once from the Rust library. *)
let table f =
  let t = Array.of_list (List.map f all) in
  fun p -> t.(index p)

let name = table octez_slh_dsa_name

let seed_size = table octez_slh_dsa_seed_size

let public_key_size = table octez_slh_dsa_public_key_size

let secret_key_size = table octez_slh_dsa_secret_key_size

let signature_size = table octez_slh_dsa_signature_size

let keygen_internal p ~sk_seed ~sk_prf ~pk_seed =
  match octez_slh_dsa_keygen_internal p sk_seed sk_prf pk_seed with
  | Some keys -> keys
  | None ->
      invalid_arg
        (Printf.sprintf
           "Slh_dsa.keygen_internal: seeds must be %d bytes long"
           (seed_size p))

let secret_key_of_bytes_opt = octez_slh_dsa_secret_key_of_bytes

let secret_key_to_bytes = octez_slh_dsa_secret_key_to_bytes

let secret_key_parameter_set = octez_slh_dsa_secret_key_parameter_set

let secret_key_to_public_key = octez_slh_dsa_secret_key_to_public_key

let sign ~randomness ~secret_key msg =
  match octez_slh_dsa_sign secret_key randomness msg with
  | Some signature -> signature
  | None ->
      let p = secret_key_parameter_set secret_key in
      if Bytes.length randomness <> seed_size p then
        invalid_arg
          (Printf.sprintf
             "Slh_dsa.sign: the randomness of %s is %d bytes long (got %d)"
             (name p)
             (seed_size p)
             (Bytes.length randomness))
      else invalid_arg (Printf.sprintf "Slh_dsa.sign: %s failed" (name p))

let verify p ~public_key ~msg signature =
  octez_slh_dsa_verify p public_key msg signature
