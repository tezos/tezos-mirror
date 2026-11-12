(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

include Class_group_vdf.Vdf_self_contained

(* Number of bits of the big-endian unsigned integer [b]. *)
let num_bits b =
  let rec first_non_zero i =
    if i >= Bytes.length b then None
    else
      let c = Char.code (Bytes.get b i) in
      if c = 0 then first_non_zero (i + 1) else Some (i, c)
  in
  match first_non_zero 0 with
  | None -> 0
  | Some (i, c) ->
      let rec bits c = if c = 0 then 0 else 1 + bits (c lsr 1) in
      (8 * (Bytes.length b - i - 1)) + bits c

(* Mirrors [bqfc_deserialize] in the library: byte 0 holds flags (bits 2
   and 3 mark the identity and generator forms, which are not decoded),
   byte 1 holds [g_size], then come the [d_bits / 16 - g_size] bytes of
   [a], with [d_bits] rounded up to a multiple of 32. *)
let has_zero_a ~d_bits form =
  Bytes.length form >= 2
  &&
  let flags = Char.code (Bytes.get form 0) in
  let g_size = Char.code (Bytes.get form 1) in
  flags land 0b1100 = 0
  && g_size < d_bits / 32
  &&
  let a_last = min (Bytes.length form - 1) (1 + (d_bits / 16) - g_size) in
  let rec all_zero i =
    i > a_last || (Char.code (Bytes.get form i) = 0 && all_zero (i + 1))
  in
  all_zero 2

let verify discriminant challenge difficulty result proof =
  (* [max 1] mirrors GMP's [mpz_sizeinbase], which returns 1 for zero. *)
  let d_bits =
    (max 1 (num_bits (discriminant_to_bytes discriminant)) + 31) / 32 * 32
  in
  if
    has_zero_a ~d_bits (challenge_to_bytes challenge)
    || has_zero_a ~d_bits (result_to_bytes result)
    || has_zero_a ~d_bits (proof_to_bytes proof)
  then raise Class_group_vdf.Utils.Utils.invalid_group_element
  else verify discriminant challenge difficulty result proof
