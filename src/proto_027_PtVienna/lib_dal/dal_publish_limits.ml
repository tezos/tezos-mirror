(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context

(* A dry-run of the "publish dal commitment" command for each tz kinds outputs:
   - tz1: fees of 513µtz and 1333 gas consumed
   - tz2: fees of 514µtz and 1318 gas consumed
   - tz3: fees of 543µtz and 1607 gas consumed
   - tz4: fees of 700µtz and 2837 gas consumed
   We added a margin to it. *)
let plain_fee_mutez = 750

let plain_gas = 3000

let plain_fee = Tez.of_mutez_exn (Int64.of_int plain_fee_mutez)

let plain_gas_limit = Gas.Arith.integral_of_int_exn plain_gas

(* The read and decoding of a keyring of at most 10 keys costs a few
   hundred gas units. *)
let keyring_read_gas = 1000

(* Default minimal fees of the mempool (see [Plugin.Mempool]): 1000
   nanotez per byte and 100 nanotez per gas unit. *)
let mutez_per_byte = 1

let gas_per_mutez = 10

let stateful ~public_key ~authenticator_hash ~unsigned_size =
  let algo = Injection.algo_of_public_key public_key in
  let signature_size = Injection.op_signature_size ~authenticator_hash algo in
  (* The signed bytes: the unsigned operation, its watermark and the
     named-key suffix (tag, chain id, hash, key name). *)
  let signed_size = unsigned_size + 1 + 64 in
  let check_milligas =
    Saturation_repr.to_int
      (Michelson_v1_gas.Cost_of.Interpreter.check_signature_on_algo
         (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key public_key)
         signed_size)
  in
  let extra_gas = ((check_milligas + 999) / 1000) + keyring_read_gas in
  let extra_bytes = signature_size - Signature.Ed25519.size in
  let fee =
    plain_fee_mutez
    + (extra_bytes * mutez_per_byte)
    + ((extra_gas + gas_per_mutez - 1) / gas_per_mutez)
  in
  ( Tez.of_mutez_exn (Int64.of_int fee),
    Gas.Arith.integral_of_int_exn (plain_gas + extra_gas) )
