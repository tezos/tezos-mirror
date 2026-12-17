(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

open Alpha_context
module S = Saturation_repr
module I = Michelson_v1_gas.Cost_of.Interpreter

(* TODO:
   https://gitlab.com/tezos/tezos/-/issues/5141
   benchmark this. *)
let serialization_cost size =
  let open S.Syntax in
  let v0 = S.safe_int size in
  v0 lsl 5

let check_signature_cost ?(extra_signed_bytes = 0) (algo : I.algo)
    (operation : _ operation) =
  let size =
    Operation.unsigned_operation_length operation + extra_signed_bytes
  in
  let open S.Syntax in
  Gas.atomic_step_cost
    (serialization_cost size + I.check_signature_on_algo algo size)

let proof_cost public_key message_size =
  let open S.Syntax in
  serialization_cost message_size
  + I.check_signature_on_algo (I.algo_of_public_key public_key) message_size

let check_consensus_key_proof_cost ~delegate ~public_key =
  proof_cost
    public_key
    (Operation.consensus_key_proof_message_length ~delegate ~public_key)

let check_keyring_proof_cost ~source ~public_key =
  proof_cost
    public_key
    (Operation.keyring_proof_message_length ~source ~public_key)
