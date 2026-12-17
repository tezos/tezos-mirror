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

val serialization_cost : int -> Gas.cost

(** [check_signature_cost ?extra_signed_bytes algo op] is the cost of the
    check of a signature of [op] by a key of [algo], signing the unsigned
    [op] followed by [extra_signed_bytes] bytes (default: none). *)
val check_signature_cost :
  ?extra_signed_bytes:int ->
  Michelson_v1_gas.Cost_of.Interpreter.algo ->
  _ operation ->
  Gas.cost

(** The cost of {!Alpha_context.Operation.check_consensus_key_proof}. *)
val check_consensus_key_proof_cost :
  delegate:Implicit_account_repr.t -> public_key:public_key -> Gas.cost

(** The cost of {!Alpha_context.Operation.check_keyring_proof}. *)
val check_keyring_proof_cost :
  source:Implicit_account_repr.t -> public_key:public_key -> Gas.cost
