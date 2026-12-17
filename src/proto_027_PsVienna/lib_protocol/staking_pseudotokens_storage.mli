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

(** This module is responsible for maintaining the
    {!Storage.Contract.Frozen_deposits_pseudotokens} and
    {!Storage.Contract.Staking_pseudotokens} tables. *)

(** When a delegate gets totally slashed, the value of its
    pseudotokens becomes 0 and before minting any new token we would
    need to iterate over all stakers to empty their pseudotoken
    balances. We want to avoid iterating over stakers so we forbid
    {!stake} in this case. *)
type error += Cannot_stake_on_fully_slashed_delegate

(** Raised when an external staker's stake amount is too small to mint any
    staking pseudotoken at the delegate's current conversion rate (the
    down-rounded pseudotoken credit would be zero). Without this check the tez
    would be transferred into the delegate's frozen deposits while the staker
    receives no pseudotoken in exchange. *)
type error += Stake_amount_too_small of Tez_repr.t

(** [stake ctxt ~contract ~delegate amount] credits the [contract]'s
    staking pseudotokens and the [delegate]'s frozen deposits pseudotokens by
    an amount of pseudotokens corresponding to [amount] using [delegate]'s
    staked frozen deposits pseudotokens/tez rate.

    This function must be called on "stake" **before** transferring tez to
    [delegate]'s frozen deposits.

    [delegate] must be [contract]'s delegate. *)
val stake :
  Raw_context.t ->
  contract:Contract_repr.t ->
  delegate:Signature.Public_key_hash.t ->
  Tez_repr.t ->
  (Raw_context.t * Receipt_repr.balance_updates) tzresult Lwt.t

(** [request_unstake ctxt ~contract ~delegate amount] debits the [contract]'s
    staking pseudotokens and the [delegate]'s frozen deposits pseudotokens by
    an amount of pseudotokens corresponding to [amount] using [delegate]'s
    staked frozen deposits pseudotokens/tez rate capped by [contract]'s staking
    pseudotokens balance.

    It returns the tez amount corresponding to the debited pseudotokens.

    Resulting context do not make sense if [delegate] is not [contract]'s
    delegate. *)
val request_unstake :
  Raw_context.t ->
  contract:Contract_repr.t ->
  delegate:Signature.Public_key_hash.t ->
  Tez_repr.t ->
  (Raw_context.t * Tez_repr.t * Receipt_repr.balance_updates) tzresult Lwt.t

module For_RPC : sig
  (** [staked_balance ctxt ~contract ~delegate] returns [contract]'s
    current staked tez.
    For delegate, it is their own frozen deposits.
    For delegators, their staking balance in pseudotokens is converted into tez
    using [delegate]'s staked frozen deposits tez/pseudotokens rate.

    The given [delegate] should be [contract]'s delegate. Otherwise the given
    [Tez.t] amount will not make sense. *)
  val staked_balance :
    Raw_context.t ->
    contract:Contract_repr.t ->
    delegate:Signature.Public_key_hash.t ->
    Tez_repr.t tzresult Lwt.t

  val staking_pseudotokens_balance :
    Raw_context.t ->
    delegator:Contract_repr.t ->
    Staking_pseudotoken_repr.t tzresult Lwt.t

  val get_frozen_deposits_pseudotokens :
    Raw_context.t ->
    delegate:Signature.Public_key_hash.t ->
    Staking_pseudotoken_repr.t tzresult Lwt.t

  val get_frozen_deposits_staked_tez :
    Raw_context.t ->
    delegate:Signature.Public_key_hash.t ->
    Tez_repr.t tzresult Lwt.t
end
