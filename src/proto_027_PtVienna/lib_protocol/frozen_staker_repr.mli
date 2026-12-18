(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2023 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Adding and removing stake can be done from/toward the funds
    - a delegate directly stakes,
    - one of its stakers stakes,
    - all its stakers stakes at once,
    - or from the edge a delegate may have on its stakers rewards.
   We need to distinguish these cases to enforce the staking over baking
   limit. *)
type t = private
  | Baker of Signature.Public_key_hash.t  (** The baker itself. *)
  | Single_staker of {
      staker : Contract_repr.t;
      delegate : Signature.Public_key_hash.t;
    }  (** A single staker, cannot be the delegate. *)
  | Shared_between_stakers of {delegate : Signature.Public_key_hash.t}
      (** The delegate's stakers simultaneously (delegate excluded). *)
  | Baker_edge of Signature.Public_key_hash.t
      (** The baker edge over its stakers rewards. *)

val baker : Signature.Public_key_hash.t -> t

val baker_edge : Signature.Public_key_hash.t -> t

val single_staker :
  staker:Contract_repr.t -> delegate:Signature.Public_key_hash.t -> t

val shared_between_stakers : delegate:Signature.Public_key_hash.t -> t

val encoding : t Data_encoding.t

val compare : t -> t -> int
