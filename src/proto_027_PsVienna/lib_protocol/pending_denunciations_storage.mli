(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2024 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)
(** This module deals with pending denunciations before they are used to slash
    delegates.

    This module is responsible for maintaining the table
    {!Storage.Pending_denunciations}

    In particular, it maintains the invariant that no key is pointing to an
    empty denunciation list.
*)

(** Returns the pending denunciations list of the given delegate.
    It returns an empty list if none are registered.
  *)
val find :
  Raw_context.t ->
  Signature.Public_key_hash.t ->
  Denunciations_repr.item list tzresult Lwt.t

(** Add a denunciation in the list of the given delegate  *)
val add_denunciation :
  Raw_context.t ->
  misbehaving_delegate:Signature.Public_key_hash.t ->
  Operation_hash.t ->
  rewarded_delegate:Signature.Public_key_hash.t ->
  Misbehaviour_repr.t ->
  Raw_context.t tzresult Lwt.t

(** Set the denunciation list of the given delegate.
    Previously set denunciations would be erased.
*)
val set_denunciations :
  Raw_context.t ->
  Signature.Public_key_hash.t ->
  Denunciations_repr.t ->
  Raw_context.t Lwt.t

(** Tells if the given delegate has some pending denunciations  *)
val has_pending_denunciations :
  Raw_context.t -> Signature.Public_key_hash.t -> bool Lwt.t

(** See {!Storage.Pending_denunciations.fold}  *)
val fold :
  Raw_context.t ->
  order:[`Sorted | `Undefined] ->
  init:'a ->
  f:
    (Signature.Public_key_hash.t ->
    Denunciations_repr.item list ->
    'a ->
    'a Lwt.t) ->
  'a Lwt.t

(** See {!Storage.Pending_denunciations.clear}  *)
val clear : Raw_context.t -> Raw_context.t Lwt.t

module For_RPC : sig
  (** Returns a list of all denunciations paired with the offending delegate pkh. *)
  val pending_denunciations_list :
    Raw_context.t ->
    (Signature.Public_key_hash.t * Denunciations_repr.item) list Lwt.t
end
