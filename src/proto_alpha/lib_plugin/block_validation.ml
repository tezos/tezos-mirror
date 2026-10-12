(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context
module Sr = Sc_rollup
module Game = Sr.Game
module Proof = Sr.Proof
module Inbox = Sr.Inbox

(* [context] is the context at the START of the block: it is not updated as
   operations are applied. The check below reads nothing from the game it
   looks up, so a stale context is sound for it; a game created by an earlier
   operation of the same block is simply not found, and the check is
   skipped. *)
type block_validation_state = {context : context}

let init_block_validation_state validation_state : block_validation_state =
  let context = Validate.get_initial_ctxt validation_state in
  {context}

let shell_fail err : 'a Environment.Error_monad.shell_tzresult Lwt.t =
  Lwt.return_error [Environment.wrap_tzerror err]

type Environment.Error_monad.error +=
  | Sc_rollup_inbox_proof_claimed_level_mismatch of {
      claimed_level : Raw_level.t;
      proven_level : Raw_level.t;
    }

let () =
  let open Environment.Error_monad in
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_claimed_level_mismatch"
    ~title:"Inbox proof claims a level different from the one it proves"
    ~description:
      "A refutation Proof move carries an inbox proof whose claimed level does \
       not match the inbox level actually proven by its inclusion proof. Such \
       a proof lets a message from one inbox level be passed off as belonging \
       to another level, so the operation is rejected."
    ~pp:(fun ppf (claimed_level, proven_level) ->
      Format.fprintf
        ppf
        "Inbox proof claims level %a but its inclusion proof proves level %a"
        Raw_level.pp
        claimed_level
        Raw_level.pp
        proven_level)
    Data_encoding.(
      obj2
        (req "claimed_level" Raw_level.encoding)
        (req "proven_level" Raw_level.encoding))
    (function
      | Sc_rollup_inbox_proof_claimed_level_mismatch
          {claimed_level; proven_level} ->
          Some (claimed_level, proven_level)
      | _ -> None)
    (fun (claimed_level, proven_level) ->
      Sc_rollup_inbox_proof_claimed_level_mismatch {claimed_level; proven_level})

(* Reject an inbox proof whose claimed [level] disagrees with the level
   actually proven by its inclusion proof, closing the inbox level-confusion
   soundness bug: [Sc_rollup_inbox_repr.verify_proof] never binds the two, so a
   dishonest player could otherwise feed the PVM a real message at the wrong
   level. The proven level is read from the inclusion proof's target (last)
   cell. *)
let check_inbox_proof_level (proof : Proof.serialized Proof.t) =
  let open Lwt_result_syntax in
  match proof.Proof.input_proof with
  | Some (Proof.Inbox_proof {level = claimed_level; proof = serialized; _}) -> (
      match Inbox.of_serialized_proof serialized with
      | None ->
          (* Malformed proof: leave rejection to the protocol. *)
          return_unit
      | Some inbox_proof -> (
          let inclusion_proof, _payloads_proof =
            Inbox.Internal_for_tests.expose_proof inbox_proof
          in
          match List.last_opt inclusion_proof with
          | None ->
              (* Empty inclusion proof: leave rejection to the protocol. *)
              return_unit
          | Some target_cell ->
              let proven_level =
                (* [level_proof_of_history_proof] is re-exported through
                   [Alpha_context] (unlike [get_level_of_history_proof], which
                   stays behind the repr seal), so we read the level directly
                   from the target cell without an encoding round trip. It still
                   leaks [Raw_level_repr.t] rather than the abstract
                   [Alpha_context.Raw_level.t], so we bridge through [int32]. *)
                Raw_level.of_int32_exn @@ Raw_level_repr.to_int32
                @@ (Inbox.Internal_for_tests.level_proof_of_history_proof
                      target_cell)
                     .level
              in
              if Raw_level.equal proven_level claimed_level then return_unit
              else
                shell_fail
                  (Sc_rollup_inbox_proof_claimed_level_mismatch
                     {claimed_level; proven_level})))
  | _ ->
      (* Not an inbox proof (reveal / first inbox message / no input proof). *)
      return_unit

let check_refute_proof context rollup stakers (proof : Proof.serialized Proof.t)
    : unit Environment.Error_monad.shell_tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* _ctxt, game_opt =
    Sr.Refutation_storage.find_game context rollup stakers
    |> Lwt.map Environment.wrap_tzresult
  in
  match game_opt with
  (* The game is only looked up to skip moves the protocol is going to reject
     anyway, for want of a game to play them on. *)
  | None -> return_unit
  | Some _ -> check_inbox_proof_level proof

let check_block_operation {context}
    ({protocol_data = Operation_data {contents; _}; _} : packed_operation) :
    block_validation_state Environment.Error_monad.shell_tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* () =
    List.iter_es
      (function
        | Contents
            (Manager_operation
               {
                 source;
                 operation = Sc_rollup_refute {rollup; opponent; refutation};
                 _;
               }) -> (
            match refutation with
            | Game.Move {step = Game.Proof proof; choice = _} ->
                let stakers = Game.Index.make source opponent in
                check_refute_proof context rollup stakers proof
            | _ -> return_unit)
        | _ -> return_unit)
      (Operation.to_list (Contents_list contents))
  in
  return {context}
