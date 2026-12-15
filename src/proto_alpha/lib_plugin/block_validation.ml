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
module Payloads = Sr.Inbox_merkelized_payload_hashes

(* [context] is the context at the START of the block: it is not updated as
   operations are applied. The refutation-move soundness checks that needed a
   fresh game state now live in [lib_protocol] ([Sc_rollup_game_repr.play]), so
   the plugin no longer reads the game state here and keeps no per-game state. *)
type block_validation_state = {context : context}

let init_block_validation_state validation_state : block_validation_state =
  let context = Validate.get_initial_ctxt validation_state in
  {context}

type Environment.Error_monad.error +=
  | Sc_rollup_inbox_proof_missing_index_proof of {head : Payloads.Hash.t}
  | Sc_rollup_inbox_proof_relabelled_indices of {head : Payloads.Hash.t}
  | Sc_rollup_inbox_proof_unreadable_cells of {head : Payloads.Hash.t}

let () =
  let open Environment.Error_monad in
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_missing_index_proof"
    ~title:"Inbox proof comes without the index proof of its level"
    ~description:
      "A refutation Proof move carries an inbox proof without the index proof \
       of the head cell of its level. The cells of the shared inbox are \
       authenticated by a hash that leaves their index out, and the protocol \
       does not record how many messages a level holds, so that index proof is \
       what establishes the position the proof claims. It has to be published \
       by a Sc_rollup_add_messages operation of the same batch."
    ~pp:(fun ppf head ->
      Format.fprintf
        ppf
        "Inbox proof comes without the index proof of the head cell %a"
        Payloads.Hash.pp
        head)
    Data_encoding.(obj1 (req "head" Payloads.Hash.encoding))
    (function
      | Sc_rollup_inbox_proof_missing_index_proof {head} -> Some head
      | _ -> None)
    (fun head -> Sc_rollup_inbox_proof_missing_index_proof {head}) ;
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_relabelled_indices"
    ~title:"Inbox proof discloses indices its skip list does not prescribe"
    ~description:
      "A refutation Proof move carries an inbox proof whose cells declare \
       indices that the shape of their skip list contradicts. Such a proof \
       presents a message at a position it does not occupy, so the operation \
       is rejected."
    ~pp:(fun ppf head ->
      Format.fprintf
        ppf
        "Inbox proof discloses relabelled payload hash indices below the head \
         cell %a"
        Payloads.Hash.pp
        head)
    Data_encoding.(obj1 (req "head" Payloads.Hash.encoding))
    (function
      | Sc_rollup_inbox_proof_relabelled_indices {head} -> Some head | _ -> None)
    (fun head -> Sc_rollup_inbox_proof_relabelled_indices {head}) ;
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_unreadable_cells"
    ~title:"Inbox proof discloses cells this node cannot read back"
    ~description:
      "A refutation Proof move carries an inbox proof whose cells could not be \
       read back from their own encoding, which leaves their indices \
       unchecked. The operation is rejected rather than let through \
       unverified."
    ~pp:(fun ppf head ->
      Format.fprintf
        ppf
        "Inbox proof discloses payload hash cells below the head cell %a that \
         this node cannot read back"
        Payloads.Hash.pp
        head)
    Data_encoding.(obj1 (req "head" Payloads.Hash.encoding))
    (function
      | Sc_rollup_inbox_proof_unreadable_cells {head} -> Some head | _ -> None)
    (fun head -> Sc_rollup_inbox_proof_unreadable_cells {head})

(* A payload hash cell is hashed without its index, so
   [Sc_rollup_inbox_repr.verify_proof] reads indices that nothing binds: a
   proof showing a message at a place it does not hold still verifies.

   The path is checked here against the shape a skip list must have, which
   needs the index it starts at. Nothing records how many messages a level
   holds, so that index comes from an index proof the batch publishes;
   [index_proofs] holds those, keyed by the cell each one is about.

   The level path needs no index check. [verify_inclusion_proof] follows
   authenticated back pointers only, so the path ends at a true ancestor of the
   game's snapshot; [Sc_rollup_inbox_repr.verify_proof] binds that cell's
   level, which its hash covers, to the level the proof claims; and the
   protocol appends one cell per level. Those three fix which cell the path
   ends at, whatever indices it declares.

   The check reads nothing but the operation: neither the game nor the
   context. *)
let check_payload_indices ~index_proofs (proof : Proof.serialized Proof.t) =
  let open Environment.Error_monad.Result_syntax in
  match proof.Proof.input_proof with
  | Some (Proof.Inbox_proof {proof = serialized; _}) -> (
      match Inbox.of_serialized_proof serialized with
      | None ->
          (* Malformed proof: leave rejection to the protocol. *)
          return_unit
      | Some inbox_proof -> (
          let _inclusion_proof, payloads_proof =
            Inbox.Internal_for_tests.expose_proof inbox_proof
          in
          match
            (payloads_proof.Inbox.Internal_for_tests.proof :> Payloads.t list)
          with
          | [] ->
              (* Empty proof: leave rejection to the protocol. *)
              return_unit
          | head :: _ as payloads_cells -> (
              let head_hash = Payloads.hash head in
              let* index_proof =
                match
                  List.assoc ~equal:Payloads.Hash.equal head_hash index_proofs
                with
                | Some index_proof -> return index_proof
                | None ->
                    tzfail
                      (Sc_rollup_inbox_proof_missing_index_proof
                         {head = head_hash})
              in
              match
                Inbox_index_proof.verify_payloads_indices
                  ~inclusion:payloads_cells
                  ~index_proof
              with
              | Inbox_index_proof.Valid -> return_unit
              | Inconsistent_indices ->
                  tzfail
                    (Sc_rollup_inbox_proof_relabelled_indices {head = head_hash})
              | Unconvertible_cells ->
                  tzfail
                    (Sc_rollup_inbox_proof_unreadable_cells {head = head_hash}))
          ))
  | _ ->
      (* Not an inbox proof (reveal / first inbox message / no input proof). *)
      return_unit

(* The index proofs a batch publishes, keyed by the cell each one is about. A
   move may come before or after the operation carrying the index proof it
   needs, as long as both sit in the same batch. *)
let index_proofs_of_batch
    ({protocol_data = Operation_data {contents; _}; _} : packed_operation) =
  List.filter_map
    (function
      | [] -> None
      | head :: _ as index_proof -> Some (Payloads.hash head, index_proof))
    (List.concat_map
       (function
         | Contents
             (Manager_operation
                {operation = Sc_rollup_add_messages {messages}; _}) ->
             Inbox_index_proof.of_messages messages
         | _ -> [])
       (Operation.to_list (Contents_list contents)))

(* The error of the first refutation Proof move of [op] whose inbox proof its
   own batch does not back, or backs with indices the skip list contradicts. *)
let find_relabelled_inbox_proof
    ({protocol_data = Operation_data {contents; _}; _} as op : packed_operation)
    =
  (* Only a batch with a refutation Proof move needs its index proofs. *)
  let index_proofs = lazy (index_proofs_of_batch op) in
  List.find_map
    (function
      | Contents
          (Manager_operation
             {
               operation =
                 Sc_rollup_refute
                   {refutation = Game.Move {step = Game.Proof proof; _}; _};
               _;
             }) -> (
          match
            check_payload_indices ~index_proofs:(Lazy.force index_proofs) proof
          with
          | Ok () -> None
          | Error trace -> Some trace)
      | _ -> None)
    (Operation.to_list (Contents_list contents))

let check_block_operation {context} (packed_op : packed_operation) :
    block_validation_state Environment.Error_monad.shell_tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* () =
    match find_relabelled_inbox_proof packed_op with
    | Some trace -> Lwt.return_error (Environment.wrap_tztrace trace)
    | None -> return_unit
  in
  return {context}
