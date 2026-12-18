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
   operations are applied. The protocol checks refutation-move soundness in
   [lib_protocol] ([Sc_rollup_game_repr.play]). The plugin reads the
   start-of-block game only for its node-side blinded-read defence, which the
   protocol does not do, and rejects a Proof move on a game that context does
   not describe: one the same operation opens or reopens, or one absent at the
   start of the block. *)
type block_validation_state = {context : context}

let init_block_validation_state validation_state : block_validation_state =
  let context = Validate.get_initial_ctxt validation_state in
  {context}

type Environment.Error_monad.error +=
  | Sc_rollup_inbox_proof_missing_index_proof of {head : Payloads.Hash.t}
  | Sc_rollup_inbox_proof_relabelled_indices of {head : Payloads.Hash.t}
  | Sc_rollup_inbox_proof_unreadable_cells of {head : Payloads.Hash.t}
  | Sc_rollup_ill_formed_pvm_proof of {rollup : Sr.t}
  | Sc_rollup_proof_on_game_started_in_same_operation of {
      rollup : Sr.t;
      stakers : Game.Index.t;
    }
  | Sc_rollup_refute_move_on_absent_game of {
      rollup : Sr.t;
      stakers : Game.Index.t;
    }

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
    (fun head -> Sc_rollup_inbox_proof_unreadable_cells {head}) ;
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_ill_formed_pvm_proof"
    ~title:"Ill-formed PVM proof"
    ~description:
      "A refutation Proof move or an outbox execution carries a Merkle proof \
       that no honest prover emits, and whose layout may show contents its \
       hash does not commit to."
    ~pp:(fun ppf rollup ->
      Format.fprintf
        ppf
        "Ill-formed PVM proof for smart rollup %a"
        Sr.Address.pp
        rollup)
    Data_encoding.(obj1 (req "rollup" Sr.Address.encoding))
    (function
      | Sc_rollup_ill_formed_pvm_proof {rollup} -> Some rollup | _ -> None)
    (fun rollup -> Sc_rollup_ill_formed_pvm_proof {rollup}) ;
  register_error_kind
    `Permanent
    ~id:
      "block_validation_plugin.sc_rollup_proof_on_game_started_in_same_operation"
    ~title:"Refutation Proof move on a game opened by the same operation"
    ~description:
      "A block contains an operation that both opens a smart rollup refutation \
       game and plays a Proof move in it. That move is applied to a game the \
       block did not start from, so it cannot be checked against the state the \
       block started from, and it is rejected."
    ~pp:(fun ppf (rollup, stakers) ->
      Format.fprintf
        ppf
        "Refutation Proof move on the game between %a and %a on rollup %a, \
         opened by the same operation"
        Sr.Staker.pp
        stakers.Game.Index.alice
        Sr.Staker.pp
        stakers.Game.Index.bob
        Sr.Address.pp
        rollup)
    Data_encoding.(
      obj2
        (req "rollup" Sr.Address.encoding)
        (req "stakers" Game.Index.encoding))
    (function
      | Sc_rollup_proof_on_game_started_in_same_operation {rollup; stakers} ->
          Some (rollup, stakers)
      | _ -> None)
    (fun (rollup, stakers) ->
      Sc_rollup_proof_on_game_started_in_same_operation {rollup; stakers}) ;
  register_error_kind
    `Temporary
    ~id:"block_validation_plugin.sc_rollup_refute_move_on_absent_game"
    ~title:"Refutation Move on a game that does not exist yet"
    ~description:
      "A block contains a smart rollup refutation Move on a refutation game \
       that did not exist at the start of the block. The player may inject it \
       again in a later block."
    ~pp:(fun ppf (rollup, stakers) ->
      Format.fprintf
        ppf
        "Refutation Move on the game between %a and %a on rollup %a, which \
         does not exist at the start of the block"
        Sr.Staker.pp
        stakers.Game.Index.alice
        Sr.Staker.pp
        stakers.Game.Index.bob
        Sr.Address.pp
        rollup)
    Data_encoding.(
      obj2
        (req "rollup" Sr.Address.encoding)
        (req "stakers" Game.Index.encoding))
    (function
      | Sc_rollup_refute_move_on_absent_game {rollup; stakers} ->
          Some (rollup, stakers)
      | _ -> None)
    (fun (rollup, stakers) ->
      Sc_rollup_refute_move_on_absent_game {rollup; stakers})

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

(* The PVM proofs of an operation: the proof of every refutation [Proof] move,
   with the stakers of the game it plays, and the output proof of every outbox
   execution. A single pass feeds both the ill-formed-proof check and the
   blinded-read check of [check_block_operation]. *)
type pvm_proof =
  | Refutation_proof of {
      proof : Proof.serialized Proof.t;
      player : Sr.Staker.t;
      opponent : Sr.Staker.t;
    }
  | Output_proof of string

let pvm_proofs_of_operation
    ({protocol_data = Operation_data {contents; _}; _} : packed_operation) =
  List.filter_map
    (function
      | Contents
          (Manager_operation
             {
               source;
               operation =
                 Sc_rollup_refute
                   {
                     rollup;
                     opponent;
                     refutation = Game.Move {step = Game.Proof proof; _};
                     _;
                   };
               _;
             }) ->
          Some (rollup, Refutation_proof {proof; player = source; opponent})
      | Contents
          (Manager_operation
             {
               operation =
                 Sc_rollup_execute_outbox_message {rollup; output_proof; _};
               _;
             }) ->
          Some (rollup, Output_proof output_proof)
      | _ -> None)
    (Operation.to_list (Contents_list contents))

module Tree_proof =
  Tezos_context_merkle_proof_encoding.Merkle_proof_encoding.V2.Tree2

(* [true] iff [proof] starts with a binary tree proof that is not well-formed.
   Arith and WASM PVM steps are such tree proofs, and their output proofs
   start with one. Anything else is left to the protocol. *)
let ill_formed_tree_proof proof =
  let bytes =
    match proof with
    | Refutation_proof {proof = p; _} -> (p.Proof.pvm_step :> string)
    | Output_proof output_proof -> output_proof
  in
  match
    Tezos_base.TzPervasives.Data_encoding.Binary.read_opt
      Tree_proof.tree_proof_encoding
      bytes
      0
      (String.length bytes)
  with
  | Some (_, tree_proof) -> not (Tree_proof.well_formed_tree_proof tree_proof)
  | None -> false

(* [true] iff [proof] decodes as a proof of the RISC-V PVM, whose proofs are
   not tree proofs. *)
let decodes_as_riscv proof =
  let (Sr.PVM.Packed ((module PVM) as pvm)) =
    Sr.Kind.pvm_of ~config:[] Sr.Kind.Riscv
  in
  match proof with
  | Refutation_proof {proof = p; _} -> (
      match Proof.unserialize_pvm_step ~pvm p.Proof.pvm_step with
      | Ok _ -> true
      | Error _ -> false)
  | Output_proof output_proof -> (
      match
        Data_encoding.Binary.of_string_opt
          PVM.output_proof_encoding
          output_proof
      with
      | Some _ -> true
      | None -> false)

(* The error of the first PVM proof of [op] that is an ill-formed tree proof,
   and no RISC-V proof. Needs no context, hence is usable by the mempool,
   which does not know the kind of the rollup. *)
let find_ill_formed_pvm_proof_any_kind op =
  List.find_map
    (fun (rollup, proof) ->
      if ill_formed_tree_proof proof && not (decodes_as_riscv proof) then
        Some (Sc_rollup_ill_formed_pvm_proof {rollup})
      else None)
    (pvm_proofs_of_operation op)

(* The error of the first proof in [pvm_proofs] that is an ill-formed tree proof
   while its rollup, read from [context], uses tree proofs. A rollup missing
   from [context] is left to the protocol to reject. *)
let find_ill_formed_in_proofs context pvm_proofs =
  let open Lwt_syntax in
  let+ found =
    List.find_s
      (fun (rollup, proof) ->
        let+ kind = Sr.kind context rollup in
        match kind with
        | Ok (_, (Example_arith | Wasm_2_0_0)) -> ill_formed_tree_proof proof
        | Ok (_, Riscv) | Error _ -> false)
      pvm_proofs
  in
  Option.map (fun (rollup, _) -> Sc_rollup_ill_formed_pvm_proof {rollup}) found

let find_ill_formed_pvm_proof context op =
  find_ill_formed_in_proofs context (pvm_proofs_of_operation op)

(* Reject a refutation [Proof] move whose PVM proof leaves out durable storage
   the disputed tick reads (a node the proof blinds).

   The protocol's WASM PVM is unchanged: on such a proof it still swallows the
   pruned read and commits a [Stuck], and [Proof.valid] still accepts it -- so
   this is NOT a consensus change. It is a node-side replay of the proof with
   blinded-read detection enabled ([with_blinded_read_detection]): the detector
   observes the pruned read in the context backend, and the operation is kept
   out of blocks.

   The replay is the protocol's own proof validation, [Proof.valid], run on the
   inbox snapshot, the DAL snapshot and the levels the game recorded when it
   started. It computes the input of the tick from [proof.input_proof] exactly
   as the protocol does, and replays the tick on that input: a tick that
   consumes an inbox message or a reveal does not read the same nodes without
   its input. [Proof.valid] converts every exception into an error, but it
   does so after the detector has seen the read, so the detector's note is
   what matters; the result is discarded (proof correctness is asserted by the
   protocol) and nothing is written to the context.

   Only what the game fixed at its start is read: that snapshot never changes
   during a game, so the replay does not depend on the moves played before this
   operation, in this block or in earlier ones. The turn and the stakes, which
   do change, are not looked at: they are the protocol's to check. When the
   game is not in the context there is no snapshot to replay on, and the move
   is rejected: an earlier operation of the block may have opened the game and
   handed the turn over, e.g. [Start; Dissection] then this [Proof]. The
   player may inject it again once the game is in the context.

   Replaying the proof here is a deliberate cost, accepted for this check: one
   replay per refutation [Proof] move. *)
let check_proof_not_blinded context ~player ~opponent rollup
    (proof : Proof.serialized Proof.t) =
  let open Environment.Error_monad.Lwt_result_syntax in
  let*! kind = Sr.kind context rollup in
  match kind with
  | Ok (_ctxt, Sr.Kind.Wasm_2_0_0) -> (
      let* signals = Sr.signals context in
      let config =
        List.map (fun (name, level) -> (name, Raw_level.to_int32 level)) signals
      in
      let pvm = Sr.Wasm_2_0_0PVM.protocol_implementation ~config in
      let (module PVM) = pvm in
      let stakers = Sr.Game.Index.make player opponent in
      let* _ctxt, game =
        Sr.Refutation_storage.find_game context rollup stakers
      in
      match
        ( game,
          Data_encoding.Binary.of_string_opt
            PVM.proof_encoding
            (proof.Proof.pvm_step :> string) )
      with
      | None, _ ->
          (* No game to replay on: reject, see above. *)
          tzfail (Sc_rollup_refute_move_on_absent_game {rollup; stakers})
      | _, None ->
          (* Malformed PVM proof: its rejection is the protocol's job. *)
          return_unit
      | Some game, Some pvm_step ->
          let* _ctxt, genesis_info = Sr.genesis_info context rollup in
          let metadata =
            Sr.Metadata.
              {address = rollup; origination_level = genesis_info.level}
          in
          let constants = Constants.parametric context in
          let dal_activation_level =
            if constants.dal.feature_enable then
              Some constants.sc_rollup.reveal_activation_level.dal_parameters
            else None
          in
          let*! (_ : unit), blinded =
            Tezos_context_sigs.Context.with_blinded_read_detection (fun () ->
                Lwt.catch
                  (fun () ->
                    let open Lwt_syntax in
                    let* _ =
                      Proof.valid
                        ~pvm:(module PVM)
                        ~metadata
                        game.Game.inbox_snapshot
                        game.Game.inbox_level
                        game.Game.dal_snapshot
                        ~find_dal_parameters:
                          (Dal.Past_parameters.parameters context)
                        ~dal_activation_level
                        ~is_reveal_enabled:
                          (Sr.is_reveal_enabled_predicate
                             constants.sc_rollup.reveal_activation_level)
                        ~dal_attested_slots_validity_lag:
                          constants.sc_rollup.reveal_activation_level
                            .dal_attested_slots_validity_lag
                        {proof with Proof.pvm_step}
                    in
                    return_unit)
                  (function
                    | (Stack_overflow | Out_of_memory | Lwt.Canceled) as exn ->
                        Lwt.reraise exn
                    | _exn -> Lwt.return_unit))
          in
          if blinded then
            tzfail
              (Proof.Sc_rollup_proof_check
                 "Refutation proof leaves out durable storage the disputed \
                  tick reads")
          else return_unit)
  (* A rollup of another PVM kind, or one missing from the context, is left to
     the protocol. *)
  | Ok (_, _) | Error _ -> return_unit

(* The games a [Start] in this operation opens. [1M] keeps the opener's [Start]
   and [Proof] in the same operation, so this operation is enough for the
   opener. A [Proof] by the opponent comes in another operation, after a
   [Dissection] hands the turn over; [check_proof_not_blinded] rejects it when
   the game is absent at the start of the block. *)
let games_started_in_operation
    ({protocol_data = Operation_data {contents; _}; _} : packed_operation) =
  List.filter_map
    (function
      | Contents
          (Manager_operation
             {
               source;
               operation = Sc_rollup_refute {rollup; opponent; refutation};
               _;
             }) -> (
          match refutation with
          | Game.Start _ -> Some (rollup, Sr.Game.Index.make source opponent)
          | Game.Move _ -> None)
      | _ -> None)
    (Operation.to_list (Contents_list contents))

let game_key_equal (rollup1, stakers1) (rollup2, stakers2) =
  Sr.Address.equal rollup1 rollup2
  && Sr.Staker.equal stakers1.Game.Index.alice stakers2.Game.Index.alice
  && Sr.Staker.equal stakers1.Game.Index.bob stakers2.Game.Index.bob

(* Each refutation [Proof] move. When this operation opens or reopens the game,
   the move is applied to one the block did not start from, so [context] cannot
   replay its proof and the move is rejected. Otherwise reject it when its PVM
   proof blinds a durable value its disputed tick reads. *)
let check_refute_proofs context ~games_started pvm_proofs =
  let open Environment.Error_monad.Lwt_result_syntax in
  List.iter_es
    (fun (rollup, proof) ->
      match proof with
      | Refutation_proof {proof; player; opponent} ->
          let stakers = Sr.Game.Index.make player opponent in
          if List.exists (game_key_equal (rollup, stakers)) games_started then
            tzfail
              (Sc_rollup_proof_on_game_started_in_same_operation
                 {rollup; stakers})
          else check_proof_not_blinded context ~player ~opponent rollup proof
      | Output_proof _ -> return_unit)
    pvm_proofs

let check_block_operation {context} (packed_op : packed_operation) :
    block_validation_state Environment.Error_monad.shell_tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* () =
    match find_relabelled_inbox_proof packed_op with
    | Some trace -> Lwt.return_error (Environment.wrap_tztrace trace)
    | None -> return_unit
  in
  (* One pass over the operation's PVM proofs feeds both checks below. *)
  let pvm_proofs = pvm_proofs_of_operation packed_op in
  let*! ill_formed = find_ill_formed_in_proofs context pvm_proofs in
  let* () =
    match ill_formed with
    | Some error -> tzfail (Environment.wrap_tzerror error)
    | None -> return_unit
  in
  let games_started = games_started_in_operation packed_op in
  let* () =
    check_refute_proofs context ~games_started pvm_proofs
    |> Lwt.map Environment.wrap_tzresult
  in
  return {context}
