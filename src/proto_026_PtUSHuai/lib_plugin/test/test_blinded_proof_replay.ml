(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Plugin.Block_validation
    Invocation:   dune exec src/proto_026_PtUSHuai/lib_plugin/test/main.exe \
                  -- --file test_blinded_proof_replay.ml
    Subject:      Block validation rejects a refutation Proof move whose WASM
                  proof hides a node that the disputed tick reads, also when
                  that tick consumes an input (here the first inbox message of
                  the rollup): the replay of the proof must be given the input
                  of the step, otherwise the tick does not read what the real
                  tick reads and the hidden node goes unnoticed.
*)

open Alpha_context
module Ctx = Tezos_context_memory.Context_binary
module Pt = Tezos_context_sigs.Context.Proof_types
module Wasm = Sc_rollup_helpers.Wasm_pvm

let register_test =
  Helpers.register_test
    ~__FILE__
    ~file_title:"blinded_proof_replay"
    ~file_tags:["sc_rollup"; "refutation"; "wasm"; "blinded"]
    ~additional_tags:[]

let ok_or_fail ~__LOC__ = function
  | Ok x -> Lwt.return x
  | Error trace -> Test.fail ~__LOC__ "%a" pp_print_trace trace

(* What the shared inbox holds for a level baked after the origination: the
   level, the hash and the timestamp of its predecessor. *)
type baked_level = {
  level : Raw_level.t;
  predecessor : Block_hash.t;
  predecessor_timestamp : Time.Protocol.t;
}

(* A block in which [player] has opened a game against [opponent] on a WASM
   rollup, with the levels baked after the origination, as the node sees them.
   The player's commitment has one tick; the opponent's tick count is
   configurable. *)
let game_block_with_start ?(opponent_ticks = 1L) () =
  let open Lwt_result_syntax in
  let levels = ref [] in
  let bake ?operations block =
    let* next = Block.bake ?operations block in
    levels :=
      {
        level = Raw_level.of_int32_exn next.Block.header.shell.level;
        predecessor = block.Block.hash;
        predecessor_timestamp = block.Block.header.shell.timestamp;
      }
      :: !levels ;
    return next
  in
  let rec bake_until level block =
    if
      Compare.Int32.(block.Block.header.shell.level >= Raw_level.to_int32 level)
    then return block
    else
      let* block = bake block in
      bake_until level block
  in
  let* block, (player, opponent) =
    Context.init_with_constants2
      {Context.default_test_constants with consensus_threshold_size = 0}
  in
  let* origination, rollup =
    Sc_rollup_helpers.origination_op (B block) player Sc_rollup.Kind.Wasm_2_0_0
  in
  let* block = Block.bake ~operation:origination block in
  let* genesis_info = Context.Sc_rollup.genesis_info (B block) rollup in
  let* chain_inbox = Context.Sc_rollup.inbox (B block) in
  let* constants = Context.get_constants (B block) in
  let commitment_period =
    constants.parametric.sc_rollup.commitment_period_in_blocks
  in
  let* number_of_ticks =
    match Sc_rollup.Number_of_ticks.of_value 1L with
    | Some number_of_ticks -> return number_of_ticks
    | None -> failwith "one tick is not a valid number of ticks"
  in
  let commitment state =
    Sc_rollup.Commitment.
      {
        predecessor = genesis_info.commitment_hash;
        inbox_level = Raw_level.add genesis_info.level commitment_period;
        number_of_ticks;
        compressed_state =
          Sc_rollup.State_hash.context_hash_to_state_hash
            (Context_hash.hash_string [state]);
      }
  in
  let player_commitment = commitment "player" in
  let* opponent_number_of_ticks =
    match Sc_rollup.Number_of_ticks.of_value opponent_ticks with
    | Some number_of_ticks -> return number_of_ticks
    | None -> failwith "invalid defender tick count"
  in
  let opponent_commitment = commitment "opponent" in
  let opponent_commitment =
    {opponent_commitment with number_of_ticks = opponent_number_of_ticks}
  in
  let* block =
    bake_until player_commitment.Sc_rollup.Commitment.inbox_level block
  in
  let* publish_player =
    Op.sc_rollup_publish (B block) player rollup player_commitment
  in
  let* publish_opponent =
    Op.sc_rollup_publish (B block) opponent rollup opponent_commitment
  in
  let* block = bake ~operations:[publish_player; publish_opponent] block in
  let* block =
    List.fold_left_es
      (fun block _ -> bake block)
      block
      (1 -- (commitment_period - 1))
  in
  let opponent_pkh = Account.pkh_of_contract_exn opponent in
  let start_refutation =
    Sc_rollup.Game.Start
      {
        player_commitment_hash =
          Sc_rollup.Commitment.hash_uncarbonated player_commitment;
        opponent_commitment_hash =
          Sc_rollup.Commitment.hash_uncarbonated opponent_commitment;
      }
  in
  let* start =
    Op.sc_rollup_refute (B block) player rollup opponent_pkh start_refutation
  in
  (* The game snapshots the inbox as the start block finds it. *)
  let* snapshot_inbox = Context.Sc_rollup.inbox (B block) in
  let before_start = block in
  let* block = Block.bake ~operation:start before_start in
  return
    ( before_start,
      start_refutation,
      block,
      rollup,
      Account.pkh_of_contract_exn player,
      opponent_pkh,
      genesis_info.level,
      chain_inbox,
      snapshot_inbox,
      List.rev !levels )

let game_block () =
  let open Lwt_result_syntax in
  let* ( _before_start,
         _start_refutation,
         block,
         rollup,
         player,
         opponent,
         origination_level,
         chain_inbox,
         snapshot_inbox,
         levels ) =
    game_block_with_start ()
  in
  return
    ( block,
      rollup,
      player,
      opponent,
      origination_level,
      chain_inbox,
      snapshot_inbox,
      levels )

(* The inbox the node keeps for the levels baked after the origination, from
   the inbox the chain had at the origination. *)
let node_inbox_of ~chain_inbox levels =
  let open Lwt_result_wrap_syntax in
  let node_inbox =
    Sc_rollup_helpers.Node_inbox.
      {
        inbox = chain_inbox;
        history = Sc_rollup.Inbox.History.empty ~capacity:10000L;
        payloads_histories = Sc_rollup_helpers.Payloads_histories.empty;
      }
  in
  let payloads_per_levels =
    List.map
      (fun {level; predecessor; predecessor_timestamp} ->
        Sc_rollup_helpers.wrap_messages
          level
          ~pred_info:(predecessor_timestamp, predecessor)
          [])
      levels
  in
  let*? node_inbox =
    Sc_rollup_helpers.Node_inbox.fill_inbox
      ~inbox_creation_level:Raw_level.root
      node_inbox
      payloads_per_levels
  in
  return node_inbox

(* The honest step of the second tick of a WASM rollup: after the
   [Start_of_level] of the level that follows the origination, the PVM consumes
   the [Info_per_level] message of that level, which the node proves against the
   inbox snapshot of the game. Returns the input of the step, its honest PVM
   proof, and the inbox proof of that input. *)
let honest_second_step ~origination_level ~node_inbox ~snapshot =
  let open Lwt_result_wrap_syntax in
  let level = Raw_level.succ origination_level in
  let*?@ payload =
    Sc_rollup.Inbox_message.(serialize (Internal Start_of_level))
  in
  let first_input =
    Sc_rollup.(
      Inbox_message {inbox_level = level; message_counter = Z.zero; payload})
  in
  let* (inclusion, payloads_proof), input =
    Sc_rollup_helpers.Node_inbox.produce_and_expose_proof
      node_inbox
      snapshot
      (level, Z.one)
  in
  let* input =
    match input with
    | Some input -> return (Sc_rollup.Inbox_message input)
    | None -> failwith "the inbox proof holds no message"
  in
  let context = Wasm.make_empty_context () in
  let*! state = Wasm.initial_state ~empty:(Wasm.make_empty_state ()) in
  let*! state = Wasm.install_boot_sector state "" in
  let*! state = Wasm.set_input first_input state in
  let*@ proof =
    Wasm.produce_proof
      context
      ~is_reveal_enabled:Sc_rollup_helpers.is_reveal_enabled_default
      (Some input)
      state
  in
  return (level, input, proof, inclusion, payloads_proof, node_inbox)

(* The batch the move needs: the index proof of the head cell of its level. *)
let index_proof_messages ~node_inbox payloads_proof =
  let open Lwt_result_wrap_syntax in
  let* head =
    match
      (payloads_proof.Sc_rollup.Inbox.Internal_for_tests.proof
        :> Sc_rollup.Inbox_merkelized_payload_hashes.t list)
    with
    | head :: _ -> return head
    | [] -> failwith "the payloads proof holds no cell"
  in
  let*! history =
    Sc_rollup_helpers.get_payloads_history
      node_inbox.Sc_rollup_helpers.Node_inbox.payloads_histories
      (Sc_rollup.Inbox_merkelized_payload_hashes.hash head)
  in
  match
    Tezos_smart_rollup_026_PtUSHuai.Inbox_index_proof.produce history ~head
  with
  | Some index_proof ->
      return
        (Tezos_smart_rollup_026_PtUSHuai.Inbox_index_proof.to_messages
           index_proof)
  | None -> failwith "could not produce the index proof of the head cell"

(* Every proof obtained from [proof] by replacing one revealed value or
   directory with the blinded node that carries its true hash, and nothing
   else. Only the nodes whose hash can be computed from the proof are replaced:
   those whose descendants are all revealed. *)
let blindings (proof : Ctx.Proof.tree Ctx.Proof.t) =
  let open Lwt_syntax in
  let context = Wasm.make_empty_context () in
  let rec to_tree : Pt.tree -> Ctx.tree option Lwt.t = function
    | Pt.Value v ->
        let+ tree = Ctx.Tree.of_value context v in
        Some tree
    | Pt.Node (_ :: _ as children) ->
        List.fold_left_s
          (fun acc (step, child) ->
            match acc with
            | None -> return_none
            | Some acc -> (
                let* child = to_tree child in
                match child with
                | None -> return_none
                | Some child ->
                    let+ acc = Ctx.Tree.add_tree acc [step] child in
                    Some acc))
          (Some (Ctx.Tree.empty context))
          children
    | _ -> return_none
  in
  (* The variants of a list of children, each rebuilt by [rebuild]. *)
  let in_list children ~variants_of ~rebuild =
    let open Lwt_syntax in
    let* inner =
      List.mapi_s
        (fun position child ->
          let+ variants = variants_of child in
          List.map
            (fun variant ->
              rebuild
                (List.mapi
                   (fun other child' ->
                     if Compare.Int.(other = position) then variant else child')
                   children))
            variants)
        children
    in
    return (List.concat inner)
  in
  let rec variants (tree : Pt.tree) : Pt.tree list Lwt.t =
    let* hashed = to_tree tree in
    let here =
      match (hashed, tree) with
      | Some hashed, Pt.Value _ -> [Pt.Blinded_value (Ctx.Tree.hash hashed)]
      | Some hashed, Pt.Node _ -> [Pt.Blinded_node (Ctx.Tree.hash hashed)]
      | _ -> []
    in
    let* inner =
      match tree with
      | Pt.Node children ->
          in_list
            children
            ~variants_of:(fun (step, child) ->
              let+ variants = variants child in
              List.map (fun variant -> (step, variant)) variants)
            ~rebuild:(fun children -> Pt.Node children)
      | Pt.Inode {length; proofs} ->
          in_list
            proofs
            ~variants_of:(fun (index, child) ->
              let+ variants = inode_variants child in
              List.map (fun variant -> (index, variant)) variants)
            ~rebuild:(fun proofs -> Pt.Inode {length; proofs})
      | Pt.Extender {length; segment; proof} ->
          let+ variants = inode_variants proof in
          List.map (fun proof -> Pt.Extender {length; segment; proof}) variants
      | Pt.Value _ | Pt.Blinded_value _ | Pt.Blinded_node _ -> return_nil
    in
    return (here @ inner)
  and inode_variants (tree : Pt.inode_tree) : Pt.inode_tree list Lwt.t =
    match tree with
    | Pt.Blinded_inode _ -> return_nil
    | Pt.Inode_values children ->
        in_list
          children
          ~variants_of:(fun (step, child) ->
            let+ variants = variants child in
            List.map (fun variant -> (step, variant)) variants)
          ~rebuild:(fun children -> Pt.Inode_values children)
    | Pt.Inode_tree {length; proofs} ->
        in_list
          proofs
          ~variants_of:(fun (index, child) ->
            let+ variants = inode_variants child in
            List.map (fun variant -> (index, variant)) variants)
          ~rebuild:(fun proofs -> Pt.Inode_tree {length; proofs})
    | Pt.Inode_extender {length; segment; proof} ->
        let+ variants = inode_variants proof in
        List.map
          (fun proof -> Pt.Inode_extender {length; segment; proof})
          variants
  in
  let+ states = variants proof.Ctx.Proof.state in
  List.map (fun state -> {proof with Ctx.Proof.state}) states

let manager ~source operation =
  Manager_operation
    {
      source;
      fee = Tez.zero;
      counter = Manager_counter.Internal_for_tests.of_int 1;
      operation;
      gas_limit = Gas.Arith.zero;
      storage_limit = Z.zero;
    }

(* A refutation Proof move, with the index proof of its
   inbox proof published by the same batch. *)
let refute_operation ?start ?(choice = Sc_rollup.Tick.initial) ~rollup ~source
    ~opponent ~level ~inclusion ~payloads_proof ~index_proof pvm_step :
    packed_operation =
  let proof =
    Sc_rollup.Inbox.Internal_for_tests.make_proof inclusion payloads_proof
  in
  let refute =
    manager
      ~source
      (Sc_rollup_refute
         {
           rollup;
           opponent;
           refutation =
             Sc_rollup.Game.Move
               {
                 choice;
                 step =
                   Proof
                     {
                       pvm_step;
                       input_proof =
                         Some
                           (Inbox_proof
                              {
                                level;
                                message_counter = Z.zero;
                                proof =
                                  Sc_rollup.Inbox.to_serialized_proof proof;
                              });
                     };
               };
         })
  in
  let add_messages =
    manager ~source (Sc_rollup_add_messages {messages = index_proof})
  in
  match start with
  | None ->
      Operation.pack
        {
          shell = {branch = Block_hash.zero};
          protocol_data =
            {contents = Cons (add_messages, Single refute); signature = None};
        }
  | Some refutation ->
      Operation.pack
        {
          shell = {branch = Block_hash.zero};
          protocol_data =
            {
              contents =
                Cons
                  ( manager
                      ~source
                      (Sc_rollup_refute {rollup; opponent; refutation}),
                    Cons (add_messages, Single refute) );
              signature = None;
            };
        }

(* Whether the detector notes a blinded read when the protocol PVM replays
   [pvm_step] on [input]. This is what the real tick does with the real input. *)
let reads_blinded_node ~input pvm_step =
  let open Lwt_syntax in
  let (module PVM) =
    Sc_rollup.Wasm_2_0_0PVM.protocol_implementation ~config:[]
  in
  match
    Data_encoding.Binary.of_string_opt
      PVM.proof_encoding
      (pvm_step : Sc_rollup.Proof.serialized :> string)
  with
  | None -> return_false
  | Some decoded ->
      let+ (), blinded =
        Tezos_context_sigs.Context.with_blinded_read_detection (fun () ->
            Lwt.catch
              (fun () ->
                let+ _ =
                  PVM.verify_proof
                    ~is_reveal_enabled:
                      Sc_rollup_helpers.is_reveal_enabled_default
                    input
                    decoded
                in
                ())
              (function
                | (Stack_overflow | Out_of_memory | Lwt.Canceled) as exn ->
                    Lwt.reraise exn
                | _exn -> Lwt.return_unit))
      in
      blinded

let serialize proof =
  match Sc_rollup.Proof.serialize_pvm_step ~pvm:(module Wasm) proof with
  | Ok serialized -> serialized
  | Error trace ->
      Test.fail "%a" pp_print_trace (Environment.wrap_tztrace trace)

let check_in_block block operation =
  let open Lwt_syntax in
  let* incremental = Incremental.begin_construction block in
  let* incremental = ok_or_fail ~__LOC__ incremental in
  let state =
    Plugin.Block_validation.init_block_validation_state
      (Incremental.validation_state incremental)
  in
  Plugin.Block_validation.check_block_operation state operation

let is_blinded_rejection = function
  | Error [Environment.Ecoproto_error (Sc_rollup.Proof.Sc_rollup_proof_check _)]
    ->
      true
  | _ -> false

let is_same_operation_rejection = function
  | Error
      [
        Environment.Ecoproto_error
          (Plugin.Block_validation
           .Sc_rollup_proof_on_game_started_in_same_operation
             _);
      ] ->
      true
  | _ -> false

let is_absent_game_rejection = function
  | Error
      [
        Environment.Ecoproto_error
          (Plugin.Block_validation.Sc_rollup_refute_move_on_absent_game _);
      ] ->
      true
  | _ -> false

let () =
  register_test
    ~title:
      "a blinded node read by an input tick is rejected by block validation"
  @@ fun () ->
  let* ( block,
         rollup,
         source,
         opponent,
         origination_level,
         chain_inbox,
         snapshot_inbox,
         levels ) =
    Lwt.bind (game_block ()) (ok_or_fail ~__LOC__)
  in
  let* node_inbox =
    Lwt.bind (node_inbox_of ~chain_inbox levels) (ok_or_fail ~__LOC__)
  in
  let snapshot = Sc_rollup.Inbox.take_snapshot snapshot_inbox in
  Check.is_true
    Sc_rollup.Inbox.(
      equal_history_proof
        (take_snapshot node_inbox.Sc_rollup_helpers.Node_inbox.inbox)
        snapshot)
    ~error_msg:"the node inbox differs from the inbox the game snapshots" ;
  let* level, input, honest, inclusion, payloads_proof, node_inbox =
    Lwt.bind
      (honest_second_step ~origination_level ~node_inbox ~snapshot)
      (ok_or_fail ~__LOC__)
  in
  let* index_proof =
    Lwt.bind
      (index_proof_messages ~node_inbox payloads_proof)
      (ok_or_fail ~__LOC__)
  in
  let operation proof =
    refute_operation
      ~rollup
      ~source
      ~opponent
      ~level
      ~inclusion
      ~payloads_proof
      ~index_proof
      (serialize proof)
  in
  (* Control: the honest proof of the same step is not rejected. *)
  let* honest_result = check_in_block block (operation honest) in
  Check.is_true
    (Result.is_ok honest_result)
    ~error_msg:"the honest proof of an input step was rejected" ;
  (* The blinded proofs the real tick notices, and that the replay without
     input does not. *)
  let* blinded = blindings honest in
  let* missed =
    Lwt_list.filter_s
      (fun proof ->
        let pvm_step = serialize proof in
        let* real = reads_blinded_node ~input:(Some input) pvm_step in
        let* without_input = reads_blinded_node ~input:None pvm_step in
        Lwt.return (real && not without_input))
      blinded
  in
  Log.info "blindings=%d missed=%d" (List.length blinded) (List.length missed) ;
  Check.is_true
    (missed <> [])
    ~error_msg:"no blinding is read by the input tick alone: nothing to test" ;
  let* accepted =
    Lwt_list.filter_s
      (fun proof ->
        let* result = check_in_block block (operation proof) in
        if is_blinded_rejection result then Lwt.return_false
        else if Result.is_ok result then Lwt.return_true
        else Test.fail "a blinded proof was rejected for another reason")
      missed
  in
  Check.((List.length accepted = 0) int)
    ~error_msg:"%L of the blinded proofs read by the input tick were accepted" ;
  unit

let () =
  register_test
    ~title:
      "a game can start and receive a proof on its final section in one \
       manager batch"
  @@ fun () ->
  let defender_ticks = 3000L in
  let choice = Sc_rollup.Tick.of_z (Z.of_int64 defender_ticks) in
  let* ( before_start,
         start_refutation,
         after_start,
         rollup,
         source,
         opponent,
         origination_level,
         chain_inbox,
         snapshot_inbox,
         levels ) =
    Lwt.bind
      (game_block_with_start ~opponent_ticks:defender_ticks ())
      (ok_or_fail ~__LOC__)
  in
  let* node_inbox =
    Lwt.bind (node_inbox_of ~chain_inbox levels) (ok_or_fail ~__LOC__)
  in
  let snapshot = Sc_rollup.Inbox.take_snapshot snapshot_inbox in
  let* level, input, honest, inclusion, payloads_proof, node_inbox =
    Lwt.bind
      (honest_second_step ~origination_level ~node_inbox ~snapshot)
      (ok_or_fail ~__LOC__)
  in
  let* index_proof =
    Lwt.bind
      (index_proof_messages ~node_inbox payloads_proof)
      (ok_or_fail ~__LOC__)
  in
  let* candidates = blindings honest in
  let* candidates =
    Lwt_list.filter_s
      (fun proof -> reads_blinded_node ~input:(Some input) (serialize proof))
      candidates
  in
  let blinded =
    match candidates with
    | proof :: _ -> proof
    | [] -> Test.fail "no blinded proof reaches the disputed input tick"
  in
  let move ?start proof =
    refute_operation
      ?start
      ~choice
      ~rollup
      ~source
      ~opponent
      ~level
      ~inclusion
      ~payloads_proof
      ~index_proof
      (serialize proof)
  in
  let* existing_game = check_in_block after_start (move blinded) in
  Check.is_true
    (is_blinded_rejection existing_game)
    ~error_msg:"control failed: the existing game did not reject the blinding" ;
  let* same_batch =
    check_in_block before_start (move ~start:start_refutation blinded)
  in
  (* The plugin rejects a proof on a game the same batch opens: the
     start-of-block context does not hold it, so it cannot be replayed. *)
  Check.is_true
    (is_same_operation_rejection same_batch)
    ~error_msg:
      "the plugin did not reject a proof on a game opened in the same batch" ;

  (* A proof in another operation than the [Start]: the game this block opens
     is not in the start-of-block context either, so the proof is rejected. *)
  let* other_operation = check_in_block before_start (move blinded) in
  Check.is_true
    (is_absent_game_rejection other_operation)
    ~error_msg:
      "the plugin did not reject a proof on a game absent at block start" ;

  (* Apply the same proof through the protocol, including its inbox proof.
     This input tick does not match the chosen terminal tick, so the resulting
     Final_move shows that the batch is possible, not that it wins. *)
  let player = Contract.Implicit source in
  let* start_operation =
    Lwt.bind
      (Op.sc_rollup_refute
         (B before_start)
         player
         rollup
         opponent
         start_refutation)
      (ok_or_fail ~__LOC__)
  in
  let* add_messages_operation =
    Lwt.bind
      (Op.sc_rollup_add_messages (B before_start) player index_proof)
      (ok_or_fail ~__LOC__)
  in
  let inbox_proof =
    Sc_rollup.Inbox.Internal_for_tests.make_proof inclusion payloads_proof
  in
  let proof_move =
    Sc_rollup.Game.Move
      {
        choice;
        step =
          Proof
            {
              pvm_step = serialize blinded;
              input_proof =
                Some
                  (Inbox_proof
                     {
                       level;
                       message_counter = Z.zero;
                       proof = Sc_rollup.Inbox.to_serialized_proof inbox_proof;
                     });
            };
      }
  in
  let* move_operation =
    Lwt.bind
      (Op.sc_rollup_refute (B before_start) player rollup opponent proof_move)
      (ok_or_fail ~__LOC__)
  in
  let* batch =
    Lwt.bind
      (Op.batch_operations
         ~recompute_counters:true
         ~source:player
         (B before_start)
         [start_operation; add_messages_operation; move_operation])
      (ok_or_fail ~__LOC__)
  in
  let* incremental =
    Lwt.bind (Incremental.begin_construction before_start) (ok_or_fail ~__LOC__)
  in
  let* incremental =
    Lwt.bind (Incremental.add_operation incremental batch) (ok_or_fail ~__LOC__)
  in
  let* games =
    Lwt.bind
      (Context.Sc_rollup.ongoing_games_for_staker (I incremental) rollup source)
      (ok_or_fail ~__LOC__)
  in
  (match games with
  | [(game, _, _)] -> (
      match game.Sc_rollup.Game.game_state with
      | Sc_rollup.Game.Final_move _ -> ()
      | _ -> Test.fail "the blinded proof unexpectedly resolved the game")
  | _ -> Test.fail "expected one ongoing game after the first proof move") ;
  unit
