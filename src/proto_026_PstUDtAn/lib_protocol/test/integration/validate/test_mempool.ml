(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2022 Nomadic Labs <contact@nomadic-labs.com>                *)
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

(** Testing
    -------
    Component:    Protocol
    Invocation:   dune exec src/proto_026_PstUDtAn/lib_protocol/test/integration/validate/main.exe \
                  -- --file test_mempool.ml
    Subject:      Integration > Validate > Mempool mode
*)

open Protocol
open Alpha_context
module Mempool = Mempool_validation

let register_test =
  Tezt_helpers.register_test_es ~__FILE__ ~file_tags:["validation"; "mempool"]

let extract_values ctxt (b : Block.t) =
  let predecessor_level =
    Level.from_raw ctxt (Raw_level.of_int32_exn b.header.shell.level)
  in
  let fitness =
    Fitness.from_raw b.header.shell.fitness |> function
    | Ok v -> v
    | Error _ -> assert false
  in
  let predecessor_round = Fitness.round fitness in
  let predecessor_hash = b.header.shell.predecessor in
  (predecessor_level, predecessor_round, predecessor_hash)

let op_with_hash op = (Operation.hash_packed op, op)

let expect_ok_added ~__LOC__ x =
  match x with
  | Ok (mempool, Mempool.Added) -> mempool
  | _ -> Format.kasprintf Stdlib.failwith "%s: expected added" __LOC__

let expect_conflict ~__LOC__ x =
  match (x : ('a, Mempool.add_error) result) with
  | Error (Add_conflict _) -> ()
  | _ -> Format.kasprintf Stdlib.failwith "%s: expected conflict" __LOC__

let expect_conflict_handled ~__LOC__ kind x =
  match (x : (Mempool.t * Mempool.add_result, Mempool.add_error) result) with
  | Ok (mempool, kind') when kind = kind' -> mempool
  | _ ->
      Format.kasprintf Stdlib.failwith "%s: expected handled conflict" __LOC__

let handler_always_keep ~existing_operation:_ ~new_operation:_ = `Keep

let handler_always_replace ~existing_operation:_ ~new_operation:_ = `Replace

let assert_empty_mempool ~__LOC__ mempool =
  let operations = Mempool.operations mempool in
  Assert.equal_bool
    ~loc:__LOC__
    true
    (Environment.Operation_hash.Map.is_empty operations)

let assert_operation_present_in_mempool ~__LOC__ mempool ophl =
  let operations = Mempool.operations mempool in
  let resulting_mempool_operations =
    Environment.Operation_hash.Map.bindings operations
    |> List.map fst
    |> List.sort Operation_hash.compare
  in
  let expected_operations = List.sort Operation_hash.compare ophl in
  Assert.assert_equal_list
    ~loc:__LOC__
    Operation_hash.equal
    "operations present in mempool"
    Operation_hash.pp
    resulting_mempool_operations
    expected_operations

let test_simple () =
  let open Lwt_result_syntax in
  let* block, (c1, c2) = Context.init2 () in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let vs, mempool =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  let* op1 = Op.transaction (B block) c1 c2 Tez.one_cent in
  let op1 = op_with_hash op1 in
  let* op1' = Op.transaction (B block) c1 c2 Tez.one in
  let op1' = op_with_hash op1' in
  let* op2 = Op.transaction (B block) c2 c1 Tez.one in
  let op2 = op_with_hash op2 in
  let*! res = Mempool.add_operation vs mempool op1 in
  let mempool = expect_ok_added ~__LOC__ res in
  let*! res = Mempool.add_operation vs mempool op2 in
  let mempool = expect_ok_added ~__LOC__ res in
  let*! res = Mempool.add_operation vs mempool op1' in
  let () = expect_conflict ~__LOC__ res in
  return_unit

let test_imcompatible_mempool () =
  let open Lwt_result_syntax in
  let* block, _ = Context.init1 ~consensus_threshold_size:0 () in
  let* block = Block.bake block in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let (_vs : Mempool.validation_info), mempool1 =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  (* Create a second mempool on a different block *)
  let* block2 = Block.bake block in
  let* ctxt2 =
    let+ incr = Incremental.begin_construction block2 in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash2 =
    extract_values ctxt2 block2
  in
  let (_vs : Mempool.validation_info), mempool2 =
    Mempool.init
      ctxt2
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash:predecessor_hash2
  in
  let () =
    match Mempool.merge mempool1 mempool2 with
    | Error Mempool.Incompatible_mempool -> ()
    | Error (Merge_conflict _) ->
        Format.kasprintf
          Stdlib.failwith
          "%s: expected incompatible mempool"
          __LOC__
    | Ok _ -> Format.kasprintf Stdlib.failwith "%s: expected conflict" __LOC__
  in
  return_unit

let test_merge () =
  let open Lwt_result_syntax in
  let* block, (c1, c2) = Context.init2 () in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let vs, mempool_i =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  (* Build two mempool with a conflicting operation and check that the
     merge fails and succeeds when a conflict handler is provided *)
  let* op1 = Op.transaction (B block) c1 c2 Tez.one_cent in
  let op1 = op_with_hash op1 in
  let* op2 = Op.transaction (B block) c2 c1 Tez.one in
  let op2 = op_with_hash op2 in
  let*! res = Mempool.add_operation vs mempool_i op1 in
  let mempool1 = expect_ok_added ~__LOC__ res in
  let*! res = Mempool.add_operation vs mempool_i op2 in
  let mempool2 = expect_ok_added ~__LOC__ res in
  let merged_non_conflicting_mempool =
    match Mempool.merge mempool1 mempool2 with
    | Ok mempool -> mempool
    | _ ->
        Format.kasprintf Stdlib.failwith "%s: expected succesful merge" __LOC__
  in
  let* op1' = Op.transaction (B block) c1 c2 Tez.one in
  let op1' = op_with_hash op1' in
  let*! res = Mempool.add_operation vs mempool_i op1' in
  let mempool3 = expect_ok_added ~__LOC__ res in
  let*! res = Mempool.add_operation vs mempool3 op2 in
  let mempool3 = expect_ok_added ~__LOC__ res in
  let () =
    match Mempool.merge merged_non_conflicting_mempool mempool3 with
    | Error (Merge_conflict _) -> ()
    | _ -> Format.kasprintf Stdlib.failwith "%s: expected conflict" __LOC__
  in
  let merged_mempool_replace =
    match
      Mempool.merge
        ~conflict_handler:handler_always_replace
        merged_non_conflicting_mempool
        mempool3
    with
    | Ok mempool -> mempool
    | _ ->
        Format.kasprintf Stdlib.failwith "%s: expected succesful merge" __LOC__
  in
  let* () =
    assert_operation_present_in_mempool
      ~__LOC__
      merged_mempool_replace
      (List.map fst [op1'; op2])
  in
  let merged_mempool_keep =
    match
      Mempool.merge
        ~conflict_handler:handler_always_keep
        merged_non_conflicting_mempool
        mempool3
    with
    | Ok mempool -> mempool
    | _ ->
        Format.kasprintf Stdlib.failwith "%s: expected succesful merge" __LOC__
  in
  let* () =
    assert_operation_present_in_mempool
      ~__LOC__
      merged_mempool_keep
      (List.map fst [op1; op2])
  in
  (* Check that merging a mempool with itself is a success and returns
     the identity *)
  let* () =
    match Mempool.merge mempool1 mempool1 with
    | Ok mempool ->
        let expected_operations =
          Environment.Operation_hash.Map.bindings (Mempool.operations mempool1)
          |> List.map fst
        in
        assert_operation_present_in_mempool ~__LOC__ mempool expected_operations
    | Error _ -> assert false
  in
  return_unit

let test_add_invalid_operation () =
  let open Lwt_result_syntax in
  let* block, c1 = Context.init1 () in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let vs, mempool_i =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  let* op1 = Op.transaction (B block) c1 c1 ~gas_limit:Zero Tez.one_cent in
  let op1 = op_with_hash op1 in
  let*! res = Mempool.add_operation vs mempool_i op1 in
  match res with
  | Error (Mempool.Validation_error _) -> return_unit
  | Error _ -> Stdlib.failwith "unexpected error"
  | Ok _ -> Stdlib.failwith "unexpected success"

let test_add_and_replace () =
  let open Lwt_result_syntax in
  let* block, (c1, c2) = Context.init2 () in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let info, mempool_i =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  (* Try adding a conflicting operation using both handler strategy *)
  let* op1 = Op.transaction (B block) c1 c2 Tez.one_cent in
  let op1 = op_with_hash op1 in
  let* op1' = Op.transaction (B block) c1 c2 Tez.one in
  let op1' = op_with_hash op1' in
  let*! res = Mempool.add_operation info mempool_i op1 in
  let mempool = expect_ok_added ~__LOC__ res in
  let*! res = Mempool.add_operation info mempool op1' in
  let () = expect_conflict ~__LOC__ res in
  let*! res =
    Mempool.add_operation
      ~conflict_handler:handler_always_keep
      info
      mempool
      op1'
  in
  let final_mempool = expect_conflict_handled ~__LOC__ Unchanged res in
  let* () =
    assert_operation_present_in_mempool ~__LOC__ final_mempool [fst op1]
  in
  let*! res =
    Mempool.add_operation
      ~conflict_handler:handler_always_replace
      info
      mempool
      op1'
  in
  let final_mempool =
    expect_conflict_handled ~__LOC__ (Replaced {removed = fst op1}) res
  in
  let* () =
    assert_operation_present_in_mempool ~__LOC__ final_mempool [fst op1']
  in
  return_unit

let test_remove_operation () =
  let open Lwt_result_syntax in
  let* block, (c1, c2) = Context.init2 () in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let info, mempool_i =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  let* op1 = Op.transaction (B block) c1 c2 Tez.one_cent in
  let op1 = op_with_hash op1 in
  let* op2 = Op.transaction (B block) c1 c2 Tez.one in
  let op2 = op_with_hash op2 in
  (* Add one operation to the mempoolg *)
  let*! res = Mempool.add_operation info mempool_i op1 in
  let mempool = expect_ok_added ~__LOC__ res in
  let* () = assert_operation_present_in_mempool ~__LOC__ mempool [fst op1] in
  (* Try removing unknown operation and check that the mempool is unchanged *)
  let mempool = Mempool.remove_operation mempool (fst op2) in
  let* () = assert_operation_present_in_mempool ~__LOC__ mempool [fst op1] in
  (* Try removing known operation and ensure that the mempool is empty  *)
  let empty_mempool = Mempool.remove_operation mempool (fst op1) in
  assert_empty_mempool ~__LOC__ empty_mempool

(* ------------------------------------------------------------------------
   Double baking evidence: conflict key symmetry.

   [Validate] indexes double baking conflicts by a (level, round) pair.
   The round always comes from the fitness of the first denounced header,
   but the level comes from that same fitness in the conflict check and in
   [add], and from the shell header in [remove].

   Nothing ties the two levels together: [check_double_baking_evidence]
   compares the shell levels of the two headers to each other and the
   rounds carried by their fitnesses to each other, but never a shell
   level to a fitness level. A header whose fitness disagrees with its
   shell level is therefore valid evidence.

   Such a header can only be produced by the accused delegate itself,
   since the fitness lies in the shell header covered by the block
   signature.
   ------------------------------------------------------------------------ *)

let fitness_exn (bh : Block_header.block_header) =
  Fitness.from_raw bh.shell.fitness |> function
  | Ok fitness -> fitness
  | Error _ -> assert false

(** [reforge_with_fitness_level ~level ~signer bh] rewrites the level
    carried by the fitness of [bh] into [level], leaves the shell level
    untouched, and signs the result with [signer]. *)
let reforge_with_fitness_level ~level ~signer (bh : Block_header.block_header) =
  let open Lwt_result_syntax in
  let fitness = fitness_exn bh in
  let fitness =
    Fitness.create
      ~level
      ~locked_round:(Fitness.locked_round fitness)
      ~predecessor_round:(Fitness.predecessor_round fitness)
      ~round:(Fitness.round fitness)
    |> function
    | Ok fitness -> fitness
    | Error _ -> assert false
  in
  let shell =
    Tezos_base.Block_header.{bh.shell with fitness = Fitness.to_raw fitness}
  in
  let contents = bh.protocol_data.contents in
  let+ signer = Account.find signer in
  let signature =
    Signature.sign
      ~watermark:Block_header.(to_watermark (Block_header Chain_id.zero))
      signer.Account.sk
      (Data_encoding.Binary.to_bytes_exn
         Block_header.unsigned_encoding
         (shell, contents))
  in
  Block_header.{shell; protocol_data = {contents; signature}}

(** Builds the evidence denouncing [bh1] and [bh2], ordering them as
    [check_double_baking_evidence] requires. *)
let double_baking ctxt bh1 bh2 =
  let bh1, bh2 =
    if Block_hash.compare (Block_header.hash bh1) (Block_header.hash bh2) < 0
    then (bh1, bh2)
    else (bh2, bh1)
  in
  op_with_hash (Op.double_baking ctxt bh1 bh2)

(** Bakes a block on top of [block] by [baker], carrying a transfer of
    [amount] so that distinct amounts yield distinct blocks at the same
    level and round. *)
let bake_fork ~baker ~amount (src, dst) block =
  let open Lwt_result_syntax in
  let* operation = Op.transaction (B block) src dst amount in
  Block.bake ~policy:(Block.By_account baker) ~operation block

(** Sets up an empty mempool along with three blocks baked by a single
    delegate on top of the mempool's predecessor, hence all at the same
    level and round. Also returns [reforge ~level_offset bh], which
    restates the fitness of [bh] as being [level_offset] levels further
    along than the shell level the three blocks share. *)
let init_forks () =
  let open Lwt_result_syntax in
  let* block, (c1, c2) = Context.init2 ~consensus_threshold_size:0 () in
  let* baker, _ = Context.get_first_different_bakers (B block) in
  let* fork_a = bake_fork ~baker ~amount:Tez.one_mutez (c1, c2) block in
  let* fork_b =
    bake_fork ~baker ~amount:(Tez.mul_exn Tez.one_mutez 2) (c1, c2) block
  in
  let* fork_c =
    bake_fork ~baker ~amount:(Tez.mul_exn Tez.one_mutez 3) (c1, c2) block
  in
  (* The delegate signs its own reforged headers with its consensus key. *)
  let* signer =
    let+ producer = Block.block_producer fork_a in
    producer.Consensus_key.consensus_pkh
  in
  let shell_level = fork_a.header.shell.level in
  let reforge ~level_offset bh =
    let level =
      Raw_level.of_int32_exn (Int32.add shell_level (Int32.of_int level_offset))
    in
    reforge_with_fitness_level ~level ~signer bh
  in
  let* ctxt =
    let+ incr = Incremental.begin_construction block in
    Incremental.alpha_ctxt incr
  in
  let predecessor_level, predecessor_round, predecessor_hash =
    extract_values ctxt block
  in
  let info, mempool =
    Mempool.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash
  in
  let headers =
    (fork_a.Block.header, fork_b.Block.header, fork_c.Block.header)
  in
  return (block, info, mempool, headers, reforge)

(** Removing a double baking evidence must clear its conflict entry.

    When the evidence's fitness level differs from its shell level, the
    entry is added under the fitness level but deleted under the shell
    level, so it outlives the operation. The next evidence sharing that
    entry resolves a hash that is no longer in the mempool, and
    [Mempool_validation.add_valid_operation] hits [assert false] while
    fetching the operation to hand over to the conflict handler. *)
let test_double_baking_evidence_removal_leaves_no_ghost () =
  let open Lwt_result_syntax in
  let* block, info, mempool, (bh_a, bh_b, bh_c), reforge = init_forks () in
  (* All three headers announce the same level in their fitness, one past
     the level they were baked at, so every evidence built out of them
     shares a single conflict entry. *)
  let* bh_a = reforge ~level_offset:1 bh_a in
  let* bh_b = reforge ~level_offset:1 bh_b in
  let* bh_c = reforge ~level_offset:1 bh_c in
  let op1 = double_baking (B block) bh_a bh_b in
  let*! res = Mempool.add_operation info mempool op1 in
  let mempool = expect_ok_added ~__LOC__ res in
  let* () = assert_operation_present_in_mempool ~__LOC__ mempool [fst op1] in
  (* The removal path the shell takes when its bounding evicts an
     operation from a full mempool. *)
  let mempool = Mempool.remove_operation mempool (fst op1) in
  let* () = assert_empty_mempool ~__LOC__ mempool in
  (* A second evidence landing on the entry the first one left behind.
     The conflict handler is what the shell always supplies, and reaching
     it is what forces the stale hash to be resolved. *)
  let op2 = double_baking (B block) bh_a bh_c in
  let*! res =
    Mempool.add_operation
      ~conflict_handler:handler_always_replace
      info
      mempool
      op2
  in
  let mempool = expect_ok_added ~__LOC__ res in
  assert_operation_present_in_mempool ~__LOC__ mempool [fst op2]

(** Two evidences denouncing the same misbehaviour must conflict.

    Only one of them can ever be applied: they accuse the same delegate of
    the same misbehaviour, identified by the shell level of the denounced
    header and the round of its fitness. Keying the conflict map on the
    fitness level instead lets a delegate fill the mempool with unbounded
    many equivalent denunciations of a single misbehaviour, each carrying
    a different announced level. *)
let test_equivalent_double_baking_evidences_conflict () =
  let open Lwt_result_syntax in
  let* block, info, mempool, (bh_a, bh_b, bh_c), reforge = init_forks () in
  let* bh_a1 = reforge ~level_offset:1 bh_a in
  let* bh_b1 = reforge ~level_offset:1 bh_b in
  let op1 = double_baking (B block) bh_a1 bh_b1 in
  let*! res = Mempool.add_operation info mempool op1 in
  let mempool = expect_ok_added ~__LOC__ res in
  (* Same shell level, same round, same delegate as [op1]: the very same
     misbehaviour, announced one level further along. *)
  let* bh_a2 = reforge ~level_offset:2 bh_a in
  let* bh_c2 = reforge ~level_offset:2 bh_c in
  let op2 = double_baking (B block) bh_a2 bh_c2 in
  let*! res = Mempool.add_operation info mempool op2 in
  let () = expect_conflict ~__LOC__ res in
  assert_operation_present_in_mempool ~__LOC__ mempool [fst op1]

let () =
  List.iter
    (fun (title, f) -> register_test ~title f)
    [
      ("simple", test_simple);
      ("incompatible mempool", test_imcompatible_mempool);
      ("merge", test_merge);
      ("adding invalid operation", test_add_invalid_operation);
      ("adding operation with conflict handler", test_add_and_replace);
      ("remove operations", test_remove_operation);
      ( "double baking evidence removal leaves no conflict ghost",
        test_double_baking_evidence_removal_leaves_no_ghost );
      ( "equivalent double baking evidences conflict",
        test_equivalent_double_baking_evidences_conflict );
    ]
