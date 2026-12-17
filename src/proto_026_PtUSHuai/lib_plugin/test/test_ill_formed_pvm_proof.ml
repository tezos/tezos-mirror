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
                  -- --file test_ill_formed_pvm_proof.ml
    Subject:      Refutation Proof moves and outbox executions whose PVM proof
                  is an ill-formed tree proof are found by the mempool filter
                  (any PVM) and by block validation (the PVM of the rollup).
*)

open Alpha_context

let register_test =
  Helpers.register_test
    ~__FILE__
    ~file_title:"ill_formed_pvm_proof"
    ~file_tags:["sc_rollup"; "refutation"; "outbox"; "proof"]
    ~additional_tags:[]

let ok_or_fail ~__LOC__ = function
  | Ok x -> Lwt.return x
  | Error trace -> Test.fail ~__LOC__ "%a" pp_print_trace trace

let of_hex hex =
  Data_encoding.Json.destruct Data_encoding.(string' Hex) (`String hex)

let zero_hash = String.concat "" (Stdlib.List.init 32 (fun _ -> "00"))

(* A WASM PVM tree proof whose state is a stable root extender,

     Extender {length = 1; segment = [0]; proof = Blinded_inode 0}

   which is not well-formed. See
   [malicious_dangling_hash_pvm_step] in [tezt/tests/sc_rollup.ml]. *)
let poisoned_tree_proof =
  String.concat "" ["03"; "0002"; zero_hash; zero_hash; "d8010140c0"; zero_hash]

let poisoned_pvm_step =
  Data_encoding.Json.destruct
    Sc_rollup.Proof.serialized_encoding
    (`String poisoned_tree_proof)

(* The proof must survive the codec round trip so the plugin can reject
   the empty extender segment. *)
let empty_extender_pvm_step () =
  let open Tezos_context_sigs.Context.Proof_types in
  let module E =
    Tezos_context_merkle_proof_encoding.Merkle_proof_encoding.V2.Tree2
  in
  let hash = Context_hash.zero in
  let proof =
    {
      version = 3;
      before = `Node hash;
      after = `Node hash;
      state =
        Extender
          {
            length = 3;
            segment = [];
            proof =
              Inode_tree
                {
                  length = 2;
                  proofs =
                    [
                      (0, Inode_values [("s", Value (Bytes.of_string "evil"))]);
                      (1, Inode_values [("s", Blinded_value hash)]);
                    ];
                };
          };
    }
  in
  let bytes = Data_encoding.Binary.to_bytes_exn E.tree_proof_encoding proof in
  let decoded =
    match Data_encoding.Binary.of_bytes_opt E.tree_proof_encoding bytes with
    | Some decoded -> decoded
    | None -> Test.fail "empty extender proof does not decode"
  in
  if decoded <> proof then
    Test.fail "empty extender proof changed after encoding" ;
  Check.((E.well_formed_tree_proof decoded = false) bool)
    ~error_msg:"expected the plugin to reject the empty extender proof" ;
  let hex = Hex.(show (of_bytes bytes)) in
  Data_encoding.Json.destruct Sc_rollup.Proof.serialized_encoding (`String hex)

(* The same tree proof, followed by a well-formed output: outbox level 0,
   message index 0 and an empty [Atomic_transaction_batch]. *)
let poisoned_output_proof =
  of_hex
    (String.concat "" [poisoned_tree_proof; "00000000"; "00"; "00"; "00000000"])

(* A PVM step the arith PVM decodes. *)
let arith_pvm_step () =
  let open Lwt_result_wrap_syntax in
  let module Arith_pvm = Sc_rollup_helpers.Arith_pvm in
  let empty = Arith_pvm.make_empty_state () in
  let*! state = Arith_pvm.initial_state ~empty in
  let*! state = Arith_pvm.install_boot_sector state "" in
  let*@ pvm_step =
    Arith_pvm.produce_proof
      (Arith_pvm.make_empty_context ())
      ~is_reveal_enabled:Sc_rollup_helpers.is_reveal_enabled_default
      (Some (Sc_rollup_helpers.make_external_input "c4c4"))
      state
  in
  let*?@ pvm_step =
    Sc_rollup.Proof.serialize_pvm_step ~pvm:(module Arith_pvm) pvm_step
  in
  return pvm_step

let manager operation =
  Manager_operation
    {
      source = Signature.Public_key_hash.zero;
      fee = Tez.zero;
      counter = Manager_counter.Internal_for_tests.of_int 1;
      operation;
      gas_limit = Gas.Arith.zero;
      storage_limit = Z.zero;
    }

let refute ?(rollup = Sc_rollup.Address.zero) pvm_step =
  manager
    (Sc_rollup_refute
       {
         rollup;
         opponent = Signature.Public_key_hash.zero;
         refutation =
           Sc_rollup.Game.Move
             {
               choice = Sc_rollup.Tick.initial;
               step = Proof {pvm_step; input_proof = None};
             };
       })

let execute_outbox ?(rollup = Sc_rollup.Address.zero) output_proof =
  manager
    (Sc_rollup_execute_outbox_message
       {
         rollup;
         cemented_commitment = Sc_rollup.Commitment.Hash.zero;
         output_proof;
       })

let pack contents : packed_operation =
  Operation.pack
    {
      shell = {branch = Block_hash.zero};
      protocol_data = {contents; signature = None};
    }

let error_name = function
  | Some (Plugin.Block_validation.Sc_rollup_ill_formed_pvm_proof _) ->
      "ill-formed"
  | Some _ -> "other error"
  | None -> "accepted"

let check_any_kind ~__LOC__ expected operation =
  let found =
    error_name
      (Plugin.Block_validation.find_ill_formed_pvm_proof_any_kind operation)
  in
  Check.((found = expected) string)
    ~error_msg:(__LOC__ ^ ": expected %R, got %L")

let () =
  register_test ~title:"the mempool filter finds ill-formed PVM proofs"
  @@ fun () ->
  let* arith_pvm_step = Lwt.bind (arith_pvm_step ()) (ok_or_fail ~__LOC__) in
  check_any_kind ~__LOC__ "accepted" (pack (Single (refute arith_pvm_step))) ;
  check_any_kind
    ~__LOC__
    "ill-formed"
    (pack (Single (refute poisoned_pvm_step))) ;
  check_any_kind
    ~__LOC__
    "ill-formed"
    (pack (Single (execute_outbox poisoned_output_proof))) ;

  (* Any proof of a batch is checked, not only the first one. *)
  check_any_kind
    ~__LOC__
    "ill-formed"
    (pack (Cons (refute arith_pvm_step, Single (refute poisoned_pvm_step)))) ;
  unit

(* A block in which an arith rollup exists. *)
let arith_rollup_block () =
  let open Lwt_result_syntax in
  let* block, originator =
    Context.init_with_constants1
      {
        Context.default_test_constants with
        consensus_threshold_size = 0;
        sc_rollup =
          {
            Context.default_test_constants.sc_rollup with
            arith_pvm_enable = true;
          };
      }
  in
  let* origination, rollup =
    Sc_rollup_helpers.origination_op
      (B block)
      originator
      Sc_rollup.Kind.Example_arith
  in
  let* block = Block.bake ~operation:origination block in
  return (block, rollup)

let check_in_block ~__LOC__ block expected operation =
  let open Lwt_syntax in
  let* incremental = Incremental.begin_construction block in
  let* incremental = ok_or_fail ~__LOC__ incremental in
  let state =
    Plugin.Block_validation.init_block_validation_state
      (Incremental.validation_state incremental)
  in
  let+ result = Plugin.Block_validation.check_block_operation state operation in
  let found =
    match result with
    | Ok _ -> "accepted"
    | Error
        [
          Environment.Ecoproto_error
            (Plugin.Block_validation.Sc_rollup_ill_formed_pvm_proof _);
        ] ->
        "ill-formed"
    | Error _ -> "other error"
  in
  Check.((found = expected) string)
    ~error_msg:(__LOC__ ^ ": expected %R, got %L")

let () =
  register_test
    ~title:"block validation checks PVM proofs against the PVM of the rollup"
  @@ fun () ->
  let* block, rollup = Lwt.bind (arith_rollup_block ()) (ok_or_fail ~__LOC__) in
  let* arith_pvm_step = Lwt.bind (arith_pvm_step ()) (ok_or_fail ~__LOC__) in
  let* () =
    check_in_block
      ~__LOC__
      block
      "accepted"
      (pack (Single (refute ~rollup arith_pvm_step)))
  in
  let* () =
    check_in_block
      ~__LOC__
      block
      "ill-formed"
      (pack (Single (refute ~rollup poisoned_pvm_step)))
  in
  let* () =
    check_in_block
      ~__LOC__
      block
      "ill-formed"
      (pack (Single (execute_outbox ~rollup poisoned_output_proof)))
  in

  (* A rollup missing from the context is left to the protocol to reject. *)
  check_in_block
    ~__LOC__
    block
    "accepted"
    (pack (Single (refute poisoned_pvm_step)))

let () =
  register_test ~title:"plugin rejects proofs with an empty extender segment"
  @@ fun () ->
  let* block, rollup = Lwt.bind (arith_rollup_block ()) (ok_or_fail ~__LOC__) in
  let* honest_step = Lwt.bind (arith_pvm_step ()) (ok_or_fail ~__LOC__) in
  let empty_extender_step = empty_extender_pvm_step () in
  let operation step = pack (Single (refute ~rollup step)) in
  check_any_kind ~__LOC__ "accepted" (operation honest_step) ;
  check_any_kind ~__LOC__ "ill-formed" (operation poisoned_pvm_step) ;
  check_any_kind ~__LOC__ "ill-formed" (operation empty_extender_step) ;
  let* () = check_in_block ~__LOC__ block "accepted" (operation honest_step) in
  let* () =
    check_in_block ~__LOC__ block "ill-formed" (operation poisoned_pvm_step)
  in
  check_in_block ~__LOC__ block "ill-formed" (operation empty_extender_step)
