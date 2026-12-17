(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Lib_scoru_wasm refutation proof verification (BB-210)
    Invocation:   dune exec src/lib_scoru_wasm/test/main.exe -- \
                  --file test_bb210_blinded_proof.ml
    Subject:      A refutation proof that blinds a durable value the disputed
                  tick reads verifies into a committed [Stuck] different from
                  the honest stop -- so, against an unmitigated L1, it wins the
                  game. This test forges exactly such a proof by driving a real
                  WASM PVM to a boot tick, producing the honest tree proof of
                  that tick, and blinding the swallowed leaf; then it asserts
                  the three discriminating facts the plugin mitigation rests on:
                  (a) the forged proof verifies with a Stuck stop (the bug),
                  (b) verifying it under [with_blinded_read_detection] flags the
                      blinded read (the node-side plugin rejection), and
                  (c) the honest proof is not flagged (no false positive).
*)

open Tezos_scoru_wasm
open Tztest_helper
module Context = Tezos_context_memory.Context_binary
module P = Context.Proof

(* The default in-memory PVM: [Wasm_vm] with [make_empty_nds = None] over
   [Context_binary] -- the mainnet-faithful machine (NDS not activated on
   chain for live 026), and the exact one the rollup node's [Blind_proof]
   forges against. Its [compute_step] reads durable storage lazily, so a read
   that reaches a blinded proof node happens inside the step and is swallowed
   there -- which is what BB-210 exploits. *)
module Pvm = Wasm_utils.Wasm

(* A minimal, valid kernel. Its body is irrelevant: the subject is the durable
   reads the PVM performs while booting it. *)
let kernel =
  {|
(module
 (memory 1)
 (export "mem" (memory 0))
 (func (export "kernel_run") nop))
|}

let wasm_entrypoint = Constants.wasm_entrypoint

(* ------------------------------------------------------------------------ *)
(* Proof forging (the reporter's PoC approach, identical to the rollup
   node's test-only [Blind_proof], but kept here on the live proof tree so no
   serialization round-trip is needed). *)

(* Irmin contents hash of a value, as a context hash: a [Blinded_value]
   carrying it has the same Merkle hash as the [Value], so blinding preserves
   the proof's [before]. *)
let hash_value (v : bytes) : Context_hash.t =
  let module CH = Tezos_context_encoding.Context.Hash in
  let module C = Tezos_context_encoding.Context.Schema.Contents in
  let module H = Irmin.Hash.Typed (CH) (C) in
  CH.to_context_hash (H.hash v)

let count_values tree =
  let n = ref 0 in
  let rec walk_tree = function
    | P.Value _ -> incr n
    | P.Node xs -> List.iter (fun (_, t) -> walk_tree t) xs
    | P.Inode inode -> List.iter (fun (_, t) -> walk_inode t) inode.P.proofs
    | P.Extender e -> walk_inode e.P.proof
    | P.Blinded_value _ | P.Blinded_node _ -> ()
  and walk_inode = function
    | P.Blinded_inode _ -> ()
    | P.Inode_values xs -> List.iter (fun (_, t) -> walk_tree t) xs
    | P.Inode_tree inode ->
        List.iter (fun (_, t) -> walk_inode t) inode.P.proofs
    | P.Inode_extender e -> walk_inode e.P.proof
  in
  walk_tree tree ;
  !n

let blind_nth n tree =
  let i = ref 0 in
  let rec walk_tree = function
    | P.Value v ->
        let k = !i in
        incr i ;
        if k = n then P.Blinded_value (hash_value v) else P.Value v
    | P.Node xs -> P.Node (List.map (fun (s, t) -> (s, walk_tree t)) xs)
    | P.Inode inode ->
        P.Inode
          {
            inode with
            P.proofs =
              List.map (fun (ix, t) -> (ix, walk_inode t)) inode.P.proofs;
          }
    | P.Extender e -> P.Extender {e with P.proof = walk_inode e.P.proof}
    | (P.Blinded_value _ | P.Blinded_node _) as t -> t
  and walk_inode = function
    | P.Blinded_inode h -> P.Blinded_inode h
    | P.Inode_values xs ->
        P.Inode_values (List.map (fun (s, t) -> (s, walk_tree t)) xs)
    | P.Inode_tree inode ->
        P.Inode_tree
          {
            inode with
            P.proofs =
              List.map (fun (ix, t) -> (ix, walk_inode t)) inode.P.proofs;
          }
    | P.Inode_extender e ->
        P.Inode_extender {e with P.proof = walk_inode e.P.proof}
  in
  walk_tree tree

let unkind = function `Value h | `Node h -> h

(* ------------------------------------------------------------------------ *)
(* Driving (low level, to classify tick states) + proof production. The PVM
   below is structurally the same machine as {!Pvm}; it is used only to advance
   the boot to a given [Decode] tick. *)

module Vm = Wasm_vm.Make_vm (struct
  let config = Wasm_pvm_config.empty

  let make_empty_nds = None
end)

module Ctx = Wasm_utils.In_memory_context
module State = Tree_state.Make (Ctx.Tree)

(* Produce a tree proof of [step] over [tree], mirroring the in-memory PVM's
   [produce_proof]. *)
let produce_proof tree step =
  let open Lwt_syntax in
  let* context = Context.add_tree (Context.make_empty_context ()) [] tree in
  let* (_ : Context_hash.t) =
    Context.commit ~time:Time.Protocol.epoch context
  in
  let index = Context.index context in
  match Context.Tree.kinded_key tree with
  | Some k -> Context.produce_tree_proof index k step
  | None -> Stdlib.failwith "produce_proof: tree has no kinded key"

(* Drive a fresh boot to the [skip]-th [Decode] tick (0 = the first), whose
   step reads [/kernel/boot.wasm]. *)
let reach_decode ~version ~skip () =
  let open Lwt_syntax in
  let open Wasm_pvm_state.Internal_state in
  let* tree =
    Wasm_utils.initial_state ~version ~ticks_per_snapshot:5_000L kernel
  in
  let* pvm_state = State.Encoding_runner.decode tree in
  let input_info level message_counter =
    Wasm_pvm_state.
      {
        inbox_level =
          Option.value_f ~default:(fun () -> assert false)
          @@ Tezos_base.Bounded.Non_negative_int32.of_value level;
        message_counter;
      }
  in
  let internal kind =
    Pvm_input_kind.(Internal_for_tests.to_binary_input (Internal kind) None)
  in
  let* pvm_state =
    Vm.set_input_step (input_info 1l Z.zero) (internal Start_of_level) pvm_state
  in
  let* pvm_state =
    Vm.set_input_step (input_info 1l Z.one) (internal End_of_level) pvm_state
  in
  let rec to_decode pvm_state skip fuel =
    if fuel <= 0 then Stdlib.failwith "did not reach the target [Decode] tick"
    else
      match pvm_state.tick_state with
      | Decode _ when skip <= 0 -> Lwt.return pvm_state
      | Stuck _ -> Stdlib.failwith "unexpected [Stuck] before the [Decode] tick"
      | Decode _ ->
          let* pvm_state = Vm.compute_step ~wasm_entrypoint pvm_state in
          to_decode pvm_state (skip - 1) (fuel - 1)
      | _ ->
          let* pvm_state = Vm.compute_step ~wasm_entrypoint pvm_state in
          to_decode pvm_state skip (fuel - 1)
  in
  let* pvm_state = to_decode pvm_state skip 10_000 in
  let* tree = State.Encoding_runner.encode pvm_state tree in
  Lwt.return tree

(* The disputed tick, run through the lazy verifier-faithful machine: if the
   tick needs no input, take one [compute_step]. A durable read this step makes
   that reaches a blinded proof node is swallowed inside the step (the bug). *)
let replay tree =
  let open Lwt_syntax in
  let* info = Pvm.get_info tree in
  match info.Wasm_pvm_state.input_request with
  | Wasm_pvm_state.No_input_required -> Pvm.compute_step ~wasm_entrypoint tree
  | _ -> Lwt.return tree

let step_unit tree =
  let open Lwt_syntax in
  let* tree' = replay tree in
  Lwt.return (tree', ())

(* Replay the disputed tick against a (possibly blinded) proof, as the shipped
   verifier does. Report whether verification succeeded, the resulting stop
   hash, and whether the tick ended [Stuck]. A blinded read swallowed by the
   PVM leaves verification succeeding with a [Stuck] stop -- the bug. *)
let observe proof =
  let open Lwt_syntax in
  let stuck = ref false in
  let hash = ref None in
  let* r =
    Lwt.catch
      (fun () ->
        Context.verify_tree_proof proof (fun tree ->
            let* tree' = replay tree in
            let* s = Pvm.Internal_for_tests.is_stuck tree' in
            stuck := Option.is_some s ;
            hash := Some (Context.Tree.hash tree') ;
            Lwt.return (tree', ())))
      (fun _exn -> Lwt.return_error (`Proof_mismatch "exn"))
  in
  Lwt.return (Result.is_ok r, !hash, !stuck)

(* Scan the honest proof's value leaves for one whose blinding is swallowed
   into a [Stuck] whose stop hash differs from the honest one, and return the
   forged proof that commits that [Stuck].

   Replaying the blinded proof reaches the swallow and records the [Stuck]
   hash, but verification of the blinded proof itself FAILS: its [after] is
   still the honest stop. The forgery is to re-stamp [after] with the recorded
   [Stuck] hash -- the forged proof then verifies, which is the attack. *)
let forge_blinded proof honest_after =
  let open Lwt_syntax in
  let n_values = count_values proof.P.state in
  let rec go n =
    if n >= n_values then Lwt.return_none
    else
      let blinded = {proof with P.state = blind_nth n proof.P.state} in
      let* _blinded_ok, oh, stuck = observe blinded in
      match oh with
      | Some h when stuck && not (Context_hash.equal h honest_after) ->
          let forged =
            {
              blinded with
              P.after =
                (match proof.P.after with
                | `Value _ -> `Value h
                | `Node _ -> `Node h);
            }
          in
          let* forged_ok, _, forged_stuck = observe forged in
          if forged_ok && forged_stuck then
            Lwt.return_some (forged, h, n, n_values)
          else go (n + 1)
      | _ -> go (n + 1)
  in
  go 0

(* ------------------------------------------------------------------------ *)

let with_blinded_read_detection =
  Tezos_context_sigs.Context.with_blinded_read_detection

(** Drive to a boot tick, forge a blinded proof of it, and assert the three
    discriminating facts. Tries the first few [Decode] ticks until a swallowed
    leaf is found. *)
let test_blinded_proof_discriminating ~version () =
  let open Lwt_result_syntax in
  let rec attempt skip =
    if skip > 6 then
      Test.fail
        ~__LOC__
        "no swallowable blinded leaf found at the first seven [Decode] ticks; \
         the boot sequence no longer performs a durable read this test can \
         forge"
    else
      let*! tree = reach_decode ~version ~skip () in
      let*! honest_proof, () = produce_proof tree step_unit in
      let honest_after = unkind honest_proof.P.after in
      (* The honest proof verifies and its stop is a real continuation, not a
         [Stuck]: the disputed tick is a genuine durable read. *)
      let*! honest_ok, _honest_hash, honest_stuck = observe honest_proof in
      if not honest_ok then
        Test.fail ~__LOC__ "the honest proof of the disputed tick was rejected" ;
      if honest_stuck then
        Test.fail
          ~__LOC__
          "the honest disputed tick is already [Stuck]; pick another tick" ;
      (* (c) CONTROL: the honest proof reads through no blinded node, so the
         detector stays silent (no false positive). *)
      let*! _honest_res, honest_blinded =
        with_blinded_read_detection (fun () ->
            Context.verify_tree_proof honest_proof step_unit)
      in
      if honest_blinded then
        Test.fail
          ~__LOC__
          "CONTROL failed: the honest proof was flagged as reading through a \
           blinded node" ;
      (* Forge a blinded proof of this tick. *)
      let*! forged = forge_blinded honest_proof honest_after in
      match forged with
      | None ->
          let*! () =
            Lwt_io.printlf
              "BB210: Decode tick %d: %d value leaves, none swallowable; \
               trying next"
              skip
              (count_values honest_proof.P.state)
          in
          attempt (skip + 1)
      | Some (forged_proof, stuck_hash, leaf, n_values) ->
          let*! () =
            Lwt_io.printlf
              "BB210: forged at Decode tick %d, leaf %d/%d"
              skip
              leaf
              n_values
          in
          (* (a) VULN: against an unmitigated verifier, the forged proof
             verifies with a [Stuck] stop different from the honest one -- it
             wins the refutation game. *)
          let*! ok, oh, stuck = observe forged_proof in
          if not ok then
            Test.fail
              ~__LOC__
              "VULN not reproduced: the forged proof failed to verify" ;
          if not stuck then
            Test.fail
              ~__LOC__
              "VULN not reproduced: the forged tick did not end [Stuck]" ;
          (match oh with
          | Some h when Context_hash.equal h stuck_hash -> ()
          | _ ->
              Test.fail
                ~__LOC__
                "VULN not reproduced: the forged stop hash is not stable") ;
          if Context_hash.equal stuck_hash honest_after then
            Test.fail
              ~__LOC__
              "VULN not reproduced: the forged [Stuck] stop equals the honest \
               stop, so it would not win the game" ;
          (* (b) MITIGATION: the very same forged proof, verified under the
             node-side detector the plugin installs, reports a blinded read --
             so the plugin rejects the operation. *)
          let*! _res, forged_blinded =
            with_blinded_read_detection (fun () ->
                Context.verify_tree_proof forged_proof step_unit)
          in
          if not forged_blinded then
            Test.fail
              ~__LOC__
              "MITIGATION failed: verifying the forged proof did not flag a \
               blinded read; the plugin would accept this game-winning \
               operation" ;
          let*! () =
            Lwt_io.printlf
              "BB210: (a) VULN: forged proof verifies unmitigated to Stuck %s \
               <> honest %s; (b) MITIGATION: detector flagged it; (c) CONTROL: \
               honest proof not flagged"
              (Context_hash.to_b58check stuck_hash)
              (Context_hash.to_b58check honest_after)
          in
          return_unit
  in
  attempt 0

let tests =
  tztests_with_pvm
    ~versions:Wasm_pvm_state.[V7]
    [
      ( "a blinded refutation proof wins unmitigated but is flagged by the \
         plugin detector",
        `Quick,
        test_blinded_proof_discriminating );
    ]

let () =
  Alcotest_lwt.run
    ~__FILE__
    "test lib scoru wasm"
    [("bb210 blinded proof", tests)]
  |> Lwt_main.run
