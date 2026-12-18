(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** F2: the operations the plugin must reject, taken from the tests of the
    repository that already exercise each filter, never written here:
    - [lib_plugin/test/test_ill_formed_pvm_proof.ml]: ill-formed PVM proofs;
    - [lib_plugin/test/test_relabelled_inbox_proof.ml]: inbox proofs without or
      with a wrong index proof;
    - [tezt/tests/RPC_test.ml] (fees_too_low) and
      [lib_protocol/test/integration/operations/test_failing_noop.ml]
      (failing noop): the mempool refusals that are policy. *)

open Alpha_context

let case ?(honest = false) ~expected ?(gaps = []) ~label
    (env : Plugin_bench.env) operation =
  {
    Plugin_bench.label;
    family = "F2";
    honest;
    env;
    operation;
    expected;
    declared_gap = gaps;
  }

(* Only the mempool filter rejects: the rollup is unknown to the context. *)
let mempool_only id = function
  | Plugin_bench.Propagated -> Plugin_bench.Reject id
  | Injectable | Passes_simulation | Passes_preapply_operations
  | Included_in_block ->
      Accept

let relabelled_cases () =
  let open Lwt_syntax in
  let open Test_relabelled_inbox_proof in
  let* g = Bench_env.get ~__LOC__ (Bench_env.game ()) in
  let source = Bench_env.pkh g.player in
  let* pvm_step = Bench_env.get ~__LOC__ (arith_pvm_step ()) in
  let* inclusion, payloads_proof, index_proof =
    Bench_env.get ~__LOC__ (honest_parts ())
  in
  let refute =
    refute ~rollup:g.rollup ~source ~opponent:g.opponent ~pvm_step inclusion
  in
  let add_messages = add_messages ~source index_proof in
  return
    [
      case
        ~expected:
          (Plugin_bench.reject_at_filters
             "sc_rollup_inbox_proof_missing_index_proof")
        ~label:"relabelled_missing_index_proof"
        g.env
        (pack (Single (refute payloads_proof)));
      case
        ~expected:
          (Plugin_bench.reject_at_filters
             "sc_rollup_inbox_proof_relabelled_indices")
        ~label:"relabelled_head_cell"
        g.env
        (pack
           (Cons (add_messages, Single (refute (relabel_head payloads_proof)))));
    ]

(* The refusals of the mempool that are policy: the protocol accepts the
   operation, so the other hooks must too. *)
let policy_gap =
  (Plugin_bench.Propagated, "mempool policy: the protocol accepts the operation")

let policy_cases () =
  let open Lwt_syntax in
  let* b = Bench_env.get ~__LOC__ (Bench_env.base ()) in
  let ctxt = Context.B b.env.block in
  let* zero_fee =
    Bench_env.get ~__LOC__ (Op.transaction ~fee:Tez.zero ctxt b.a b.b Tez.one)
  in
  let* noop =
    Bench_env.get ~__LOC__ (Op.failing_noop ctxt (Bench_env.pkh b.a) "noop")
  in
  return
    [
      case
        ~expected:(mempool_only "prefilter.fees_too_low")
        ~gaps:[policy_gap]
        ~label:"policy_zero_fee_transfer"
        b.env
        zero_fee;
      case
        ~expected:(mempool_only "prefilter.wrong_operation")
        ~gaps:
          [
            ( Plugin_bench.Propagated,
              "failing_noop is refused by the mempool, rejected by the \
               protocol itself (test_failing_noop.ml)" );
          ]
        ~label:"policy_failing_noop"
        b.env
        noop;
    ]

let cases () =
  let open Lwt_syntax in
  let* relabelled = relabelled_cases () in
  let* policy = policy_cases () in
  return (relabelled @ policy)
