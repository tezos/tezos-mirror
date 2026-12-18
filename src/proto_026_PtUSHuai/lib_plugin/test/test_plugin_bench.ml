(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Plugin (Mempool, Block_validation, RPC run_operation)
    Invocation:   dune exec src/proto_026_PtUSHuai/lib_plugin/test/main.exe \
                  -- --file test_plugin_bench.ml
    Subject:      Every entry point of the plugin that receives an operation,
                  on honest operations (F1, F3) and on operations taken from the
                  tests of the plugin filters (F2). Invariants I1 to I6 of
                  [Plugin_bench]. Writes a TSV to $PLUGIN_BENCH_TSV if set.
*)

let register_test =
  Helpers.register_test
    ~__FILE__
    ~file_title:"plugin_bench"
    ~file_tags:["plugin_bench"]
    ~additional_tags:[]

let write_tsv rows =
  match Sys.getenv_opt "PLUGIN_BENCH_TSV" with
  | None -> ()
  | Some path ->
      let header = "family\tcase\tstage\texpected\tverdict\tprotocol" in
      Out_channel.with_open_text path (fun oc ->
          List.iter (fun line -> output_string oc (line ^ "\n")) (header :: rows))

let () =
  register_test ~title:"plugin entry points" @@ fun () ->
  let open Lwt_syntax in
  let* honest = Cases_honest.cases () in
  let* rejected = Cases_rejected.cases () in
  let* proofs = Cases_proofs.cases () in
  let* blinded = Cases_blinded.cases () in
  let* report = Plugin_bench.evaluate (honest @ rejected @ proofs @ blinded) in
  write_tsv report.tsv ;
  let lines, violated = Plugin_bench.summary report in
  List.iter (fun line -> Log.report "%s" line) lines ;
  List.iter (fun line -> Log.report "%s" line) (Cases_blinded.table report.tsv) ;
  if violated then Test.fail "a plugin bench invariant is violated" ;
  unit
