(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Plugin.Mempool
    Invocation:   dune exec src/proto_027_PtVienna/lib_plugin/test/main.exe \
                  -- --file test_mempool_sources.ml
    Subject:      The sources of an operation, by which the shell selects
                  the operations of the mempool (the [sources] argument of
                  its RPCs), are account hashes: a tza account is one.
*)

let register_test =
  Helpers.register_test
    ~__FILE__
    ~file_title:"sources_from_operation"
    ~file_tags:["mempool"; "sources"]

let get_ok ~__LOC__ = function
  | Ok x -> x
  | Error trace -> Test.fail ~__LOC__ "%a" Error_monad.pp_print_trace trace

let tza =
  match
    Implicit_account_repr.of_b58check_opt
      (Environment.Account_hash.to_b58check
         (Environment.Account_hash.hash_tza [Bytes.of_string "mempool"]))
  with
  | Some tza -> tza
  | None -> Test.fail ~__LOC__ "a tza address is an implicit account"

let check_sources ~__LOC__ ctxt op source =
  let open Lwt_syntax in
  let+ sources = Plugin.Mempool.sources_from_operation ctxt op in
  Check.(
    (List.map Tezos_crypto.Hashed.Account_hash.to_b58check sources
    = [Implicit_account_repr.to_b58check source])
      (list string)
      ~__LOC__)
    ~error_msg:"the sources are %L, expected %R"

let () =
  register_test ~title:"tza and tz1 sources" ~additional_tags:["tza"]
  @@ fun () ->
  let open Lwt_syntax in
  let* r = Context.init1 () in
  let blk, bootstrap = get_ok ~__LOC__ r in
  let* r = Plugin.Mempool.get_context blk.context ~head:blk.header.shell in
  let ctxt = get_ok ~__LOC__ r in
  let _oph, op =
    Helpers.generate_manager_op_with_fee_and_gas ~fee_in_mutez:1 ~gas:1
  in
  let* () =
    check_sources
      ~__LOC__
      ctxt
      (Helpers.set_fee_and_source 1L ~source:tza op)
      tza
  in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh bootstrap) in
  check_sources ~__LOC__ ctxt (Helpers.set_fee_and_source 1L ~source op) source
