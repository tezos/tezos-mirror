(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Tezt / Operation_rejection
   Invocation:   dune exec tezt/tests/main.exe -- --file operation_rejection_test.ml
   Subject:      Self-tests of the [Operation_rejection.check] helper, on
                 operations whose fate does not depend on any plugin filter
                 under development: they show that the helper lets a valid
                 operation through every stage and that it detects the
                 expected refusals.
*)

let team = Tag.layer1

let keys =
  Array.to_list Account.Bootstrap.keys
  |> List.map (fun (key : Account.key) -> key.alias)

(* The chain is activated only a little in the past so that the baker daemon
   stage, when it runs, can bring the head to wall-clock at a small round. *)
let init ~protocol =
  Client.init_with_protocol
    ~timestamp:(Client.Ago (Client.Time.Span.of_seconds_exn 25.))
    ~protocol
    `Client
    ()

(* Positive control: a plain transfer goes through every stage. In particular
   it shows that the external pool the helper writes is one [bake for] loads:
   the stages that expect an operation to be left out rely on it. *)
let test_valid_operation_passes =
  Protocol.register_test
    ~__FILE__
    ~title:"Operation_rejection: a valid operation passes every stage"
    ~tags:[team; "operation_rejection"; "positive_control"]
  @@ fun protocol ->
  let* node, client = init ~protocol in
  let* op =
    Operation.Manager.(
      operation [make ~source:Constant.bootstrap1 (transfer ())])
      client
  in
  Operation_rejection.check
    ~propagated:true
    ~included_in_block:true
    ~protocol
    ~node
    ~client
    ~keys
    ~what:"plain transfer"
    op

(* An operation that injection really refuses: a transfer of [bootstrap1]
   signed by [bootstrap2]. *)
let test_refused_at_injection =
  Protocol.register_test
    ~__FILE__
    ~title:"Operation_rejection: an operation refused at injection"
    ~tags:[team; "operation_rejection"; "injection"]
  @@ fun protocol ->
  let* node, client = init ~protocol in
  let* op =
    Operation.Manager.(
      operation
        ~signer:Constant.bootstrap2
        [make ~source:Constant.bootstrap1 (transfer ())])
      client
  in
  Operation_rejection.check
    ~injection:
      (Operation_rejection.Rejected (rex "The operation signature is invalid"))
    ~protocol
    ~node
    ~client
    ~keys
    ~what:"wrongly signed transfer"
    op

(* An operation that is injectable but that nothing lets further: a transfer
   paying no fee. The injection fast-path admits it, [pre_filter] refuses it at
   the next flush and the bakers leave it out of their blocks, which they do
   without reporting it as filtered. It exercises the stages that expect an
   operation to be stopped, the baker daemon included. *)
let test_zero_fee_not_propagated_nor_included =
  Protocol.register_test
    ~__FILE__
    ~title:"Operation_rejection: a zero-fee operation is stopped"
    ~tags:[team; "operation_rejection"; "fees"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client = init ~protocol in
  let* op =
    Operation.Manager.(
      operation [make ~fee:0 ~source:Constant.bootstrap1 (transfer ())])
      client
  in
  Operation_rejection.check
    ~propagated:false
    ~included_in_block:false
    ~daemon:true
    ~protocol
    ~node
    ~client
    ~keys
    ~what:"zero-fee transfer"
    op

(* Negative controls: the helper must FAIL when an operation goes through a
   stage it is expected to be stopped at. [expect_check_failure ~error f] runs
   [f] and requires it to fail with the failure message [error] of the helper.

   [Test.fail] raises an exception that Tezt does not export, so it cannot be
   matched by its constructor. Tezt registers a printer that renders it as its
   bare message: an exception is taken for the expected failure only when it
   prints as a message matching [error], and any other one is raised again. *)
let expect_check_failure ~error f =
  let* outcome =
    Lwt.catch
      (fun () ->
        let* () = f () in
        Lwt.return_none)
      (fun exn ->
        let message = Printexc.to_string exn in
        if message =~ error then Lwt.return_some message else Lwt.reraise exn)
  in
  match outcome with
  | None ->
      Test.fail
        "Operation_rejection.check returned normally, but it was expected to \
         fail with an error matching %s."
        (show_rex error)
  | Some message ->
      Log.info "OK (negative control): check failed as expected: %s" message ;
      unit

(* The injection of a valid transfer is accepted: expecting it to be refused
   must fail, whatever the expected error. *)
let test_accepted_injection_fails_the_check =
  Protocol.register_test
    ~__FILE__
    ~title:"Operation_rejection: an accepted injection fails the check"
    ~tags:[team; "operation_rejection"; "injection"; "negative_control"]
  @@ fun protocol ->
  let* node, client = init ~protocol in
  let* op =
    Operation.Manager.(
      operation [make ~source:Constant.bootstrap1 (transfer ())])
      client
  in
  expect_check_failure
    ~error:
      (rex
         "Expected the plain transfer operation to be refused at injection, \
          but it was accepted")
  @@ fun () ->
  Operation_rejection.check
    ~injection:(Operation_rejection.Rejected (rex ".*"))
    ~protocol
    ~node
    ~client
    ~keys
    ~what:"plain transfer"
    op

(* A valid transfer is included by [bake for]: expecting it to be left out
   must fail. *)
let test_inclusion_fails_the_check =
  Protocol.register_test
    ~__FILE__
    ~title:"Operation_rejection: an included operation fails the check"
    ~tags:[team; "operation_rejection"; "negative_control"]
  @@ fun protocol ->
  let* node, client = init ~protocol in
  let* op =
    Operation.Manager.(
      operation [make ~source:Constant.bootstrap1 (transfer ())])
      client
  in
  expect_check_failure
    ~error:
      (rex
         "The plain transfer operation \\w+ was included by 'bake for' in the \
          block at level \\d+; it was expected to be left out")
  @@ fun () ->
  Operation_rejection.check
    ~propagated:true
    ~included_in_block:false
    ~protocol
    ~node
    ~client
    ~keys
    ~what:"plain transfer"
    op

let register ~protocols =
  test_valid_operation_passes protocols ;
  test_refused_at_injection protocols ;
  test_zero_fee_not_propagated_nor_included protocols ;
  test_accepted_injection_fails_the_check protocols ;
  test_inclusion_fails_the_check protocols
