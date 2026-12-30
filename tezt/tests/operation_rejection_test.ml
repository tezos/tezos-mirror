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
    ~passes_simulation:true
    ~passes_preapply_operations:true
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
    ~injectable:false
    ~injection_error:(rex "The operation signature is invalid")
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
    ~passes_simulation:true
    ~passes_preapply_operations:true
    ~included_in_block:false
    ~daemon:true
    ~protocol
    ~node
    ~client
    ~keys
    ~what:"zero-fee transfer"
    op

let register ~protocols =
  test_valid_operation_passes protocols ;
  test_refused_at_injection protocols ;
  test_zero_fee_not_propagated_nor_included protocols
