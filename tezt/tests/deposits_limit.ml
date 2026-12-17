(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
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

(* Testing
   -------
   Component:    Deposits Limit
   Invocation:   dune exec tezt/tests/main.exe -- --file deposits_limit.ml
   Subject:      Tests for setting and unsetting deposits limits.
*)

(* The counter of the operation depends on the operations of the switch to a
   stateful account, which precede it. *)
let scrub_counter output =
  replace_string
    (rex "Expected counter: [0-9]+")
    ~by:"Expected counter: [COUNTER]"
    output

let test_set_deposits_limit =
  Protocol.register_regression_test
    ~__FILE__
    ~title:"set deposits limit"
    ~tags:["deposits_limit"]
  @@ fun protocol ->
  let* _, client = Client.init_with_protocol ~protocol `Client () in
  let* () =
    Stateful_switch.maybe_switch_accounts ~protocol client [Constant.bootstrap1]
  in
  let src = Constant.bootstrap1.alias in
  let process = Client.spawn_set_deposits_limit ~src ~limit:"1000" client in
  (* From protocol R on, autostaking is immediately off so the
     set_deposits_limit operation fails. *)
  let expect_failure = Protocol.(number protocol > 021 (* Q *)) in
  let* result = Process.check_and_read_stdout ~expect_failure process in
  Regression.capture (scrub_counter result) ;
  unit

let test_unset_deposits_limit =
  Protocol.register_regression_test
    ~__FILE__
    ~title:"unset deposits limit"
    ~tags:["deposits_limit"]
  @@ fun protocol ->
  let* _, client = Client.init_with_protocol ~protocol `Client () in
  let* () =
    Stateful_switch.maybe_switch_accounts ~protocol client [Constant.bootstrap1]
  in
  let src = Constant.bootstrap1.alias in
  let process = Client.spawn_unset_deposits_limit ~src client in
  (* From protocol R on, autostaking is immediately off so the
     set_deposits_limit operation fails. *)
  let expect_failure = Protocol.(number protocol > 021 (* Q *)) in
  let* result = Process.check_and_read_stdout ~expect_failure process in
  Regression.capture (scrub_counter result) ;
  unit

let register ~protocols =
  test_set_deposits_limit protocols ;
  test_unset_deposits_limit protocols
