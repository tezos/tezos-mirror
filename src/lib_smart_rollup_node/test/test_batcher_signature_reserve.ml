(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Smart rollup node
    Invocation:   dune exec src/lib_smart_rollup_node/test/main.exe \
                  -- -f src/lib_smart_rollup_node/test/test_batcher_signature_reserve.ml
    Subject:      The room the batcher keeps for the signatures of its
                  operators, read in the background
*)

module R = Batcher_signature_reserve

let check_extra ~__LOC__ r expected =
  Check.((R.extra r = expected) int ~__LOC__)
    ~error_msg:"room for signatures: %L, expected %R"

let start_exn ~__LOC__ r =
  match R.start r with
  | Some token -> token
  | None -> Test.fail ~__LOC__ "a read should start"

let check_no_start ~__LOC__ r =
  match R.start r with
  | None -> ()
  | Some _ -> Test.fail ~__LOC__ "no read should start"

let heads r n =
  for _ = 1 to n do
    R.new_head r
  done

(* The largest room until the first read, which starts at once. *)
let test_launch () =
  let r = R.create ~max:5000 in
  check_extra ~__LOC__ r 5000 ;
  let token = start_exn ~__LOC__ r in
  R.finish r token (Ok 0) ;
  check_extra ~__LOC__ r 0 ;
  (* Not again until a head comes. *)
  check_no_start ~__LOC__ r ;
  (* Then at every head: the operators may rotate their keys at any time,
     and the room follows their current keys. *)
  for _ = 1 to 3 do
    R.new_head r ;
    let token = start_exn ~__LOC__ r in
    R.finish r token (Ok 100) ;
    check_extra ~__LOC__ r 100
  done

(* A failed read keeps the room, and it is read again at the next head. *)
let test_failure_retries () =
  let r = R.create ~max:5000 in
  let token = start_exn ~__LOC__ r in
  R.finish r token (Ok 100) ;
  R.new_head r ;
  let token = start_exn ~__LOC__ r in
  R.finish r token (Error ()) ;
  check_extra ~__LOC__ r 100 ;
  Check.is_true (R.needs_refresh r) ~error_msg:"the room should be unknown" ;
  R.new_head r ;
  ignore (start_exn ~__LOC__ r : int)

(* A single read at a time: a slow read is not replaced at each head (it
   would never apply), and applies when it ends. The heads which came
   meanwhile may have rotated keys: the room is read again at the next
   call. *)
let test_single_read () =
  let r = R.create ~max:5000 in
  let token = start_exn ~__LOC__ r in
  heads r 3 ;
  check_no_start ~__LOC__ r ;
  R.finish r token (Ok 100) ;
  check_extra ~__LOC__ r 100 ;
  Check.is_false (R.needs_refresh r) ~error_msg:"the room should be known" ;
  ignore (start_exn ~__LOC__ r : int)

(* A read started before a protocol change is for the previous protocol:
   it does not overwrite the largest room of the new one, which is read
   again. *)
let test_protocol_change () =
  let r = R.create ~max:0 in
  let token = start_exn ~__LOC__ r in
  R.finish r token (Ok 0) ;
  R.new_head r ;
  let stale = start_exn ~__LOC__ r in
  R.reset r ~max:5000 ;
  R.finish r stale (Ok 0) ;
  check_extra ~__LOC__ r 5000 ;
  Check.is_true (R.needs_refresh r) ~error_msg:"the room should be unknown" ;
  let token = start_exn ~__LOC__ r in
  R.finish r token (Ok 64) ;
  check_extra ~__LOC__ r 64

(* The background read: batching does not wait for it, and a read which
   does not answer is given up (or the room would never be read again). *)

let on_success _ = Lwt.return_unit

let failures () =
  let failures = ref 0 in
  let on_failure _ =
    incr failures ;
    Lwt.return_unit
  in
  (failures, on_failure)

let test_pending_read () =
  let open Lwt_syntax in
  let r = R.create ~max:5000 in
  let promise, resolver = Lwt.wait () in
  let failures, on_failure = failures () in
  let read = ref [] in
  let on_success extra =
    read := extra :: !read ;
    Lwt.return_unit
  in
  R.refresh r ~timeout:60. ~read:(fun () -> promise) ~on_success ~on_failure ;
  (* Not waited for: the largest room meanwhile, and no second read. *)
  check_extra ~__LOC__ r 5000 ;
  R.new_head r ;
  check_no_start ~__LOC__ r ;
  Lwt.wakeup resolver (Ok 64) ;
  let* () = Lwt.pause () in
  check_extra ~__LOC__ r 64 ;
  Check.((!read = [64]) (list int)) ~error_msg:"the room read is %L, not %R" ;
  Check.((!failures = 0) int) ~error_msg:"unexpected failures: %L" ;
  return_unit

(* A read which ends after a protocol change is dropped: it is not reported
   as the room. *)
let test_stale_read_not_reported () =
  let open Lwt_syntax in
  let r = R.create ~max:5000 in
  let promise, resolver = Lwt.wait () in
  let failures, on_failure = failures () in
  let read = ref [] in
  let on_success extra =
    read := extra :: !read ;
    Lwt.return_unit
  in
  R.refresh r ~timeout:60. ~read:(fun () -> promise) ~on_success ~on_failure ;
  R.reset r ~max:6000 ;
  Lwt.wakeup resolver (Ok 64) ;
  let* () = Lwt.pause () in
  check_extra ~__LOC__ r 6000 ;
  Check.((!read = []) (list int)) ~error_msg:"a stale room was reported: %L" ;
  Check.((!failures = 0) int) ~error_msg:"unexpected failures: %L" ;
  return_unit

(* A failed read which ends after a protocol change is not reported either. *)
let test_stale_failure_not_reported () =
  let open Lwt_syntax in
  let r = R.create ~max:5000 in
  let promise, resolver = Lwt.wait () in
  let failures, on_failure = failures () in
  R.refresh r ~timeout:60. ~read:(fun () -> promise) ~on_success ~on_failure ;
  R.reset r ~max:6000 ;
  Lwt.wakeup resolver (Error (TzTrace.make (error_of_fmt "no node"))) ;
  let* () = Lwt.pause () in
  check_extra ~__LOC__ r 6000 ;
  Check.((!failures = 0) int) ~error_msg:"a stale failure was reported" ;
  return_unit

(* The exceptions of the callbacks do not reach the exception hook (which
   exits the node by default). *)
let test_callback_exceptions () =
  let open Lwt_syntax in
  let hook = !Lwt.async_exception_hook in
  let raised = ref None in
  (Lwt.async_exception_hook := fun exn -> raised := Some exn) ;
  let r = R.create ~max:5000 in
  R.refresh
    r
    ~timeout:60.
    ~read:(fun () -> return_ok 64)
    ~on_success:(fun _ -> raise Not_found)
    ~on_failure:(fun _ -> return_unit) ;
  let* () = Lwt.pause () in
  check_extra ~__LOC__ r 64 ;
  let r = R.create ~max:5000 in
  R.refresh
    r
    ~timeout:60.
    ~read:(fun () -> failwith "no node")
    ~on_success
    ~on_failure:(fun _ -> Lwt.fail Not_found) ;
  let* () = Lwt.pause () in
  Lwt.async_exception_hook := hook ;
  (match !raised with
  | None -> ()
  | Some exn ->
      Test.fail ~__LOC__ "%s reached the hook" (Printexc.to_string exn)) ;
  return_unit

let test_timeout () =
  let open Lwt_syntax in
  let r = R.create ~max:5000 in
  let failures, on_failure = failures () in
  let never, _ = Lwt.wait () in
  R.refresh r ~timeout:0.01 ~read:(fun () -> never) ~on_success ~on_failure ;
  let* () = Lwt_unix.sleep 0.1 in
  Check.((!failures = 1) int) ~error_msg:"expected a failure, got %L" ;
  check_extra ~__LOC__ r 5000 ;
  (* The read is over: another one starts at the next head. *)
  R.new_head r ;
  ignore (start_exn ~__LOC__ r : int) ;
  return_unit

let test_read_error () =
  let open Lwt_syntax in
  let r = R.create ~max:5000 in
  let failures, on_failure = failures () in
  R.refresh
    r
    ~timeout:60.
    ~read:(fun () -> failwith "no node")
    ~on_success
    ~on_failure ;
  let* () = Lwt.pause () in
  R.refresh
    r
    ~timeout:60.
    ~read:(fun () -> raise Not_found)
    ~on_success
    ~on_failure ;
  let* () = Lwt.pause () in
  Check.((!failures = 2) int) ~error_msg:"expected two failures, got %L" ;
  check_extra ~__LOC__ r 5000 ;
  return_unit

(* Fatal exceptions are not turned into failed reads. *)
let test_fatal_exception () =
  let open Lwt_syntax in
  let r = R.create ~max:5000 in
  let failures, on_failure = failures () in
  let hook = !Lwt.async_exception_hook in
  let raised = ref None in
  (Lwt.async_exception_hook := fun exn -> raised := Some exn) ;
  R.refresh
    r
    ~timeout:60.
    ~read:(fun () -> raise Out_of_memory)
    ~on_success
    ~on_failure ;
  let* () = Lwt.pause () in
  Lwt.async_exception_hook := hook ;
  Check.((!failures = 0) int) ~error_msg:"a fatal exception was a failure" ;
  (match !raised with
  | Some Out_of_memory -> ()
  | _ -> Test.fail ~__LOC__ "Out_of_memory did not reach the hook") ;
  return_unit

let lwt_tests =
  [
    Alcotest_lwt.test_case "pending read is not waited for" `Quick (fun _ () ->
        test_pending_read ());
    Alcotest_lwt.test_case "stale read is not reported" `Quick (fun _ () ->
        test_stale_read_not_reported ());
    Alcotest_lwt.test_case "stale failure is not reported" `Quick (fun _ () ->
        test_stale_failure_not_reported ());
    Alcotest_lwt.test_case "callback exceptions are ignored" `Quick (fun _ () ->
        test_callback_exceptions ());
    Alcotest_lwt.test_case "read times out" `Quick (fun _ () -> test_timeout ());
    Alcotest_lwt.test_case "failed read" `Quick (fun _ () -> test_read_error ());
    Alcotest_lwt.test_case "fatal exception" `Quick (fun _ () ->
        test_fatal_exception ());
  ]

let tests =
  [
    Alcotest.test_case "largest room until read" `Quick test_launch;
    Alcotest.test_case "failure is retried" `Quick test_failure_retries;
    Alcotest.test_case "single read in flight" `Quick test_single_read;
    Alcotest.test_case
      "protocol change drops stale read"
      `Quick
      test_protocol_change;
  ]

let () =
  Alcotest_lwt.run
    ~__FILE__
    "lib_smart_rollup_node"
    [
      ( "Batcher_signature_reserve",
        List.map
          (fun (name, speed, f) -> Alcotest_lwt.test_case_sync name speed f)
          tests
        @ lwt_tests );
    ]
  |> Lwt_main.run
