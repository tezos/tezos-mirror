(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Smart rollup node
    Invocation:   dune exec src/lib_smart_rollup_node/test/main.exe \
                  -- -f src/lib_smart_rollup_node/test/test_injector_split.ml
    Subject:      The parts of the batches split by the injector: their ids,
                  their order in the queue, their encoding, and the part
                  which carries a batched message
*)

module Op = Injector.Inj_operation
module Id = Octez_injector.Injector_sigs.Id

let batch messages = L1_operation.Add_messages {messages}

let messages_of (op : Op.t) =
  match op.operation with
  | Add_messages {messages} -> messages
  | _ -> Test.fail "not a batch"

let split (op : Op.t) =
  match messages_of op with
  | messages ->
      let first, second =
        List.split_n (Injector.split_point (List.length messages)) messages
      in
      (Op.split_part op 0 (batch first), Op.split_part op 1 (batch second))

let check_distinct_ids ~__LOC__ ops =
  let ids = List.map (fun (op : Op.t) -> op.id) ops in
  let distinct = List.sort_uniq Id.compare ids in
  Check.((List.length distinct = List.length ids) int ~__LOC__)
    ~error_msg:"%L distinct ids for %R parts"

(* Two parts with the same contents (a batch whose halves carry the same
   messages) have distinct ids: one does not shadow the other in the queue
   of the injector, nor in the table of its injected operations. *)
let test_identical_halves () =
  let op = Op.make (batch ["m"; "n"; "m"; "n"]) in
  let first, second = split op in
  Check.((messages_of first = messages_of second) (list string))
    ~error_msg:"the halves should be equal: %L, %R" ;
  check_distinct_ids ~__LOC__ [op; first; second] ;
  (* Two batches with the same messages are distinct operations, and so are
     their parts. *)
  let op' = Op.make (batch ["m"; "n"; "m"; "n"]) in
  let first', second' = split op' in
  check_distinct_ids ~__LOC__ [first; second; first'; second']

(* The parts of a split batch keep their order in the queue of the injector,
   when one of them is split again (a batch whose first half still does not
   fit, e.g. with larger messages first): the queue is a heap, which orders
   its operations by [Op.compare] only, whatever the order of their
   insertion. *)
let test_order_of_parts () =
  let op = Op.make (batch ["a"; "b"; "c"; "d"; "e"; "f"]) in
  let later = Op.make (batch ["g"]) in
  let first, second = split op in
  let first_first, first_second = split first in
  let module Heap = Bounded_min_heap.Make (Id) (Op) in
  let heap = Heap.create 10 in
  (* Inserted as the injector does: the operation queued after [op], the
     second part, then the parts of the first part. *)
  List.iter
    (fun (op : Op.t) ->
      match Heap.insert op heap with
      | Ok () -> ()
      | Error _ -> Test.fail "heap full")
    [later; second; first_second; first_first] ;
  let rec pop acc =
    match Heap.pop heap with
    | None -> List.rev acc
    | Some op -> pop (messages_of op :: acc)
  in
  Check.(
    (pop [] = [["a"]; ["b"; "c"]; ["d"; "e"; "f"]; ["g"]]) (list (list string)))
    ~error_msg:"the queue is %L, expected %R"

(* The encoding of the operations persisted by the injector: the parts keep
   their position, and the operations written before the injector split
   operations (without position) are read as they were. *)
let test_encoding () =
  let roundtrip (op : Op.t) =
    let bytes = Data_encoding.Binary.to_bytes_exn Op.encoding op in
    Data_encoding.Binary.of_bytes_exn Op.encoding bytes
  in
  let op = Op.make (batch ["a"; "b"; "c"]) in
  let first, second = split op in
  let _, second_second = split second in
  List.iter
    (fun (o : Op.t) ->
      let o' = roundtrip o in
      Check.((o'.split_path = o.split_path) (list int))
        ~error_msg:"split path %L, expected %R" ;
      Check.((Id.to_b58check o'.id = Id.to_b58check o.id) string)
        ~error_msg:"id %L, expected %R")
    [op; first; second; second_second] ;
  (* The encoding of the operations before the parts. *)
  let previous_encoding =
    let open Data_encoding in
    obj6
      (req "id" Id.encoding)
      (opt "order" n)
      (req "counter" n)
      (req "operation" L1_operation.encoding)
      (opt "traceparent" string)
      (req
         "errors"
         (obj2 (req "count" int31) (opt "last_error" trace_encoding)))
  in
  let previous =
    Data_encoding.Binary.to_bytes_exn
      previous_encoding
      (op.id, Some Z.one, op.counter, op.operation, None, (0, None))
  in
  let op' = Data_encoding.Binary.of_bytes_exn Op.encoding previous in
  Check.((messages_of op' = messages_of op) (list string))
    ~error_msg:"the operation was read as %L, expected %R" ;
  Check.((op'.split_path = []) (list int))
    ~error_msg:"split path %L, expected %R" ;
  Check.(
    (Bytes.to_string (Data_encoding.Binary.to_bytes_exn Op.encoding op')
    = Bytes.to_string previous)
      string)
    ~error_msg:"an operation which was not split is written as %L, not %R"

(* The part which carries a batched message is found by the position of the
   message, not its contents: a batch may carry the same message twice, on
   both sides of a split. *)
let test_message_part () =
  let op = Op.make (batch ["m"; "x"; "y"; "m"; "z"]) in
  let first, second = split op in
  let second_first, second_second = split second in
  let parts = Id.Table.create 3 in
  Id.Table.replace parts op.id (first.id, second.id) ;
  Id.Table.replace parts second.id (second_first.id, second_second.id) ;
  let split_parts = Id.Table.find_opt parts in
  let check position ((expected : Op.t), expected_position) =
    let id, position', length =
      Injector.message_part ~split_parts op.id ~position ~length:5
    in
    Check.((Id.to_b58check id = Id.to_b58check expected.id) string)
      ~error_msg:(Printf.sprintf "message %d: part %%L, expected %%R" position) ;
    Check.((position' = expected_position) int)
      ~error_msg:
        (Printf.sprintf "message %d: position %%L, expected %%R" position) ;
    Check.((length = List.length (messages_of expected)) int)
      ~error_msg:
        (Printf.sprintf "message %d: length %%L, expected %%R" position) ;
    Check.(
      (List.nth (messages_of expected) position'
      = List.nth (messages_of op) position)
        (option string))
      ~error_msg:(Printf.sprintf "message %d: %%L, expected %%R" position)
  in
  (* [first] is [m; x], [second_first] is [y], [second_second] is [m; z]. *)
  check 0 (first, 0) ;
  check 1 (first, 1) ;
  check 2 (second_first, 0) ;
  check 3 (second_second, 0) ;
  check 4 (second_second, 1)

let () =
  Alcotest_lwt.run
    ~__FILE__
    "lib_smart_rollup_node"
    [
      ( "Injector split",
        List.map
          (fun (name, f) -> Alcotest_lwt.test_case_sync name `Quick f)
          [
            ("identical halves have distinct ids", test_identical_halves);
            ("parts keep their order in the queue", test_order_of_parts);
            ("encoding of parts", test_encoding);
            ("the part of a message is found by position", test_message_part);
          ] );
    ]
  |> Lwt_main.run
