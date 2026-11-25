(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2021 Nomadic Labs <contact@nomadic-labs.com>                *)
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

(** Testing
    -------
    Component:  Protocol (baking)
    Invocation: dune exec src/proto_026_PstUDtAn/lib_protocol/test/unit/main.exe \
                  -- --file test_level_module.ml
    Subject:    some functions in the Level module
*)

open Protocol

let test_create_cycle_eras () =
  let open Lwt_result_wrap_syntax in
  let@ empty_cycle_eras = Level_repr.create_cycle_eras [] in
  let* () =
    Assert.proto_error_with_info
      ~loc:__LOC__
      empty_cycle_eras
      "Invalid cycle eras"
  in
  let@ increasing_first_levels =
    [
      Level_repr.
        {
          first_level = Raw_level_repr.of_int32_exn 1l;
          first_cycle = Cycle_repr.succ Cycle_repr.root;
          blocks_per_cycle = 8l;
          blocks_per_commitment = 2l;
        };
      {
        first_level = Raw_level_repr.of_int32_exn 9l;
        first_cycle = Cycle_repr.root;
        blocks_per_cycle = 8l;
        blocks_per_commitment = 2l;
      };
    ]
    |> Level_repr.create_cycle_eras
  in
  let* () =
    Assert.proto_error_with_info
      ~loc:__LOC__
      increasing_first_levels
      "Invalid cycle eras"
  in
  let@ increasing_first_cycles =
    [
      Level_repr.
        {
          first_level = Raw_level_repr.of_int32_exn 9l;
          first_cycle = Cycle_repr.root;
          blocks_per_cycle = 8l;
          blocks_per_commitment = 2l;
        };
      {
        first_level = Raw_level_repr.of_int32_exn 1l;
        first_cycle = Cycle_repr.succ Cycle_repr.root;
        blocks_per_cycle = 8l;
        blocks_per_commitment = 2l;
      };
    ]
    |> Level_repr.create_cycle_eras
  in
  Assert.proto_error_with_info
    ~loc:__LOC__
    increasing_first_cycles
    "Invalid cycle eras"

let test_case_1 =
  ( [
      Level_repr.
        {
          first_level = Raw_level_repr.of_int32_exn 1l;
          first_cycle = Cycle_repr.root;
          blocks_per_cycle = 8l;
          blocks_per_commitment = 2l;
        };
    ],
    [
      (1, (1, 0, 0, 0, false));
      (2, (2, 1, 0, 1, true));
      (3, (3, 2, 0, 2, false));
      (8, (8, 7, 0, 7, true));
      (9, (9, 8, 1, 0, false));
      (16, (16, 15, 1, 7, true));
      (17, (17, 16, 2, 0, false));
      (64, (64, 63, 7, 7, true));
      (65, (65, 64, 8, 0, false));
    ] )

let test_case_2 =
  ( List.rev
      [
        Level_repr.
          {
            first_level = Raw_level_repr.of_int32_exn 1l;
            first_cycle = Cycle_repr.root;
            blocks_per_cycle = 8l;
            blocks_per_commitment = 2l;
          };
        {
          first_level = Raw_level_repr.of_int32_exn 17l;
          first_cycle = Cycle_repr.of_int32_exn 2l;
          blocks_per_cycle = 16l;
          blocks_per_commitment = 4l;
        };
      ],
    [
      (1, (1, 0, 0, 0, false));
      (2, (2, 1, 0, 1, true));
      (3, (3, 2, 0, 2, false));
      (8, (8, 7, 0, 7, true));
      (9, (9, 8, 1, 0, false));
      (16, (16, 15, 1, 7, true));
      (17, (17, 16, 2, 0, false));
      (32, (32, 31, 2, 15, true));
      (33, (33, 32, 3, 0, false));
      (64, (64, 63, 4, 15, true));
      (65, (65, 64, 5, 0, false));
    ] )

let test_case_3 =
  ( List.rev
      [
        Level_repr.
          {
            first_level = Raw_level_repr.of_int32_exn 1l;
            first_cycle = Cycle_repr.root;
            blocks_per_cycle = 8l;
            blocks_per_commitment = 2l;
          };
        {
          first_level = Raw_level_repr.of_int32_exn 17l;
          first_cycle = Cycle_repr.of_int32_exn 2l;
          blocks_per_cycle = 16l;
          blocks_per_commitment = 4l;
        };
        {
          first_level = Raw_level_repr.of_int32_exn 49l;
          first_cycle = Cycle_repr.of_int32_exn 4l;
          blocks_per_cycle = 6l;
          blocks_per_commitment = 3l;
        };
      ],
    [
      (1, (1, 0, 0, 0, false));
      (2, (2, 1, 0, 1, true));
      (3, (3, 2, 0, 2, false));
      (8, (8, 7, 0, 7, true));
      (9, (9, 8, 1, 0, false));
      (16, (16, 15, 1, 7, true));
      (17, (17, 16, 2, 0, false));
      (32, (32, 31, 2, 15, true));
      (33, (33, 32, 3, 0, false));
      (48, (48, 47, 3, 15, true));
      (49, (49, 48, 4, 0, false));
      (64, (64, 63, 6, 3, false));
      (65, (65, 64, 6, 4, false));
      (66, (66, 65, 6, 5, true));
      (67, (67, 66, 7, 0, false));
    ] )

let test_cycle_from_raw () =
  let open Lwt_result_wrap_syntax in
  List.iter_es
    (fun (cycle_eras, test_cases) ->
      List.iter_es
        (fun (input_level, (_, _, cycle, _, _)) ->
          let raw_level =
            Raw_level_repr.of_int32_exn (Int32.of_int input_level)
          in
          let*?@ cycle_eras = Level_repr.create_cycle_eras cycle_eras in
          let cycle_from_raw =
            Protocol.Level_repr.cycle_from_raw ~cycle_eras raw_level
          in
          Assert.equal_int
            ~loc:__LOC__
            (Int32.to_int (Cycle_repr.to_int32 cycle_from_raw))
            cycle)
        test_cases)
    [test_case_1; test_case_2; test_case_3]

let test_level_from_raw () =
  let open Lwt_result_wrap_syntax in
  List.iter_es
    (fun (cycle_eras, test_cases) ->
      List.iter_es
        (fun ( input_level,
               ( level,
                 level_position,
                 cycle,
                 cycle_position,
                 expected_commitment ) )
           ->
          let raw_level =
            Raw_level_repr.of_int32_exn (Int32.of_int input_level)
          in
          let*?@ cycle_eras = Level_repr.create_cycle_eras cycle_eras in
          let level_from_raw =
            Protocol.Level_repr.level_from_raw ~cycle_eras raw_level
          in
          let* () =
            Assert.equal_int
              ~loc:__LOC__
              (Int32.to_int (Raw_level_repr.to_int32 level_from_raw.level))
              level
          in
          let* () =
            Assert.equal_int
              ~loc:__LOC__
              (Int32.to_int level_from_raw.level_position)
              level_position
          in
          let* () =
            Assert.equal_int
              ~loc:__LOC__
              (Int32.to_int (Cycle_repr.to_int32 level_from_raw.cycle))
              cycle
          in
          let* () =
            Assert.equal_int
              ~loc:__LOC__
              (Int32.to_int level_from_raw.cycle_position)
              cycle_position
          in
          let* () =
            Assert.equal_bool
              ~loc:__LOC__
              level_from_raw.expected_commitment
              expected_commitment
          in
          let offset =
            Int32.neg (Int32.add Int32.one (Int32.of_int input_level))
          in
          let@ res =
            Level_repr.level_from_raw_with_offset ~cycle_eras ~offset raw_level
          in
          Assert.proto_error ~loc:__LOC__ res (fun err ->
              let error_info =
                Error_monad.find_info_of_error (Environment.wrap_tzerror err)
              in
              error_info.title = "Negative sum of level and offset"))
        test_cases)
    [test_case_1; test_case_2; test_case_3]

let test_first_level_in_cycle () =
  let open Lwt_result_wrap_syntax in
  let cycle_eras = fst test_case_3 in
  let test_cases =
    (* cycle, level *)
    [
      (0l, 1);
      (1l, 9);
      (2l, 17);
      (3l, 33);
      (4l, 49);
      (5l, 55);
      (6l, 61);
      (7l, 67);
    ]
  in
  let f (input_cycle, level) =
    let*?@ cycle_eras = Level_repr.create_cycle_eras cycle_eras in
    let input_cycle = Cycle_repr.of_int32_exn input_cycle in
    let level_res =
      Level_repr.first_level_in_cycle_from_eras ~cycle_eras input_cycle
    in
    Assert.equal_int
      ~loc:__LOC__
      (Int32.to_int (Raw_level_repr.to_int32 level_res.level))
      level
  in
  List.iter_es f test_cases

(** [Level_repr.first_level_in_cycle_from_eras] rejects a cycle whose
    first-level offset overflows [int32], whatever the sign of the wrapped
    value. With 14400 blocks per cycle, the largest valid position is 149130.
    Position 149131 wraps to a large negative offset, 298261 to -8896, and
    298262 to +5504. *)
let test_first_level_in_cycle_overflow () =
  let open Lwt_result_wrap_syntax in
  let*?@ cycle_eras =
    Level_repr.create_cycle_eras
      [
        Level_repr.
          {
            first_level = Raw_level_repr.of_int32_exn 10_000l;
            first_cycle = Cycle_repr.root;
            blocks_per_cycle = 14400l;
            blocks_per_commitment = 240l;
          };
      ]
  in
  let first_level cycle =
    Level_repr.first_level_in_cycle_from_eras
      ~cycle_eras
      (Cycle_repr.of_int32_exn cycle)
  in
  let* () =
    let level = first_level 149130l in
    Assert.equal_int32
      ~loc:__LOC__
      (Raw_level_repr.to_int32 level.level)
      (Int32.add 10_000l (Int32.mul 14400l 149130l))
  in
  List.iter_es
    (fun cycle ->
      match first_level cycle with
      | exception Invalid_argument _ -> return_unit
      | level ->
          failwith
            "first_level_in_cycle_from_eras: cycle %ld: expected \
             Invalid_argument, got level %ld"
            cycle
            (Raw_level_repr.to_int32 level.level))
    [149131l; 298261l; 298262l]

(** [Level_repr.update_cycle_eras] fails with an error, rather than raising,
    when the previous protocol's constants do not match the last era. *)
let test_update_cycle_eras_mismatch () =
  let open Lwt_result_wrap_syntax in
  let*?@ cycle_eras =
    Level_repr.Internal_for_tests.make_cycle_eras
      ~blocks_per_cycle:8l
      ~blocks_per_commitment:4l
  in
  let update ~prev_blocks_per_cycle ~prev_blocks_per_commitment =
    Level_repr.update_cycle_eras
      cycle_eras
      ~level:100l
      ~prev_blocks_per_cycle
      ~new_blocks_per_cycle:16l
      ~prev_blocks_per_commitment
      ~new_blocks_per_commitment:8l
    |> Environment.wrap_tzresult
  in
  let expect_unreachable ~loc res =
    Assert.proto_error ~loc res (function
      | Misc.Unreachable_error _ -> true
      | _ -> false)
  in
  let* () =
    expect_unreachable
      ~loc:__LOC__
      (update ~prev_blocks_per_cycle:9l ~prev_blocks_per_commitment:4l)
  in
  let* () =
    expect_unreachable
      ~loc:__LOC__
      (update ~prev_blocks_per_cycle:8l ~prev_blocks_per_commitment:5l)
  in
  let*?@ updated =
    Level_repr.update_cycle_eras
      cycle_eras
      ~level:100l
      ~prev_blocks_per_cycle:8l
      ~new_blocks_per_cycle:16l
      ~prev_blocks_per_commitment:4l
      ~new_blocks_per_commitment:8l
  in
  (* The single era starts at level 0 with 8 blocks per cycle, so level 100
     is in cycle 12. The new era starts at the next level and cycle. *)
  let {
    Level_repr.first_level;
    first_cycle;
    blocks_per_cycle;
    blocks_per_commitment;
  } =
    Level_repr.current_era updated
  in
  let* () =
    Assert.equal_int32 ~loc:__LOC__ (Raw_level_repr.to_int32 first_level) 101l
  in
  let* () =
    Assert.equal_int32 ~loc:__LOC__ (Cycle_repr.to_int32 first_cycle) 13l
  in
  let* () = Assert.equal_int32 ~loc:__LOC__ blocks_per_cycle 16l in
  let* () = Assert.equal_int32 ~loc:__LOC__ blocks_per_commitment 8l in
  let number_of_eras =
    match
      Data_encoding.Json.construct Level_repr.cycle_eras_encoding updated
    with
    | `A eras -> List.length eras
    | _ -> -1
  in
  Assert.equal_int ~loc:__LOC__ number_of_eras 2

let test_cycle_of_string_opt () =
  let open Lwt_result_syntax in
  let check s expected =
    let actual = Option.map Cycle_repr.to_int32 (Cycle_repr.of_string_opt s) in
    if Option.equal Int32.equal actual expected then return_unit
    else failwith "Cycle_repr.of_string_opt %S: unexpected result" s
  in
  let* () = check "0" (Some 0l) in
  let* () = check "42" (Some 42l) in
  let* () = check "2147483647" (Some Int32.max_int) in
  let* () = check "-1" None in
  let* () = check "abc" None in
  let* () = check "" None in
  check "2147483648" None

let tests =
  [
    Tztest.tztest "Cycle_repr.of_string_opt" `Quick test_cycle_of_string_opt;
    Tztest.tztest "create_cycle_eras" `Quick test_create_cycle_eras;
    Tztest.tztest "cycle_from_raw" `Quick test_cycle_from_raw;
    Tztest.tztest "level_from_raw" `Quick test_level_from_raw;
    Tztest.tztest "first_level_in_cycle" `Quick test_first_level_in_cycle;
    Tztest.tztest
      "first_level_in_cycle: int32 overflow"
      `Quick
      test_first_level_in_cycle_overflow;
    Tztest.tztest
      "update_cycle_eras: mismatching previous constants"
      `Quick
      test_update_cycle_eras_mismatch;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("level module", tests)]
  |> Lwt_main.run
