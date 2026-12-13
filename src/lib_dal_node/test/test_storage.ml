(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2024 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Dal node storage
   Invocation:   dune exec src/lib_dal_node/test/main.exe \
                  -- --file test_storage.ml
   Subject:      Testsuite related with the DAL node storage backend
*)

(* [number_of_slots] indicates the number of available slots per
   block.
   TODO: Update this value to match the current protocol constant when
   needed. *)
let number_of_slots = 32

module Helpers = struct
  open QCheck2.Gen
  open Tezos_dal_node_lib.Dal_proto_types
  open Tezos_dal_node_services.Types

  let ( let* ) = ( >>= )

  (* Generate levels. *)
  module Level = struct
    type t = level

    (* Arbitrary upper bound. *)
    let gen = int_bound 100_000 >|= Int32.of_int
  end

  (* In the following we approximate the size of the data used by the store. *)

  let gen_bytes size = bytes_size ~gen:(char_range 'a' 'z') size

  module Skip_list_hash = struct
    include Skip_list_hash

    (* A pointer hash is 32 bytes length. *)
    let gen =
      let* data = gen_bytes (pure 32) in
      (* To write the data size we perform {to/of}_bytes_exn. *)
      let bytes = Data_encoding.(Binary.to_bytes_exn bytes) data in
      let t = Data_encoding.Binary.of_bytes_exn Skip_list_hash.encoding bytes in
      pure t

    let pp fmt t =
      Format.fprintf
        fmt
        "\"%s\""
        (Data_encoding.Binary.to_string_exn Skip_list_hash.encoding t)
  end

  module Skip_list_cell = struct
    include Skip_list_cell

    (* We support at most 64 back-pointers, each of which takes 32
       bytes. *)
    let gen =
      let* data = gen_bytes (int_bound 64 >|= fun i -> 32 * i) in
      (* To write the data size we perform {to/of}_bytes_exn. *)
      let bytes = Data_encoding.(Binary.to_bytes_exn bytes) data in
      let t = Data_encoding.Binary.of_bytes_exn Skip_list_cell.encoding bytes in
      pure t

    (* This can be pretty large, the data is then truncated. *)
    let pp fmt t =
      let s = Data_encoding.Binary.to_string_exn Skip_list_cell.encoding t in
      let l = String.length s in
      let s' = String.sub s 0 (min 10 l) ^ if l < 10 then "" else ".." in
      Format.fprintf fmt "\"%s\"" s'
  end

  module HashSet = Set.Make (struct
    type t = Skip_list_hash.t

    let compare = compare
  end)

  module LevelMap = Map.Make (Int32)

  module State = struct
    (* The state keeps traces of:
       - each registered cell hash in [registered_hashes], together
       with their attested level.
       - each removed cell hash in [removed_hashes]. *)
    type t = {
      mutable removed_hashes : HashSet.t;
      mutable registered_hashes : HashSet.t LevelMap.t;
    }

    let zero =
      {removed_hashes = HashSet.empty; registered_hashes = LevelMap.empty}

    let pp_removed_hashes fmt removed_hashes =
      let elements = HashSet.elements removed_hashes in
      match elements with
      | [] -> Format.fprintf fmt "[]"
      | _ ->
          Format.pp_print_list
            Skip_list_hash.pp
            fmt
            (HashSet.elements removed_hashes)

    let pp_registered_hashes_item fmt (level, removed_hashes) =
      Format.fprintf
        fmt
        "registered_hashes.level %ld = %a"
        level
        pp_removed_hashes
        removed_hashes

    let pp_registered_hashes fmt registered_hashes =
      let bindings = LevelMap.bindings registered_hashes in
      match bindings with
      | [] -> Format.fprintf fmt "[]"
      | _ -> Format.pp_print_list pp_registered_hashes_item fmt bindings

    let pp fmt state =
      Format.fprintf
        fmt
        "removed_hashes = %a@. registered_hashes = %a"
        pp_removed_hashes
        state.removed_hashes
        pp_registered_hashes
        state.registered_hashes
  end

  module Action = struct
    type t =
      | Insert of {
          attested_level : Level.t;
          payload : (Skip_list_hash.t * Skip_list_cell.t * int) list;
        }
      | Find of {skip_list_hash : Skip_list_hash.t}
      | Remove of {attested_level : Level.t}

    let gen_insert ?level state =
      let* attested_level = Option.fold ~none:Level.gen ~some:pure level in
      let* payload =
        list_repeat number_of_slots (pair Skip_list_hash.gen Skip_list_cell.gen)
      in
      let payload = List.mapi (fun i (h, c) -> (h, c, i)) payload in
      let hashes =
        List.fold_left
          (fun acc (hash, _, _) -> HashSet.add hash acc)
          HashSet.empty
          payload
      in
      let new_registered_hashes =
        LevelMap.add attested_level hashes state.State.registered_hashes
      in
      let new_removed_hashes = HashSet.diff state.State.removed_hashes hashes in
      let new_state =
        {
          State.registered_hashes = new_registered_hashes;
          removed_hashes = new_removed_hashes;
        }
      in
      pure (Some (new_state, Insert {attested_level; payload}))

    let gen_find state =
      match LevelMap.choose_opt state.State.registered_hashes with
      | None -> pure None
      | Some (_attested_level, removed_hashes) -> (
          match HashSet.choose_opt removed_hashes with
          | None -> pure None
          | Some skip_list_hash -> pure (Some (state, Find {skip_list_hash})))

    let gen_remove state =
      match LevelMap.choose_opt state.State.registered_hashes with
      | None -> pure None
      | Some (attested_level, removed_hashes) ->
          let new_registered_hashes =
            LevelMap.remove attested_level state.registered_hashes
          in
          let new_removed_hashes =
            HashSet.union removed_hashes state.State.removed_hashes
          in
          let new_state =
            {
              State.registered_hashes = new_registered_hashes;
              removed_hashes = new_removed_hashes;
            }
          in
          pure (Some (new_state, Remove {attested_level}))

    let pp_action_insert_payload_item fmt (hash, cell, slot_index) =
      Format.fprintf
        fmt
        "(%a, %a, %d)"
        Skip_list_hash.pp
        hash
        Skip_list_cell.pp
        cell
        slot_index

    let pp_action_insert_payload fmt payload =
      Format.pp_print_list pp_action_insert_payload_item fmt payload

    let pp fmt action =
      match action with
      | Insert {attested_level; payload} ->
          Format.fprintf
            fmt
            "insert at attested level %ld the following payload:@, %a"
            attested_level
            pp_action_insert_payload
            payload
      | Find {skip_list_hash} ->
          Format.fprintf
            fmt
            "find skip list hash %a"
            Skip_list_hash.pp
            skip_list_hash
      | Remove {attested_level} ->
          Format.fprintf fmt "remove attested level %ld" attested_level
  end

  type scenario = {state : State.t; actions : Action.t list}

  let pp fmt {state; actions} =
    Format.fprintf
      fmt
      "scenario.state: %a@. scenario.actions:%a"
      State.pp
      state
      (Format.pp_print_list Action.pp)
      actions

  (** [gen_with_state ?insert_dist ?find_dist ?remove_dist state n]
      generates a [scenario] containing a list of [n] actions and a
      [state] resulting from their interpretations. Actions are
      selected according to the probability distribution defined by
      [insert_dist], [find_dist], and [remove_dist] (each defaulting
      to 1).

      The sum of distribution weights must be non-zero. Additionally,
      [insert_dist] must be non-zero since [find] and [remove] actions
      operate on payloads introduced by prior [insert] actions. *)
  let gen_with_state ?(insert_dist = 1) ?(find_dist = 1) ?(remove_dist = 1)
      state n =
    assert (n >= 0) ;
    let rec loop l acc state n =
      if n = 0 then pure {state; actions = List.rev acc}
      else
        let choices =
          [
            (insert_dist, Action.gen_insert ~level:l);
            (find_dist, Action.gen_find);
            (remove_dist, Action.gen_remove);
          ]
        in
        let* choice = frequencyl choices in
        let* res = choice state in
        match res with
        | None -> loop l acc state n
        | Some (new_state, (Action.Insert _ as action)) ->
            loop (Int32.succ l) (action :: acc) new_state (pred n)
        | Some (new_state, action) -> loop l (action :: acc) new_state (pred n)
    in
    loop 0l [] state n

  let gen ?insert_dist ?find_dist ?remove_dist n =
    gen_with_state ?insert_dist ?find_dist ?remove_dist State.zero n
end

let unwrap action =
  let* result = action in
  match result with
  | Ok value -> Lwt.return value
  | Error trace -> Test.fail "%a" pp_print_trace trace

let () =
  Test.register
    ~__FILE__
    ~title:"DAL skip-list level writes roll back and can be retried"
    ~tags:["dal"; "storage"]
  @@ fun () ->
  let module Cells = Dal_store_sqlite3.Skip_list_cells in
  let open Dal_proto_types in
  Lwt_utils_unix.with_tempdir "skip-list-transaction" @@ fun data_dir ->
  let* store = unwrap (Cells.init ~data_dir ~perm:Read_write ()) in
  Lwt.finalize
    (fun () ->
      let extract slot =
        ( Skip_list_hash.of_proto Data_encoding.int31 slot,
          Skip_list_cell.of_proto Data_encoding.int31 slot,
          slot,
          8 )
      in
      let write ?conn slots extract =
        Cells.insert ?conn store ~attested_level:20l slots extract
      in
      let read () = unwrap (Cells.find_by_level store ~published_level:12l) in
      let* failed =
        write [0; 1] (fun slot ->
            if slot = 1 then Stdlib.failwith "injected extraction failure"
            else extract slot)
      in
      (match failed with
      | Ok () -> Test.fail "expected batch failure"
      | Error _ -> ()) ;
      let* after_failure = read () in
      if after_failure <> [] then Test.fail "partial level survived rollback" ;
      let* () = unwrap (write [0; 1] extract) in
      let* () =
        unwrap
          ( Cells.use store @@ fun conn ->
            Octez_sqlite.Sqlite.with_transaction conn @@ fun conn ->
            write ~conn [1; 2] extract )
      in
      let* rows = read () in
      let slots = List.map (fun (_, _, slot, _) -> slot) rows in
      if slots <> [2; 1; 0] then Test.fail "incorrect slots after retry" ;
      unit)
    (fun () -> Cells.close store)

let () =
  Test.register
    ~__FILE__
    ~title:"DAL skip-list pruning rolls back both deletions and can be retried"
    ~tags:["dal"; "storage"]
  @@ fun () ->
  let module Cells = Dal_store_sqlite3.Skip_list_cells in
  let module Sqlite = Octez_sqlite.Sqlite in
  Lwt_utils_unix.with_tempdir "skip-list-pruning" @@ fun data_dir ->
  let* store = unwrap (Cells.init ~data_dir ~perm:Read_write ()) in
  Lwt.finalize
    (fun () ->
      let use_db f =
        unwrap (Cells.use store (fun conn -> Sqlite.with_connection conn f))
      in
      let exec sql =
        let open Sqlite.Request in
        let open Caqti_type.Std in
        use_db (fun db -> Sqlite.Db.exec db ((unit ->. unit) sql) ())
      in
      let counts () =
        let open Sqlite.Request in
        let open Caqti_type.Std in
        let query =
          (unit ->! t2 int int)
            "SELECT (SELECT COUNT(*) FROM skip_list_cells), (SELECT COUNT(*) \
             FROM skip_list_slots)"
        in
        use_db (fun db -> Sqlite.Db.find db query ())
      in
      let open Dal_proto_types in
      let hash = Skip_list_hash.of_proto Data_encoding.int31 1 in
      let cell = Skip_list_cell.of_proto Data_encoding.int31 2 in
      let* () =
        unwrap
          (Cells.insert store ~attested_level:20l [(hash, cell, 0, 8)] Fun.id)
      in
      let* () =
        exec
          {|CREATE TRIGGER fail_slot_delete BEFORE DELETE ON skip_list_slots
            BEGIN
              SELECT RAISE(ABORT, 'injected slot deletion failure');
            END|}
      in
      let* failure = Cells.remove store ~published_level:12l in
      (match failure with
      | Ok () -> Test.fail "expected slot deletion to fail"
      | Error _ -> ()) ;
      let* remaining = counts () in
      if remaining <> (1, 1) then
        Test.fail "partial level removal survived rollback" ;
      let* () = exec "DROP TRIGGER fail_slot_delete" in
      let* () = unwrap (Cells.remove store ~published_level:12l) in
      let* remaining = counts () in
      if remaining <> (0, 0) then
        Test.fail "retry left rows in the skip-list store" ;
      unit)
    (fun () -> Cells.close store)
