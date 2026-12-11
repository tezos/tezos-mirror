(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2024 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Key-value store
   Invocation:   dune exec src/lib_stdlib_unix/test/main.exe \
                  -- --file test_key_value_store_fuzzy.ml
   Subject:      Test the key-value store
*)

open Error_monad

(* MUST READ IF YOU PLAN TO MODIFY/DEBUG THIS TEST

   Modifying this test is in general a very frustrating experience.

   The property check against a generated value is by essence flaky
   since it depends on the Lwt scheduler and consequently on the
   underlying system scheduler. This is done on purpose so that we can
   detect an issue without relying on a specific sequence of actions
   from the scheduler perspective. This is not flaky if the scenario
   generated contains only sequential actions. This is why the default
   shrinker of the test always tries to replace any parallel action by
   a sequential one.

   Use Tezt's [--seed] to reproduce the generated scenarios. This seed
   does not control the order in which the scheduler runs promises.

   It may also happen that there is a deadlock, in that case it is
   tempting to add a timeout so that the test does not run forever.
   Actually, it does not work either because using [Lwt.pick] will
   also block. It can be an issue for the CI, but in practice, a good
   old Ctrl+C will work. For the CI, there are other timeouts that
   should be sufficient in practice and since deadlocks are not
   supposed to happen, it should not be an issue either.

   If you observe what seems to be a deadlock, then it is a bug in the
   KVS that must be fixed. It is likely related to the strategy used
   by the KVS to ensure the number of opened files is below some limit
   (check the [add_lru] function)

   If you observe any error while running this test, you may likely
   need to rely on "hello-debugging" to understand what is going on.

   Please be sure you have run the test in a loop before pushing any
   modification to make sure it is not flaky. No failure after a total
   of 100_000 runs sounds reasonable.
*)

(* This test file checks the correctness of the key-value store
   (module [L]) with respect to the interface [S] using a reference
   implementation (see module [R]) which is obviously correct.

   The main property tested is that the implementation agrees with the
   reference implementation in a sequential and concurrent
   setting. Because the reference implementation does not do I/Os, the
   property means that the key-value store is consistent with the
   order of the operations (ex: If for a given key, we write the value
   1, and then the value 2, any subsequent read will return the value
   2 for this key). Note that this property is not trivial if the
   writes are processed concurrently and actually is false if the
   function [write_values] is used (this is a reason why we do not
   expose it in the interface of [S]).

   This property is tested on random scenarios, where a scenario is roughly a
   list of actions and two consecutive actions can be bound either sequentially
   or in parallel.

   We check that both implementations return the same results on the generated
   scenarios. *)

module type S = sig
  type ('file, 'key, 'value) t

  val init :
    lru_size:int -> root_dir:string -> ('file, 'key, 'value) t tzresult Lwt.t

  val close : ('file, 'key, 'value) t -> unit tzresult Lwt.t

  val write_value :
    ?override:bool ->
    ('file, 'key, 'value) t ->
    ('file, 'key, 'value) Key_value_store.file_layout ->
    'file ->
    'key ->
    'value ->
    unit tzresult Lwt.t

  val read_value :
    ('file, 'key, 'value) t ->
    ('file, 'key, 'value) Key_value_store.file_layout ->
    'file ->
    'key ->
    'value tzresult Lwt.t

  val read_values :
    ('file, 'key, 'value) t ->
    ('file, 'key, 'value) Key_value_store.file_layout ->
    ('file * 'key) Seq.t ->
    ('file * 'key * 'value tzresult) Seq_s.t

  val remove_file :
    ('file, 'key, 'value) t ->
    ('file, 'key, 'value) Key_value_store.file_layout ->
    'file ->
    unit tzresult Lwt.t

  val count_values :
    ('file, 'key, 'value) t ->
    ('file, 'key, 'value) Key_value_store.file_layout ->
    'file ->
    int tzresult Lwt.t

  module View : sig
    val opened_files : ('file, 'key, 'value) t -> int

    val ongoing_actions : ('file, 'key, 'value) t -> int
  end
end

module L : S = Key_value_store

module R : S = struct
  type ('file, 'key, 'value) t = ('file * 'key, 'value) Stdlib.Hashtbl.t

  let init ~lru_size:_ ~root_dir:_ = Lwt.return_ok @@ Stdlib.Hashtbl.create 100

  let close _ = Lwt_syntax.return_ok_unit

  let write_value ?(override = false) t _file_layout file key value =
    let open Lwt_result_syntax in
    if override || not (Stdlib.Hashtbl.mem t (file, key)) then (
      Stdlib.Hashtbl.replace t (file, key) value ;
      return_unit)
    else return_unit

  let read_value t _file_layout file key =
    let key = (file, key) in
    let open Lwt_result_syntax in
    match Stdlib.Hashtbl.find_opt t key with
    | None -> failwith "key not found"
    | Some key -> return key

  let read_values t file_layout seq =
    let open Lwt_syntax in
    seq |> Seq_s.of_seq
    |> Seq_s.S.map (fun (file, key) ->
           let* value = read_value t file_layout file key in
           Lwt.return (file, key, value))

  let remove_file t _file_layout file =
    Stdlib.Hashtbl.filter_map_inplace
      (fun (file', _) value -> if file = file' then None else Some value)
      t ;
    Lwt.return (Ok ())

  let count_values t _file_layout file =
    Lwt_result_syntax.return
    @@ Stdlib.Hashtbl.fold
         (fun (file', _) _ count -> if file = file' then count + 1 else count)
         t
         0

  module View = struct
    let opened_files table =
      table |> Stdlib.Hashtbl.to_seq_keys |> Seq.map fst |> List.of_seq
      |> List.sort_uniq compare |> List.length

    let ongoing_actions table =
      table |> Stdlib.Hashtbl.to_seq_keys |> Seq.map fst |> List.of_seq
      |> List.sort_uniq compare |> List.length
  end
end

module Helpers = struct
  open QCheck2.Gen

  (* Ideally, we would like to generate those values for a given
     range. However in practice, taking those constants is more than
     enough to stumble across issues that would be raised with higher
     values.

     Anybody with an adventurer spirit can try to change this value.

     Do note that the higher those values are, the less is the
     coverage since the space to explore is higher. *)
  let number_of_files_max = 3

  let key_max = 4

  let value_size = 1

  let make_file id = Printf.sprintf "file_%d" id

  let gen_filename = int_bound (number_of_files_max - 1) >|= make_file

  type key = string * int

  let gen_key = pair gen_filename (int_bound (key_max - 1))

  type value = string

  let gen_value = string_size ~gen:(char_range 'a' 'z') (pure value_size)

  type write_payload = {key : key; override : bool; default : bool}

  let gen_write_payload =
    triple gen_key bool bool >|= fun (key, override, default) ->
    {key; override; default}

  let pp_write_payload fmt {key = file, key; override; default} =
    Format.fprintf
      fmt
      "[key=%s/%d, override=%b, default=%b]"
      file
      key
      override
      default

  type action =
    | Count_values of string
    | Read_value of key
    | Write_value of write_payload
    | Remove_file of string
    | Read_values of key list

  let gen_action =
    oneof
      [
        (gen_filename >|= fun filename -> Count_values filename);
        (gen_key >|= fun key -> Read_value key);
        (gen_write_payload >|= fun payload -> Write_value payload);
        (gen_filename >|= fun filename -> Remove_file filename);
        (list_size (int_bound 5) gen_key >|= fun keys -> Read_values keys);
      ]

  let pp_action fmt = function
    | Write_value payload -> Format.fprintf fmt "W%a" pp_write_payload payload
    | Read_value (file, key) -> Format.fprintf fmt "R[key=%s/%d]" file key
    | Read_values keys ->
        let str_keys =
          String.concat
            "; "
            (keys
            |> List.map (fun (file, key) -> Printf.sprintf "key=%s/%d" file key)
            )
        in
        Format.fprintf fmt "R[%s]" str_keys
    | Remove_file file -> Format.fprintf fmt "REMOVE[file=%s]" file
    | Count_values file -> Format.fprintf fmt "COUNT[file=%s]" file

  type bind = Sequential | Parallel

  let gen_bind = oneofl [Sequential; Parallel]

  type parameters = {
    number_of_files : int;
    number_of_keys_per_file : int;
    read_values_seq_size : int;
    lru_size : int;
    value_size : int; (* in bytes *)
    values : (key, value) Stdlib.Hashtbl.t;
    overwritten : (key, value) Stdlib.Hashtbl.t;
  }

  let gen_parameters =
    let number_of_files = number_of_files_max in
    let number_of_keys_per_file = key_max in
    let lru_size = max 0 (number_of_files - 2) in
    let all_keys =
      Stdlib.List.init number_of_files (fun file ->
          Stdlib.List.init number_of_keys_per_file (fun key ->
              (make_file file, key)))
      |> List.flatten
    in
    let gen_values =
      list_repeat (List.length all_keys) gen_value >|= fun values ->
      Stdlib.List.combine all_keys values
      |> List.to_seq |> Stdlib.Hashtbl.of_seq
    in
    triple (int_range 1 key_max) gen_values gen_values
    >|= fun (read_values_seq_size, values, overwritten) ->
    {
      number_of_files;
      number_of_keys_per_file;
      read_values_seq_size;
      lru_size;
      value_size;
      values;
      overwritten;
    }

  let keys files_max keys_max =
    Stdlib.List.init (files_max - 1) (fun file ->
        Stdlib.List.init (keys_max - 1) (fun key -> (make_file file, key)))
    |> List.flatten |> Array.of_list

  let pp_parameters fmt
      {
        number_of_files;
        number_of_keys_per_file;
        read_values_seq_size;
        lru_size;
        value_size;
        values;
        overwritten;
      } =
    let string_of_values values =
      values |> Stdlib.Hashtbl.to_seq |> List.of_seq
      |> List.map (fun ((file, key), value) ->
             Format.asprintf "[key=%s/%d,value=%s]" file key value)
      |> String.concat " "
    in
    Format.fprintf fmt "number of files = %d@." number_of_files ;
    Format.fprintf fmt "number of keys per file = %d@." number_of_keys_per_file ;
    Format.fprintf fmt "sequence length for reads  = %d@." read_values_seq_size ;
    Format.fprintf fmt "lru size = %d@." lru_size ;
    Format.fprintf fmt "value size = %d (in bytes)@." value_size ;
    Format.fprintf fmt "default values = %s@." (string_of_values values) ;
    Format.fprintf fmt "override values = %s@." (string_of_values overwritten)

  (* A scenario is a list of actions. The bind elements tells whether
     the next bind waits for the previous promises running or is done
     in parallel. This datatype does not allow to bind sequentially a
     group of parallel actions though. *)
  type scenario = action * (bind * action) list

  let gen_scenario =
    pair gen_action (list_size (int_range 1 50) (pair gen_bind gen_action))

  (* This printer is not ideal because it does not reflect well what
     is executed in parallel, what is not. Instead, we just print the
     AST and rely on the reader to know how it will be interpreted. *)
  let pp_scenario fmt (action, next_actions) =
    let rec pp fmt next_actions =
      match next_actions with
      | [] -> ()
      | (Parallel, next_action) :: actions ->
          Format.fprintf fmt "P %a@.%a@." pp_action next_action pp actions
      | (Sequential, next_action) :: actions ->
          Format.fprintf fmt "S %a@.%a@." pp_action next_action pp actions
    in
    Format.fprintf fmt "%a@." pp_action action ;
    Format.fprintf fmt "%a" pp next_actions
end

include Helpers

let run_scenario
    {lru_size; values; overwritten; number_of_files; number_of_keys_per_file; _}
    scenario =
  let open Lwt_result_syntax in
  let pid = Unix.getpid () in
  let tmp_dir = Filename.get_temp_dir_name () in
  let root_dir =
    Format.asprintf "key-value-store-test-key-%d" pid
    |> Filename.concat "tezos-pbt-tests"
    |> Filename.concat tmp_dir
  in
  (* To avoid any conflict with previous runs of this test. *)
  Unix.system @@ Format.asprintf "rm -rf %s" root_dir |> ignore ;
  let file_layout ~root_dir file =
    let filepath = Filename.concat root_dir file in
    Key_value_store.layout
      ~encoding:(Data_encoding.Fixed.bytes value_size)
      ~filepath
      ~eq:( = )
      ~index_of:Fun.id
      ~number_of_keys_per_file:4096
      ()
  in
  let with_store ~lru_size f =
    let* store = L.init ~lru_size ~root_dir in
    Lwt.try_bind
      (fun () -> f store)
      (fun result ->
        let*! closed = L.close store in
        Lwt.return (Result.bind result (fun () -> closed)))
      (fun exn ->
        let*! _ = L.close store in
        Lwt.reraise exn)
  in
  with_store ~lru_size @@ fun left ->
  let* right = R.init ~lru_size ~root_dir in
  let action, next_actions = scenario in
  let compare_tzresult finalization pp_while pp_val left_result right_result =
    let pp_result fmt = function
      | Ok v -> pp_val fmt v
      | Error err -> Error_monad.pp_print_trace fmt err
    in
    let fail () =
      failwith
        "%s Unexpected different value while %a.@. At %s:@.Expected: %a@.Got: \
         %a@."
        finalization
        pp_while
        ()
        root_dir
        pp_result
        right_result
        pp_result
        left_result
    in
    match (left_result, right_result) with
    | Ok left_value, Ok right_value ->
        if left_value = right_value then return_unit else fail ()
    | Error _, Error _ -> return_unit
    | Ok _, Error _ | Error _, Ok _ -> fail ()
  in
  let compare_result ~finalization (file, key) left_result right_result =
    let finalization = if finalization then "(finalization) " else "" in
    compare_tzresult
      finalization
      (fun fmt () -> Format.fprintf fmt "reading key %s/%d" file key)
      (fun fmt b -> Format.fprintf fmt "%s" (Bytes.to_string b))
      left_result
      right_result
  in
  let rec run_actions action next_actions promises_running_seq =
    let value_of_key ~default file key =
      let key = (file, key) in
      let table = if default then values else overwritten in
      Stdlib.Hashtbl.find table key
    in
    let promise =
      match action with
      | Write_value {override; default; key = file, key} ->
          let value = value_of_key ~default file key |> Bytes.of_string in
          let left_promise =
            let* r = L.write_value ~override left file_layout file key value in
            return r
          in
          let right_promise =
            R.write_value ~override right file_layout file key value
          in
          tzjoin [left_promise; right_promise]
      | Read_value (file, key) ->
          let left_promise = L.read_value left file_layout file key in
          let right_promise = R.read_value right file_layout file key in
          let*! left_result = left_promise in
          let*! right_result = right_promise in
          compare_result
            ~finalization:false
            (file, key)
            left_result
            right_result
      | Read_values seq ->
          let left_promise =
            let seq_s = L.read_values left file_layout (List.to_seq seq) in
            Seq_s.E.iter (fun _ -> Ok ()) seq_s
          in
          let left_promise =
            let* promise = left_promise in
            return promise
          in
          let right_promise =
            let seq_s = R.read_values right file_layout (List.to_seq seq) in
            Seq_s.E.iter (fun _ -> Ok ()) seq_s
          in
          tzjoin [left_promise; right_promise]
      | Remove_file file ->
          let left_promise = L.remove_file left file_layout file in
          let left_promise =
            let* promise = left_promise in
            return promise
          in
          let right_promise = R.remove_file right file_layout file in

          tzjoin [left_promise; right_promise]
      | Count_values file ->
          let left_promise = L.count_values left file_layout file in
          let left_promise =
            let* promise = left_promise in
            return promise
          in
          let right_promise = R.count_values right file_layout file in
          let*! left_result = left_promise in
          let*! right_result = right_promise in
          compare_tzresult
            ""
            (fun fmt () -> Format.fprintf fmt "counting values in file %s" file)
            (fun fmt -> Format.fprintf fmt "%d")
            left_result
            right_result
    in
    let finalize () =
      with_store ~lru_size:number_of_files @@ fun left ->
      Seq.ES.iter
        (fun (file, key) ->
          let*! left_result = L.read_value left file_layout file key in
          let*! right_result = R.read_value right file_layout file key in
          compare_result ~finalization:true (file, key) left_result right_result)
        (keys number_of_files number_of_keys_per_file |> Array.to_seq)
    in
    match next_actions with
    | [] ->
        let* () = promise in
        let* () =
          Seq_s.ES.iter
            (function Ok () -> return_unit | Error err -> fail err)
            promises_running_seq
        in
        finalize ()
    | (Sequential, action) :: next_actions ->
        let* () = promise in
        let* () =
          Seq_s.ES.iter
            (function Ok () -> return_unit | Error err -> fail err)
            promises_running_seq
        in
        (* After waiting for all the promises to be executed, the
           number of opened files in theory should not exceed the
           number of files in the LRU. *)
        if L.View.opened_files left <= lru_size then
          if L.View.ongoing_actions left <= lru_size then
            run_actions action next_actions Seq_s.empty
          else
            failwith
              "Expected size of actions table to be at most %d. Got %d \
               (remaining actions: %d)."
              lru_size
              (L.View.ongoing_actions left)
              (List.length next_actions + 1)
        else
          failwith
            "Expected size of files table to be at most %d. Got %d (remaining \
             actions: %d)."
            lru_size
            (L.View.opened_files left)
            (List.length next_actions + 1)
    | (Parallel, action) :: next_actions ->
        (* We do not wait for promises to end and append them to the
           list of promises on-going. *)
        let promises_running_seq = Seq_s.cons_s promise promises_running_seq in
        run_actions action next_actions promises_running_seq
  in
  run_actions action next_actions Seq_s.empty

let pp fmt (scenario, parameters) =
  Format.fprintf
    fmt
    "@.Parameters:@.%a@.@.Scenario:@.%a@.@."
    pp_parameters
    parameters
    pp_scenario
    scenario

(* The previous 20-second budget ran about 1,600 cases locally. *)
let () =
  let count = 2000 in
  let title = "key-value store sequential writes/reads" in
  Tezt_core.Test.register ~__FILE__ ~title ~tags:["kvs"; "qcheck"] ~seed:Random
  @@ fun () ->
  let seen = Stdlib.Hashtbl.create count in
  let property =
    QCheck2.Test.make
      ~name:title
      ~count
      ~print:(Format.asprintf "%a" pp)
      QCheck2.Gen.(pair gen_scenario gen_parameters)
      (fun (scenario, parameters) ->
        match Lwt_main.run (run_scenario parameters scenario) with
        | Ok () ->
            Stdlib.Hashtbl.replace seen scenario () ;
            true
        | Error err ->
            QCheck2.Test.fail_reportf "%a" Error_monad.pp_print_trace err)
  in
  QCheck2.Test.check_exn ~rand:(Random.get_state ()) property ;
  let distinct = Stdlib.Hashtbl.length seen in
  if distinct < 50 || 10 * distinct < count then
    Tezt_core.Test.fail "Only %d distinct scenarios out of %d" distinct count ;
  Lwt.return_unit
