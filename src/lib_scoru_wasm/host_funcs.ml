(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2022 TriliTech <contact@trili.tech>                         *)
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
open Tezos_webassembly_interpreter
open Instance

module Error = struct
  type t =
    | Store_key_too_large
    | Store_invalid_key
    | Store_not_a_value
    | Store_invalid_access
    | Store_value_size_exceeded
    | Memory_invalid_access
    | Input_output_too_large
    | Generic_invalid_access
    | Store_readonly_value
    | Store_not_a_node
    | Full_outbox
    | Store_invalid_subkey_index
    | Store_value_already_exists
    | Nds_database_out_of_bounds
    | Nds_resize_invalid
    | Nds_not_enabled

  (** [code error] returns the error code associated to the error. *)
  let code = function
    | Store_key_too_large -> -1l
    | Store_invalid_key -> -2l
    | Store_not_a_value -> -3l
    | Store_invalid_access -> -4l
    | Store_value_size_exceeded -> -5l
    | Memory_invalid_access -> -6l
    | Input_output_too_large -> -7l
    | Generic_invalid_access -> -8l
    | Store_readonly_value -> -9l
    | Store_not_a_node -> -10l
    | Full_outbox -> -11l
    | Store_invalid_subkey_index -> -12l
    | Store_value_already_exists -> -13l
    | Nds_database_out_of_bounds -> -14l
    | Nds_resize_invalid -> -15l
    | Nds_not_enabled -> -16l
end

module type Memory_access = sig
  type t

  (** TODO Use the same type for offsets & memory size *)

  type size := int

  type addr := int32

  val store_bytes : t -> addr -> string -> unit Lwt.t

  (** [store_bytes_from_bytes mem addr data] is [store_bytes mem addr]
      from a [bytes] without going through an intermediate [string],
      saving one copy on the hot write path. *)
  val store_bytes_from_bytes : t -> addr -> bytes -> unit Lwt.t

  val load_bytes : t -> addr -> size -> string Lwt.t

  val load_bytes_to_bytes : t -> addr -> size -> bytes Lwt.t

  val store_num : t -> addr -> addr -> Values.num -> unit Lwt.t

  val bound : t -> int64

  val exn_to_error : default:Error.t -> exn -> Error.t
end

module Memory_access_interpreter :
  Memory_access with type t = Instance.memory_inst = struct
  include Memory

  let exn_to_error ~(default : Error.t) exn =
    match exn with Memory.Bounds -> Error.Memory_invalid_access | _ -> default
end

exception Bad_input

exception Key_too_large of int

let check_key_length key_length = key_length > Durable.max_key_length

let return_error e = Lwt.return (Error.code e)

let extract_error_code = function
  | Error error -> return_error error
  | Ok res -> Lwt.return res

let extract_error durable = function
  | Error error -> Lwt.return (durable, Error.code error)
  | Ok res -> Lwt.return res

let check_memory memories =
  let crash_with msg = Error (Eval.Crash (Source.no_region, msg)) in
  match memories with
  | Host_funcs.No_memories_during_init ->
      crash_with "host functions must not access memory during initialisation"
  | Host_funcs.Available_memories memories
    when Vector.num_elements memories = 1l ->
      Ok memories
  | Host_funcs.Available_memories _ ->
      crash_with "caller module must have exactly 1 memory instance"

let retrieve_memory memories =
  match check_memory memories with
  | Ok memories -> Vector.get 0l memories
  | Error exn -> raise exn

type read_input_info = {level : int32; id : int32}

let read_input_info_encoding =
  let open Data_encoding in
  conv
    (function {level; id} -> (level, id))
    (fun (level, id) -> {level; id})
    (obj2
       (req "level" Data_encoding_utils.Little_endian.int32)
       (req "id" Data_encoding_utils.Little_endian.int32))

module Aux = struct
  module type S = sig
    type memory

    (** max size of intputs and outputs. *)
    val input_output_max_size : int

    val load_bytes :
      memory:memory -> addr:int32 -> size:int32 -> (string, int32) result Lwt.t

    val load_raw_bytes :
      memory:memory -> addr:int32 -> size:int32 -> (bytes, int32) result Lwt.t

    (** [store_bytes ~memory ~addr ~data] writes [data] into [memory] at
        [addr]. Returns [Error.Memory_invalid_access] (as an [int32]
        error code) on out-of-bounds writes rather than raising. *)
    val store_bytes :
      memory:memory -> addr:int32 -> data:string -> (unit, int32) result Lwt.t

    (** [store_bytes_from_bytes ~memory ~addr ~data] is {!store_bytes}
        from a [bytes] without going through an intermediate [string]. *)
    val store_bytes_from_bytes :
      memory:memory -> addr:int32 -> data:bytes -> (unit, int32) result Lwt.t

    (** [write_output ~output_buffer ~memory ~src ~num_bytes] reads
     num_bytes from the memory of module_inst starting at src and writes
     this to the output_buffer. It also checks that the input payload is
     no larger than `max_output`. It returns 0 for Ok. *)
    val write_output :
      output_buffer:Output_buffer.t ->
      memory:memory ->
      src:int32 ->
      num_bytes:int32 ->
      int32 Lwt.t

    (** [read_input ~input_buffer ~output_buffer ~memory ~level_offset
     ~id_offset ~dst ~max_bytes] reads `input_buffer` and writes its
     components to the memory based on the memory addreses offsets described.
     It also checks that the input payload is no larger than `max_input` and
     fails with `Input_output_too_large` otherwise. It returns the size of the
     payload. Note also that, if the level increases this function also updates
     the level of the output buffer and resets its id to zero. *)
    val read_input :
      input_buffer:Input_buffer.t ->
      memory:memory ->
      info_addr:int32 ->
      dst:int32 ->
      max_bytes:int32 ->
      int32 Lwt.t

    val store_exists :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      int32 Lwt.t

    val store_has :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      int32 Lwt.t

    val generic_store_delete :
      kind:Durable.kind ->
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      (Durable.t * int32) Lwt.t

    val store_copy :
      durable:Durable.t ->
      memory:memory ->
      from_key_offset:int32 ->
      from_key_length:int32 ->
      to_key_offset:int32 ->
      to_key_length:int32 ->
      (Durable.t * int32) Lwt.t

    val store_move :
      durable:Durable.t ->
      memory:memory ->
      from_key_offset:int32 ->
      from_key_length:int32 ->
      to_key_offset:int32 ->
      to_key_length:int32 ->
      (Durable.t * int32) Lwt.t

    val store_create :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      size:int32 ->
      (Durable.t * int32) Lwt.t

    val store_value_size :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      int32 Lwt.t

    val store_read :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      value_offset:int32 ->
      dest:int32 ->
      max_bytes:int32 ->
      int32 Lwt.t

    val store_write :
      reject_oversized:bool ->
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      value_offset:int32 ->
      src:int32 ->
      num_bytes:int32 ->
      (Durable.t * int32) Lwt.t

    val store_list_size :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      (Durable.t * int64) Lwt.t

    val store_get_nth_key :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      index:int64 ->
      dst:int32 ->
      max_size:int32 ->
      int32 Lwt.t

    val store_get_hash :
      durable:Durable.t ->
      memory:memory ->
      key_offset:int32 ->
      key_length:int32 ->
      dst:int32 ->
      max_size:int32 ->
      int32 Lwt.t

    val reveal :
      memory:memory ->
      dst:int32 ->
      max_bytes:int32 ->
      payload:bytes ->
      int32 Lwt.t

    val read_mem_for_debug :
      memory:memory -> src:int32 -> num_bytes:int32 -> string Lwt.t

    val write_debug :
      implem:Builtins.write_debug ->
      memory:memory ->
      src:int32 ->
      num_bytes:int32 ->
      unit Lwt.t
  end

  module Make (M : Memory_access) : S with type memory = M.t = struct
    type memory = M.t

    let input_output_max_size = 4096

    let guard func =
      let open Lwt_result_syntax in
      Lwt.catch
        (fun () ->
          let*! res = func () in
          return res)
        (function
          | Durable.Out_of_bounds _ -> fail Error.Store_invalid_access
          | Durable.Readonly_value -> fail Error.Store_readonly_value
          | Durable.Invalid_key _ -> fail Error.Store_invalid_key
          | Durable.Value_not_found -> fail Error.Store_not_a_value
          | Durable.Tree_not_found -> fail Error.Store_not_a_node
          | Durable.IO_too_large -> fail Error.Input_output_too_large
          | Durable.Index_too_large _ -> fail Error.Store_invalid_subkey_index
          | Output_buffer.Full_outbox -> fail Error.Full_outbox
          | exn ->
              fail @@ M.exn_to_error ~default:Error.Generic_invalid_access exn)

    module M = struct
      include M

      let load_bytes mem addr size =
        guard @@ fun () -> M.load_bytes mem addr size

      let load_bytes_to_bytes mem addr size =
        guard @@ fun () -> M.load_bytes_to_bytes mem addr size

      let store_bytes mem addr data =
        guard @@ fun () -> M.store_bytes mem addr data

      let store_bytes_from_bytes mem addr data =
        guard @@ fun () -> M.store_bytes_from_bytes mem addr data
    end

    let load_bytes ~memory ~addr ~size =
      let open Lwt_result_syntax in
      Lwt_result.map_error Error.code
      @@
      let size = Int32.to_int size in
      if size > input_output_max_size then fail Error.Input_output_too_large
      else M.load_bytes memory addr size

    let load_raw_bytes ~memory ~addr ~size =
      let open Lwt_result_syntax in
      Lwt_result.map_error Error.code
      @@
      let size = Int32.to_int size in
      if size > input_output_max_size then fail Error.Input_output_too_large
      else M.load_bytes_to_bytes memory addr size

    let store_bytes ~memory ~addr ~data =
      let open Lwt_result_syntax in
      Lwt_result.map_error Error.code
      @@
      let size = String.length data in
      if size > input_output_max_size then fail Error.Input_output_too_large
      else M.store_bytes memory addr data

    let store_bytes_from_bytes ~memory ~addr ~data =
      let open Lwt_result_syntax in
      Lwt_result.map_error Error.code
      @@
      let size = Bytes.length data in
      if size > input_output_max_size then fail Error.Input_output_too_large
      else M.store_bytes_from_bytes memory addr data

    let load_key_from_memory key_offset key_length memory =
      let open Lwt_result_syntax in
      let key_length = Int32.to_int key_length in
      if check_key_length key_length then fail Error.Store_key_too_large
      else
        let* key = M.load_bytes memory key_offset key_length in
        guard (fun () -> Lwt.return (Durable.key_of_string_exn key))

    (* [check_address memory address length] checks a value of size [length] can
       be safely stored at the [address] in the [memory]. *)
    let check_address memory address length =
      let open Result_syntax in
      let size = M.bound memory in
      let address = I64_convert.extend_i32_u address in
      let* length =
        if length < 0l then fail Error.Memory_invalid_access
        else return (Int64.of_int32 length)
      in
      if Int64.add address length < size then return_unit
      else fail Error.Memory_invalid_access

    let read_input ~input_buffer ~memory ~info_addr ~dst ~max_bytes =
      let open Lwt_result_syntax in
      let*! res =
        Lwt.catch
          (fun () ->
            (* Check the input info can be safely stored in the memory at the
               given address. *)
            let*? () =
              match
                Data_encoding.Binary.maximum_length read_input_info_encoding
              with
              | Some length ->
                  check_address memory info_addr (Int32.of_int length)
              | None ->
                  (* According to the representation of read_input_info the size
                     is always fixed (8 bytes), there's no reason this value can
                     fail. *)
                  Error Error.Generic_invalid_access
            in
            (* We never read more than the maximum bytes expected from the
               protocol. Contrary to `write_output` were the control of the size
               of the output is managed by the kernel and can be bigger than the
               protocol accepted value, this does not lead to an error since the
               value is enforced by the protocol. This is purely defensive. *)
            let max_bytes =
              Int32.min (Int32.of_int input_output_max_size) max_bytes
            in
            (* Check the input payload can be safely stored in the memory at the
               given address and with the maximum expected size. *)
            let*? () = check_address memory dst max_bytes in
            (* Once we know the input can be contained in the memory, we can
               safely dequeue it. *)
            let*! {raw_level; message_counter; payload} =
              Input_buffer.dequeue input_buffer
            in
            let input_size = Bytes.length payload in
            let input_size =
              if
                Tezos_webassembly_interpreter.I32.le_u
                  max_bytes
                  (Int32.of_int input_size)
              then Int32.to_int max_bytes
              else input_size
            in
            (* [input_size] is at most 4,096 bytes (enforced by the protocol),
               so [Bytes.sub] won't raise an exception. *)
            let payload = Bytes.sub payload 0 input_size in
            let* () = M.store_bytes memory dst (Bytes.to_string payload) in
            let* () =
              M.store_bytes
                memory
                info_addr
                (Data_encoding.Binary.to_string_exn
                   read_input_info_encoding
                   {level = raw_level; id = Z.to_int32 message_counter})
            in
            return (Int32.of_int input_size))
          (fun exn ->
            match exn with
            | Input_buffer.Dequeue_from_empty_queue -> return 0l
            | _ -> fail Error.Generic_invalid_access)
      in
      extract_error_code res

    let write_output ~output_buffer ~memory ~src ~num_bytes =
      let open Lwt_result_syntax in
      let*! res =
        if num_bytes > Int32.of_int input_output_max_size then
          fail Error.Input_output_too_large
        else
          let num_bytes = Int32.to_int num_bytes in
          let* payload = M.load_bytes memory src num_bytes in
          let* Output_buffer.{outbox_level = _; message_index = _} =
            guard (fun () ->
                Output_buffer.push_message
                  output_buffer
                  (Bytes.of_string payload))
          in
          return 0l
      in
      extract_error_code res

    let store_exists ~durable ~memory ~key_offset ~key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let*! res = Durable.exists durable key in
        return (if res then 1l else 0l)
      in
      extract_error_code res

    let store_has_unknown_key = 0l

    let store_has_value_only = 1l

    let store_has_subtrees_only = 2l

    let store_has_value_and_subtrees = 3l

    let store_has ~durable ~memory ~key_offset ~key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let*! value_opt = Durable.find_value durable key in
        let*! num_subtrees = Durable.count_subtrees durable key in
        match (value_opt, num_subtrees) with
        | None, 0 -> return store_has_unknown_key
        | Some _, 1 -> return store_has_value_only
        | None, _ -> return store_has_subtrees_only
        | _ -> return store_has_value_and_subtrees
      in
      extract_error_code res

    let generic_store_delete ~kind ~durable ~memory ~key_offset ~key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let+ durable = guard (fun () -> Durable.delete ~kind durable key) in
        (durable, 0l)
      in
      extract_error durable res

    let store_list_size ~durable ~memory ~key_offset ~key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let+ num_subtrees =
          guard (fun () -> Durable.count_subtrees durable key)
        in
        (durable, I64.of_int_s num_subtrees)
      in
      match res with
      | Error error -> Lwt.return (durable, Int64.of_int32 (Error.code error))
      | Ok res -> Lwt.return res

    let store_copy ~durable ~memory ~from_key_offset ~from_key_length
        ~to_key_offset ~to_key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* from_key =
          load_key_from_memory from_key_offset from_key_length memory
        in
        let* to_key = load_key_from_memory to_key_offset to_key_length memory in
        let+ durable =
          guard (fun () -> Durable.copy_tree_exn durable from_key to_key)
        in
        (durable, 0l)
      in
      extract_error durable res

    let store_move ~durable ~memory ~from_key_offset ~from_key_length
        ~to_key_offset ~to_key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* from_key =
          load_key_from_memory from_key_offset from_key_length memory
        in
        let* to_key = load_key_from_memory to_key_offset to_key_length memory in
        let+ durable =
          guard (fun () -> Durable.move_tree_exn durable from_key to_key)
        in
        (durable, 0l)
      in
      extract_error durable res

    let store_create ~durable ~memory ~key_offset ~key_length ~size =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let* () =
          (* Internally there's no distinction between signed and unsigned
             value, as such a negative value can be considered as an unsigned 32
             bits integer. By convention and construction, we cannot have values
             above Int32.max_int (`store_value_size` returns a size up tp
             Int32.max_int, the negative values are error codes, `store_write`
             checks that the offset + bytes are always within [0 ..
             Int32.max_int]).

             The error stating the size exceeded is then correct. *)
          if size < Int32.zero then fail Error.Store_value_size_exceeded
          else return_unit
        in
        let* allocated_durable =
          guard (fun () ->
              Durable.create_value_exn durable key (Int64.of_int32 size))
        in
        match allocated_durable with
        | None -> fail Error.Store_value_already_exists
        | Some durable -> return (durable, 0l)
      in
      extract_error durable res

    let store_value_size_aux ~durable ~key =
      let open Lwt_result_syntax in
      let* bytes = guard (fun () -> Durable.find_value durable key) in
      match bytes with
      | Some bytes ->
          let size = Tezos_lazy_containers.Chunked_byte_vector.length bytes in
          return (Int64.to_int32 size)
      | None -> fail Error.Store_not_a_value

    let store_value_size ~durable ~memory ~key_offset ~key_length =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        store_value_size_aux ~durable ~key
      in
      extract_error_code res

    let store_read ~durable ~memory ~key_offset ~key_length ~value_offset ~dest
        ~max_bytes =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let value_offset = Int64.of_int32 value_offset in
        let max_bytes = Int64.of_int32 max_bytes in
        let* value =
          guard (fun () ->
              Durable.read_value_exn durable key value_offset max_bytes)
        in
        let* () = M.store_bytes memory dest value in
        return (Int32.of_int (String.length value))
      in
      extract_error_code res

    let store_write ~reject_oversized ~durable ~memory ~key_offset ~key_length
        ~value_offset ~src ~num_bytes =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let*! value_size_err = store_value_size_aux ~durable ~key in
        let* value_size =
          match value_size_err with
          | Ok s -> return s
          | Error Error.Store_not_a_value -> return 0l
          | Error e -> fail e
        in
        let* () =
          (* Checks for overflow. *)
          if value_size > Int32.add value_size num_bytes then
            fail Error.Store_value_size_exceeded
          else return_unit
        in
        let value_offset = Int64.of_int32 value_offset in
        let num_bytes = Int32.to_int num_bytes in
        let* () =
          if
            reject_oversized
            && Int64.compare (Int64.of_int num_bytes) Durable.max_store_io_size
               > 0
          then fail Error.Input_output_too_large
          else return_unit
        in
        let* payload = M.load_bytes memory src num_bytes in
        let+ durable =
          guard (fun () ->
              Durable.write_value_exn durable key value_offset payload)
        in
        (durable, 0l)
      in
      extract_error durable res

    let store_get_nth_key ~durable ~memory ~key_offset ~key_length ~index ~dst
        ~max_size =
      let open Lwt_result_syntax in
      let*! res =
        let index = Int64.to_int index in
        let* key = load_key_from_memory key_offset key_length memory in
        let* result =
          guard (fun () -> Durable.subtree_name_at durable key index)
        in
        let result_size = String.length result in
        let max_size = Int32.to_int max_size in
        let result =
          if max_size < result_size then String.sub result 0 max_size
          else result
        in
        let+ () =
          if result <> "" then M.store_bytes memory dst result else return_unit
        in
        Int32.of_int @@ String.length result
      in
      extract_error_code res

    let store_get_hash ~durable ~memory ~key_offset ~key_length ~dst ~max_size =
      let open Lwt_result_syntax in
      let*! res =
        let* key = load_key_from_memory key_offset key_length memory in
        let* result =
          guard (fun () -> Durable.hash_exn ~kind:Directory durable key)
        in
        let result =
          Data_encoding.Binary.to_string_exn Context_hash.encoding result
        in
        let result_size = String.length result in
        let max_size = Int32.to_int max_size in
        let result =
          if max_size < result_size then String.sub result 0 max_size
          else result
        in
        let+ () =
          if result <> "" then M.store_bytes memory dst result else return_unit
        in
        Int32.of_int @@ String.length result
      in
      extract_error_code res

    let reveal ~memory ~dst ~max_bytes ~payload =
      let open Lwt_syntax in
      let* res =
        let open Lwt_result_syntax in
        let payload_size = Bytes.length payload in
        let revealed_bytes = min payload_size (Int32.to_int max_bytes) in
        let payload = Bytes.sub payload 0 revealed_bytes in
        let+ () = M.store_bytes memory dst (Bytes.to_string payload) in
        Int32.of_int revealed_bytes
      in
      extract_error_code res

    let read_mem_for_debug ~memory ~src ~num_bytes =
      let open Lwt.Syntax in
      let get_error_message = function
        | err -> Printf.sprintf "Error code: %ld" @@ Error.code err
      in
      let+ result = M.load_bytes memory src (I32.to_int_u num_bytes) in
      Result.fold ~ok:Fun.id ~error:get_error_message result

    let write_debug_impl ~memory:_ ~src:_ ~num_bytes:_ = Lwt.return_unit

    let alternate_write_debug_impl ~f ~memory ~src ~num_bytes =
      let open Lwt.Syntax in
      let* result = read_mem_for_debug ~memory ~src ~num_bytes in
      Lwt.catch (fun () -> f result) (fun _exn -> Lwt_syntax.return_unit)

    let write_debug ~implem =
      match implem with
      | Builtins.Noop -> write_debug_impl
      | Printer f -> alternate_write_debug_impl ~f
  end

  include Make (Memory_access_interpreter)
end

module Tick_model = struct
  include Tezos_webassembly_interpreter.Tick_model

  (* Note that we cannot have negative key length since their unsigned
     representation is taken into account, and it will result in an error before
     actually reading the memory. As such, it is safe to use the "unsafe"
     version here. *)

  let read_key_in_memory key_length =
    of_int32_exn key_length * ticks_per_byte_read

  let value_written_in_memory value_size =
    of_int32_exn value_size * ticks_per_byte_written

  let value_read_from_memory value_size =
    of_int32_exn value_size * ticks_per_byte_read

  let tree_access = one

  let tree_move = one

  let tree_copy = one

  let tree_deletion = one

  let tree_write = one

  let tree_read = one

  let with_error result compute_ticks =
    if result < 0l then nop else compute_ticks ()

  (* TODO: https://linear.app/tezos/issue/L2-2189
     The NDS host functions do not charge the per-byte costs below yet.
  *)

  (** {2 NDS backend tick costs}

      Same model as tree operations: one tick per backend call,
      plus memory I/O costs per byte read/written. *)

  let nds_access = one

  let nds_read = one

  let nds_write = one

  let nds_delete = one

  let nds_move = one

  let nds_copy = one

  let nds_clear = one

  let nds_size = one

  let nds_resize = one

  let nds_hash = one
end

let value i = Values.(Num (I32 i))

let read_input_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let read_input_name = "tezos_read_input"

let read_input_ticks input_size =
  Tick_model.(
    with_error input_size (fun () -> value_written_in_memory input_size) |> to_z)

let read_input =
  Host_funcs.Host_func
    (fun input_buffer _output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | [
       Values.(Num (I32 info_addr));
       Values.(Num (I32 dst));
       Values.(Num (I32 max_bytes));
      ] ->
          let* memory = retrieve_memory memories in
          let* written_bytes =
            Aux.read_input ~input_buffer ~memory ~info_addr ~dst ~max_bytes
          in
          Lwt.return
            (durable, [value written_bytes], read_input_ticks written_bytes)
      | _ -> raise Bad_input)

let write_output_name = "tezos_write_output"

let write_output_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let write_output_ticks output_size =
  Tick_model.(
    with_error output_size (fun () -> value_read_from_memory output_size)
    |> to_z)

let write_output =
  Host_funcs.Host_func
    (fun _input_buffer output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | [Values.(Num (I32 src)); Values.(Num (I32 num_bytes))] ->
          let* memory = retrieve_memory memories in
          let* read_bytes =
            Aux.write_output ~output_buffer ~memory ~src ~num_bytes
          in
          Lwt.return (durable, [value read_bytes], write_output_ticks read_bytes)
      | _ -> raise Bad_input)

let write_debug_name = "tezos_write_debug"

let write_debug_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Vector.empty () in
  Types.FuncType (input_types, output_types)

(* [write_debug ~debug] accepts a pointer to the start of a sequence of
   bytes, and a length.

   The PVM, however, does not check that these are valid: from its
   point of view, [write_debug] is a no-op. *)
let write_debug ~implem =
  let open Lwt.Syntax in
  let run = Aux.write_debug ~implem in
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      let* memory = retrieve_memory memories in
      match inputs with
      | [Values.(Num (I32 src)); Values.(Num (I32 num_bytes))] ->
          let+ () = run ~memory ~src ~num_bytes in
          (* Write_debug is considered a no-op, it shouldn't take more than the
             default ticks. *)
          (durable, [], Tick_model.(to_z nop))
      | _ -> raise Bad_input)

let store_exists_name = "tezos_store_exists"

let store_exists_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let store_exists_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_exists =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | [Values.(Num (I32 key_offset)); Values.(Num (I32 key_length))] ->
          let* memory = retrieve_memory memories in
          let+ r =
            Aux.store_exists
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
          in
          (durable, [value r], store_exists_ticks key_length r)
      | _ -> raise Bad_input)

let store_has_name = "tezos_store_has"

let store_has_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let store_has_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_has =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | [Values.(Num (I32 key_offset)); Values.(Num (I32 key_length))] ->
          let* memory = retrieve_memory memories in
          let+ r =
            Aux.store_has
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
          in
          (durable, [value r], store_has_ticks key_length r)
      | _ -> raise Bad_input)

let store_delete_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_deletion)
    |> to_z)

let generic_store_delete ~kind =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      match inputs with
      | [Values.(Num (I32 key_offset)); Values.(Num (I32 key_length))] ->
          let open Lwt.Syntax in
          let* memory = retrieve_memory memories in
          let+ durable, code =
            Aux.generic_store_delete
              ~kind
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
          in
          ( Durable.to_storage durable,
            [value code],
            store_delete_ticks key_length code )
      | _ -> raise Bad_input)

let store_delete_name = "tezos_store_delete"

let store_delete_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Vector.of_list [Types.NumType I32Type] in
  Types.FuncType (input_types, output_types)

let store_delete = generic_store_delete ~kind:Durable.Directory

let store_delete_value_name = "tezos_store_delete_value"

let store_delete_value_type = store_delete_type

let store_delete_value = generic_store_delete ~kind:Durable.Value

let store_create_name = "tezos_store_create"

let store_create_type =
  let open Instance in
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Vector.of_list Types.[NumType I32Type] in
  Types.FuncType (input_types, output_types)

(* `store_create` does not write anything, simply allocates a new value in the
   storage. As such, it doesn't need to be tickified more than reading the key
   and accessing the durable storage. *)
let store_create_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_create =
  let open Lwt_syntax in
  let open Values in
  Host_funcs.Host_func
    (fun _input _output durable memories inputs ->
      match inputs with
      | [Num (I32 key_offset); Num (I32 key_length); Num (I32 size)] ->
          let* memory = retrieve_memory memories in
          let+ durable, res =
            Aux.store_create
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
              ~size
          in
          ( Durable.to_storage durable,
            [value res],
            store_create_ticks key_length res )
      | _ -> raise Bad_input)

let store_value_size_name = "tezos_store_value_size"

let store_value_size_type =
  let open Instance in
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Vector.of_list Types.[NumType I32Type] in
  Types.FuncType (input_types, output_types)

let store_value_size_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_value_size =
  let open Lwt_syntax in
  let open Values in
  Host_funcs.Host_func
    (fun _input _output durable memories inputs ->
      match inputs with
      | [Num (I32 key_offset); Num (I32 key_length)] ->
          let* memory = retrieve_memory memories in
          let+ res =
            Aux.store_value_size
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
          in
          (durable, [value res], store_value_size_ticks key_length res)
      | _ -> raise Bad_input)

let store_list_size_name = "tezos_store_list_size"

let store_list_size_type =
  let open Instance in
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I64Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let store_list_size_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_list_size =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | [Values.(Num (I32 key_offset)); Values.(Num (I32 key_length))] ->
          let* memory = retrieve_memory memories in
          let+ durable, result =
            Aux.store_list_size
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
          in
          ( Durable.to_storage durable,
            [Values.(Num (I64 result))],
            store_list_size_ticks key_length (Int64.to_int32 result) )
      | _ -> raise Bad_input)

let store_get_nth_key_name = "tezos_store_get_nth_key_list"

let store_get_nth_key_type =
  let input_types =
    Types.
      [
        NumType I32Type;
        NumType I32Type;
        NumType I64Type;
        NumType I32Type;
        NumType I32Type;
      ]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let store_get_nth_key_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_get_nth_key =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | Values.
          [
            Num (I32 key_offset);
            Num (I32 key_length);
            Num (I64 index);
            Num (I32 dst);
            Num (I32 max_size);
          ] ->
          let* memory = retrieve_memory memories in
          let+ result =
            Aux.store_get_nth_key
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
              ~index
              ~dst
              ~max_size
          in
          (durable, [value result], store_get_nth_key_ticks key_length result)
      | _ -> raise Bad_input)

let store_get_hash_name = "tezos_internal_store_get_hash"

let store_get_hash_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type; NumType I32Type]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let store_get_hash_ticks key_size result =
  Tick_model.(
    with_error result (fun () -> read_key_in_memory key_size + tree_access)
    |> to_z)

let store_get_hash =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      let open Lwt.Syntax in
      match inputs with
      | Values.
          [
            Num (I32 key_offset);
            Num (I32 key_length);
            Num (I32 dst);
            Num (I32 max_size);
          ] ->
          let* memory = retrieve_memory memories in
          let+ result =
            Aux.store_get_hash
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
              ~dst
              ~max_size
          in
          (durable, [value result], store_get_hash_ticks key_length result)
      | _ -> raise Bad_input)

let store_copy_name = "tezos_store_copy"

let store_copy_type =
  let open Instance in
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type; NumType I32Type]
    |> Vector.of_list
  in
  let output_types = Vector.of_list Types.[NumType I32Type] in
  Types.FuncType (input_types, output_types)

let store_copy_ticks from_key_size to_key_size result =
  Tick_model.(
    with_error result (fun () ->
        read_key_in_memory from_key_size
        + read_key_in_memory to_key_size
        + tree_copy)
    |> to_z)

let store_copy =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      match inputs with
      | [
       Values.(Num (I32 from_key_offset));
       Values.(Num (I32 from_key_length));
       Values.(Num (I32 to_key_offset));
       Values.(Num (I32 to_key_length));
      ] ->
          let open Lwt.Syntax in
          let* memory = retrieve_memory memories in
          let durable = Durable.of_storage_exn durable in
          let+ durable, code =
            Aux.store_copy
              ~durable
              ~memory
              ~from_key_offset
              ~from_key_length
              ~to_key_offset
              ~to_key_length
          in
          ( Durable.to_storage durable,
            [value code],
            store_copy_ticks from_key_length to_key_length code )
      | _ -> raise Bad_input)

let store_move_name = "tezos_store_move"

let store_move_type =
  let open Instance in
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type; NumType I32Type]
    |> Vector.of_list
  in
  let output_types = Vector.of_list Types.[NumType I32Type] in
  Types.FuncType (input_types, output_types)

let store_move_ticks from_key_size to_key_size result =
  Tick_model.(
    with_error result (fun () ->
        read_key_in_memory from_key_size
        + read_key_in_memory to_key_size
        + tree_move)
    |> to_z)

let store_move =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      match inputs with
      | [
       Values.(Num (I32 from_key_offset));
       Values.(Num (I32 from_key_length));
       Values.(Num (I32 to_key_offset));
       Values.(Num (I32 to_key_length));
      ] ->
          let open Lwt.Syntax in
          let* memory = retrieve_memory memories in
          let durable = Durable.of_storage_exn durable in
          let+ durable, code =
            Aux.store_move
              ~durable
              ~memory
              ~from_key_offset
              ~from_key_length
              ~to_key_offset
              ~to_key_length
          in
          ( Durable.to_storage durable,
            [value code],
            store_move_ticks to_key_length from_key_length code )
      | _ -> raise Bad_input)

let store_read_name = "tezos_store_read"

let store_read_type =
  let input_types =
    Types.
      [
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
      ]
    |> Vector.of_list
  in
  let output_types = Vector.of_list Types.[NumType I32Type] in
  Types.FuncType (input_types, output_types)

let store_read_ticks key_size value_size =
  Tick_model.(
    with_error value_size (fun () ->
        read_key_in_memory key_size
        + tree_access
        + value_written_in_memory value_size)
    |> to_z)

let store_read =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      match inputs with
      | [
       Values.(Num (I32 key_offset));
       Values.(Num (I32 key_length));
       Values.(Num (I32 value_offset));
       Values.(Num (I32 dest));
       Values.(Num (I32 max_bytes));
      ] ->
          let open Lwt.Syntax in
          let* memory = retrieve_memory memories in
          let+ len =
            Aux.store_read
              ~durable:(Durable.of_storage_exn durable)
              ~memory
              ~key_offset
              ~key_length
              ~value_offset
              ~dest
              ~max_bytes
          in
          (durable, [value len], store_read_ticks key_length len)
      | _ -> raise Bad_input)

let reveal_preimage_name = "tezos_reveal_preimage"

let reveal_preimage_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type; NumType I32Type]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let reveal_preimage_parse_args memories args =
  match args with
  | Values.
      [
        Num (I32 hash_addr);
        Num (I32 hash_size);
        Num (I32 base);
        Num (I32 max_bytes);
      ] ->
      let open Lwt_result_syntax in
      let*! memory = retrieve_memory memories in
      let* hash = Aux.load_bytes ~memory ~addr:hash_addr ~size:hash_size in
      Lwt_result.return
        (Wasm_pvm_state.reveal_raw_data hash, Host_funcs.{base; max_bytes})
  | _ -> raise Bad_input

let reveal_preimage = Host_funcs.Reveal_func reveal_preimage_parse_args

let reveal_metadata_name = "tezos_reveal_metadata"

let reveal_metadata_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

(* The rollup address is a 20-byte hash. The origination level is
   a 4-byte (32bit) integer. *)
let metadata_size = Int32.add 20l 4l

let reveal_metadata_parse_args _memories args =
  match args with
  | Values.[Num (I32 base); Num (I32 max_bytes)] ->
      Lwt.return
        (Ok (Wasm_pvm_state.reveal_metadata, Host_funcs.{base; max_bytes}))
  | _ -> raise Bad_input

let reveal_metadata = Host_funcs.Reveal_func reveal_metadata_parse_args

let reveal_raw_name = "tezos_reveal"

let reveal_raw_type =
  let input_types =
    Types.[NumType I32Type; NumType I32Type; NumType I32Type; NumType I32Type]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let reveal_raw_parse_args memories args =
  match args with
  | Values.
      [
        Num (I32 payload_addr);
        Num (I32 payload_size);
        Num (I32 destination_addr);
        Num (I32 max_bytes);
      ] ->
      let open Lwt_result_syntax in
      let*! memory = retrieve_memory memories in
      let* payload =
        Aux.load_bytes ~memory ~addr:payload_addr ~size:payload_size
      in
      Lwt_result.return
        ( Host_funcs.(Reveal_raw payload),
          Host_funcs.{base = destination_addr; max_bytes} )
  | _ -> raise Bad_input

let reveal_raw = Host_funcs.Reveal_func reveal_raw_parse_args

let store_write_name = "tezos_write_read"

let store_write_type =
  let input_types =
    Types.
      [
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
      ]
    |> Vector.of_list
  in
  let output_types = Vector.of_list Types.[NumType I32Type] in
  Types.FuncType (input_types, output_types)

let store_write_ticks key_size value_size result =
  Tick_model.(
    with_error result (fun () ->
        read_key_in_memory key_size
        + tree_access
        + value_read_from_memory value_size)
    |> to_z)

let store_write ~reject_oversized =
  Host_funcs.Host_func
    (fun _input_buffer _output_buffer durable memories inputs ->
      match inputs with
      | [
       Values.(Num (I32 key_offset));
       Values.(Num (I32 key_length));
       Values.(Num (I32 value_offset));
       Values.(Num (I32 src));
       Values.(Num (I32 num_bytes));
      ] ->
          let open Lwt.Syntax in
          let* memory = retrieve_memory memories in
          let durable = Durable.of_storage_exn durable in
          let+ durable, code =
            Aux.store_write
              ~reject_oversized
              ~durable
              ~memory
              ~key_offset
              ~key_length
              ~value_offset
              ~src
              ~num_bytes
          in
          ( Durable.to_storage durable,
            [value code],
            store_write_ticks key_length num_bytes code )
      | _ -> raise Bad_input)

module Nds_aux = struct
  (** Size in bytes of an NDS hash (Blake3-256). The natural full-length
      output of {!database_get_hash}; callers
      supplying a smaller [max_bytes] receive a truncated prefix. *)
  let nds_hash_size = 32l

  (** [Int32.max_int] boxed once as an [int64], reused by the
      [store_value_size] overflow guard so the comparison does not
      allocate a fresh [int64] per call. *)
  let max_int32_as_int64 = Int64.of_int32 Int32.max_int

  (** Map NDS errors to host function error codes. *)
  let nds_error_code = function
    | Nds_errors.Key_not_found -> Error.code Error.Store_not_a_value
    | Nds_errors.Key_too_long -> Error.code Error.Store_key_too_large
    | Nds_errors.Io_request_too_large -> Error.code Error.Input_output_too_large
    | Nds_errors.Offset_too_large -> Error.code Error.Store_invalid_access
    | Nds_errors.Value_size_too_large ->
        Error.code Error.Store_value_size_exceeded
    | Nds_errors.Database_index_out_of_bounds ->
        Error.code Error.Nds_database_out_of_bounds
    | Nds_errors.Registry_resize_too_large ->
        Error.code Error.Nds_resize_invalid

  let extract_nds_error_code = function
    | Error code -> Lwt.return code
    | Ok res -> Lwt.return res

  let map_nds r = Result.map_error nds_error_code r

  module type S = sig
    type memory

    val registry_resize : nds:Nds.t -> diff:int64 -> int32 Lwt.t

    val registry_copy : nds:Nds.t -> src:int64 -> dst:int64 -> int32 Lwt.t

    val registry_move : nds:Nds.t -> src:int64 -> dst:int64 -> int32 Lwt.t

    val registry_clear : nds:Nds.t -> db_index:int64 -> int32 Lwt.t

    val store_exists :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      key_offset:int32 ->
      key_len:int32 ->
      int32 Lwt.t

    val store_read :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      key_offset:int32 ->
      key_len:int32 ->
      offset:int64 ->
      dst:int32 ->
      max_bytes:int32 ->
      int32 Lwt.t

    val store_write :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      key_offset:int32 ->
      key_len:int32 ->
      offset:int64 ->
      src:int32 ->
      num_bytes:int32 ->
      int32 Lwt.t

    val store_set :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      key_offset:int32 ->
      key_len:int32 ->
      src:int32 ->
      num_bytes:int32 ->
      int32 Lwt.t

    val store_delete :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      key_offset:int32 ->
      key_len:int32 ->
      int32 Lwt.t

    val store_value_size :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      key_offset:int32 ->
      key_len:int32 ->
      int32 Lwt.t

    val database_get_hash :
      nds:Nds.t ->
      memory:memory ->
      db_index:int64 ->
      dst:int32 ->
      max_bytes:int32 ->
      int32 Lwt.t
  end

  module Make (Memory_access : Memory_access) :
    S with type memory = Memory_access.t = struct
    type memory = Memory_access.t

    module Aux = Aux.Make (Memory_access)

    (* The two memory implementations write differently past the end of
       the memory: the interpreter's [Partial_memory] stores byte by byte
       and commits the in-bounds prefix before the out-of-bounds byte
       raises, while Wasmer's [Memory.set_string] checks the range and
       writes nothing.  Rejecting the write up front is what makes them
       agree.  An empty write accesses no byte, so it checks no bound. *)
    let check_write memory ~addr ~size =
      let open Result_syntax in
      if Compare.Int.(size = 0) then return_unit
      else
        let bound = Memory_access.bound memory in
        let addr = I64_convert.extend_i32_u addr in
        if Int64.compare (Int64.add addr (Int64.of_int size)) bound <= 0 then
          return_unit
        else fail (Error.code Error.Memory_invalid_access)

    (** [registry_resize ~nds ~diff] queries the current registry size and
      then, if [diff] is non-zero, adjusts the registry by [diff]
      databases. Returns the new size as [int32].

      - [diff = 0] is a pure size query (no [Nds.resize] call).
      - [new_size < 0] returns [Nds_resize_invalid] without touching
        the registry.
      - [new_size > Int32.max_int] returns [Nds_resize_invalid] without
        touching the registry.
      - The Rust backend additionally enforces "delta of at most one"
        and reports out-of-range deltas as
        [Nds_errors.Registry_resize_too_large], which maps to
        [Nds_resize_invalid] (also [-15]).
  *)
    let registry_resize ~nds ~diff =
      let open Lwt_result_syntax in
      let*! res =
        let size = Nds.size nds in
        let new_size = Int64.add size diff in
        if
          Int64.compare new_size 0L < 0
          || Int64.compare new_size max_int32_as_int64 > 0
        then fail (Error.code Error.Nds_resize_invalid)
        else if Int64.equal diff 0L then return (Int64.to_int32 new_size)
        else
          let*? () = map_nds (Nds.resize nds new_size) in
          return (Int64.to_int32 new_size)
      in
      extract_nds_error_code res

    let registry_copy ~nds ~src ~dst =
      map_nds (Nds.copy_database nds ~src ~dst)
      |> Result.map (fun () -> 0l)
      |> extract_nds_error_code

    let registry_move ~nds ~src ~dst =
      map_nds (Nds.move_database nds ~src ~dst)
      |> Result.map (fun () -> 0l)
      |> extract_nds_error_code

    let registry_clear ~nds ~db_index =
      map_nds (Nds.clear nds db_index)
      |> Result.map (fun () -> 0l)
      |> extract_nds_error_code

    let store_exists ~nds ~memory ~db_index ~key_offset ~key_len =
      let open Lwt_result_syntax in
      let*! res =
        let* key = Aux.load_raw_bytes ~memory ~addr:key_offset ~size:key_len in
        let*? exists = map_nds (Nds.exists nds ~db_index ~key) in
        return (if exists then 1l else 0l)
      in
      extract_nds_error_code res

    let store_read ~nds ~memory ~db_index ~key_offset ~key_len ~offset ~dst
        ~max_bytes =
      let open Lwt_result_syntax in
      let*! res =
        (* Mirror [Aux.load_bytes]: reject oversized [max_bytes] before
         paying the NDS read cost, rather than letting [store_bytes]
         reject after the fact.  A negative one never reaches the backend
         as a huge unsigned length. *)
        if Int32.compare max_bytes 0l < 0 then
          fail (Error.code Error.Memory_invalid_access)
        else if
          Int32.compare max_bytes (Int32.of_int Aux.input_output_max_size) > 0
        then fail (Error.code Error.Input_output_too_large)
        else
          let* key =
            Aux.load_raw_bytes ~memory ~addr:key_offset ~size:key_len
          in
          let len = Int64.of_int32 max_bytes in
          let*? data = map_nds (Nds.read nds ~db_index ~key ~offset ~len) in
          let bytes_read = Int32.of_int (Bytes.length data) in
          (* Against the length of the value, not [max_bytes]: a kernel
             may ask for more bytes than it has room for at [dst], as
             long as what it reads fits. *)
          let*? () = check_write memory ~addr:dst ~size:(Bytes.length data) in
          let* () = Aux.store_bytes_from_bytes ~memory ~addr:dst ~data in
          return bytes_read
      in
      extract_nds_error_code res

    let store_write ~nds ~memory ~db_index ~key_offset ~key_len ~offset ~src
        ~num_bytes =
      let open Lwt_result_syntax in
      let*! res =
        let* key = Aux.load_raw_bytes ~memory ~addr:key_offset ~size:key_len in
        let* data = Aux.load_raw_bytes ~memory ~addr:src ~size:num_bytes in
        let*? total_len =
          map_nds (Nds.write nds ~db_index ~key ~offset ~value:data)
        in
        (* [Nds.write] returns [int64] because the backend tracks byte
         counts in platform-size integers. We narrow to [int32] here
         because the WASM ABI for [nds_store_write] declares an [i32]
         return (matching the classic [store_write] convention).

         The narrowing is lossless on this path: [total_len] equals
         [Bytes.length value], [value] was produced by
         [Aux.load_raw_bytes], and that helper rejects [size >
         input_output_max_size] (4096). So [total_len <= 4096] holds
         unconditionally here, and [Int64.to_int32] is a no-op
         modulo representation. *)
        return (Int64.to_int32 total_len)
      in
      extract_nds_error_code res

    let store_set ~nds ~memory ~db_index ~key_offset ~key_len ~src ~num_bytes =
      let open Lwt_result_syntax in
      let*! res =
        let* key = Aux.load_raw_bytes ~memory ~addr:key_offset ~size:key_len in
        let* data = Aux.load_raw_bytes ~memory ~addr:src ~size:num_bytes in
        let*? () = map_nds (Nds.set nds ~db_index ~key ~value:data) in
        return 0l
      in
      extract_nds_error_code res

    let store_delete ~nds ~memory ~db_index ~key_offset ~key_len =
      let open Lwt_result_syntax in
      let*! res =
        let* key = Aux.load_raw_bytes ~memory ~addr:key_offset ~size:key_len in
        let*? () = map_nds (Nds.delete nds ~db_index ~key) in
        return 0l
      in
      extract_nds_error_code res

    let store_value_size ~nds ~memory ~db_index ~key_offset ~key_len =
      let open Lwt_result_syntax in
      let*! res =
        let* key = Aux.load_raw_bytes ~memory ~addr:key_offset ~size:key_len in
        let*? len = map_nds (Nds.value_length nds ~db_index ~key) in
        (* [Nds.value_length] returns [int64] (backend platform-size
         integer). We must narrow to [int32] for the WASM ABI — but a
         silent [Int64.to_int32] would wrap to a negative code on
         values >= 2^31 bytes, indistinguishable from an error.
         Clamp explicitly to [Store_value_size_exceeded] so the
         kernel sees a well-defined error instead. *)
        if Int64.compare len max_int32_as_int64 > 0 then
          fail (Error.code Error.Store_value_size_exceeded)
        else return (Int64.to_int32 len)
      in
      extract_nds_error_code res

    let database_get_hash ~nds ~memory ~db_index ~dst ~max_bytes =
      let open Lwt_result_syntax in
      let*! res =
        (* A negative [max_bytes] is not a truncation request: rejected
           before [Bytes.sub], which raises [Invalid_argument] on a
           negative length. *)
        if Int32.compare max_bytes 0l < 0 then
          fail (Error.code Error.Memory_invalid_access)
        else
          let*? hash = map_nds (Nds.hash nds ~db_index) in
          let hash_len = Bytes.length hash in
          let max_bytes = Int32.to_int max_bytes in
          let written = Int.min hash_len max_bytes in
          let data =
            if Int.compare max_bytes hash_len < 0 then
              Bytes.sub hash 0 max_bytes
            else hash
          in
          let*? () = check_write memory ~addr:dst ~size:written in
          let* () = Aux.store_bytes_from_bytes ~memory ~addr:dst ~data in
          return (Int32.of_int written)
      in
      extract_nds_error_code res
  end

  include Make (Memory_access_interpreter)
end

let nds_disabled_code = Error.code Error.Nds_not_enabled

(* TODO: https://linear.app/tezos/issue/L2-2189
   When NDS is activated on chain, charge a cost per value byte and answer
   an error code for a negative key length.
*)
module Nds_ticks = struct
  (* Worst case: one [Nds.size] plus one [Nds.resize] backend call,
     charged unconditionally so the cost does not branch on the runtime
     [diff] value. *)
  let registry_resize () = Tick_model.(to_z (nds_size + nds_resize))

  let registry_copy () = Tick_model.(to_z nds_copy)

  let registry_move () = Tick_model.(to_z nds_move)

  let registry_clear () = Tick_model.(to_z nds_clear)

  let store_exists ~key_len =
    Tick_model.(to_z (read_key_in_memory key_len + nds_access))

  let store_read ~key_len =
    Tick_model.(to_z (read_key_in_memory key_len + nds_read))

  let store_write ~key_len =
    Tick_model.(to_z (read_key_in_memory key_len + nds_write))

  let store_set ~key_len =
    Tick_model.(to_z (read_key_in_memory key_len + nds_write))

  let store_delete ~key_len =
    Tick_model.(to_z (read_key_in_memory key_len + nds_delete))

  let store_value_size ~key_len =
    Tick_model.(to_z (read_key_in_memory key_len + nds_read))

  let database_get_hash () =
    Tick_model.(to_z (nds_hash + value_written_in_memory Nds_aux.nds_hash_size))
end

let nds_implem ~nds_host_functions_enabled ~extract_inputs ~ticks_from_input
    body =
  let open Lwt_syntax in
  let apply body inputs =
    let inputs = extract_inputs inputs in
    let ticks = ticks_from_input inputs in
    let* code = body inputs in
    return ([Values.(Num (I32 code))], ticks)
  in
  if not nds_host_functions_enabled then
    Host_funcs.Host_func
      (fun _input _output durable _memories inputs ->
        let* returned_value, ticks =
          apply (fun _ -> return nds_disabled_code) inputs
        in
        return (durable, returned_value, ticks))
  else
    Host_funcs.Nds_host_func
      (fun _input _output nds memories inputs ->
        let* returned_value, ticks = apply (body nds memories) inputs in
        return (nds, returned_value, ticks))

let nds_registry_resize ~nds_host_functions_enabled =
  let ticks_from_input _ = Nds_ticks.registry_resize () in
  let extract_inputs = function
    | [Values.Num (I64 diff)] -> diff
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds _memories diff -> Nds_aux.registry_resize ~nds ~diff

let nds_registry_copy ~nds_host_functions_enabled =
  let ticks_from_input _ = Nds_ticks.registry_copy () in
  let extract_inputs = function
    | [Values.Num (I64 src); Values.Num (I64 dst)] -> (src, dst)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds _memories (src, dst) -> Nds_aux.registry_copy ~nds ~src ~dst

let nds_registry_move ~nds_host_functions_enabled =
  let ticks_from_input _ = Nds_ticks.registry_move () in
  let extract_inputs = function
    | [Values.Num (I64 src); Values.Num (I64 dst)] -> (src, dst)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds _memories (src, dst) -> Nds_aux.registry_move ~nds ~src ~dst

let nds_registry_clear ~nds_host_functions_enabled =
  let ticks_from_input _ = Nds_ticks.registry_clear () in
  let extract_inputs = function
    | [Values.Num (I64 db_index)] -> db_index
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds _memories db_index -> Nds_aux.registry_clear ~nds ~db_index

let nds_store_exists ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input (_, _, key_len) = Nds_ticks.store_exists ~key_len in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 key_offset);
        Values.Num (I32 key_len);
      ] ->
        (db_index, key_offset, key_len)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, key_offset, key_len) ->
  let* memory = retrieve_memory memories in
  Nds_aux.store_exists ~nds ~memory ~db_index ~key_offset ~key_len

let nds_store_read ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input (_, _, key_len, _, _, _) =
    Nds_ticks.store_read ~key_len
  in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 key_offset);
        Values.Num (I32 key_len);
        Values.Num (I64 offset);
        Values.Num (I32 dst);
        Values.Num (I32 max_bytes);
      ] ->
        (db_index, key_offset, key_len, offset, dst, max_bytes)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, key_offset, key_len, offset, dst, max_bytes) ->
  let* memory = retrieve_memory memories in
  Nds_aux.store_read
    ~nds
    ~memory
    ~db_index
    ~key_offset
    ~key_len
    ~offset
    ~dst
    ~max_bytes

let nds_store_write ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input (_, _, key_len, _, _, _) =
    Nds_ticks.store_write ~key_len
  in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 key_offset);
        Values.Num (I32 key_len);
        Values.Num (I64 offset);
        Values.Num (I32 src);
        Values.Num (I32 num_bytes);
      ] ->
        (db_index, key_offset, key_len, offset, src, num_bytes)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, key_offset, key_len, offset, src, num_bytes) ->
  let* memory = retrieve_memory memories in
  Nds_aux.store_write
    ~nds
    ~memory
    ~db_index
    ~key_offset
    ~key_len
    ~offset
    ~src
    ~num_bytes

let nds_store_set ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input (_, _, key_len, _, _) = Nds_ticks.store_set ~key_len in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 key_offset);
        Values.Num (I32 key_len);
        Values.Num (I32 src);
        Values.Num (I32 num_bytes);
      ] ->
        (db_index, key_offset, key_len, src, num_bytes)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, key_offset, key_len, src, num_bytes) ->
  let* memory = retrieve_memory memories in
  Nds_aux.store_set ~nds ~memory ~db_index ~key_offset ~key_len ~src ~num_bytes

let nds_store_delete ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input (_, _, key_len) = Nds_ticks.store_delete ~key_len in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 key_offset);
        Values.Num (I32 key_len);
      ] ->
        (db_index, key_offset, key_len)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, key_offset, key_len) ->
  let* memory = retrieve_memory memories in
  Nds_aux.store_delete ~nds ~memory ~db_index ~key_offset ~key_len

let nds_store_value_size ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input (_, _, key_len) = Nds_ticks.store_value_size ~key_len in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 key_offset);
        Values.Num (I32 key_len);
      ] ->
        (db_index, key_offset, key_len)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, key_offset, key_len) ->
  let* memory = retrieve_memory memories in
  Nds_aux.store_value_size ~nds ~memory ~db_index ~key_offset ~key_len

let nds_database_get_hash ~nds_host_functions_enabled =
  let open Lwt.Syntax in
  let ticks_from_input _ = Nds_ticks.database_get_hash () in
  let extract_inputs = function
    | [
        Values.Num (I64 db_index);
        Values.Num (I32 dst);
        Values.Num (I32 max_bytes);
      ] ->
        (db_index, dst, max_bytes)
    | _ -> raise Bad_input
  in
  nds_implem ~nds_host_functions_enabled ~ticks_from_input ~extract_inputs
  @@ fun nds memories (db_index, dst, max_bytes) ->
  let* memory = retrieve_memory memories in
  Nds_aux.database_get_hash ~nds ~memory ~db_index ~dst ~max_bytes

let nds_registry_resize_name = "nds_registry_resize"

let nds_registry_resize_type =
  let input_types = Types.[NumType I64Type] |> Vector.of_list in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_registry_copy_name = "nds_registry_copy"

let nds_registry_copy_type =
  let input_types =
    Types.[NumType I64Type; NumType I64Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_registry_move_name = "nds_registry_move"

let nds_registry_move_type =
  let input_types =
    Types.[NumType I64Type; NumType I64Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_registry_clear_name = "nds_registry_clear"

let nds_registry_clear_type =
  let input_types = Types.[NumType I64Type] |> Vector.of_list in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_store_exists_name = "nds_store_exists"

let nds_store_exists_type =
  let input_types =
    Types.[NumType I64Type; NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_store_read_name = "nds_store_read"

let nds_store_read_type =
  let input_types =
    Types.
      [
        NumType I64Type;
        NumType I32Type;
        NumType I32Type;
        NumType I64Type;
        NumType I32Type;
        NumType I32Type;
      ]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_store_write_name = "nds_store_write"

let nds_store_write_type =
  let input_types =
    Types.
      [
        NumType I64Type;
        NumType I32Type;
        NumType I32Type;
        NumType I64Type;
        NumType I32Type;
        NumType I32Type;
      ]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_store_set_name = "nds_store_set"

let nds_store_set_type =
  let input_types =
    Types.
      [
        NumType I64Type;
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
        NumType I32Type;
      ]
    |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_store_delete_name = "nds_store_delete"

let nds_store_delete_type =
  let input_types =
    Types.[NumType I64Type; NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_store_value_size_name = "nds_store_value_size"

let nds_store_value_size_type =
  let input_types =
    Types.[NumType I64Type; NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let nds_database_get_hash_name = "nds_database_get_hash"

let nds_database_get_hash_type =
  let input_types =
    Types.[NumType I64Type; NumType I32Type; NumType I32Type] |> Vector.of_list
  in
  let output_types = Types.[NumType I32Type] |> Vector.of_list in
  Types.FuncType (input_types, output_types)

let lookup_opt ~version name =
  (* [at_least v ty name] is [Some] iff [version] is at least [v] in
     the linear version order (see {!Wasm_pvm_state.at_least}).
     Replaces the per-threshold [vX_and_above] helpers. *)
  let at_least v ty name =
    if Wasm_pvm_state.at_least version v then
      Some (ExternFunc (HostFunc (ty, name)))
    else None
  in
  (* NDS host functions are gated purely on the version (V6+). The
     [Nds_host_functions] feature flag is enforced at runtime by
     {!registry} — when the flag is off, each [nds_*] call returns
     a no-op success code. Importing NDS on a flag-off node thus
     never produces a link error. *)
  let nds_host_function ty name = at_least V6 ty name in
  match name with
  | "read_input" ->
      Some (ExternFunc (HostFunc (read_input_type, read_input_name)))
  | "write_output" ->
      Some (ExternFunc (HostFunc (write_output_type, write_output_name)))
  | "write_debug" ->
      Some (ExternFunc (HostFunc (write_debug_type, write_debug_name)))
  | "store_has" -> Some (ExternFunc (HostFunc (store_has_type, store_has_name)))
  | "store_list_size" ->
      Some (ExternFunc (HostFunc (store_list_size_type, store_list_size_name)))
  | "store_get_nth_key" ->
      Some
        (ExternFunc (HostFunc (store_get_nth_key_type, store_get_nth_key_name)))
  | "store_delete" ->
      Some (ExternFunc (HostFunc (store_delete_type, store_delete_name)))
  | "store_delete_value" ->
      at_least V1 store_delete_value_type store_delete_value_name
  | "store_copy" ->
      Some (ExternFunc (HostFunc (store_copy_type, store_copy_name)))
  | "store_move" ->
      Some (ExternFunc (HostFunc (store_move_type, store_move_name)))
  | "store_value_size" ->
      Some
        (ExternFunc (HostFunc (store_value_size_type, store_value_size_name)))
  | "reveal_preimage" ->
      Some (ExternFunc (HostFunc (reveal_preimage_type, reveal_preimage_name)))
  | "reveal_metadata" ->
      Some (ExternFunc (HostFunc (reveal_metadata_type, reveal_metadata_name)))
  | "store_read" ->
      Some (ExternFunc (HostFunc (store_read_type, store_read_name)))
  | "store_write" ->
      Some (ExternFunc (HostFunc (store_write_type, store_write_name)))
  | "__internal_store_get_hash" ->
      at_least V1 store_get_hash_type store_get_hash_name
  | "store_create" -> at_least V1 store_create_type store_create_name
  | "store_exists" -> at_least V2 store_exists_type store_exists_name
  | "reveal" -> at_least V3 reveal_raw_type reveal_raw_name
  | "nds_registry_resize" ->
      nds_host_function nds_registry_resize_type nds_registry_resize_name
  | "nds_registry_copy" ->
      nds_host_function nds_registry_copy_type nds_registry_copy_name
  | "nds_registry_move" ->
      nds_host_function nds_registry_move_type nds_registry_move_name
  | "nds_registry_clear" ->
      nds_host_function nds_registry_clear_type nds_registry_clear_name
  | "nds_store_exists" ->
      nds_host_function nds_store_exists_type nds_store_exists_name
  | "nds_store_read" ->
      nds_host_function nds_store_read_type nds_store_read_name
  | "nds_store_write" ->
      nds_host_function nds_store_write_type nds_store_write_name
  | "nds_store_set" -> nds_host_function nds_store_set_type nds_store_set_name
  | "nds_store_delete" ->
      nds_host_function nds_store_delete_type nds_store_delete_name
  | "nds_store_value_size" ->
      nds_host_function nds_store_value_size_type nds_store_value_size_name
  | "nds_database_get_hash" ->
      nds_host_function nds_database_get_hash_type nds_database_get_hash_name
  | _ -> None

let lookup ~version name =
  match lookup_opt ~version name with Some f -> f | None -> raise Not_found

let base =
  List.fold_left
    (fun registry (global_name, implem) ->
      Host_funcs.with_host_function ~global_name ~implem registry)
    Host_funcs.empty_builder
    [
      (read_input_name, read_input);
      (write_output_name, write_output);
      (store_has_name, store_has);
      (store_list_size_name, store_list_size);
      (store_get_nth_key_name, store_get_nth_key);
      (store_delete_name, store_delete);
      (store_copy_name, store_copy);
      (store_move_name, store_move);
      (store_value_size_name, store_value_size);
      (reveal_preimage_name, reveal_preimage);
      (reveal_metadata_name, reveal_metadata);
      (store_read_name, store_read);
      (store_write_name, store_write ~reject_oversized:false);
    ]

let with_write_debug ~write_debug:implem builder =
  Host_funcs.with_host_function
    ~global_name:write_debug_name
    ~implem:(write_debug ~implem)
    builder

let registry_V0 ~write_debug =
  Host_funcs.(base |> with_write_debug ~write_debug |> construct)

let registry_V0_noop = registry_V0 ~write_debug:Noop

let base_V1 =
  Host_funcs.(
    base
    |> with_host_function
         ~global_name:store_get_hash_name
         ~implem:store_get_hash
    |> with_host_function
         ~global_name:store_delete_value_name
         ~implem:store_delete_value
    |> with_host_function ~global_name:store_create_name ~implem:store_create)

let registry_V1 ~write_debug =
  Host_funcs.(base_V1 |> with_write_debug ~write_debug |> construct)

let registry_V1_noop = registry_V1 ~write_debug:Noop

let base_V2 =
  Host_funcs.(
    base_V1
    |> with_host_function ~global_name:store_exists_name ~implem:store_exists)

let registry_V2 ~write_debug =
  Host_funcs.(base_V2 |> with_write_debug ~write_debug |> construct)

let registry_V2_noop = registry_V2 ~write_debug:Noop

let base_V3 =
  Host_funcs.(
    base_V2
    |> with_host_function ~global_name:reveal_raw_name ~implem:reveal_raw)

let registry_V3 ~write_debug =
  Host_funcs.(base_V3 |> with_write_debug ~write_debug |> construct)

let registry_V3_noop = registry_V3 ~write_debug:Noop

let base_V4 = base_V3

let registry_V4 ~write_debug =
  Host_funcs.(base_V4 |> with_write_debug ~write_debug |> construct)

let registry_V4_noop = registry_V4 ~write_debug:Noop

let base_V5 = base_V4

let registry_V5 ~write_debug =
  Host_funcs.(base_V5 |> with_write_debug ~write_debug |> construct)

let registry_V5_noop = registry_V5 ~write_debug:Noop

let base_V6 ~nds_host_functions_enabled =
  Host_funcs.(
    base_V4
    |> with_host_function
         ~global_name:nds_registry_resize_name
         ~implem:(nds_registry_resize ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_registry_copy_name
         ~implem:(nds_registry_copy ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_registry_move_name
         ~implem:(nds_registry_move ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_registry_clear_name
         ~implem:(nds_registry_clear ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_store_exists_name
         ~implem:(nds_store_exists ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_store_read_name
         ~implem:(nds_store_read ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_store_write_name
         ~implem:(nds_store_write ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_store_set_name
         ~implem:(nds_store_set ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_store_delete_name
         ~implem:(nds_store_delete ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_store_value_size_name
         ~implem:(nds_store_value_size ~nds_host_functions_enabled)
    |> with_host_function
         ~global_name:nds_database_get_hash_name
         ~implem:(nds_database_get_hash ~nds_host_functions_enabled))

let registry_V6 ~nds_host_functions_enabled ~write_debug =
  Host_funcs.(
    base_V6 ~nds_host_functions_enabled
    |> with_write_debug ~write_debug
    |> construct)

let registry_V6_noop_enabled =
  registry_V6 ~nds_host_functions_enabled:true ~write_debug:Noop

let registry_V6_noop_disabled =
  registry_V6 ~nds_host_functions_enabled:false ~write_debug:Noop

let base_V7 ~nds_host_functions_enabled =
  Host_funcs.(
    base_V6 ~nds_host_functions_enabled
    |> with_host_function
         ~global_name:store_write_name
         ~implem:(store_write ~reject_oversized:true))

let registry_V7 ~nds_host_functions_enabled ~write_debug =
  Host_funcs.(
    base_V7 ~nds_host_functions_enabled
    |> with_write_debug ~write_debug
    |> construct)

let registry_V7_noop_enabled =
  registry_V7 ~nds_host_functions_enabled:true ~write_debug:Noop

let registry_V7_noop_disabled =
  registry_V7 ~nds_host_functions_enabled:false ~write_debug:Noop

let registry_VExperimental ~nds_host_functions_enabled ~write_debug =
  Host_funcs.(
    base_V7 ~nds_host_functions_enabled
    |> with_write_debug ~write_debug
    |> construct)

let registry_VExperimental_noop_enabled =
  registry_VExperimental ~nds_host_functions_enabled:true ~write_debug:Noop

let registry_VExperimental_noop_disabled =
  registry_VExperimental ~nds_host_functions_enabled:false ~write_debug:Noop

let registry ~version ~nds_host_functions_enabled ~write_debug =
  (* Top-level definitions for [Noop] cases let tick-model tests pin
     a stable registry and let registry construction happen at
     compile time on those paths. V6+ also cache per
     [nds_host_functions_enabled] value so tests that mutate the
     registry (e.g. [Test_nds_host_func_crash]) observe the same
     instance the runtime uses. *)
  match (version, write_debug) with
  | Wasm_pvm_state.V0, Builtins.Noop -> registry_V0_noop
  | Wasm_pvm_state.V0, _ -> registry_V0 ~write_debug
  | Wasm_pvm_state.V1, Noop -> registry_V1_noop
  | Wasm_pvm_state.V1, _ -> registry_V1 ~write_debug
  | Wasm_pvm_state.V2, Noop -> registry_V2_noop
  | Wasm_pvm_state.V2, _ -> registry_V2 ~write_debug
  | Wasm_pvm_state.V3, Noop -> registry_V3_noop
  | Wasm_pvm_state.V3, _ -> registry_V3 ~write_debug
  | Wasm_pvm_state.V4, Noop -> registry_V4_noop
  | Wasm_pvm_state.V4, _ -> registry_V4 ~write_debug
  | Wasm_pvm_state.V5, Noop -> registry_V5_noop
  | Wasm_pvm_state.V5, _ -> registry_V5 ~write_debug
  | Wasm_pvm_state.V6, Noop ->
      if nds_host_functions_enabled then registry_V6_noop_enabled
      else registry_V6_noop_disabled
  | Wasm_pvm_state.V6, _ -> registry_V6 ~nds_host_functions_enabled ~write_debug
  | Wasm_pvm_state.V7, Noop ->
      if nds_host_functions_enabled then registry_V7_noop_enabled
      else registry_V7_noop_disabled
  | Wasm_pvm_state.V7, _ -> registry_V7 ~nds_host_functions_enabled ~write_debug
  | Wasm_pvm_state.VExperimental, Noop ->
      if nds_host_functions_enabled then registry_VExperimental_noop_enabled
      else registry_VExperimental_noop_disabled
  | Wasm_pvm_state.VExperimental, _ ->
      registry_VExperimental ~nds_host_functions_enabled ~write_debug

module Internal_for_tests = struct
  let metadata_size = Int32.to_int metadata_size

  let write_output = Func.HostFunc (write_output_type, write_output_name)

  let read_input = Func.HostFunc (read_input_type, read_input_name)

  let store_has = Func.HostFunc (store_has_type, store_has_name)

  let store_exists = Func.HostFunc (store_exists_type, store_exists_name)

  let store_delete = Func.HostFunc (store_delete_type, store_delete_name)

  let store_delete_value =
    Func.HostFunc (store_delete_value_type, store_delete_value_name)

  let store_copy = Func.HostFunc (store_copy_type, store_copy_name)

  let store_move = Func.HostFunc (store_move_type, store_move_name)

  let store_create = Func.HostFunc (store_create_type, store_create_name)

  let store_read = Func.HostFunc (store_read_type, store_read_name)

  let store_write = Func.HostFunc (store_write_type, store_write_name)

  let store_value_size =
    Func.HostFunc (store_value_size_type, store_value_size_name)

  let store_list_size =
    Func.HostFunc (store_list_size_type, store_list_size_name)

  let store_get_nth_key =
    Func.HostFunc (store_get_nth_key_type, store_get_nth_key_name)

  let store_get_hash = Func.HostFunc (store_get_hash_type, store_get_hash_name)

  let write_debug = Func.HostFunc (write_debug_type, write_debug_name)

  let nds_registry_resize =
    Func.HostFunc (nds_registry_resize_type, nds_registry_resize_name)

  let nds_registry_copy =
    Func.HostFunc (nds_registry_copy_type, nds_registry_copy_name)

  let nds_registry_move =
    Func.HostFunc (nds_registry_move_type, nds_registry_move_name)

  let nds_registry_clear =
    Func.HostFunc (nds_registry_clear_type, nds_registry_clear_name)

  let nds_store_exists =
    Func.HostFunc (nds_store_exists_type, nds_store_exists_name)

  let nds_store_read = Func.HostFunc (nds_store_read_type, nds_store_read_name)

  let nds_store_write =
    Func.HostFunc (nds_store_write_type, nds_store_write_name)

  let nds_store_set = Func.HostFunc (nds_store_set_type, nds_store_set_name)

  let nds_store_delete =
    Func.HostFunc (nds_store_delete_type, nds_store_delete_name)

  let nds_store_value_size =
    Func.HostFunc (nds_store_value_size_type, nds_store_value_size_name)

  let nds_database_get_hash =
    Func.HostFunc (nds_database_get_hash_type, nds_database_get_hash_name)
end
