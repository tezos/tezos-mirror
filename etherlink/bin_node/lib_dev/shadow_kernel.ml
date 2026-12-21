(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Ethereum_types

module Event = struct
  include Internal_event.Simple

  let section = Events.section @ ["shadow"]

  let started =
    declare_1
      ~section
      ~name:"shadow_kernel_started"
      ~msg:"shadow mode: blueprints are also applied with the kernel {kernel}"
      ~level:Notice
      ("kernel", Data_encoding.string)

  let diverged =
    declare_2
      ~section
      ~name:"shadow_kernel_diverged"
      ~msg:
        "shadow mode: level {level} diverged from the shadow kernel ({rows} \
         differences)"
      ~level:Warning
      ("level", Data_encoding.z)
      ("rows", Data_encoding.int31)

  let failed =
    declare_2
      ~section
      ~name:"shadow_kernel_failed"
      ~msg:"shadow mode: cannot compare level {level}: {trace}"
      ~level:Warning
      ~pp2:pp_print_trace
      ("level", Data_encoding.z)
      ("trace", Events.trace_encoding)
end

module Types = struct
  type parameters = {
    kernel_path : Pvm_types.kernel;
    compare_state_root : bool;
    data_dir : string;
    chain_family : L2_types.ex_chain_family;
    config : Pvm_types.config;
  }

  type state = {
    kernel_subtree : Irmin_context.tree;
        (** The kernel is stored in the durable storage as a chunked byte
            vector of about 18,000 chunks of 512 bytes: writing it for each
            block is expensive. Instead, it is written once, when the worker is
            launched, and the resulting subtree (whose hashes are computed
            once) is grafted into each state. *)
    compare_state_root : bool;
    data_dir : string;
    chain_family : L2_types.ex_chain_family;
    config : Pvm_types.config;
    pool : Lwt_domain.pool;
        (** Pool dedicated to the shadow executions, so that they do not
            compete with the executions of the node (whose pool has a single
            domain). *)
  }
end

module Name = struct
  type t = unit

  let encoding = Data_encoding.unit

  let base = ["evm_node_worker"; "shadow_kernel"]

  let pp _ _ = ()

  let equal () () = true
end

module Request = struct
  type ('a, 'b) t =
    | Apply : {
        pre_state : Evm_state.t;
        chunks : Sequencer_blueprint.unsigned_chunked_blueprint;
        block : legacy_transaction_object block;
        tezos_block : L2_types.Tezos_block.t option;
        post_state : Evm_state.t;
      }
        -> (unit, tztrace) t

  type view = {level : Z.t}

  let view : type a b. (a, b) t -> view = function
    | Apply {block; _} ->
        let (Qty level) = block.number in
        {level}

  let encoding =
    let open Data_encoding in
    conv (fun {level} -> level) (fun level -> {level}) (obj1 (req "level" z))

  let pp ppf {level} = Format.fprintf ppf "apply level %a" Z.pp_print level
end

module Worker = Worker.MakeSingle (Name) (Request) (Types)

type t = Worker.infinite Worker.queue Worker.t

(** Where the chunked kernel lives in the state: the durable storage is under
    ["durable"], and a value under the ["@"] marker of its key. *)
let kernel_tree_path = ["durable"; "kernel"; "boot.wasm"; "@"]

let write_kernel kernel state =
  Durable_storage.write Kernel_boot_wasm (Bytes.of_string kernel) state

let graft_kernel subtree state =
  let open Lwt_syntax in
  let+ tree =
    Irmin_context.Tree.add_tree
      (Pvm.Wasm_internal.to_irmin_exn state)
      kernel_tree_path
      subtree
  in
  Pvm.Wasm_internal.of_irmin tree

(** Writes [kernel] in an empty state to retrieve its subtree, and checks that
    grafting it into the empty state gives exactly the state obtained by writing
    it: a wrong path would silently leave the kernel of the node in place. *)
let init_kernel_subtree kernel =
  let open Lwt_result_syntax in
  let empty = Pvm.State.empty (module Pvm.Irmin_context) () in
  let* written = write_kernel kernel empty in
  let*! subtree =
    Irmin_context.Tree.find_tree
      (Pvm.Wasm_internal.to_irmin_exn written)
      kernel_tree_path
  in
  match subtree with
  | None -> failwith "the kernel was not found in the state after writing it"
  | Some subtree ->
      (* Compute the hashes now, so that the shared subtree is only read
         afterwards. *)
      let (_ : Context_hash.t) = Irmin_context.Tree.hash subtree in
      let*! grafted = graft_kernel subtree empty in
      if
        Irmin_context.Tree.equal
          (Pvm.Wasm_internal.to_irmin_exn grafted)
          (Pvm.Wasm_internal.to_irmin_exn written)
      then return subtree
      else failwith "the grafted state differs from the written one"

(** [shadow_failure ~level error] is the row reporting that the shadow kernel
    failed to produce a block at [level]. *)
let shadow_failure ~level error =
  {
    Block_diff.level;
    transaction = None;
    kind = Candidate_failure;
    reference = "";
    candidate = error;
  }

(** Applies [chunks], the blueprint of level [level], on [pre_state] with the
    shadow kernel. *)
let apply_with_shadow (state : Types.state) ~level ~pre_state ~chunks =
  let open Lwt_syntax in
  let started_at = Unix.gettimeofday () in
  let* result =
    protect @@ fun () ->
    let open Lwt_result_syntax in
    (* Put the shadow kernel in place of the kernel of the node. *)
    let*! shadow_pre_state = graft_kernel state.kernel_subtree pre_state in
    Metrics.set_shadow_patch_time ~seconds:(Unix.gettimeofday () -. started_at) ;
    let (Ex_chain_family chain_family) = state.chain_family in
    Evm_state.apply_unsigned_chunks
      ~pool:state.pool
      ~native_execution_policy:Never
      ~data_dir:state.data_dir
      ~chain_family
      ~config:state.config
      shadow_pre_state
      chunks
  in
  Metrics.set_shadow_execution_time ~seconds:(Unix.gettimeofday () -. started_at) ;
  Metrics.set_shadow_executed_level ~level ;
  return result

(** Receipts of [block], the block that has just been produced, resulting in
    [state]. *)
let block_receipts (block : _ block) state =
  let open Lwt_result_syntax in
  let* storage_version = Durable_storage.storage_version state in
  if Storage_version.legacy_storage_compatible ~storage_version then
    failwith
      "The receipts cannot be compared on the legacy block storage (storage \
       version %d)"
      storage_version
  else
    Etherlink_durable_storage.current_transactions_receipts
      block.hash
      storage_version
      state

let compare_with_shadow ~compare_state_root ~level shadow_result
    ~(block : legacy_transaction_object block) ~tezos_block ~post_state =
  let open Lwt_result_syntax in
  let* rows =
    match shadow_result with
    | Error trace ->
        let*! () = Event.(emit failed) (level, trace) in
        return [shadow_failure ~level "the shadow kernel failed"]
    | Ok Evm_state.Apply_failure ->
        return [shadow_failure ~level "the shadow kernel produced no block"]
    | Ok (Apply_success {block = Tez _; _}) ->
        return [shadow_failure ~level "the shadow kernel produced a Tez block"]
    | Ok
        (Apply_success
           {
             block = Eth shadow_block;
             evm_state = shadow_state;
             tezos_block = shadow_tezos_block;
           }) ->
        let*! evm_rows =
          if shadow_block.hash = block.hash then Lwt.return_nil
          else
            let*! receipts =
              protect @@ fun () -> block_receipts block post_state
            in
            let*! shadow_receipts =
              protect @@ fun () -> block_receipts shadow_block shadow_state
            in
            Lwt.return
              (Block_diff.compare_blocks
                 ~compare_state_root
                 ~level
                 block
                 shadow_block
              @ Block_diff.compare_all_receipts ~level receipts shadow_receipts
              )
        in
        return
          (evm_rows
          @ Block_diff.compare_tezos_blocks
              ~compare_state_root
              ~level
              tezos_block
              shadow_tezos_block)
  in
  let diverged_block = not (List.is_empty rows) in
  let diverged_transactions = Block_diff.diverged_transactions rows in
  let*! () =
    if diverged_block then Event.(emit diverged) (level, List.length rows)
    else Lwt.return_unit
  in
  Metrics.record_shadow_comparison ~level ~diverged_transactions ~diverged_block ;
  return_unit

(** Applies [chunks] on [pre_state] with the shadow kernel, and compares the
    result with [block] and [tezos_block], produced by the node from the same
    blueprint on the same state, resulting in [post_state]. It never fails: the
    shadow kernel is only observed, its failures are reported by the
    comparison, and the errors of the comparison are logged. *)
let apply_and_compare state ~pre_state ~chunks
    ~(block : legacy_transaction_object block) ~tezos_block ~post_state =
  let open Lwt_syntax in
  let (Qty level) = block.number in
  let* shadow_result = apply_with_shadow state ~level ~pre_state ~chunks in
  let* result =
    protect @@ fun () ->
    compare_with_shadow
      ~compare_state_root:state.compare_state_root
      ~level
      shadow_result
      ~block
      ~tezos_block
      ~post_state
  in
  let* () =
    match result with
    | Ok () -> return_unit
    | Error trace -> Event.(emit failed) (level, trace)
  in
  return_ok_unit

module Handlers = struct
  type self = t

  let on_request : type r request_error.
      t -> (r, request_error) Request.t -> (r, request_error) result Lwt.t =
   fun w request ->
    match request with
    | Apply {pre_state; chunks; block; tezos_block; post_state} ->
        apply_and_compare
          (Worker.state w)
          ~pre_state
          ~chunks
          ~block
          ~tezos_block
          ~post_state

  type launch_error = tztrace

  let on_launch _w ()
      Types.{kernel_path; compare_state_root; data_dir; chain_family; config} =
    let open Lwt_result_syntax in
    let* kernel, is_binary = Pvm.Kernel.read_kernel kernel_path in
    let*! kernel =
      if is_binary then Lwt.return kernel
      else Wasm_utils_functor.wat2wasm kernel
    in
    let* kernel_subtree = init_kernel_subtree kernel in
    let*! () =
      Event.(emit started)
        (match kernel_path with
        | In_memory _ -> "<memory>"
        | On_disk path -> path)
    in
    return
      Types.
        {
          kernel_subtree;
          compare_state_root;
          data_dir;
          chain_family;
          config;
          pool = Lwt_domain.setup_pool 1;
        }

  let on_error (type a b) _w _st (_r : (a, b) Request.t) (_errs : b) :
      [`Continue | `Shutdown] tzresult Lwt.t =
    Lwt_result_syntax.return `Continue

  let on_completion _ _ _ _ = Lwt.return_unit

  let on_no_request _ = Lwt.return_unit

  (* Called before the state is dropped. Waits for the execution in progress
     on the pool, if any, which cannot be cancelled. The pool is torn down from
     another thread: the execution needs the main thread for each storage
     access. *)
  let on_close w =
    Lwt_preemptive.detach Lwt_domain.teardown_pool (Worker.state w).pool
end

let table = Worker.create_table Queue

let create ~kernel_path ~compare_state_root ~data_dir ~chain_family ~config =
  Worker.launch
    table
    ()
    {
      kernel_path;
      compare_state_root;
      data_dir;
      chain_family = Ex_chain_family chain_family;
      config;
    }
    (module Handlers)

let shutdown = Worker.shutdown

(** When the shadow kernel is slower than the node, requests pile up (each one
    holding a state and a block in memory). Beyond this number of pending
    requests, blueprints are not applied with the shadow kernel. *)
let max_pending = 8

let push_blueprint worker ~pre_state ~chunks ~block ~tezos_block ~post_state =
  if Worker.Queue.pending_requests_length worker >= max_pending then
    Metrics.inc_shadow_skipped ()
  else
    Worker.Queue.push_request_now
      worker
      (Apply {pre_state; chunks; block; tezos_block; post_state})
