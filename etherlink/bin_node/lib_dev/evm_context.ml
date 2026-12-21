(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2023 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2024 Functori <contact@functori.com>                        *)
(*                                                                           *)
(*****************************************************************************)

exception
  Divergence of {
    level : Ethereum_types.quantity;
    computed_block_hash : Ethereum_types.block_hash;
    expected_block_hash : Ethereum_types.block_hash;
  }

exception Unsync

open Evm_context_types

type init_status = Loaded | Created

type snapshot_source = Url_legacy of string

type signer_source = Sequencer | Sandbox

type sequencer_key_source =
  | Local of signer_source * Signer.map
  | RPC_fetch of {evm_node_endpoint : Uri.t; timeout : float; keep_alive : bool}

type head = {
  current_block_hash : Ethereum_types.block_hash;
  finalized_number : Ethereum_types.quantity;
  next_blueprint_number : Ethereum_types.quantity;
  evm_state : Evm_state.t;
  pending_upgrade : Evm_events.Upgrade.t option;
  pending_sequencer_upgrade : Evm_events.Sequencer_upgrade.t option;
  storage_version : int;
  tezosx_runtimes : Tezosx.runtime list;
}

type parameters = {
  configuration : Configuration.t;
  kernel_path : Pvm_types.kernel option;
  smart_rollup_address : string option;
  store_perm : Sqlite.perm;
  sequencer_key_source : sequencer_key_source option;
  snapshot_source : snapshot_source option;
  preemptive_kernel_download : bool;
  shadow : Shadow_kernel.t option;
}

type future_block_info = {
  timestamp : Time.Protocol.t;
  next_tx_index : int32;
  receipts_count : int;
      (** Number of EVM receipts produced so far in the block in progress,
          including synthetic receipts of cross-runtime calls. *)
  applied_sequencer_upgrade : bool;
  da_fee_per_byte : Ethereum_types.quantity;
  base_fee_per_gas : Z.t;
}

type future_block_info_state =
  | Disabled
  | Awaiting_next_block_info
  | Executing of future_block_info

type kernel_change =
  | Force_change
  | Kernel_upgrade of Evm_store.pending_kernel_upgrade
  | No

type session_state = {
  mutable context : Pvm.Context.rw;
  mutable storage_version : int;
  mutable finalized_number : Ethereum_types.quantity;
  mutable next_blueprint_number : Ethereum_types.quantity;
  mutable current_block_hash : Ethereum_types.block_hash;
  mutable kernel_change : kernel_change;
  mutable pending_sequencer_upgrade :
    Evm_store.pending_sequencer_upgrade option;
  mutable evm_state : Evm_state.t;
  mutable last_split_block : (Ethereum_types.quantity * Time.Protocol.t) option;
      (** Garbage collector session related information. *)
  mutable post_transaction_run_hook : (unit -> unit Lwt.t) option;
      (** A function to be run by the worker at the end of the current
          {!Transaction.run} call. This can be used to delay some computation
          only once the commits in Irmin and SQlite have been confirmed. *)
  mutable future_block_info : future_block_info_state;
      (** Instant confirmation state machine:
          - [Disabled]: IC is not enabled (always for sequencer, or for
            observer when IC is not enabled)
          - [Awaiting_next_block_info]: IC enabled, waiting for valid block info
          - [Executing]: Actively executing transactions for IC *)
  mutable tezosx_runtimes : Tezosx.runtime list;
}

type t = {
  configuration : Configuration.t;
  index : Pvm.Context.rw_index;
  smart_rollup_address : Tezos_crypto.Hashed.Smart_rollup_address.t;
  chain_id : L2_types.chain_id option;
      (** The L2 chain id, read once from the durable storage at startup (it is
          immutable for the life of the node). [None] for a freshly created
          node whose state has no chain id yet. *)
  store : Evm_store.t;
  session : session_state;
  signer : Signer.map option;
  execution_pool : Lwt_domain.pool;
  shadow : Shadow_kernel.t option;
      (** Shadow kernel (observer only): each blueprint is also applied with
          it, its result being only compared, never committed. *)
}

let is_sequencer t = Option.is_some t.signer

let pvm_config ~(configuration : Configuration.t) ~smart_rollup_address =
  Pvm.Kernel.config
    ~preimage_directory:(Configuration.preimages_path configuration)
    ?preimage_endpoint:configuration.kernel_execution.preimages_endpoint
    ~kernel_debug:true
    ~destination:smart_rollup_address
    ~trace_host_funs:configuration.opentelemetry.trace_host_functions
    ()

let select_blueprint_version storage_version tezosx_runtimes :
    Sequencer_blueprint.blueprint_version =
  if storage_version >= 49 && not (List.is_empty tezosx_runtimes) then V1
  else Legacy

(* The kernel deserializes V1 blueprints (a per-transaction runtime tag plus a
   version marker) once the storage version is recent enough and at least one
   Tezos X runtime is enabled; otherwise it uses the Legacy format. *)
let blueprint_version (head_info : head) : Sequencer_blueprint.blueprint_version
    =
  select_blueprint_version head_info.storage_version head_info.tezosx_runtimes

type error += Cannot_apply_blueprint of {local_state_level : Z.t}

type error +=
  | Incorrect_history_mode of {
      store_history_mode : Configuration.history_mode;
      history_mode : Configuration.history_mode;
    }

let () =
  register_error_kind
    `Permanent
    ~id:"evm_node_dev_cannot_apply_blueprint"
    ~title:"Cannot apply a blueprint"
    ~description:
      "The EVM node could not apply a blueprint on top of its local EVM state."
    ~pp:(fun ppf local_state_level ->
      Format.fprintf
        ppf
        "The EVM node could not apply a blueprint on top of its local EVM \
         state at level %a."
        Z.pp_print
        local_state_level)
    Data_encoding.(obj1 (req "current_state_level" n))
    (function
      | Cannot_apply_blueprint {local_state_level} -> Some local_state_level
      | _ -> None)
    (fun local_state_level -> Cannot_apply_blueprint {local_state_level})

let () =
  register_error_kind
    `Permanent
    ~id:"evm_node_dev_incorrect_history_mode"
    ~title:"Incorrect history mode"
    ~description:"The EVM has stored data with a different history mode."
    ~pp:(fun ppf (store_history_mode, history_mode) ->
      Format.fprintf
        ppf
        "The EVM node has stored data with history mode %a, it cannot be run \
         with history mode %a without risk. Please use the command switch \
         history mode to change history mode for the node."
        Configuration.pp_history_mode_debug
        store_history_mode
        Configuration.pp_history_mode_debug
        history_mode)
    Data_encoding.(
      obj2
        (req "store_history_mode_level" Configuration.history_mode_encoding)
        (req "history_mode_level" Configuration.history_mode_encoding))
    (function
      | Incorrect_history_mode {store_history_mode; history_mode} ->
          Some (store_history_mode, history_mode)
      | _ -> None)
    (fun (store_history_mode, history_mode) ->
      Incorrect_history_mode {store_history_mode; history_mode})

module Types = struct
  type state = t

  type nonrec parameters = parameters
end

module Name = struct
  type t = unit

  let encoding = Data_encoding.unit

  let base = ["evm_node_worker"; "evm_context"]

  let pp _fmt () = ()

  let equal () () = true
end

let head_info, head_info_waker = Lwt.task ()

let init_status, init_status_waker = Lwt.task ()

let execution_config, execution_config_waker = Lwt.task ()

let lock_data_dir ~data_dir = Data_dir.lock ~data_dir

let head_watcher :
    ( Transaction_object.t,
      Transaction_receipt.t )
    Ethereum_types.Subscription.output
    Lwt_watcher.input =
  Lwt_watcher.create_input ()

let receipt_watcher : Transaction_receipt.t Lwt_watcher.input =
  Lwt_watcher.create_input ()

let l1_l2_levels_watcher :
    Ethereum_types.Subscription.l1_l2_levels_output Lwt_watcher.input =
  Lwt_watcher.create_input ()

module State = struct
  let current_blueprint_number ctxt =
    let (Qty next_blueprint_number) = ctxt.session.next_blueprint_number in
    Ethereum_types.Qty (Z.pred next_blueprint_number)

  module Transaction : sig
    (** [run ctxt k] executes [k ctxt' conn] where [ctxt'] is a copy of [ctxt]
        whose [session] field can be safely modified in-place and [conn] is a
        handler to a SQLite connection with a pre-started transaction.

        If [k] returns an [Error] or raises an exception, the changes made to
        [ctxt'] by [k] are not applied to [ctxt] (i.e., it is left unchanged),
        and the SQLite transaction is aborted. *)
    val run : t -> (t -> Sqlite.conn -> 'a tzresult Lwt.t) -> 'a tzresult Lwt.t

    val initialize_head_info : t -> unit
  end = struct
    let with_store_transaction ctxt k =
      Evm_store.use ctxt.store @@ fun conn ->
      Evm_store.with_transaction conn @@ fun conn -> k conn

    (* [dup session] creates a copy of [session] that can be safely modified
       without altering the initial value. *)
    let dup
        {
          context;
          storage_version;
          finalized_number;
          next_blueprint_number;
          current_block_hash;
          kernel_change;
          pending_sequencer_upgrade;
          evm_state;
          last_split_block;
          post_transaction_run_hook;
          future_block_info;
          tezosx_runtimes;
        } =
      {
        context;
        storage_version;
        finalized_number;
        next_blueprint_number;
        current_block_hash;
        kernel_change;
        pending_sequencer_upgrade;
        evm_state;
        last_split_block;
        post_transaction_run_hook;
        future_block_info;
        tezosx_runtimes;
      }

    (* [apply session session'] modifies [session] in-place to match the content of [session']. *)
    let apply session
        {
          context;
          storage_version;
          finalized_number;
          next_blueprint_number;
          current_block_hash;
          kernel_change;
          pending_sequencer_upgrade;
          evm_state;
          last_split_block;
          post_transaction_run_hook;
          future_block_info;
          tezosx_runtimes;
        } =
      session.context <- context ;
      session.storage_version <- storage_version ;
      session.finalized_number <- finalized_number ;
      session.next_blueprint_number <- next_blueprint_number ;
      session.current_block_hash <- current_block_hash ;
      session.kernel_change <- kernel_change ;
      session.pending_sequencer_upgrade <- pending_sequencer_upgrade ;
      session.evm_state <- evm_state ;
      session.last_split_block <- last_split_block ;
      session.post_transaction_run_hook <- post_transaction_run_hook ;
      session.future_block_info <- future_block_info ;
      session.tezosx_runtimes <- tezosx_runtimes

    let session_to_head_info session =
      {
        evm_state = session.evm_state;
        finalized_number = session.finalized_number;
        next_blueprint_number = session.next_blueprint_number;
        current_block_hash = session.current_block_hash;
        pending_upgrade =
          (match session.kernel_change with
          | Kernel_upgrade upgrade -> Some upgrade.kernel_upgrade
          | _ -> None);
        pending_sequencer_upgrade =
          Option.map
            (fun pending_upgrade -> pending_upgrade.Evm_store.sequencer_upgrade)
            session.pending_sequencer_upgrade;
        storage_version = session.storage_version;
        tezosx_runtimes = session.tezosx_runtimes;
      }

    let run ctxt (k : t -> Sqlite.conn -> 'a tzresult Lwt.t) : 'a tzresult Lwt.t
        =
      let open Lwt_result_syntax in
      let ctxt' = {ctxt with session = dup ctxt.session} in
      let* res =
        with_store_transaction ctxt @@ fun conn ->
        let*! res = k ctxt' conn in
        match res with
        | Ok res ->
            apply ctxt.session ctxt'.session ;
            let*! head_info in
            head_info := session_to_head_info ctxt.session ;
            let (Qty level) = current_blueprint_number ctxt in
            let (Qty finalized_level) = ctxt.session.finalized_number in
            Metrics.set_confirmed_level ~level:finalized_level ;
            Metrics.set_level ~level ;
            return res
        | Error err -> fail err
      in
      let*! () =
        Option.iter_s
          (fun hook -> hook ())
          ctxt.session.post_transaction_run_hook
      in
      ctxt.session.post_transaction_run_hook <- None ;
      return res

    let initialize_head_info ctxt =
      let first_head = ref (session_to_head_info ctxt.session) in
      Lwt.wakeup head_info_waker first_head
  end

  let execute_in_place ctxt ?wasm_entrypoint ?execution_timestamp
      ~native_execution ~data_dir ~config inbox =
    let open Lwt_result_syntax in
    let* evm_state =
      Evm_state.execute
        ~pool:ctxt.execution_pool
        ?wasm_entrypoint
        ?execution_timestamp
        ~native_execution
        ~data_dir
        ~config
        ctxt.session.evm_state
        inbox
    in
    ctxt.session.evm_state <- evm_state ;
    return_unit

  let modify_in_place ctxt ~key ~value =
    let open Lwt_result_syntax in
    let* evm_state =
      Durable_storage.write
        (Raw_path key)
        (Bytes.of_string value)
        ctxt.session.evm_state
    in
    ctxt.session.evm_state <- evm_state ;
    return_unit

  let delete_in_place ctxt ~kind key =
    let open Lwt_result_syntax in
    let delete_f =
      match kind with
      | Tezos_scoru_wasm.Durable.Directory ->
          Durable_storage.delete_dir (Raw_dir key)
      | Value -> Durable_storage.delete (Raw_path key)
    in
    let* evm_state = delete_f ctxt.session.evm_state in
    ctxt.session.evm_state <- evm_state ;
    return_unit

  let load ?sqlite_compression ~l2_chains ~data_dir ~store_perm:perm index =
    let open Lwt_result_syntax in
    (* TODO: We should iterate when multichain https://gitlab.com/tezos/tezos/-/issues/7859 *)
    let (Ex_chain_family chain_family) =
      Configuration.retrieve_chain_family ~l2_chains
    in
    let* store =
      Evm_store.init ?sqlite_compression ~chain_family ~data_dir ~perm ()
    in
    Evm_store.use store @@ fun conn ->
    let* latest = Evm_store.Context_hashes.find_latest conn in
    match latest with
    | Some (Qty latest_blueprint_number, checkpoint) ->
        let*! context = Pvm.Context.checkout_exn index checkpoint in
        let*! evm_state = Pvm.State.get context in
        let+ current_block_hash =
          Evm_state.current_block_hash ~chain_family evm_state
        in
        ( store,
          context,
          Ethereum_types.Qty Z.(succ latest_blueprint_number),
          current_block_hash,
          Loaded )
    | None ->
        let context = Pvm.Context.empty index in
        let genesis_parent_hash = L2_types.genesis_parent_hash ~chain_family in
        return
          ( store,
            context,
            Ethereum_types.Qty Z.zero,
            genesis_parent_hash,
            Created )

  let commit store (context : Pvm.Context.rw) evm_state number =
    let open Lwt_result_syntax in
    let*! context = Pvm.State.set context evm_state in
    let*! checkpoint = Pvm.Context.commit context in
    let* () = Evm_store.Context_hashes.store store number checkpoint in
    return context

  (* History pruning.

     The GC only moves the retention bound ({!Evm_store.reset_before}),
     atomically with the split: removing a whole retention chunk of blocks,
     transactions and blueprints at once would delay the block until done.
     Instead, in seed and rolling modes, every block removes a step of what is
     left below the bound ({!Evm_store.prune_step}) in its transaction,
     bounded by [gc.max_levels_per_block] and [gc.max_transactions_per_block].
     With nothing left below the bound, a step is a single indexed query that
     returns no row.

     No progress is stored: after a restart or a failed block, the next block
     resumes from what is left below the bound. *)
  let prune_history ctxt conn ~history_mode =
    Evm_store.prune_step
      conn
      ~history_mode
      ~max_levels:ctxt.configuration.gc.max_levels_per_block
      ~max_rows:ctxt.configuration.gc.max_transactions_per_block

  let gc ctxt conn gc_level head_level =
    let open Lwt_result_syntax in
    let*! () = Evm_context_events.gc_started ~gc_level ~head_level in
    let start_timestamp = Time.System.now () in
    let* hash = Evm_store.Context_hashes.find conn gc_level in
    let*? hash =
      Option.to_result
        ~none:
          [
            error_of_fmt
              "Context hash of GC candidate %a is missing from store"
              Ethereum_types.pp_quantity
              gc_level;
          ]
        hash
    in
    let* () = Evm_store.reset_before conn ~l2_level:gc_level in
    let*! () = Pvm.Context.gc ctxt.index hash in
    Metrics.start_pruning () ;
    let gc_waiter () =
      let open Lwt_syntax in
      let* () = Pvm.Context.wait_gc_completion ctxt.index in
      let stop_timestamp = Time.System.now () in
      Metrics.stop_pruning () ;
      Evm_context_events.gc_finished
        ~gc_level
        ~head_level
        (Ptime.diff stop_timestamp start_timestamp)
    in

    let data_dir = ctxt.configuration.data_dir in
    match ctxt.configuration.experimental_features.periodic_snapshot_path with
    | Some path ->
        let*! () =
          Lwt.catch gc_waiter (fun exn ->
              Metrics.stop_pruning () ;
              Evm_context_events.gc_waiter_failed exn ;
              Lwt.reraise exn)
        in
        let snapshot_file =
          if Filename.is_relative path then Filename.concat data_dir path
          else path
        in
        let* _dest =
          Snapshots_legacy.export
            ~snapshot_file
            ~compression:On_the_fly
            ~data_dir
            ()
        in
        return_unit
    | None ->
        Lwt.dont_wait gc_waiter (fun exn ->
            Metrics.stop_pruning () ;
            Evm_context_events.gc_waiter_failed exn) ;
        return_unit

  let maybe_split_context ctxt conn ~history_mode timestamp level =
    let open Lwt_result_syntax in
    match (history_mode : Configuration.history_mode) with
    | Archive -> return_none
    | Rolling gc_param | Full gc_param | Seed gc_param ->
        let split =
          match ctxt.session.last_split_block with
          | None -> true
          | Some (_level, last_split_timestamp) -> (
              let ts = Time.Protocol.to_seconds timestamp in
              let last_ts = Time.Protocol.to_seconds last_split_timestamp in
              let period = Int64.of_int gc_param.split_frequency_in_seconds in
              match ctxt.configuration.gc.time_of_day with
              | None ->
                  (* Default behaviour: the GC drifts relative to the previous
                     split. *)
                  Compare.Int64.(ts >= Int64.add last_ts period)
              | Some time_of_day ->
                  (* Anchor the GC to a fixed UTC time of day: split as soon as
                     the block timestamp crosses a new [time_of_day]-aligned
                     daily boundary. This assumes [period = 86400] (one day),
                     which holds today because [split_frequency_in_seconds] is
                     pinned to 86400 (see [gc_param_from_retention_period] and
                     the legacy-config migration). [Int64.div] truncates towards
                     zero, which equals floor here since [ts - offset] is
                     positive for real Unix timestamps ([offset < 86400]). *)
                  let offset = Int64.of_int time_of_day in
                  let boundary t = Int64.div (Int64.sub t offset) period in
                  Compare.Int64.(boundary ts > boundary last_ts))
        in
        if split then (
          Pvm.Context.split ctxt.index ;
          let* () = Evm_store.Irmin_chunks.insert conn level timestamp in
          let*! () = Evm_context_events.gc_split level timestamp in
          let* chunk_needing_gc =
            Evm_store.Irmin_chunks.nth conn gc_param.number_of_chunks
          in
          match chunk_needing_gc with
          | Some (gc_level, _gc_timestamp) ->
              let* () = gc ctxt conn gc_level level in
              return_some (level, timestamp)
          | None -> return_none)
        else return_none

  let commit_next_head (ctxt : t) conn timestamp evm_state =
    let open Lwt_result_syntax in
    let* context =
      commit
        conn
        ctxt.session.context
        evm_state
        ctxt.session.next_blueprint_number
    in
    let* history_mode = Evm_store.Metadata.get_history_mode conn in
    let* split_info =
      maybe_split_context
        ctxt
        conn
        ~history_mode
        timestamp
        ctxt.session.next_blueprint_number
    in
    (* After the split, so that the block triggering the GC starts pruning
       below the new bound. *)
    let* () = prune_history ctxt conn ~history_mode in
    return (context, split_info)

  let replace_current_commit (ctxt : t) conn =
    let open Lwt_result_syntax in
    let (Qty next) = ctxt.session.next_blueprint_number in
    let* context =
      commit
        conn
        ctxt.session.context
        ctxt.session.evm_state
        (Qty Z.(pred next))
    in
    ctxt.session.context <- context ;
    return_unit

  let on_new_delayed_transaction ctxt ~delayed_transaction =
    let open Lwt_result_syntax in
    let*! data_dir, config = execution_config in
    let native_execution =
      ctxt.configuration.kernel_execution.native_execution_policy
      = Configuration.Always
    in
    if
      Storage_version.populate_delayed_inbox_disabled
        ~storage_version:ctxt.session.storage_version
    then
      execute_in_place
        ctxt
        ~native_execution
        ~data_dir
        ~config
        (`Inbox
           [
             "\254" ^ Bytes.to_string
             @@ Rlp.encode
                  (Evm_events.Delayed_transaction.to_rlp delayed_transaction);
           ])
    else
      let* () =
        modify_in_place
          ctxt
          ~key:
            (Durable_storage_path.delayed_input
               ~storage_version:ctxt.session.storage_version)
          ~value:
            (Bytes.to_string
            @@ Rlp.encode
                 (Evm_events.Delayed_transaction.to_rlp delayed_transaction))
      in
      execute_in_place
        ctxt
        ~wasm_entrypoint:"populate_delayed_inbox"
        ~native_execution
        ~data_dir
        ~config
        `Skip_stage_one

  let on_dropped_delayed_transaction ctxt txn_hash =
    let open Lwt_result_syntax in
    let*! data_dir, config = execution_config in
    let native_execution =
      ctxt.configuration.kernel_execution.native_execution_policy
      = Configuration.Always
    in
    let* () =
      modify_in_place
        ctxt
        ~key:
          (Durable_storage_path.delayed_input
             ~storage_version:ctxt.session.storage_version)
        ~value:
          (Bytes.to_string
          @@ Rlp.encode
               (Evm_events.Dropped_delayed_transaction.to_input txn_hash))
    in
    execute_in_place
      ctxt
      ~wasm_entrypoint:"drop_delayed_transaction"
      ~native_execution
      ~data_dir
      ~config
      `Skip_stage_one

  let activation_dry_run ~ctxt upgrade_event =
    let open Lwt_syntax in
    let* data_dir, config = execution_config in
    let (Ex_chain_family chain_family) =
      Configuration.retrieve_chain_family
        ~l2_chains:ctxt.configuration.experimental_features.l2_chains
    in
    (* Ensure [evm_state] contains the kernel upgrade payload, to
       handle the case preimages have been provisioned ahead of the trigger
       time. *)
    let* evm_state =
      Misc.unwrap_error_monad @@ fun () ->
      Durable_storage.(
        write Kernel_upgrade upgrade_event ctxt.session.evm_state)
    in
    let chunks =
      Sequencer_blueprint.make_blueprint_chunks
        ~number:ctxt.session.next_blueprint_number
        {
          version =
            select_blueprint_version
              ctxt.session.storage_version
              ctxt.session.tezosx_runtimes;
          parent_hash = ctxt.session.current_block_hash;
          delayed_transactions = [];
          transactions = [];
          timestamp = upgrade_event.timestamp;
        }
    in
    let* result =
      Lwt.catch
        (fun () ->
          let pool = Lwt_domain.setup_pool 1 in
          let+ r =
            Evm_state.apply_unsigned_chunks
              ~pool
              ~native_execution_policy:
                ctxt.configuration.kernel_execution.native_execution_policy
              ~data_dir
              ~chain_family
              ~config
              evm_state
              chunks
          in
          Lwt_domain.teardown_pool pool ;
          r)
        (fun _exn -> return_ok Evm_state.Apply_failure)
    in
    match result with
    | Ok (Evm_state.Apply_success _) ->
        Events.kernel_activation_dry_run upgrade_event.hash
    | Ok Evm_state.Apply_failure | Error _ ->
        Events.kernel_activation_dry_run_failed upgrade_event.hash

  let background_preemptive_download ~ctxt upgrade_event =
    let open Lwt_syntax in
    let open Evm_events.Upgrade in
    let rec downloader root_hash preimages_endpoint preimages =
      Lwt.catch
        (fun () ->
          (* Download the kernel. *)
          Misc.unwrap_error_monad @@ fun () ->
          Kernel_download.download
            ~preimages
            ~preimages_endpoint
            ~root_hash
            ~concurrency:
              ctxt.configuration.kernel_execution.preimages_download_concurrency
            ())
        (fun exn ->
          (*  Error handling. *)
          let* () =
            Events.predownload_kernel_failed
              root_hash
              [Error_monad.error_of_exn exn]
          in
          let* () = Lwt_unix.sleep 60.0 in
          downloader root_hash preimages_endpoint preimages)
    in
    match
      ctxt.configuration.Configuration.kernel_execution.preimages_endpoint
    with
    | None -> ()
    | Some preimages_endpoint ->
        let (Hash (Hex root_hash)) = upgrade_event.hash in
        let root_hash = `Hex root_hash in
        Lwt.async (fun () ->
            let* () =
              downloader
                root_hash
                preimages_endpoint
                (Configuration.preimages_path ctxt.configuration)
            in
            activation_dry_run ~ctxt upgrade_event)

  let reset_to_level ctxt conn l2_level checkpoint =
    let open Lwt_result_syntax in
    let*! () = Evm_context_events.reset_at_level l2_level in
    (* Find the [l2_level] evm_state. *)
    let*! context = Pvm.Context.checkout_exn ctxt.index checkpoint in
    let*! evm_state = Pvm.State.get context in
    let* storage_version = Durable_storage.storage_version evm_state in
    let* tezosx_runtimes = Durable_storage.list_runtimes evm_state in
    (* Clear the TX queue if needed, to preserve its invariants about nonces always increasing. *)
    let* () = Tx_queue.clear () in
    (* Clear the store. *)
    let* () = Evm_store.reset_after conn ~l2_level in
    let* pending_upgrade = Evm_store.Kernel_upgrades.find_latest_pending conn in
    let kernel_change =
      match pending_upgrade with
      | None -> No
      | Some upgrade -> Kernel_upgrade upgrade
    in
    let* pending_sequencer_upgrade =
      Evm_store.Sequencer_upgrades.find_latest_pending conn
    in
    (* Update mutable session values. *)
    let next_blueprint_number = Ethereum_types.Qty.next l2_level in
    (* TODO: We should iterate when multichain https://gitlab.com/tezos/tezos/-/issues/7859 *)
    let (Ex_chain_family chain_family) =
      Configuration.retrieve_chain_family
        ~l2_chains:ctxt.configuration.experimental_features.l2_chains
    in
    let* current_block_hash =
      Evm_state.current_block_hash ~chain_family evm_state
    in
    ctxt.session.storage_version <- storage_version ;
    ctxt.session.tezosx_runtimes <- tezosx_runtimes ;
    ctxt.session.next_blueprint_number <- next_blueprint_number ;
    ctxt.session.evm_state <- evm_state ;
    ctxt.session.current_block_hash <- current_block_hash ;
    ctxt.session.context <- context ;
    ctxt.session.kernel_change <- kernel_change ;
    ctxt.session.pending_sequencer_upgrade <- pending_sequencer_upgrade ;
    return_unit

  let reset_to_finalized_level exit_error ctxt conn =
    let open Lwt_result_syntax in
    let* safe_checkpoint = Evm_store.Context_hashes.find_finalized conn in
    match safe_checkpoint with
    | Some (finalized_number, checkpoint) ->
        reset_to_level ctxt conn finalized_number checkpoint
    | None ->
        let*! () =
          Evm_context_events.reset_impossible_missing_finalized_state ()
        in
        tzfail exit_error

  (* The last block produced before Shadownet broke; the kernel migration
     rewinds the chain to it (see [fix_shadownet] in [migration.rs]). We only
     heal the sequencer key when the node sits exactly on this block, i.e. it
     is about to apply the first blueprint of the recovered sequencer. *)
  let shadownet_healthy_block_number = Z.of_int 5107609

  (* The sequencer later diverged from the rollup node at block 5122749;
     [fix_shadownet_2] (see [migration.rs]) rewinds the chain to block 5122748,
     the last block both sides agreed on. *)
  let shadownet_healthy_block_number_2 = Z.of_int 5122748

  (* Shadownet healing.

     The sequencer public key stored in Shadownet's durable storage got
     corrupted, which prevents the node from validating the signature of the
     blueprints produced by the (recovered) sequencer. The kernel repairs the
     key during its migration (see [fix_shadownet] in [migration.rs]), but the
     EVM node checks blueprint signatures against its local state *before*
     executing the kernel. It would therefore reject the very blueprint
     carrying the healing migration, and would never apply it.

     We mirror the kernel fix here, patching the sequencer key directly in the
     local state so the node accepts the next blueprint. The patched state is
     committed (replacing the stale commit for the current head level) so the
     corrupted key is not reloaded on the next restart. Applying the healing
     blueprint later runs the kernel migration which rewrites the key (and the
     rest of the healed state) consistently. *)
  let shadownet_chain_id = L2_types.Chain_id.of_string_exn "127823"

  let is_shadownet ctxt =
    Option.equal L2_types.Chain_id.equal ctxt.chain_id (Some shadownet_chain_id)

  let blueprint_applied_event ctxt conn
      ({number = Qty number; hash = expected_block_hash} :
        Evm_events.Blueprint_applied.t) =
    let open Lwt_result_syntax in
    (* We use [max] to not rely on the order of the EVM events (because
       it is possible to see several blueprints applied during on L1
       level). *)
    let (Qty current_finalized) = ctxt.session.finalized_number in
    let latest_finalized_level = Z.max current_finalized number in
    ctxt.session.finalized_number <- Qty latest_finalized_level ;
    let* block_hash_opt =
      Evm_store.Blocks.find_hash_of_number conn (Qty number)
    in
    match block_hash_opt with
    | Some found_block_hash ->
        if found_block_hash = expected_block_hash then
          let*! () =
            Evm_events_follower_events.upstream_blueprint_applied
              (number, expected_block_hash)
          in
          return_unit
        else
          let*! () =
            Evm_events_follower_events.diverged
              (number, expected_block_hash, found_block_hash)
          in
          let exit_error =
            Node_error.Diverged
              {
                level = number;
                expected_block_hash;
                found_block_hash = Some found_block_hash;
                must_exit = true;
              }
          in
          if is_sequencer ctxt then
            (* Sequencer must fail in case of divergence. *)
            tzfail exit_error
          else
            (* Observers needs to reset at finalized level. *)
            let* () = reset_to_finalized_level exit_error ctxt conn in
            return_unit
    | None when is_sequencer ctxt ->
        let*! () =
          Evm_events_follower_events.missing_blueprint
            (number, expected_block_hash)
        in
        tzfail
          (Node_error.Diverged
             {
               level = number;
               expected_block_hash;
               found_block_hash = None;
               must_exit = true;
             })
    | None ->
        let*! () = Evm_events_follower_events.rollup_node_ahead (Qty number) in

        let* () =
          (* On Shadownet the recovery migration discards blocks the
             rollup node had already confirmed; replaying their
             [blueprint_applied] events re-records a level that still
             holds a stale pending confirmation. There, drop the stale
             row first so the healed confirmation overwrites it
             instead of violating the [level] primary key. On every
             other network a duplicate level is a genuine anomaly and
             must surface, so the plain insert is kept. *)
          when_
            (is_shadownet ctxt
            && Z.geq number shadownet_healthy_block_number
            && Z.leq number (Z.succ shadownet_healthy_block_number_2))
            (fun () ->
              Evm_store.Pending_confirmations.delete_with_level
                conn
                (Qty number))
        in
        Evm_store.Pending_confirmations.insert
          conn
          (Qty number)
          expected_block_hash

  let check_pending_upgrade ctxt timestamp =
    match ctxt.session.kernel_change with
    | No | Force_change -> None
    | Kernel_upgrade upgrade ->
        if Time.Protocol.(upgrade.kernel_upgrade.timestamp <= timestamp) then
          Some upgrade
        else None

  let check_pending_sequencer_upgrade ctxt timestamp =
    match ctxt.session.pending_sequencer_upgrade with
    | None -> None
    | Some sequencer_upgrade ->
        if
          Time.Protocol.(
            sequencer_upgrade.sequencer_upgrade.timestamp <= timestamp)
        then Some sequencer_upgrade
        else None

  let check_upgrade ctxt evm_state =
    let open Lwt_result_syntax in
    function
    | Some
        Evm_store.{kernel_upgrade = Evm_events.Upgrade.{hash = root_hash; _}; _}
      ->
        let* new_hash_candidate =
          Durable_storage.read_opt Kernel_root_hash evm_state
        in

        let*! () =
          match
            Option.map (fun h -> Ethereum_types.Hash h) new_hash_candidate
          with
          | Some current_root_hash when root_hash = current_root_hash ->
              Events.applied_upgrade
                root_hash
                ctxt.session.next_blueprint_number
          | _ ->
              Events.failed_upgrade root_hash ctxt.session.next_blueprint_number
        in

        (* Even if the upgrade failed, we consider it has been applied. *)
        return_true
    | None -> return_false

  let check_sequencer_upgrade ctxt
      Evm_events.Sequencer_upgrade.{sequencer = new_sequencer; _} =
    let open Lwt_result_syntax in
    let* current_sequencer =
      Durable_storage.read Sequencer_key ctxt.session.evm_state
    in
    if new_sequencer = current_sequencer then
      let*! () =
        Events.applied_sequencer_upgrade
          new_sequencer
          ctxt.session.next_blueprint_number
      in
      return_true
    else
      let*! () =
        Events.failed_sequencer_upgrade
          ~new_sequencer
          ~found_sequencer:(Some current_sequencer)
          ctxt.session.next_blueprint_number
      in
      return_false

  let execution_gas ~base_fee_per_gas ~da_fee_per_byte receipt object_ =
    let da_fees =
      Fees.gas_used_for_da_fees
        ~da_fee_per_byte
        ~base_fee_per_gas
        Ethereum_types.(object_.input |> hex_to_real_bytes)
    in
    let (Qty gas_used) = receipt.Transaction_receipt.gasUsed in
    Z.sub gas_used da_fees

  (** EVM receipt gas split.

      Direction: this record lives on the {b EVM side}.
      - [top_level_gas]: gas consumed by real EVM transactions.
      - [crac_from_michelson_gas]: gas from synthetic receipts originating
        from a Michelson caller (Michelson{->}EVM direction).  This gas
        re-expresses Michelson milligas in EVM units and is already billed
        on the initiating Michelson op, so it must not be added to the EVM
        side a second time.

      See {!Tezos_services.consumed_milligas_breakdown} for the symmetric
      Michelson-side record. *)
  type evm_execution_gas_breakdown = {
    top_level_gas : Z.t;
    crac_from_michelson_gas : Z.t;
  }

  let empty_evm_execution_gas_breakdown =
    {top_level_gas = Z.zero; crac_from_michelson_gas = Z.zero}

  (* Sentinel [from] for synthetic Michelson->EVM CRAC receipts;
     mirrors [TEZOSX_CALLER_ADDRESS] in [revm/precompiles/constants.rs]. *)
  let tezosx_caller_h160 =
    Ethereum_types.Address (Hex "7e20580000000000000000000000000000000001")

  let accumulate_execution_gas breakdown receipt gas =
    if
      Ethereum_types.Address.equal
        receipt.Transaction_receipt.from
        tezosx_caller_h160
    then
      {
        breakdown with
        crac_from_michelson_gas = Z.add breakdown.crac_from_michelson_gas gas;
      }
    else {breakdown with top_level_gas = Z.add breakdown.top_level_gas gas}

  let store_block_unsafe ?tez_block ~compact_receipt_encoding ~base_fee_per_gas
      ~da_fee_per_byte conn evm_state block =
    let open Lwt_result_syntax in
    (* Store the block itself. *)
    let* () = Evm_store.Blocks.store ?tez_block conn block in
    (* Store all transactions from the block. *)
    match block.transactions with
    | Ethereum_types.TxHash hashes ->
        let* storage_version = Durable_storage.storage_version evm_state in
        if not (Storage_version.legacy_storage_compatible ~storage_version) then
          let* receipts =
            Etherlink_durable_storage.current_transactions_receipts
              block.hash
              storage_version
              evm_state
          in
          let* transaction_objects =
            Etherlink_durable_storage.current_transactions_objects
              ~block_hash:block.hash
              storage_version
              evm_state
          in
          let mismatch_error =
            error_of_fmt
              "Inconsistent durable storage: %d receipts and %d transaction \
               objects for block %a"
              (List.length receipts)
              (List.length transaction_objects)
              Ethereum_types.pp_block_hash
              block.hash
          in
          let* receipts_and_objects =
            List.fold_left2_es
              ~when_different_lengths:(TzTrace.make mismatch_error)
              (fun acc receipt object_ -> return ((object_, receipt) :: acc))
              []
              receipts
              transaction_objects
          in
          let store_info_and_acc_gas breakdown (object_, receipt) =
            let info = Transaction_info.of_receipt_and_object receipt object_ in
            let* () =
              Evm_store.Transactions.store ~compact_receipt_encoding conn info
            in
            let gas =
              execution_gas ~base_fee_per_gas ~da_fee_per_byte receipt object_
            in
            return (accumulate_execution_gas breakdown receipt gas, receipt)
          in
          let gas_and_receipts =
            List.fold_left_map_es
              store_info_and_acc_gas
              empty_evm_execution_gas_breakdown
              receipts_and_objects
          in
          gas_and_receipts
        else
          List.fold_left_map_es
            (fun breakdown hash ->
              let* receipt =
                let* receipt_opt =
                  Etherlink_durable_storage.transaction_receipt
                    evm_state
                    ~block_hash:block.hash
                    hash
                in
                match receipt_opt with
                | Some receipt -> return receipt
                | None ->
                    failwith
                      "Receipt missing for %a"
                      Ethereum_types.pp_hash
                      hash
              in
              let* object_ =
                let* object_opt =
                  Etherlink_durable_storage.transaction_object evm_state hash
                in
                match object_opt with
                | Some object_ -> return object_
                | None ->
                    failwith "Object missing for %a" Ethereum_types.pp_hash hash
              in
              let info =
                Transaction_info.of_receipt_and_object receipt object_
              in
              let* () =
                Evm_store.Transactions.store ~compact_receipt_encoding conn info
              in
              let gas =
                execution_gas ~base_fee_per_gas ~da_fee_per_byte receipt object_
              in
              return (accumulate_execution_gas breakdown receipt gas, receipt))
            empty_evm_execution_gas_breakdown
            hashes
    | TxFull _ ->
        (* Block must be read without the transactions objects. Even though
           we could be resilient and store the objects, it doesn't make sense
           at the moment in the code to deal this case. The node does not need
           to read the full block on block processing. If for some reasons
           the code reads the full block, simply store the transactions objects
           and fetch the receipts here. *)
        assert false

  let store_tez_block_unsafe conn block =
    let open Lwt_result_syntax in
    (* Store the block itself. *)
    let* () = Evm_store.Blocks.tez_store conn block in
    return_nil

  (** [store_finalized_levels ... ~l1_level ~start_l2_level
      ~end_l2_level] will:
      - store the mapping between the [l1_level] and the
        [current_blueprint_number] into [L1_l2_levels_relationships]
        table. This is needed even for nodes not tracking a rollup
        node because the [Evm_store.Context_hashes.find_finalized]
        returns the minimum between the current blueprint and the last
        L2 finalized level known,

      - store the mapping between the [l1_level] and its corresponding
        L2 level range [start_l2_level; end_l2_level] into
        [L1_l2_finalized_levels.store],

      - updates [Metrics.l1_level] metrics,

      - broadcast the mapping to the [l1_l2_levels_watcher] stream
        subscribers. *)
  let store_finalized_levels ctxt conn ~l1_level ~start_l2_level ~end_l2_level =
    let open Lwt_result_syntax in
    let* () =
      Evm_store.L1_l2_levels_relationships.store
        conn
        ~l1_level
        ~latest_l2_level:(current_blueprint_number ctxt)
    in
    let* () =
      Evm_store.L1_l2_finalized_levels.store
        conn
        ~l1_level
        ~start_l2_level
        ~end_l2_level
    in
    Metrics.set_l1_level ~level:l1_level ;
    Broadcast.notify_finalized_levels ~l1_level ~start_l2_level ~end_l2_level ;
    Lwt_watcher.notify
      l1_l2_levels_watcher
      {l1_level; start_l2_level; end_l2_level} ;
    return_unit

  let handle_sequencer_upgrade ctxt conn ~timestamp ~data_dir ~config =
    let open Lwt_result_syntax in
    match check_pending_sequencer_upgrade ctxt timestamp with
    | Some {sequencer_upgrade; _} ->
        (* The sequencer upgrade is based on the l1 timestamp
           found in the inbox. To activate it it's enough to
           trigger a kernel run with a correct timestamp (>=
           activation_timestamp) and an empty inbox. The sequencer
           upgrade is checked in the kernel just after finishing
           to parse the inbox, there is no need for a blueprint to
           be applied.

           Also as the application of the sequencer upgrade is
           done after parsing the blueprint and it clears the
           storage. If we try to do a run with a blueprint :

           - For the previous sequencer, the blueprint will be
           validated but removed when the sequencer upgrade is
           applied.

           - for the new sequencer, the blueprint will not be
           validated.

           Because of all that it's necessary to do a run with no
           specified blueprint. *)
        let* () =
          execute_in_place
            ctxt
            ~execution_timestamp:timestamp
            ~native_execution:
              (ctxt.configuration.kernel_execution.native_execution_policy
             = Configuration.Always)
            ~data_dir
            ~config
            (`Inbox [])
        in
        let* applied_sequencer_upgrade =
          check_sequencer_upgrade ctxt sequencer_upgrade
        in
        let* () =
          when_ applied_sequencer_upgrade @@ fun () ->
          Evm_store.Sequencer_upgrades.record_apply
            conn
            ctxt.session.next_blueprint_number
        in
        return applied_sequencer_upgrade
    | None -> return false

  let reset_future_block_info_if_enabled ctxt =
    match ctxt.session.future_block_info with
    | Disabled | Awaiting_next_block_info -> ()
    | Executing _ -> ctxt.session.future_block_info <- Awaiting_next_block_info

  let executing_ic_state ctxt conn ~timestamp =
    let open Lwt_result_syntax in
    let*! data_dir, config = execution_config in
    let* applied_sequencer_upgrade =
      handle_sequencer_upgrade ctxt conn ~timestamp ~data_dir ~config
    in
    let* da_fee_per_byte =
      Etherlink_durable_storage.da_fee_per_byte ctxt.session.evm_state
    in
    let* (Ethereum_types.Qty base_fee_per_gas) =
      Etherlink_durable_storage.base_fee_per_gas ctxt.session.evm_state
    in
    return
    @@ Executing
         {
           timestamp;
           next_tx_index = 0l;
           receipts_count = 0;
           applied_sequencer_upgrade;
           da_fee_per_byte;
           base_fee_per_gas;
         }

  let set_next_block_info ctxt conn (timestamp : Time.Protocol.t)
      (number : Ethereum_types.quantity) =
    let open Lwt_result_syntax in
    match ctxt.session.future_block_info with
    | Disabled -> return_unit
    | Executing _
      when Ethereum_types.Qty.(number = ctxt.session.next_blueprint_number) ->
        let*! () =
          Evm_context_events.ic_reset ctxt.session.next_blueprint_number
        in
        let*! evm_state = Pvm.State.get ctxt.session.context in
        ctxt.session.evm_state <- evm_state ;
        Octez_telemetry.Trace.add_attrs (fun () ->
            [Telemetry.Attributes.Block.number number]) ;
        let* exec_ic_state = executing_ic_state ctxt conn ~timestamp in
        ctxt.session.future_block_info <- exec_ic_state ;
        return_unit
    | Executing _ ->
        (* Defensive guard: in normal operation, [apply_blueprint] resets IC
           to [Awaiting] before [next_blueprint_number] advances, so we should
           never be [Executing] for a stale level when a new level's
           [next_block_info] arrives. Reset to [Awaiting] as a safety net. *)
        let*! () =
          Evm_context_events.ic_reset_unexpected_level
            ctxt.session.next_blueprint_number
        in
        reset_future_block_info_if_enabled ctxt ;
        return_unit
    | Awaiting_next_block_info ->
        if Ethereum_types.Qty.(number = ctxt.session.next_blueprint_number) then (
          Octez_telemetry.Trace.add_attrs (fun () ->
              [Telemetry.Attributes.Block.number number]) ;
          let* exec_ic_state = executing_ic_state ctxt conn ~timestamp in
          ctxt.session.future_block_info <- exec_ic_state ;
          return_unit)
        else (
          ctxt.session.future_block_info <- Awaiting_next_block_info ;
          return_unit)

  let compute_execution_gas ~tx ~da_fee_per_byte ~base_fee_per_gas ~gas_used =
    match tx with
    | Broadcast.Common (Evm raw_tx) -> (
        match Transaction_object.decode raw_tx with
        | Ok transaction_object ->
            let input_hex = Transaction_object.input transaction_object in
            let da_fees =
              Fees.gas_used_for_da_fees
                ~da_fee_per_byte
                ~base_fee_per_gas
                (Ethereum_types.hex_to_real_bytes input_hex)
            in
            Z.sub gas_used da_fees
        | Error _ -> gas_used)
    | Common (Michelson _) | Delayed _ ->
        (* TODO: Update computation for Michelson case *)
        gas_used

  let execute_single_transaction ctxt (tx : Broadcast.transaction) hash =
    let open Lwt_result_syntax in
    match ctxt.session.future_block_info with
    | Executing
        ({
           timestamp;
           next_tx_index;
           receipts_count;
           da_fee_per_byte;
           base_fee_per_gas;
           _;
         } as future_block_info) ->
        let*! data_dir, config = execution_config in
        let* receipt, evm_state =
          Evm_state.execute_single_transaction
            ~storage_version:ctxt.session.storage_version
            ~pool:ctxt.execution_pool
            ~native_execution:
              (ctxt.configuration.kernel_execution.native_execution_policy
             = Always)
            ~data_dir
            ~config
            ctxt.session.evm_state
            {
              timestamp;
              number = ctxt.session.next_blueprint_number;
              transactions_count = next_tx_index;
              receipts_count;
            }
            hash
            tx
        in
        ctxt.session.evm_state <- evm_state ;
        ctxt.session.future_block_info <-
          Executing
            {
              future_block_info with
              next_tx_index = Int32.succ next_tx_index;
              receipts_count =
                (if Option.is_some receipt then receipts_count + 1
                 else receipts_count);
            } ;
        Option.iter
          (fun (r : Transaction_receipt.t) ->
            let (Ethereum_types.Qty gas_used) = r.gasUsed in
            let gas =
              compute_execution_gas
                ~tx
                ~da_fee_per_byte
                ~base_fee_per_gas
                ~gas_used
            in
            Octez_telemetry.Trace.add_attrs (fun () ->
                Telemetry.Attributes.Transaction.
                  [receipt_type tx; execution_gas gas]))
          receipt ;
        let*! () = Events.single_tx_execution_done hash in
        return receipt
    | Disabled -> return_none
    | Awaiting_next_block_info ->
        let*! () = Evm_context_events.ic_execute_skipped hash in
        return_none

  let commit_application_result ~ctxt ~conn ~timestamp ~time_processed ~payload
      ~block ~chain_family evm_state =
    let open Lwt_result_syntax in
    let block_number = L2_types.block_number block in
    let block_hash = L2_types.block_hash block in

    (* Check if observer diverged *)
    let* () =
      if is_sequencer ctxt then return_unit
      else
        let* finalized_hash =
          Evm_store.Pending_confirmations.find_with_level conn block_number
        in
        match finalized_hash with
        | None -> return_unit
        | Some expected_block_hash ->
            if expected_block_hash = block_hash then
              Evm_store.Pending_confirmations.delete_with_level
                conn
                block_number
            else
              let Ethereum_types.(Qty number) = block_number in

              let*! () =
                Evm_events_follower_events.diverged
                  (number, expected_block_hash, block_hash)
              in
              (* If the observer cannot reset to finalized level it must exit. *)
              let exit_error =
                Node_error.Diverged
                  {
                    level = number;
                    expected_block_hash;
                    found_block_hash = Some block_hash;
                    must_exit = true;
                  }
              in
              let* () = reset_to_finalized_level exit_error ctxt conn in
              (* If the observer managed to reset to finalized level it must not exit. *)
              tzfail
                (Node_error.Diverged
                   {
                     level = number;
                     expected_block_hash;
                     found_block_hash = Some block_hash;
                     must_exit = false;
                   })
    in

    (* Set metrics for the block *)
    let () =
      match block with
      | Eth block ->
          let number_of_transactions =
            match block.transactions with
            | TxHash l -> List.length l
            | TxFull l -> List.length l
          in
          Metrics.set_block ~time_processed ~transactions:number_of_transactions ;
          Option.iter
            (fun baseFeePerGas ->
              baseFeePerGas |> Ethereum_types.Qty.to_z |> Metrics.set_gas_price)
            block.baseFeePerGas
      | Tez _ ->
          (* TODO: https://gitlab.com/tezos/tezos/-/issues/7866 *)
          ()
    in
    let* payload in
    let* () =
      Evm_store.Blueprints.store
        conn
        {number = block_number; timestamp; payload}
    in

    (* TezosX: if the Tezos runtime is active, retrieve the Tezos block
       produced alongside the primary EVM block so we can store both in a
       single INSERT. Only attempt to fetch the Tezos block once the sunrise
       level has been reached (i.e. the runtime started producing Tezos
       blocks). *)
    let* tezosx_tez_block =
      let* tezos_enabled =
        Durable_storage.exists (Tezosx_feature_flag Tezos) evm_state
      in
      if tezos_enabled then
        let* sunrise_level =
          Durable_storage.read_opt Michelson_runtime_sunrise_level evm_state
        in
        let past_sunrise =
          match sunrise_level with
          | None -> false
          | Some (Ethereum_types.Qty sunrise) ->
              let (Ethereum_types.Qty level) = block_number in
              Z.compare level sunrise >= 0
        in
        if past_sunrise then
          let* tez_block =
            Durable_storage.read_opt Tezosx_tezos_current_block evm_state
          in
          match tez_block with
          | Some (Tez block) -> return_some block
          | _ ->
              if
                Storage_version.tezosx_tezos_blocks
                  ~storage_version:ctxt.session.storage_version
              then
                failwith
                  "Expected to find a Tezos block alongside the EVM block, but \
                   none was found."
              else return_none
        else return_none
      else return_none
    in

    (* Walk the Tez (sub-)block's operation receipts and split the total
       milligas into [top_level] (real Michelson work) and [crac_from_evm]
       (synthetic CRAC sub-operations already billed to the initiating
       EVM tx). See [Tezos_services.consumed_milligas_breakdown]. *)
    let michelson_milligas_breakdown_of_tez_block tez_block =
      let open Tezos_services in
      let ( (module Proto : Tezlink_protocol),
            (module Next_proto : Tezlink_protocol) ) =
        Tezlink_directory.protocol_for_block_or_level (Ok tez_block)
      in
      let module Block_services = Make_block_service (Proto) (Next_proto) in
      Lwt.return
        (Block_services.consumed_milligas_breakdown
           tez_block.L2_types.Tezos_block.operations)
    in
    (* floor(milligas / 1000), mirroring the kernel's milligas->gas
       conversion ([michelson_milligas_to_evm_gas] in [kernel/src/chains.rs]
       and the CRAC charge-back in [revm/precompiles/runtime_gateway.rs]). *)
    let michelson_gas_of_milligas m = Z.div m (Z.of_int 1000) in
    let empty_breakdown = Tezos_services.empty_consumed_milligas_breakdown in
    (* Store block and share receipts *)
    let* ( evm_state,
           receipts,
           execution_gas,
           evm_execution_gas,
           michelson_execution_gas,
           tezos_nb_operations ) =
      let* receipts, evm_breakdown, michelson_breakdown =
        match block with
        | Eth block ->
            let* da_fee_per_byte =
              Etherlink_durable_storage.da_fee_per_byte evm_state
            in
            let* (Qty base_fee_per_gas) =
              Etherlink_durable_storage.base_fee_per_gas evm_state
            in
            let* evm_breakdown, receipts =
              store_block_unsafe
                ?tez_block:tezosx_tez_block
                ~compact_receipt_encoding:
                  ctxt.configuration.experimental_features
                    .compact_receipt_encoding
                ~da_fee_per_byte
                ~base_fee_per_gas
                conn
                evm_state
                block
            in
            let* michelson_breakdown =
              match tezosx_tez_block with
              | None -> return empty_breakdown
              | Some tez_block ->
                  michelson_milligas_breakdown_of_tez_block tez_block
            in
            return (receipts, evm_breakdown, michelson_breakdown)
        | Tez block ->
            let* receipts = store_tez_block_unsafe conn block in
            let* michelson_breakdown =
              michelson_milligas_breakdown_of_tez_block block
            in
            return
              (receipts, empty_evm_execution_gas_breakdown, michelson_breakdown)
      in
      let* evm_state =
        Evm_state.clear_block_storage chain_family block evm_state
      in
      let* multiplier_i64 =
        Etherlink_durable_storage.michelson_to_evm_gas_multiplier evm_state
      in
      let multiplier = Z.of_int64 multiplier_i64 in
      (* Discard [crac_from_michelson_gas]: it duplicates work already
         counted on the Michelson side via [michelson_execution_gas]. *)
      let raw_evm_gas = evm_breakdown.top_level_gas in
      (* Strip the EVM->Michelson CRAC charge from [raw_evm_gas]: the
         Michelson sub-execution's gas is already converted into EVM
         units and included by the runtime gateway precompile. *)
      let crac_michelson_evm_gas =
        Z.div
          (Z.mul michelson_breakdown.crac_from_evm multiplier)
          (Z.of_int 1000)
      in
      let evm_execution_gas = Z.sub raw_evm_gas crac_michelson_evm_gas in
      let michelson_milligas =
        Z.add michelson_breakdown.top_level michelson_breakdown.crac_from_evm
      in
      let michelson_execution_gas =
        michelson_gas_of_milligas michelson_milligas
      in
      let execution_gas =
        Z.add evm_execution_gas (Z.mul michelson_execution_gas multiplier)
      in
      return
        ( evm_state,
          receipts,
          execution_gas,
          evm_execution_gas,
          michelson_execution_gas,
          michelson_breakdown.nb_operations )
    in

    List.iter (Lwt_watcher.notify receipt_watcher) receipts ;

    Octez_telemetry.Trace.add_attrs (fun () ->
        Telemetry.Attributes.
          [
            Block.number ctxt.session.next_blueprint_number;
            Block.transaction_count (List.length receipts);
            Block.execution_gas execution_gas;
            Block.evm_execution_gas evm_execution_gas;
            Block.michelson_execution_gas michelson_execution_gas;
          ]) ;

    (* Look for potential kernel upgrades *)
    let upgrade_candidate = check_pending_upgrade ctxt timestamp in
    let* applied_kernel_upgrade =
      check_upgrade ctxt evm_state upgrade_candidate
    in
    let* () =
      when_ applied_kernel_upgrade @@ fun () ->
      Evm_store.Kernel_upgrades.record_apply
        conn
        ctxt.session.next_blueprint_number
    in

    let* context, split_info = commit_next_head ctxt conn timestamp evm_state in

    let* evm_state =
      if ctxt.session.storage_version >= 43 then return evm_state
      else Evm_state.clear_events evm_state
    in

    return
      ( evm_state,
        context,
        applied_kernel_upgrade,
        split_info,
        execution_gas,
        evm_execution_gas,
        michelson_execution_gas,
        tezos_nb_operations )

  (* Helper to find Divergence or Unsync in error trace.
    The exception emitted by `apply_blueprint_store_unsafe` is caught by
    `Sqlite.with_transaction` and converted to `Error`, so we need to pattern match
    on the error result rather than using `Lwt.catch` to find retry cases. *)
  let find_divergence_or_unsync trace =
    List.find_map
      (function
        | Exn
            (Divergence
               {
                 level = Qty level;
                 computed_block_hash = block_hash;
                 expected_block_hash;
               }) ->
            Some (`Divergence (level, block_hash, expected_block_hash))
        | Exn Unsync -> Some `Unsync
        | _ -> None)
      trace

  (** [apply_blueprint_store_unsafe ctxt conn timestamp chunks payload
      delayed_transactions] applies the blueprint [chunks] on the head of
      [ctxt], and commit the resulting state and the blueprint signed [payload]
      (when the promise is fulfilled) to Irmin and the node's store.

      If instant confirmations are enabled, the block is instead assembled using the
      previously validated transactions. Resulting block hash is then matched against
      the one provided by the sequencer. If they differ, reset the current block state
      and apply the blueprint chunks through the standard procedure.

      This function expects its connection to the store [conn] to be wrapped in
      a SQL transaction. *)
  let apply_blueprint_store_unsafe ctxt conn timestamp chunks payload
      delayed_transactions sequencer_block_hash =
    let open Lwt_result_syntax in
    Evm_store.assert_in_transaction conn ;

    let*! data_dir, config = execution_config in
    let (Qty next) = ctxt.session.next_blueprint_number in
    let* () =
      List.iter_es
        (Evm_store.Delayed_transactions.store conn (Qty next))
        delayed_transactions
    in

    let time_processed = ref Ptime.Span.zero in

    (* TODO: We should iterate when multichain https://gitlab.com/tezos/tezos/-/issues/7859 *)
    let (Ex_chain_family chain_family) =
      Configuration.retrieve_chain_family
        ~l2_chains:ctxt.configuration.experimental_features.l2_chains
    in

    (* [shadow_kernel] pairs the shadow kernel (if any) with the state on
       which [chunks] are applied, if they are: an assembled block was built
       from the transactions executed incrementally on the state. *)
    let* try_apply, applied_sequencer_upgrade, shadow_kernel =
      Misc.with_timing
        (fun time -> Lwt.return (time_processed := time))
        (fun () ->
          match ctxt.session.future_block_info with
          | Executing {timestamp; applied_sequencer_upgrade; _} ->
              let+ result =
                Evm_state.assemble_block
                  ~pool:ctxt.execution_pool
                  ~native_execution:
                    (ctxt.configuration.kernel_execution.native_execution_policy
                   = Always)
                  ~chain_family
                  ~data_dir
                  ~config
                  ~timestamp
                  ~number:ctxt.session.next_blueprint_number
                  ctxt.session.evm_state
              in
              (result, applied_sequencer_upgrade, None)
          | Disabled | Awaiting_next_block_info ->
              let* applied_sequencer_upgrade =
                handle_sequencer_upgrade ctxt conn ~timestamp ~data_dir ~config
              in
              let pre_state = ctxt.session.evm_state in
              let+ result =
                Evm_state.apply_unsigned_chunks
                  ~pool:ctxt.execution_pool
                  ~native_execution_policy:
                    ctxt.configuration.kernel_execution.native_execution_policy
                  ~data_dir
                  ~chain_family
                  ~config
                  pre_state
                  chunks
              in
              ( result,
                applied_sequencer_upgrade,
                Option.map (fun shadow -> (pre_state, shadow)) ctxt.shadow ))
    in

    match try_apply with
    | Apply_success {evm_state; block; tezos_block} -> (
        let block_hash = L2_types.block_hash block in
        match (ctxt.session.future_block_info, sequencer_block_hash) with
        (* When IC is executing and sequencer hash is present:
            Node could execute txns incrementally and it received the block hash
            for verification *)
        | Executing _, Some sequencer_block_hash
          when sequencer_block_hash <> block_hash ->
            let*! () = Events.assemble_block_diverged next in
            Lwt.fail
              (Divergence
                 {
                   level = L2_types.block_number block;
                   expected_block_hash = sequencer_block_hash;
                   computed_block_hash = block_hash;
                 })
        (* When observer, future info is present but no sequencer hash was received:
            Should not happen but if it does we re-apply the full blueprint
            as we have no way of checking the assemble validity *)
        | Executing _, None ->
            let*! () = Events.seq_block_hash_missing next in
            Lwt.fail Unsync
        (* Any other case is standard procedure *)
        | _ ->
            (* The shadow kernel (if any) applies the blueprint on the same
               state, while the node goes on, and compares the blocks. *)
            (match (shadow_kernel, block) with
            | Some (pre_state, shadow), Eth eth_block ->
                Shadow_kernel.push_blueprint
                  shadow
                  ~pre_state
                  ~chunks
                  ~block:eth_block
                  ~tezos_block
                  ~post_state:evm_state
            | None, _ | Some _, Tez _ -> ()) ;
            reset_future_block_info_if_enabled ctxt ;
            let* ( evm_state,
                   context,
                   applied_kernel_upgrade,
                   split_info,
                   execution_gas,
                   evm_execution_gas,
                   michelson_execution_gas,
                   tezos_nb_operations ) =
              commit_application_result
                ~ctxt
                ~conn
                ~timestamp
                ~time_processed:!time_processed
                ~payload
                ~block
                ~chain_family
                evm_state
            in
            return
              ( evm_state,
                context,
                block,
                tezos_block,
                applied_kernel_upgrade,
                applied_sequencer_upgrade,
                split_info,
                execution_gas,
                evm_execution_gas,
                michelson_execution_gas,
                tezos_nb_operations ))
    | Apply_failure (* Did not produce a block *) ->
        let*! () =
          if is_sequencer ctxt then
            Blueprint_events.invalid_blueprint_produced next
          else Blueprint_events.invalid_blueprint_applied next
        in
        tzfail (Cannot_apply_blueprint {local_state_level = Z.pred next})

  let on_new_head ?split_info ctxt ~kernel_change ~applied_sequencer_upgrade
      evm_state context block blueprint_with_events =
    let open Lwt_syntax in
    let block_hash = L2_types.block_hash block in
    let (Qty level) = ctxt.session.next_blueprint_number in
    ctxt.session.evm_state <- evm_state ;
    ctxt.session.context <- context ;
    ctxt.session.next_blueprint_number <- Qty (Z.succ level) ;
    ctxt.session.current_block_hash <- block_hash ;
    (* TODO: https://gitlab.com/tezos/tezos/-/issues/7865 *)
    (match block with
    | Eth block ->
        Lwt_watcher.notify
          head_watcher
          (Ethereum_types.Subscription.NewHeads block)
    | Tez _ ->
        (* TODO: https://gitlab.com/tezos/tezos/-/issues/7866 *)
        ()) ;
    Option.iter
      (fun (split_level, split_timestamp) ->
        ctxt.session.last_split_block <- Some (split_level, split_timestamp))
      split_info ;
    if applied_sequencer_upgrade then
      ctxt.session.pending_sequencer_upgrade <- None ;
    let* () =
      if kernel_change then (
        let* storage_version = Durable_storage.storage_version evm_state in
        let* tezosx_runtimes = Durable_storage.list_runtimes evm_state in
        ctxt.session.kernel_change <- No ;
        Result.iter
          (* Etherlink kernel always set a storage version, the error case
             should never happen. *)
          (fun storage_version ->
            ctxt.session.storage_version <- storage_version)
          storage_version ;
        Result.iter
          (fun tezosx_runtimes ->
            ctxt.session.tezosx_runtimes <- tezosx_runtimes)
          tezosx_runtimes ;
        return_unit)
      else return_unit
    in
    ctxt.session.post_transaction_run_hook <-
      Some
        (fun () ->
          let open Lwt_syntax in
          Broadcast.notify_block_hash block_hash ;
          Broadcast.notify_blueprint blueprint_with_events ;
          (* We ignore failure. A failure means the prevalidator is not yet
             started, meaning the call is useless for now. *)
          let* _result = Prevalidator.refresh_state () in
          return_unit) ;
    return_unit

  type error +=
    | Invalid_rollup_node of {
        smart_rollup_address : Tezos_crypto.Hashed.Smart_rollup_address.t;
        rollup_node_smart_rollup_address :
          Tezos_crypto.Hashed.Smart_rollup_address.t;
      }

  let prepare_local_flushed_blueprint ctxt parent_hash
      Evm_events.Flushed_blueprint.
        {transactions; timestamp; level = flushed_level} =
    let open Lwt_result_syntax in
    let sign ~signer chunks =
      let+ blueprint_chunks = Sequencer_blueprint.sign ~signer ~chunks in
      Sequencer_blueprint.create_inbox_payload
        ~smart_rollup_address:
          (Tezos_crypto.Hashed.Smart_rollup_address.to_string
             ctxt.smart_rollup_address)
        ~chunks:blueprint_chunks
    in
    let hashes =
      List.map (fun tx -> tx.Evm_events.Delayed_transaction.hash) transactions
    in
    let* signer =
      match ctxt.signer with
      | None ->
          failwith "Only sequencer is capable to handle the flushed blueprint"
      | Some signer -> return signer
    in
    let chunks =
      Sequencer_blueprint.make_blueprint_chunks
        ~number:flushed_level
        {
          version =
            select_blueprint_version
              ctxt.session.storage_version
              ctxt.session.tezosx_runtimes;
          parent_hash;
          delayed_transactions = hashes;
          transactions = [];
          timestamp;
        }
    in

    let* sequencer =
      Durable_storage.read Sequencer_key ctxt.session.evm_state
    in
    let*? signer = Signer.get_signer signer sequencer in
    return (chunks, sign ~signer chunks)

  let clear_head_delayed_inbox ctxt =
    let open Lwt_result_syntax in
    let* cleaned_evm_state =
      Evm_state.clear_delayed_inbox ctxt.session.evm_state
    in
    ctxt.session.evm_state <- cleaned_evm_state ;
    return_unit

  let shadownet_sequencer_key =
    Signature.Public_key.of_b58check_exn
      "edpkup5BgSfjSqEtFkUyKyqF4vLjuiEGvjmxN2wMG2eJ2MCVq97XH8"

  let heal_shadownet_sequencer_key conn ctxt =
    let open Lwt_result_syntax in
    let (Ethereum_types.Qty next) = ctxt.session.next_blueprint_number in
    let evm_state = ctxt.session.evm_state in
    if is_shadownet ctxt && Z.equal (Z.pred next) shadownet_healthy_block_number
    then (
      (* Write through [Raw_path] (as [patch_sequencer_key_if_necessary] does) *)
      let sequencer_key_path =
        Durable_storage_path.sequencer_key
          ~storage_version:ctxt.session.storage_version
      in
      let* evm_state =
        Durable_storage.write
          (Raw_path sequencer_key_path)
          (Bytes.of_string
             (Signature.Public_key.to_b58check shadownet_sequencer_key))
          evm_state
      in
      let*! () =
        Events.healed_shadownet_sequencer_key shadownet_sequencer_key
      in
      ctxt.session.evm_state <- evm_state ;
      let* () = replace_current_commit ctxt conn in
      return_unit)
    else return_unit

  (* On Shadownet, the kernel migration rewinds the chain to
     [shadownet_healthy_block_number] and discards the blocks produced after it.
     The rollup-node events follower may have recorded finalized L2 levels past
     that block: it advances [finalized_number] from the rollup's events even
     for blocks it has not applied locally (see [blueprint_applied_event]). When
     the node sits exactly on the healthy block (i.e. it is about to apply the
     first blueprint of the recovered sequencer), drop those stale finalized
     levels so the node does not believe it is finalized past the healed head.

     We use [clear_after] rather than wiping the table so the [healthy_level]
     row is kept and [Context_hashes.find_finalized] keeps working. The
     finalized level is then recomputed from the remaining rows and returned to
     the caller. *)
  let clear_shadownet_finalized_levels_at conn ctxt ~healthy_block_number
      ~healed_marker l1_level =
    let open Lwt_result_syntax in
    let (Ethereum_types.Qty next) = ctxt.session.next_blueprint_number in
    let evm_state = ctxt.session.evm_state in
    if is_shadownet ctxt && Z.equal (Z.pred next) healthy_block_number then
      (* Marker written by the healing migration (see [migration.rs]): asserts
         the healing kernel actually ran before we drop the finalized levels. *)
      let* healed =
        Durable_storage.read_opt (Raw_path healed_marker) evm_state
      in
      if Option.is_some healed then (
        let healthy_level = Ethereum_types.Qty healthy_block_number in
        let* () =
          Evm_store.L1_l2_finalized_levels.clear_after conn healthy_level
        in
        let* latest = Evm_store.L1_l2_finalized_levels.last conn in
        let finalized_level, l1_level =
          match latest with
          | None -> (Ethereum_types.Qty Z.zero, None)
          | Some (l1_level, {end_l2_level; _}) -> (end_l2_level, Some l1_level)
        in
        ctxt.session.finalized_number <- finalized_level ;
        let*! () =
          Events.cleared_shadownet_finalized_levels
            ~healthy_level
            ~finalized_level
        in
        return l1_level)
      else return l1_level
    else return l1_level

  let clear_shadownet_finalized_levels conn ctxt l1_level =
    let open Lwt_result_syntax in
    (* Only one heal can be active at a given head, and each [_at] call is a
       pass-through no-op when its own guard is inactive, so threading the
       value through both calls returns the recomputed level of whichever heal
       fired (or the input untouched if none did). *)
    let* l1_level =
      clear_shadownet_finalized_levels_at
        conn
        ctxt
        ~healthy_block_number:shadownet_healthy_block_number
        ~healed_marker:"/__shadownet_healed"
        l1_level
    in
    clear_shadownet_finalized_levels_at
      conn
      ctxt
      ~healthy_block_number:shadownet_healthy_block_number_2
      ~healed_marker:"/__shadownet_really_healed"
      l1_level

  (* On Shadownet recovery, the rollup-node events follower registered pending
     confirmations for the blocks produced past [shadownet_healthy_block_number]
     (the rollup node confirmed them but the node never applied them locally,
     see [blueprint_applied_event]). The kernel migration discards those blocks,
     so the confirmations reference a different chain: when the node re-applies
     the first healed block it would compare it against the stale confirmation
     and wrongly report a divergence (see [commit_application_result]). Drop the
     pending confirmations so the healed chain is accepted. *)
  let clear_shadownet_pending_confirmations_at conn ctxt ~healthy_block_number
      ~healed_marker =
    let open Lwt_result_syntax in
    let (Ethereum_types.Qty next) = ctxt.session.next_blueprint_number in
    let evm_state = ctxt.session.evm_state in
    if is_shadownet ctxt && Z.equal (Z.pred next) healthy_block_number then
      (* Marker written by the healing migration (see [migration.rs]): asserts
       the healing kernel actually ran before we drop the confirmations. *)
      let* healed =
        Durable_storage.read_opt (Raw_path healed_marker) evm_state
      in
      if Option.is_some healed then
        (* Only the confirmations above the healthy block reference the
           discarded chain; the ones up to [healthy_block_number] are still
           valid. *)
        let* () =
          Evm_store.Pending_confirmations.clear_after
            conn
            (Ethereum_types.Qty healthy_block_number)
        in
        let*! () = Events.cleared_shadownet_pending_confirmations () in
        return_unit
      else return_unit
    else return_unit

  let clear_shadownet_pending_confirmations conn ctxt =
    let open Lwt_result_syntax in
    let* () =
      clear_shadownet_pending_confirmations_at
        conn
        ctxt
        ~healthy_block_number:shadownet_healthy_block_number
        ~healed_marker:"/__shadownet_healed"
    in
    clear_shadownet_pending_confirmations_at
      conn
      ctxt
      ~healthy_block_number:shadownet_healthy_block_number_2
      ~healed_marker:"/__shadownet_really_healed"

  let rec apply_blueprint ?(events = []) ?expected_block_hash ctxt conn
      timestamp chunks payload delayed_transactions :
      ('a L2_types.block * L2_types.Tezos_block.t option) tzresult Lwt.t =
    let open Lwt_result_syntax in
    let+ ( current_block,
           current_tezos_block,
           _execution_gas,
           _evm_execution_gas,
           _michelson_execution_gas,
           _tezos_nb_operations ) =
      Misc.with_timing_f_e
        (fun
          ( block,
            _tezos_block,
            execution_gas,
            evm_execution_gas,
            michelson_execution_gas,
            tezos_nb_operations )
        ->
          Blueprint_events.blueprint_applied
            block
            execution_gas
            ~evm_execution_gas
            ~michelson_execution_gas
            ~tezos_nb_operations)
      @@ fun () ->
      let* ( evm_state,
             context,
             current_block,
             current_tezos_block,
             applied_kernel_upgrade,
             applied_sequencer_upgrade,
             split_info,
             execution_gas,
             evm_execution_gas,
             michelson_execution_gas,
             tezos_nb_operations ) =
        (* No intermediate commit: the blueprint is applied on top of the
           events, and its resulting state is committed right after. *)
        let* () = apply_evm_events ~commit:false conn ctxt events in
        apply_blueprint_store_unsafe
          ctxt
          conn
          timestamp
          chunks
          payload
          delayed_transactions
          expected_block_hash
      in
      let kernel_upgrade =
        match ctxt.session.kernel_change with
        | Kernel_upgrade {injected_before; kernel_upgrade}
          when injected_before = ctxt.session.next_blueprint_number ->
            Some kernel_upgrade
        | _ -> None
      in

      let sequencer_upgrade =
        match ctxt.session.pending_sequencer_upgrade with
        | Some {injected_before; sequencer_upgrade}
          when injected_before = ctxt.session.next_blueprint_number ->
            Some sequencer_upgrade
        | _ -> None
      in

      let* payload in

      let blueprint_with_events =
        Blueprint_types.
          {
            delayed_transactions;
            kernel_upgrade;
            sequencer_upgrade;
            blueprint =
              {number = ctxt.session.next_blueprint_number; timestamp; payload};
          }
      in

      let* current_block =
        match current_block with
        | Eth block ->
            let*? current_block =
              Transaction_object.reconstruct_block blueprint_with_events block
            in
            return (L2_types.Eth current_block)
        | Tez block -> return (L2_types.Tez block)
      in

      let*! () =
        on_new_head
          ?split_info
          ctxt
          ~kernel_change:
            (applied_kernel_upgrade || ctxt.session.kernel_change = Force_change)
          ~applied_sequencer_upgrade
          evm_state
          context
          current_block
          blueprint_with_events
      in
      (* Heal the Shadownet sequencer key once the head has advanced onto the
         healthy block, so the next blueprint's signature check uses the
         repaired key even while live-following without a restart. The head,
         its state and its commit have just been updated by [on_new_head], so
         the re-commit performed by [heal_shadownet_sequencer_key] targets the
         block we just applied. *)
      let* () = heal_shadownet_sequencer_key conn ctxt in
      (* The finalized-levels and pending-confirmations cleanups must run here
         too, not only at [create]: a node started below the healthy block
         reaches it while live-following, and without clearing the stale
         finalized levels / pending confirmations it would compare the first
         healed block against the discarded chain and wrongly report a
         divergence. Each cleanup is a no-op unless the head is exactly on a
         healthy block whose healing marker is set, so running it on every
         applied block is safe. The recomputed L1 level is irrelevant here (it
         is only threaded into the startup return value). *)
      let* (_ : int32 option) =
        clear_shadownet_finalized_levels conn ctxt None
      in
      let* () = clear_shadownet_pending_confirmations conn ctxt in
      return
        ( current_block,
          current_tezos_block,
          execution_gas,
          evm_execution_gas,
          michelson_execution_gas,
          tezos_nb_operations )
    in
    (current_block, current_tezos_block)

  (** [apply_evm_event_unsafe ctxt conn event] applies [event] and returns
      [true] iff it modified [ctxt.session.evm_state] without committing it,
      that is, iff a {!replace_current_commit} is needed afterwards. *)
  and apply_evm_event_unsafe ctxt conn event =
    let open Lwt_result_syntax in
    let*! () = Evm_events_follower_events.new_event event in
    match event with
    | Evm_events.Upgrade_event upgrade ->
        ctxt.session.kernel_change <-
          Kernel_upgrade
            {
              kernel_upgrade = upgrade;
              injected_before = ctxt.session.next_blueprint_number;
            } ;
        background_preemptive_download ~ctxt upgrade ;
        let payload = Evm_events.Upgrade.to_bytes upgrade |> String.of_bytes in
        let* storage_version =
          Durable_storage.storage_version ctxt.session.evm_state
        in
        let* () =
          modify_in_place
            ctxt
            ~key:(Durable_storage_path.kernel_upgrade ~storage_version)
            ~value:payload
        in
        let* () =
          Evm_store.Kernel_upgrades.store
            conn
            ctxt.session.next_blueprint_number
            upgrade
        in
        let*! () = Events.pending_upgrade upgrade in
        return_true
    | Sequencer_upgrade_event sequencer_upgrade ->
        ctxt.session.pending_sequencer_upgrade <-
          Some
            {
              sequencer_upgrade;
              injected_before = ctxt.session.next_blueprint_number;
            } ;
        let payload =
          Evm_events.Sequencer_upgrade.to_bytes sequencer_upgrade
          |> String.of_bytes
        in
        let* () =
          modify_in_place
            ctxt
            ~key:
              (Durable_storage_path.sequencer_upgrade
                 ~storage_version:ctxt.session.storage_version)
            ~value:payload
        in
        let* () =
          Evm_store.Sequencer_upgrades.store
            conn
            ctxt.session.next_blueprint_number
            sequencer_upgrade
        in
        let*! () = Events.pending_sequencer_upgrade sequencer_upgrade in
        return_true
    | Blueprint_applied event ->
        let+ () = blueprint_applied_event ctxt conn event in
        false
    | New_delayed_transaction delayed_transaction ->
        let+ () = on_new_delayed_transaction ctxt ~delayed_transaction in
        true
    | Flush_delayed_inbox flushed_blueprint ->
        let*! () =
          Evm_events_follower_events.flush_delayed_inbox
            ~timestamp:flushed_blueprint.timestamp
            flushed_blueprint.level
        in
        let+ () = flush_delayed_inbox ctxt conn flushed_blueprint in
        (* [flush_delayed_inbox] applies a blueprint, which commits the
           resulting state. *)
        false
    | Dropped_delayed_transaction txn_hash ->
        let+ () = on_dropped_delayed_transaction ctxt txn_hash in
        true

  (** [apply_evm_events ?finalized_level ?commit conn ctxt events] applies
      [events]. Unless [commit] is [false] (default [true]), the resulting
      state is committed as the state of the current head if any event
      modified it. *)
  and apply_evm_events ?finalized_level ?(commit = true) conn (ctxt : t) events
      =
    let open Lwt_result_syntax in
    let* needs_process =
      match finalized_level with
      | None ->
          (* We are not taking events from a rollup block, we don't need to check
             if it's the last known l1 block successor. *)
          return_true
      | Some rollup_block_level -> (
          let* last_known_l1_block =
            let* level = Evm_store.L1_l2_levels_relationships.find conn in
            match level with
            | Some {l1_level; _} -> return_some l1_level
            | None -> return_none
          in
          match last_known_l1_block with
          | None -> return_true
          | Some last_known_l1_block ->
              let level_expected = Int32.succ last_known_l1_block in
              if Int32.equal rollup_block_level level_expected then return_true
              else if Compare.Int32.(rollup_block_level < level_expected) then
                let*! () =
                  Evm_context_events.unexpected_l1_block
                    ~expected_level:level_expected
                    ~provided_level:rollup_block_level
                in
                return false
              else
                tzfail
                  (Node_error.Out_of_sync
                     {level_received = rollup_block_level; level_expected}))
    in
    if needs_process then
      let start_finalized_number = ctxt.session.finalized_number in
      let* state_modified =
        List.fold_left_es
          (fun state_modified event ->
            let+ event_modified_state =
              apply_evm_event_unsafe ctxt conn event
            in
            state_modified || event_modified_state)
          false
          events
      in
      (* Avoid an unnecessary {!replace_current_commit} if no event left an
         uncommitted change in the kernel state (e.g. only [Blueprint_applied]
         events), or if the caller commits the state itself. *)
      let* () =
        when_ (commit && state_modified) (fun () ->
            replace_current_commit ctxt conn)
      in
      let (Qty latest_finalized_number) = ctxt.session.finalized_number in
      Option.iter_es
        (fun l1_level ->
          let* () =
            store_finalized_levels
              ctxt
              conn
              ~l1_level
              ~start_l2_level:start_finalized_number
              ~end_l2_level:(Ethereum_types.Qty latest_finalized_number)
          in
          let*! () =
            Evm_context_events.processed_l1_level
              (l1_level, latest_finalized_number)
          in
          return_unit)
        finalized_level
    else return_unit

  and flush_delayed_inbox ctxt conn
      (Evm_events.Flushed_blueprint.
         {transactions = delayed_transactions; timestamp; level = flushed_level}
       as flushed_blueprint) =
    let open Lwt_result_syntax in
    let before_flushed_level =
      Ethereum_types.Qty.pred
        flushed_blueprint.Evm_events.Flushed_blueprint.level
    in
    (* save upgrades before reset *)
    let* lost_upgrade =
      Evm_store.Kernel_upgrades.find_latest_injected_after
        conn
        before_flushed_level
    in
    let* lost_sequencer_upgrade =
      Evm_store.Sequencer_upgrades.find_latest_injected_after
        conn
        before_flushed_level
    in
    (* The kernel has produced a block for level [flushed_level]. The first thing
       to do is go back to an EVM state before this flushed blueprint. *)
    let* () =
      let* checkpoint =
        Evm_store.Context_hashes.find conn before_flushed_level
      in
      match checkpoint with
      | None ->
          let*! () = Evm_context_events.missing_state before_flushed_level in
          tzfail (Node_error.Cannot_handle_flushed_blueprint flushed_level)
      | Some checkpoint ->
          reset_to_level ctxt conn before_flushed_level checkpoint
    in
    (* Clean unreliable delayed inbox *)
    let* () = clear_head_delayed_inbox ctxt in
    (* Prepare an event list to be reapplied on current head *)
    let events =
      Evm_events.of_parts
        ~delayed_transactions
        ~kernel_upgrade:lost_upgrade
        ~sequencer_upgrade:lost_sequencer_upgrade
    in
    (* TODO: We should iterate when multichain https://gitlab.com/tezos/tezos/-/issues/7859 *)
    let (Ex_chain_family chain_family) =
      Configuration.retrieve_chain_family
        ~l2_chains:ctxt.configuration.experimental_features.l2_chains
    in
    (* Prepare a blueprint payload signed by the sequencer to execute locally. *)
    let* parent_hash =
      Evm_state.current_block_hash ~chain_family ctxt.session.evm_state
    in
    let* chunks, payload =
      prepare_local_flushed_blueprint ctxt parent_hash flushed_blueprint
    in
    (* Apply the blueprint. *)
    let+ _block =
      apply_blueprint
        ~events
        ctxt
        conn
        timestamp
        chunks
        payload
        delayed_transactions
    in
    ()

  let () =
    register_error_kind
      `Permanent
      ~id:"evm_node_dev_invalid_rollup_node"
      ~title:"Invalid rollup node"
      ~description:"The rollup node has a different smart rollup address."
      ~pp:(fun ppf (smart_rollup_address, rollup_node_smart_rollup_address) ->
        Format.fprintf
          ppf
          "The EVM node follows the smart rollup address %a but the rollup \
           node has the address %a, please change the rollup node endpoint."
          Tezos_crypto.Hashed.Smart_rollup_address.pp
          smart_rollup_address
          Tezos_crypto.Hashed.Smart_rollup_address.pp
          rollup_node_smart_rollup_address)
      Data_encoding.(
        obj2
          (req
             "smart_rollup_address"
             Tezos_crypto.Hashed.Smart_rollup_address.encoding)
          (req
             "rollup_node_smart_rollup_address"
             Tezos_crypto.Hashed.Smart_rollup_address.encoding))
      (function
        | Invalid_rollup_node
            {smart_rollup_address; rollup_node_smart_rollup_address} ->
            Some (smart_rollup_address, rollup_node_smart_rollup_address)
        | _ -> None)
      (fun (smart_rollup_address, rollup_node_smart_rollup_address) ->
        Invalid_rollup_node
          {smart_rollup_address; rollup_node_smart_rollup_address})

  let check_smart_rollup_address ~store_smart_rollup_address
      ~smart_rollup_address =
    let open Lwt_result_syntax in
    match (store_smart_rollup_address, smart_rollup_address) with
    | Some store_smart_rollup_address, Some smart_rollup_address ->
        let* () =
          fail_unless
            (Tezos_crypto.Hashed.Smart_rollup_address.equal
               smart_rollup_address
               store_smart_rollup_address)
            (Invalid_rollup_node
               {
                 smart_rollup_address = store_smart_rollup_address;
                 rollup_node_smart_rollup_address = smart_rollup_address;
               })
        in
        return smart_rollup_address
    | None, Some smart_rollup_address -> return smart_rollup_address
    | Some store_smart_rollup_address, None -> return store_smart_rollup_address
    | None, None ->
        (* Ok. This is dirty. In normal condition it does not make sense that
           the sr1 is missing from the local storage and not provided by
           the caller.

           However, it can happen if the node is ran in sandbox mode
           on a non existing context. Returning the zero address here is
           so much convenient for a case that's really not supposed to happen,
           ever. An error that would be detected relatively fast as well.
        *)
        return Tezos_crypto.Hashed.Smart_rollup_address.zero

  let history_mode_switch_status h1 h2 =
    let open Configuration in
    match (h1, h2) with
    | Archive, Archive -> `No_switch
    | (Rolling gc, Rolling gc' | Full gc, Full gc' | Seed gc, Seed gc')
      when gc.number_of_chunks = gc'.number_of_chunks ->
        `No_switch
    (* Keep this match explicit *)
    | Rolling _, Full _
    | Rolling _, Archive
    | Rolling _, Seed _
    | Full _, Archive
    | Seed _, Archive
    | Seed _, Full _ ->
        `Cannot_switch
    | Rolling _, Rolling _
    | Full _, Full _
    | Full _, Rolling _
    | Full _, Seed _
    | Seed _, Seed _
    | Seed _, Rolling _
    | Archive, Rolling _
    | Archive, Full _
    | Archive, Seed _ ->
        `Needs_switch

  let check_history_mode ?(switch = false) ~store_history_mode ~history_mode ()
      =
    let open Lwt_result_syntax in
    match (store_history_mode, history_mode) with
    | Some h, None -> return h
    | None, None -> return Configuration.default_history_mode
    | None, Some h -> return h
    | Some store_history_mode, Some history_mode -> (
        match history_mode_switch_status store_history_mode history_mode with
        | `No_switch ->
            if switch then
              Format.printf
                "History mode is already %a, not switching@."
                Configuration.pp_history_mode_debug
                store_history_mode ;
            return store_history_mode
        | `Needs_switch when switch ->
            let*! () =
              Evm_context_events.switching_history_mode
                ~from:store_history_mode
                ~to_:history_mode
            in
            return history_mode
        | _ ->
            tzfail (Incorrect_history_mode {store_history_mode; history_mode}))

  let check_metadata ~store_metadata ~smart_rollup_address ~history_mode () =
    let open Lwt_result_syntax in
    let* smart_rollup_address =
      check_smart_rollup_address
        ~store_smart_rollup_address:
          (Option.map
             (fun (metadata : Evm_store.metadata) ->
               metadata.smart_rollup_address)
             store_metadata)
        ~smart_rollup_address
    in
    let* history_mode =
      check_history_mode
        ~store_history_mode:
          (Option.map
             (fun (metadata : Evm_store.metadata) -> metadata.history_mode)
             store_metadata)
        ~history_mode
        ()
    in
    return ({smart_rollup_address; history_mode} : Evm_store.metadata)

  let irmin_load ?snapshot_source configuration =
    let open Lwt_result_syntax in
    let open Configuration in
    let data_dir = configuration.data_dir in
    let*! store_already_exists =
      Lwt_utils_unix.dir_exists (Evm_state.irmin_store_path ~data_dir)
    in
    let* () =
      match snapshot_source with
      | Some (Url_legacy snapshot_url) when not store_already_exists -> (
          let* history_mode =
            Snapshots_legacy.import_from
              ~force:true
              ?history_mode:configuration.history_mode
              ~data_dir
              ~snapshot_file:snapshot_url
              ()
          in
          match history_mode with
          | Some h ->
              let* store =
                Evm_store.init
                  ~chain_family:L2_types.EVM
                  ~data_dir
                  ~perm:Read_write
                  ()
              in
              let* () =
                Evm_store.use store @@ fun conn ->
                Evm_store.Metadata.store_history_mode conn h
              in
              let*! () = Evm_store.close store in
              return_unit
          | None -> return_unit)
      | _ -> return_unit
    in
    Pvm.Context.load
      (module Pvm.Irmin_context)
      ~cache_size:100_000
      ~async_domain:true
      Read_write
      (Evm_state.irmin_store_path ~data_dir)

  let patch_sequencer_key_if_necessary ~sequencer_key_source
      ~next_blueprint_number evm_state ~sequencer_key_paths () =
    let open Lwt_result_syntax in
    let* patch_sequencer_key =
      match sequencer_key_source with
      | Some (Local (Sandbox, signer)) ->
          let*? pk, _ = Signer.first_lexicographic_signer signer in
          return_some pk
      | Some (RPC_fetch {evm_node_endpoint; timeout; keep_alive}) ->
          let (Ethereum_types.Qty next) = next_blueprint_number in
          let current_head = Ethereum_types.Qty (Z.pred next) in
          let* pk =
            Batch.call
              ~timeout
              ~keep_alive
              (module Rpc_encodings.Sequencer)
              ~evm_node_endpoint
              (Block_parameter (Number current_head))
          in
          return_some pk
      | Some (Local (Sequencer, _)) | None -> return_none
    in
    match patch_sequencer_key with
    | Some pk ->
        let*! () = Events.patched_sequencer_key pk in
        let bytes = Bytes.of_string (Signature.Public_key.to_b58check pk) in
        let* evm_state =
          List.fold_left_es
            (fun evm_state path ->
              Durable_storage.write (Raw_path path) bytes evm_state)
            evm_state
            sequencer_key_paths
        in
        return (evm_state, true)
    | None -> return (evm_state, false)

  (** Load the existing evm_state from Irmin, read the storage_version
      and patch the sequencer key if necessary. Used on restart when no
      kernel execution is needed. *)
  let load_existing_state ~sequencer_key_source ~next_blueprint_number context =
    let open Lwt_result_syntax in
    let*! evm_state = Pvm.State.get context in
    let* storage_version = Durable_storage.storage_version evm_state in
    let sequencer_key_path =
      Durable_storage_path.sequencer_key ~storage_version
    in
    let* evm_state, _patched =
      patch_sequencer_key_if_necessary
        ~sequencer_key_source
        ~next_blueprint_number
        evm_state
        ~sequencer_key_paths:[sequencer_key_path]
        ()
    in
    return (evm_state, context, storage_version)

  (** First start: create a fresh evm_state from [kernel], pre-write the
      sequencer key under every known path (since the storage_version
      is not yet known), execute the kernel, then remove the key from the
      paths the kernel does not read. *)
  let init_kernel_and_execute ~pool ~configuration ~smart_rollup_address
      ~sequencer_key_source ~next_blueprint_number conn context ~kernel =
    let open Lwt_result_syntax in
    let* evm_state = Evm_state.init ~kernel in
    (* Pre-write the sequencer public key into durable storage before
       the first kernel execution. Without it, the kernel has no
       sequencer configured and immediately falls back to proxy mode,
       which causes an unwanted block to be produced on the very first
       run.

       This is only useful for manual sandbox tests without an
       installer. In production the installer has already written the
       key, so this write is a no-op.
    *)
    (* The storage version is unknown before the first run: write every path. *)
    let* evm_state, sequencer_key_patched =
      patch_sequencer_key_if_necessary
        ~sequencer_key_source
        ~next_blueprint_number
        evm_state
        ~sequencer_key_paths:Durable_storage_path.sequencer_key_locations
        ()
    in
    let config =
      Pvm.Kernel.config
        ~preimage_directory:(Configuration.preimages_path configuration)
        ?preimage_endpoint:configuration.kernel_execution.preimages_endpoint
        ~kernel_debug:true
        ~trace_host_funs:configuration.opentelemetry.trace_host_functions
        ~destination:smart_rollup_address
        ()
    in
    let* evm_state =
      Evm_state.execute
        ~pool
        ~data_dir:configuration.data_dir
        ~config
        ~native_execution:false
        evm_state
        (`Inbox [])
    in
    let* storage_version = Durable_storage.storage_version evm_state in
    let* evm_state = Evm_state.flag_local_exec evm_state in
    (* Keep the key only at the path that this storage version reads. *)
    let* evm_state =
      if sequencer_key_patched then
        let canonical = Durable_storage_path.sequencer_key ~storage_version in
        List.fold_left_es
          (fun evm_state path ->
            if String.equal path canonical then return evm_state
            else Durable_storage.delete (Raw_path path) evm_state)
          evm_state
          Durable_storage_path.sequencer_key_locations
      else return evm_state
    in
    let (Qty next) = next_blueprint_number in
    let* context = commit conn context evm_state (Qty Z.(pred next)) in
    return (evm_state, context, storage_version)

  let init ~(configuration : Configuration.t) ?kernel_path ?smart_rollup_address
      ~store_perm ?sequencer_key_source ?snapshot_source
      ~preemptive_kernel_download ?shadow () =
    let open Lwt_result_syntax in
    let signer =
      match sequencer_key_source with
      | Some (Local (_, signer)) -> Some signer
      | _ -> None
    in
    let pool =
      (* All interactions of the Evm_context worker with the kernel are purely
         sequential. As a consequence, a pool of 1 domain is enough. *)
      Lwt_domain.setup_pool 1
    in
    let*! () =
      Lwt_utils_unix.create_dir
        (Evm_state.kernel_logs_directory ~data_dir:configuration.data_dir)
    in
    let preimages_dir = Configuration.preimages_path configuration in
    let*! () = Lwt_utils_unix.create_dir preimages_dir in
    let* index = irmin_load ?snapshot_source configuration in
    let* store, context, next_blueprint_number, current_block_hash, init_status
        =
      load
        ?sqlite_compression:
          configuration.experimental_features.sqlite_compression
        ~l2_chains:configuration.experimental_features.l2_chains
        ~data_dir:configuration.data_dir
        ~store_perm
        index
    in
    Evm_store.use store @@ fun conn ->
    let* () =
      let* is_empty = Evm_store.Pending_confirmations.is_empty conn in
      when_
        (Option.is_some signer && not is_empty)
        (fun () ->
          failwith "Store has pending confirmation, state is not final")
    in
    let* pending_upgrade = Evm_store.Kernel_upgrades.find_latest_pending conn in
    let kernel_change =
      match pending_upgrade with
      | None -> No
      | Some upgrade -> Kernel_upgrade upgrade
    in
    let* pending_sequencer_upgrade =
      Evm_store.Sequencer_upgrades.find_latest_pending conn
    in
    let* latest = Evm_store.L1_l2_finalized_levels.last conn in
    let finalized_number, l1_level =
      match latest with
      | None -> (Ethereum_types.Qty Z.zero, None)
      | Some (l1_level, {end_l2_level; _}) -> (end_l2_level, Some l1_level)
    in
    let* {smart_rollup_address; history_mode} =
      let smart_rollup_address =
        Option.map
          Tezos_crypto.Hashed.Smart_rollup_address.of_string_exn
          smart_rollup_address
      in
      let* store_metadata = Evm_store.Metadata.find conn in
      let* metadata =
        check_metadata
          ~store_metadata
          ~smart_rollup_address
          ~history_mode:configuration.history_mode
          ()
      in
      let* () =
        when_ (Option.is_none store_metadata) (fun () ->
            Evm_store.Metadata.store conn metadata)
      in
      return metadata
    in
    let*! () =
      match
        ( history_mode,
          configuration.experimental_features.periodic_snapshot_path )
      with
      | Archive, Some _ -> Events.ignored_periodic_snapshot ()
      | _ -> Lwt.return_unit
    in
    let*! () = Evm_context_events.start_history_mode history_mode in

    let* evm_state, context, storage_version =
      match (kernel_path, init_status) with
      | kernel_path, Loaded ->
          (* The data-dir was already populated or a snapshot was imported.
             We ignore the kernel argument and just load the existing state. *)
          let* () =
            when_ (Option.is_some kernel_path) @@ fun () ->
            Lwt_result.ok (Events.ignored_kernel_arg ())
          in
          load_existing_state
            ~sequencer_key_source
            ~next_blueprint_number
            context
      | Some kernel, Created ->
          (* First start: initialize a fresh evm_state from the kernel and
             execute it once (with an empty inbox) to set up Etherlink. *)
          init_kernel_and_execute
            ~pool
            ~configuration
            ~smart_rollup_address
            ~sequencer_key_source
            ~next_blueprint_number
            conn
            context
            ~kernel
      | None, Created ->
          failwith
            "Cannot compute the initial EVM state without the path to the \
             initial kernel"
    in

    let* tezosx_runtimes = Durable_storage.list_runtimes evm_state in

    let* last_split_block =
      match history_mode with
      | Rolling _ | Full _ | Seed _ -> Evm_store.Irmin_chunks.latest conn
      | Archive -> return_none
    in

    let*! () =
      match (history_mode, configuration.gc.time_of_day) with
      | (Rolling _ | Full _ | Seed _), Some time_of_day ->
          Evm_context_events.gc_scheduled
            ~time_of_day:(Configuration.string_of_gc_time_of_day time_of_day)
      | Archive, Some _ -> Evm_context_events.gc_time_ignored_in_archive ()
      | (Rolling _ | Full _ | Seed _), None | Archive, None -> Lwt.return_unit
    in

    let future_block_info =
      if
        configuration.experimental_features.preconfirmation_stream_enabled
        && Option.is_none signer
      then Awaiting_next_block_info
      else Disabled
    in

    (* Read the chain id once at startup; it is immutable for the life of the
       node, so callers can rely on the cached value instead of reading the
       durable storage on every event. *)
    let* chain_id = Durable_storage.read_opt Chain_id evm_state in

    let ctxt =
      {
        configuration;
        index;
        smart_rollup_address;
        chain_id;
        session =
          {
            context;
            storage_version;
            finalized_number;
            next_blueprint_number;
            current_block_hash;
            kernel_change;
            pending_sequencer_upgrade;
            evm_state;
            last_split_block;
            post_transaction_run_hook = None;
            future_block_info;
            tezosx_runtimes;
          };
        store;
        signer;
        execution_pool = pool;
        shadow;
      }
    in
    let* () = heal_shadownet_sequencer_key conn ctxt in
    let* l1_level = clear_shadownet_finalized_levels conn ctxt l1_level in
    let* () = clear_shadownet_pending_confirmations conn ctxt in

    let* () =
      let* ro_store =
        Evm_store.init
          ~chain_family:L2_types.EVM
          ~data_dir:configuration.data_dir
          ~perm:(Read_only {pool_size = 1})
          ()
      in
      let* evm_node_endpoint =
        if is_sequencer ctxt then return_none
        else
          match configuration.observer with
          | Some observer -> return_some observer.evm_node_endpoint
          | None -> return_none
      in

      Block_storage_setup.enable
        ~keep_alive:configuration.keep_alive
        ~timeout:configuration.rpc_timeout
        ?evm_node_endpoint
        ro_store ;
      return_unit
    in

    let*! () =
      Option.iter_s
        (fun {Evm_store.kernel_upgrade; _} ->
          (* The preemptive download started when the upgrade was announced
             (see [apply_evm_event_unsafe]) does not survive a restart, and the
             announcement event is not applied a second time. Start it again
             here, so that a node restarted during the upgrade window still
             fetches the preimages it is missing before the activation. *)
          if preemptive_kernel_download then
            background_preemptive_download ~ctxt kernel_upgrade ;
          Events.pending_upgrade kernel_upgrade)
        pending_upgrade
    in

    return (ctxt, (init_status, smart_rollup_address, l1_level))

  let reset ~data_dir ~l2_level =
    let open Lwt_result_syntax in
    let* store =
      Evm_store.init ~chain_family:L2_types.EVM ~data_dir ~perm:Read_write ()
    in
    Evm_store.use store @@ fun conn ->
    Evm_store.with_transaction conn @@ fun store ->
    Evm_store.reset_after store ~l2_level

  let wasm_pvm_version (ctxt : t) =
    let open Lwt_result_syntax in
    let*! version = Evm_state.wasm_pvm_version ctxt.session.evm_state in
    return version

  let canonical_block_number ctxt = function
    | None -> None
    | Some block_number ->
        if Ethereum_types.Qty.(current_blueprint_number ctxt = block_number)
        then None
        else Some block_number

  let perform_commit = commit

  let patch_state (ctxt : t) conn ?block_number ~commit ~key patch () =
    let open Lwt_result_syntax in
    let block_number = canonical_block_number ctxt block_number in
    let* () =
      match block_number with
      | None -> return_unit
      | Some block_number -> (
          let* hash = Evm_store.Context_hashes.find conn block_number in
          match hash with
          | Some hash ->
              let*! context = Pvm.Context.checkout_exn ctxt.index hash in
              let*! evm_state = Pvm.State.get context in
              ctxt.session.evm_state <- evm_state ;
              return_unit
          | None ->
              failwith
                "Missing context for block number %a"
                Ethereum_types.pp_quantity
                block_number)
    in
    if key = Durable_storage_path.kernel_boot_wasm then
      ctxt.session.kernel_change <- Force_change ;
    let* previous_value =
      Durable_storage.read_opt (Raw_path key) ctxt.session.evm_state
    in
    let new_value = patch (Option.map Bytes.to_string previous_value) in
    let* () =
      match new_value with
      | Some value -> modify_in_place ctxt ~key ~value
      | None when Option.is_some previous_value ->
          delete_in_place ctxt ~kind:Value key
      | None -> return_unit
    in
    let* (Qty number) =
      match block_number with
      | None ->
          if commit then
            let* () = replace_current_commit ctxt conn in
            return (current_blueprint_number ctxt)
          else return (current_blueprint_number ctxt)
      | Some block_number ->
          if commit then (
            let* context =
              perform_commit
                conn
                ctxt.session.context
                ctxt.session.evm_state
                block_number
            in
            ctxt.session.context <- context ;
            return block_number)
          else return block_number
    in
    let*! () = Events.patched_state key (Qty Z.(succ number)) in
    (* Refresh tezosx_runtimes from the current evm_state so that the
       session reflects any feature flag changes made by this patch. *)
    let* () =
      if commit then (
        let* tezosx_runtimes =
          Durable_storage.list_runtimes ctxt.session.evm_state
        in
        ctxt.session.tezosx_runtimes <- tezosx_runtimes ;
        return_unit)
      else return_unit
    in
    return_unit

  let observer_apply_reorg ctxt conn blueprint_with_events pred_number =
    let open Lwt_result_syntax in
    (* Checkout the state before the blueprint. *)
    let* checkpoint = Evm_store.Context_hashes.find conn pred_number in
    match checkpoint with
    | None ->
        let*! () =
          Evm_context_events.observer_reorg_cannot_find_state pred_number
        in
        return_none
    | Some checkpoint ->
        let* () = reset_to_level ctxt conn pred_number checkpoint in
        (* Apply the blueprint. *)
        let events =
          Blueprint_types.events_of_blueprint_with_events blueprint_with_events
        in
        let* sequencer =
          Durable_storage.read Sequencer_key ctxt.session.evm_state
        in
        let*? chunks =
          Sequencer_blueprint.chunks_of_external_messages
            blueprint_with_events.blueprint.payload
        in
        let*? chunks = Sequencer_blueprint.check_signatures sequencer chunks in
        let* _block =
          apply_blueprint
            ~events
            ctxt
            conn
            blueprint_with_events.blueprint.timestamp
            chunks
            (return blueprint_with_events.blueprint.payload)
            blueprint_with_events.delayed_transactions
        in

        (* Ask the blueprint follower to restart at blueprint's successor. *)
        return_some ctxt.session.next_blueprint_number

  let rec potential_observer_reorg ~evm_node_endpoint conn ctxt
      blueprint_with_events =
    let open Lwt_result_syntax in
    (*
       1. Check if this blueprint was finalized on L1.
       2. Check if the blueprint is different than the one
          we already received.
       3. Check if the sequencer signed this new blueprint.
       4. Find the divergence point.
       5. Apply the reorganized blueprint.
       6. Restart blueprint follower after this level.
    *)
    let blueprint_number =
      blueprint_with_events.Blueprint_types.blueprint.number
    in
    let*! () = Evm_context_events.observer_potential_reorg blueprint_number in
    (* We check in the local storage if we already saw a blueprint
       for this number, and whether it's the same or not.

       If it's not the same blueprint, it might be the sign of a
       reorganization.
    *)
    let* is_it_the_same_blueprint =
      let+ blueprint_in_store =
        Evm_store.Blueprints.find_with_events conn blueprint_number
      in
      match blueprint_in_store with
      | None ->
          (* The blueprint has been removed from the store, we cannot check it. *)
          false
      | Some blueprint_in_store ->
          Blueprint_types.with_events_equal
            blueprint_in_store
            blueprint_with_events
    in
    if is_it_the_same_blueprint then
      (* The endpoint simply republished an old blueprint. *)
      let*! () =
        Evm_context_events.observer_reorg_old_blueprint blueprint_number
      in
      return_none
    else
      (* As we have a different blueprint we want to check if it was signed
         by the sequencer, otherwise it is meaningless.

         We also decode the blueprint to retrieve the parent hash to see
         if we agree with it.
      *)
      let* sequencer =
        Durable_storage.read Sequencer_key ctxt.session.evm_state
      in
      let*? blueprint_parent_hash =
        Sequencer_blueprint.kernel_blueprint_parent_hash_of_payload
          sequencer
          blueprint_with_events.blueprint.payload
      in
      match blueprint_parent_hash with
      | Some blueprint_parent_hash -> (
          (* If the blueprint parent hash is not equal to whatever block hash
             we have for its predecessor, that means this is not the first
             block of the reorganization and we traverse backward the blueprints
             until we find the blueprint.
          *)
          let (Qty pred_number) = Ethereum_types.Qty.pred blueprint_number in
          let* local_parent_block_hash =
            Evm_store.Blocks.find_hash_of_number conn (Qty pred_number)
          in
          match local_parent_block_hash with
          | None ->
              let*! () =
                Evm_context_events.observer_reorg_cannot_find_divergence
                  blueprint_number
              in
              return_none
          | Some local_parent_block_hash ->
              if local_parent_block_hash <> blueprint_parent_hash then
                (* Reorganization started on an older block, we
                   traverse the chain backward. *)
                let* blueprint_pred =
                  Evm_services.get_blueprint_with_events
                    ~keep_alive:true
                    ~timeout:ctxt.configuration.rpc_timeout
                    ~evm_node_endpoint
                    (Qty pred_number)
                in
                potential_observer_reorg
                  ~evm_node_endpoint
                  conn
                  ctxt
                  blueprint_pred
              else
                (* We agree with the blueprint predecessor but not the blueprint,
                   this is the divergence point. *)
                observer_apply_reorg
                  ctxt
                  conn
                  blueprint_with_events
                  (Qty pred_number))
      | None ->
          let*! () =
            Evm_context_events.observer_reorg_cannot_decode_blueprint
              blueprint_number
          in
          return_none
end

module Worker = Octez_telemetry.Worker.MakeSingle (Name) (Request) (Types)

type worker = Worker.infinite Worker.queue Worker.t

module Handlers = struct
  open Request

  type self = worker

  type launch_error = tztrace

  let on_launch _self ()
      {
        configuration : Configuration.t;
        kernel_path;
        smart_rollup_address : string option;
        store_perm;
        sequencer_key_source;
        snapshot_source;
        preemptive_kernel_download;
        shadow;
      } =
    let open Lwt_result_syntax in
    let* ctxt, status =
      State.init
        ~configuration
        ?kernel_path
        ?smart_rollup_address
        ~store_perm
        ?sequencer_key_source
        ?snapshot_source
        ~preemptive_kernel_download
        ?shadow
        ()
    in
    Lwt.wakeup execution_config_waker
    @@ ( ctxt.configuration.data_dir,
         pvm_config
           ~configuration:ctxt.configuration
           ~smart_rollup_address:ctxt.smart_rollup_address ) ;
    Lwt.wakeup init_status_waker status ;
    State.Transaction.initialize_head_info ctxt ;
    return ctxt

  let on_request : type r request_error.
      self -> (r, request_error) Request.t -> (r, request_error) result Lwt.t =
   fun self request ->
    let open Lwt_result_syntax in
    match request with
    | Apply_evm_events {finalized_level; events} ->
        protect @@ fun () ->
        let ctxt = Worker.state self in
        State.Transaction.run ctxt @@ fun ctxt conn ->
        State.apply_evm_events ?finalized_level conn ctxt events
    | Apply_blueprint
        {
          events;
          timestamp;
          chunks;
          payload;
          delayed_transactions;
          expected_block_hash;
        } ->
        protect @@ fun () ->
        (* As defined in [blueprint_storage.rs] *)
        let maximum_number_of_chunks = 128 in
        let* () =
          (* As assessed in [check_unsigned_blueprint_chunk] in [parsing.rs] *)
          when_
            (maximum_number_of_chunks
            < List.length (chunks :> Sequencer_blueprint.unsigned_chunk list))
          @@ fun () ->
          failwith
            "Blueprint exceeds the maximum number of chunks allowed by the \
             kernel"
        in
        let ctxt = Worker.state self in
        let fail_on_divergence =
          match ctxt.configuration.observer with
          | Some config -> config.fail_on_divergence
          | None -> true
        in
        let apply_blueprint ?expected_block_hash ctxt conn =
          State.apply_blueprint
            ?events
            ?expected_block_hash
            ctxt
            conn
            timestamp
            chunks
            payload
            delayed_transactions
        in
        let retry_apply_blueprint ctxt conn =
          let*! evm_state = Pvm.State.get ctxt.session.context in
          ctxt.session.evm_state <- evm_state ;
          State.reset_future_block_info_if_enabled ctxt ;
          apply_blueprint ?expected_block_hash:None ctxt conn
        in
        let*! result =
          State.Transaction.run ctxt @@ fun ctxt conn ->
          apply_blueprint ?expected_block_hash ctxt conn
        in
        let* block, tezos_block =
          match result with
          | Ok (block, tezos_block) -> return (block, tezos_block)
          | Error trace -> (
              match State.find_divergence_or_unsync trace with
              | Some (`Divergence (level, block_hash, expected_block_hash)) ->
                  if not fail_on_divergence then
                    State.Transaction.run ctxt retry_apply_blueprint
                  else
                    tzfail
                      (Node_error.Diverged
                         {
                           level;
                           expected_block_hash;
                           found_block_hash = Some block_hash;
                           must_exit = true;
                         })
              | Some `Unsync -> State.Transaction.run ctxt retry_apply_blueprint
              | None -> Lwt.return (Error trace))
        in
        let tx_hashes =
          match block with
          | Eth block -> (
              match block.transactions with
              | TxHash tx_hashes -> List.to_seq tx_hashes
              | TxFull tx_objects ->
                  List.to_seq tx_objects |> Seq.map Transaction_object.hash)
          | Tez _ -> Seq.empty
        in
        let* tezos_tx_hashes =
          match tezos_block with
          | None -> return Seq.empty
          | Some block ->
              let open Tezos_services in
              let ( (module Proto : Tezlink_protocol),
                    (module Next_proto : Tezlink_protocol) ) =
                Tezlink_directory.protocol_for_block_or_level (Ok block)
              in
              let module Block_services =
                Make_block_service (Proto) (Next_proto)
              in
              let*? op_headers =
                Block_services.deserialize_operations_header block.operations
              in
              op_headers |> List.to_seq
              |> Seq.map (fun (hash, _header, _op_and_receipt) ->
                     hash |> Operation_hash.to_bytes
                     |> Ethereum_types.decode_hash)
              |> return
        in
        return (Seq.append tx_hashes tezos_tx_hashes)
    | Last_known_L1_level -> (
        protect @@ fun () ->
        let ctxt = Worker.state self in
        Evm_store.use ctxt.store @@ fun conn ->
        let+ level = Evm_store.L1_l2_levels_relationships.find conn in
        match level with Some {l1_level; _} -> Some l1_level | None -> None)
    | Patch_state {commit; key; patch; block_number} ->
        protect @@ fun () ->
        let ctxt = Worker.state self in
        State.Transaction.run ctxt @@ fun ctxt conn ->
        State.patch_state ?block_number ctxt conn ~commit ~key patch ()
    | Wasm_pvm_version ->
        protect @@ fun () ->
        let ctxt = Worker.state self in
        State.wasm_pvm_version ctxt
    | Potential_observer_reorg {evm_node_endpoint; blueprint_with_events} ->
        protect @@ fun () ->
        let ctxt = Worker.state self in
        State.Transaction.run ctxt @@ fun ctxt conn ->
        State.potential_observer_reorg
          ~evm_node_endpoint
          conn
          ctxt
          blueprint_with_events
    | Finalized_levels {l1_level; start_l2_level; end_l2_level} ->
        protect @@ fun () ->
        let ctxt = Worker.state self in
        State.Transaction.run ctxt @@ fun ctxt conn ->
        ctxt.session.finalized_number <- end_l2_level ;
        let* () =
          State.store_finalized_levels
            ctxt
            conn
            ~l1_level
            ~start_l2_level
            ~end_l2_level
        in
        let*! () =
          Evm_context_events.observer_applied_finalized_levels end_l2_level
        in
        return_unit
    | Next_block_info {timestamp; number} ->
        let ctxt = Worker.state self in
        State.Transaction.run ctxt @@ fun ctxt conn ->
        State.set_next_block_info ctxt conn timestamp number
    | Execute_single_transaction {tx; hash} ->
        let ctxt = Worker.state self in
        State.Transaction.run ctxt @@ fun ctxt _conn ->
        State.execute_single_transaction ctxt tx hash

  let on_completion (type a err) _self (_r : (a, err) Request.t) (_res : a) _st
      =
    Lwt_syntax.return_unit

  let on_no_request _self = Lwt.return_unit

  let on_close _self = Lwt.return_unit

  module Eq = struct
    type (_, _) eq = Eq : ('a, 'a) eq

    let request : type a b. (a, b) Request.t -> (b, tztrace) eq = function
      | Apply_evm_events _ -> Eq
      | Apply_blueprint _ -> Eq
      | Last_known_L1_level -> Eq
      | Patch_state _ -> Eq
      | Wasm_pvm_version -> Eq
      | Potential_observer_reorg _ -> Eq
      | Finalized_levels _ -> Eq
      | Next_block_info _ -> Eq
      | Execute_single_transaction _ -> Eq
  end

  let on_error (type a b) _self _st (req : (a, b) Request.t) (errs : b) :
      [`Continue | `Shutdown] tzresult Lwt.t =
    let open Lwt_result_syntax in
    match (req, errs) with
    | Apply_evm_events _, [Node_error.Diverged {must_exit = true; _}]
    | Apply_blueprint _, [Node_error.Diverged {must_exit = true; _}] ->
        Lwt_exit.exit_and_raise Node_error.exit_code_when_diverge
    | ( Apply_evm_events _,
        [Node_error.Out_of_sync {level_expected; level_received}] ) ->
        let*! () =
          Evm_events_follower_events.out_of_sync
            ~expected:level_expected
            ~received:level_received
        in
        Lwt_exit.exit_and_raise Node_error.exit_code_when_out_of_sync
    | _ ->
        let Eq = Eq.request req in
        let request_view = Request.view req in
        let*! () = Evm_context_events.worker_request_failed request_view errs in
        return `Continue
end

let table = Worker.create_table Queue

let worker_promise, worker_waker = Lwt.task ()

type error += No_worker

let check_status_and_return worker =
  match Worker.status worker with
  | Closed (_, _, errs) -> (
      match errs with
      | Some errs -> Error errs
      | None -> error_with "Worker failed with no error")
  | _ -> Ok worker

let worker =
  lazy
    (match Lwt.state worker_promise with
    | Lwt.Return worker -> check_status_and_return worker
    | Lwt.Fail e -> Error (TzTrace.make @@ error_of_exn e)
    | Lwt.Sleep -> Error (TzTrace.make No_worker))

let bind_worker f =
  let open Lwt_result_syntax in
  let res = Lazy.force worker in
  match res with
  | Error [No_worker] ->
      (* There is no worker, nothing to do *)
      return_unit
  | Error errs -> fail errs
  | Ok w -> f w

let worker_add_request ~request =
  let open Lwt_result_syntax in
  bind_worker @@ fun w ->
  let*! (_pushed : bool) = Worker.Queue.push_request w request in
  return_unit

let return_ : (_, _ Worker.message_error) result -> _ =
  let open Lwt_result_syntax in
  function
  | Ok res -> return res
  | Error (Closed (Some trace)) -> Lwt.return (Error trace)
  | Error (Closed None) ->
      failwith
        "Cannot interact with the EVM context worker because it is closed"
  | Error (Request_error err) -> Lwt.return (Error err)
  | Error (Any exn) -> fail_with_exn exn

let smart_rollup_address () =
  let open Lwt_result_syntax in
  let*? w = Lazy.force worker in
  return (Worker.state w).smart_rollup_address

let worker_wait_for_request req =
  let open Lwt_result_syntax in
  let*? w = Lazy.force worker in
  let*! res = Worker.Queue.push_request_and_wait w req in
  return_ res

let start ~(configuration : Configuration.t) ?kernel_path ?smart_rollup_address
    ~store_perm ?sequencer_key_source ?snapshot_source
    ?(preemptive_kernel_download = false) ?shadow () =
  let open Lwt_result_syntax in
  let* () = lock_data_dir ~data_dir:configuration.data_dir in
  let* worker =
    Worker.launch
      table
      ()
      {
        configuration;
        kernel_path;
        smart_rollup_address;
        store_perm;
        sequencer_key_source;
        snapshot_source;
        preemptive_kernel_download;
        shadow;
      }
      (module Handlers)
  in
  let*! () = Blueprint_events.publisher_is_ready () in
  Lwt.wakeup worker_waker worker ;
  let*! init_status, sr1, l1_level = init_status in
  let*! head_info in
  let (Qty finalized_number) = !head_info.finalized_number in
  let (Qty next_blueprint_number) = !head_info.next_blueprint_number in
  Metrics.set_level ~level:(Z.pred next_blueprint_number) ;
  Metrics.set_confirmed_level ~level:finalized_number ;
  Option.iter (fun l1_level -> Metrics.set_l1_level ~level:l1_level) l1_level ;
  let*! () = Evm_context_events.ready () in
  return (init_status, sr1)

let rollup_node_metadata ~rollup_node_data_dir =
  let open Lwt_result_syntax in
  let* metadata =
    Metadata.Versioned.read_metadata_file ~dir:rollup_node_data_dir
  in
  match metadata with
  | None -> failwith "missing metadata in the rollup node data dir"
  | Some (V0 _) -> failwith "metadata has version 0, we need at least version 1"
  | Some (V1 {rollup_address; genesis_info = {level; _}; _}) ->
      return (Address.to_string rollup_address, level)

let init_context_from_rollup_node ~data_dir ~rollup_node_data_dir =
  let open Lwt_result_syntax in
  let open Octez_smart_rollup_node_store in
  let* rollup_node_store =
    Store.init Read_only ~data_dir:rollup_node_data_dir
  in
  let* final_l2_block =
    Store.L2_blocks.find_last_committed_finalized rollup_node_store
  in
  let* final_l2_block =
    match final_l2_block with
    | Some b -> return b
    | None ->
        failwith
          "Rollup node has no finalized l2 block with a committed context"
  in
  let checkpoint =
    WithExceptions.Option.get ~loc:__LOC__ final_l2_block.header.context_hash
  in
  let rollup_node_context_dir =
    Filename.Infix.(rollup_node_data_dir // "context")
  in
  let evm_context_dir = Evm_state.irmin_store_path ~data_dir in
  let* () =
    Format.eprintf "Acquiring rollup node locks@." ;
    Lwt_lock_file.with_lock
      ~when_locked:`Block
      ~filename:(Filename.concat rollup_node_data_dir "gc_lock")
    @@ fun () ->
    Lwt_lock_file.with_lock
      ~when_locked:`Block
      ~filename:(Filename.concat rollup_node_data_dir "processing_lock")
    @@ fun () ->
    let message =
      Format.sprintf
        "Exporting context for %ld in %s"
        final_l2_block.header.level
        evm_context_dir
    in
    Tezos_stdlib_unix.Utils.copy_dir
      ~progress:(message, Terminal.Color.(rgb 255 153 51))
      rollup_node_context_dir
      evm_context_dir ;
    return_unit
  in
  let* evm_node_index =
    Pvm.Context.load
      (module Pvm.Irmin_context)
      ~cache_size:100_000
      ~async_domain:true
      Read_write
      evm_context_dir
  in
  let*! evm_node_context = Pvm.Context.checkout_exn evm_node_index checkpoint in
  let*! evm_state = Pvm.State.get evm_node_context in
  return (evm_node_context, evm_state, final_l2_block.header.level)

let init_store_from_rollup_node ~chain_family ~data_dir ~evm_state
    ~irmin_context =
  let open Lwt_result_syntax in
  (* Tell the kernel that it is executed by an EVM node *)
  let* evm_state = Evm_state.flag_local_exec evm_state in
  (* We remove the delayed inbox from the EVM state. Its contents will be
     retrieved by the sequencer by inspecting the evm events. *)
  let* evm_state = Evm_state.clear_delayed_inbox evm_state in

  (* For changes made to [evm_state] to take effect, we commit the result *)
  let*! evm_node_context = Pvm.State.set irmin_context evm_state in
  let*! checkpoint = Pvm.Context.commit evm_node_context in

  (* Assert we can read the current blueprint number *)
  let* (Qty current_blueprint_number) =
    Durable_storage.read (Current_block_number chain_family) evm_state
  in

  (* Read the current block *)
  let* block =
    Etherlink_durable_storage.current_block
      evm_state
      ~full_transaction_object:true
  in
  (* Init the store *)
  let* store =
    Evm_store.init ~chain_family:L2_types.EVM ~data_dir ~perm:Read_write ()
  in
  let* () =
    Evm_store.(
      use store @@ fun conn ->
      Context_hashes.store conn (Qty current_blueprint_number) checkpoint)
  in
  Evm_store.(use store @@ fun conn -> Blocks.store conn block)

let reset = State.reset

let get_evm_events_from_rollup_node_state ~omit_delayed_tx_events evm_state =
  let open Lwt_result_syntax in
  let* storage_version = Durable_storage.storage_version evm_state in
  let* kernel_upgrade =
    let* kernel_upgrade_payload =
      Durable_storage.read_opt
        (Raw_path (Durable_storage_path.kernel_upgrade ~storage_version))
        evm_state
    in
    Option.bind kernel_upgrade_payload Evm_events.Upgrade.of_bytes
    |> Option.map (fun e -> Evm_events.Upgrade_event e)
    |> return
  in

  let* sequencer_upgrade =
    let* storage_version = Durable_storage.storage_version evm_state in
    let* sequencer_upgrade_payload =
      Durable_storage.read_opt
        (Raw_path (Durable_storage_path.sequencer_upgrade ~storage_version))
        evm_state
    in
    Option.bind sequencer_upgrade_payload Evm_events.Sequencer_upgrade.of_bytes
    |> Option.map (fun e -> Evm_events.Sequencer_upgrade_event e)
    |> return
  in

  let* new_delayed_transactions =
    if omit_delayed_tx_events then return []
    else
      let* hashes = Evm_state.delayed_inbox_hashes evm_state in
      let* events =
        List.map_es
          (fun hash ->
            let* item = Evm_state.get_delayed_inbox_item evm_state hash in
            return (Evm_events.New_delayed_transaction item))
          hashes
      in
      return events
  in

  return
  @@ Option.to_list kernel_upgrade
  @ Option.to_list sequencer_upgrade
  @ new_delayed_transactions

let apply_evm_events ?finalized_level events =
  worker_add_request ~request:(Apply_evm_events {finalized_level; events})

let apply_evm_events' ?finalized_level events =
  worker_wait_for_request (Apply_evm_events {finalized_level; events})

let init_from_rollup_node ~(configuration : Configuration.t)
    ~omit_delayed_tx_events ~rollup_node_data_dir () =
  let open Lwt_result_syntax in
  let* () = lock_data_dir ~data_dir:configuration.data_dir in
  let* irmin_context, evm_state, finalized_level =
    init_context_from_rollup_node
      ~data_dir:configuration.data_dir
      ~rollup_node_data_dir
  in
  let* evm_events =
    get_evm_events_from_rollup_node_state ~omit_delayed_tx_events evm_state
  in
  let (Ex_chain_family chain_family) =
    Configuration.retrieve_chain_family
      ~l2_chains:configuration.Configuration.experimental_features.l2_chains
  in
  let* () =
    init_store_from_rollup_node
      ~chain_family
      ~data_dir:configuration.data_dir
      ~evm_state
      ~irmin_context
  in
  let* smart_rollup_address, _genesis_level =
    rollup_node_metadata ~rollup_node_data_dir
  in
  let* _loaded =
    start ~configuration ~smart_rollup_address ~store_perm:Read_write ()
  in
  worker_wait_for_request
    (Apply_evm_events
       {finalized_level = Some finalized_level; events = evm_events})

let head_info () =
  let open Lwt_syntax in
  let+ head_info in
  !head_info

let apply_blueprint ?events ?expected_block_hash timestamp payload
    delayed_transactions =
  let open Lwt_result_syntax in
  let*! head = head_info () in
  let* sequencer =
    (* To guess the identity of the sequencer public key to use, we need to
       cover the edge case were a bleuprint contains the sequencer upgrade that
       needs to be triggered to get the correct sequencer. *)
    let incoming_sequencer_upgrade =
      List.find_map
        (function
          | Evm_events.Sequencer_upgrade_event upgrade -> Some upgrade
          | _ -> None)
        (Option.value ~default:[] events)
    in
    match
      Option.either incoming_sequencer_upgrade head.pending_sequencer_upgrade
    with
    | Some {sequencer; timestamp = upgrade_timestamp; _}
      when Time.Protocol.(timestamp >= upgrade_timestamp) ->
        return sequencer
    | _ -> Durable_storage.read Sequencer_key head.evm_state
  in
  let*? chunks = Sequencer_blueprint.chunks_of_external_messages payload in
  let*? chunks = Sequencer_blueprint.check_signatures sequencer chunks in
  worker_wait_for_request
    (Apply_blueprint
       {
         events;
         timestamp;
         chunks;
         payload = return payload;
         delayed_transactions;
         expected_block_hash;
       })

let apply_chunks ~signer timestamp chunks delayed_transactions =
  let open Lwt_result_syntax in
  let*! head = head_info () in
  let* expected_sequencer =
    match head.pending_sequencer_upgrade with
    | Some {sequencer; timestamp = upgrade_timestamp; _}
      when Time.Protocol.(timestamp >= upgrade_timestamp) ->
        (* If we are this is the first block after the sequencer upgrade, the sequencer key in the state will still be the previous one. before applying the chunks, the sequencer key will change for the new one.
In order to still be able to sign the chunks, we need to use the next sequencer key instead of the one in the state. *)
        return sequencer
    | _ -> Durable_storage.read Sequencer_key head.evm_state
  in
  let*? signer = Signer.get_signer signer expected_sequencer in
  let blueprint_chunks = Sequencer_blueprint.sign ~signer ~chunks in
  let payload =
    let* blueprint_chunks in
    let+ smart_rollup_address = smart_rollup_address () in
    Sequencer_blueprint.create_inbox_payload
      ~smart_rollup_address:
        (Tezos_crypto.Hashed.Smart_rollup_address.to_string
           smart_rollup_address)
      ~chunks:blueprint_chunks
  in
  let* sequencer = Signer.public_key signer in
  if Signature.Public_key.(sequencer = expected_sequencer) then
    let* confirmed_txs =
      worker_wait_for_request
        (Apply_blueprint
           {
             events = None;
             timestamp;
             chunks;
             payload;
             delayed_transactions;
             expected_block_hash = None;
           })
    and* blueprint_chunks
    and* payload in
    return (blueprint_chunks, payload, confirmed_txs)
  else
    failwith
      "Cannot apply a blueprint produced by sequencer %a"
      Signature.Public_key.pp
      sequencer

let apply_finalized_levels ~l1_level ~start_l2_level ~end_l2_level =
  worker_wait_for_request
    (Finalized_levels {l1_level; start_l2_level; end_l2_level})

let next_blueprint_number () =
  let open Lwt_syntax in
  let+ head_info = head_info () in
  head_info.next_blueprint_number

let last_known_l1_level () = worker_wait_for_request Last_known_L1_level

let patch_kernel ?block_number kernel =
  let open Lwt_result_syntax in
  let* kernel, is_binary = Pvm.Kernel.read_kernel kernel in
  let* version = worker_wait_for_request Wasm_pvm_version in
  let* () =
    Pvm.Kernel.check_kernel ~binary:is_binary ~name:"boot.wasm" version kernel
  in
  let* () =
    worker_wait_for_request
      (Patch_state
         {
           commit = true;
           key = Durable_storage_path.kernel_boot_wasm;
           patch = Fun.const (Some kernel);
           block_number;
         })
  in
  return_unit

let provision_balance ?block_number ~storage_version address value =
  let new_info u =
    String.of_bytes
      (Tezosx.Tezos_runtime.encode_account_info
         {
           balance = Tezos_types.Tez.of_mutez_exn u;
           nonce = 0L;
           public_key = None;
         })
  in
  let patch_requests =
    let open Request in
    let (Ethereum_types.Qty u) = value in
    match address with
    | Tezosx.Ethereum_address address ->
        [
          Patch_state
            {
              commit = false;
              key =
                Durable_storage_path.Accounts.balance ~storage_version address;
              patch =
                (let open Ethereum_types in
                 function
                 | Some old_balance ->
                     let (Qty v) =
                       decode_number_le (Bytes.unsafe_of_string old_balance)
                     in
                     Some (String.of_bytes (encode_u256_le (Qty Z.(u + v))))
                 | None -> Some (String.of_bytes (encode_u256_le value)));
              block_number;
            };
        ]
    | Tezos_address address ->
        (* Mutez precision is 10^-6 while eth is 10^-18. *)
        let u = Z.(to_int64 @@ (u / pow (of_int 10) 12)) in
        [
          Patch_state
            {
              commit = false;
              key = Tezosx.Durable_storage_path.Accounts.Tezos.info address;
              patch =
                (function
                | Some old_info -> (
                    match
                      Tezosx.Tezos_runtime.decode_account_info
                        (Bytes.unsafe_of_string old_info)
                    with
                    | Ok old_info ->
                        let balance =
                          Tezos_types.Tez.(
                            of_mutez_exn
                            @@ Int64.add (to_mutez old_info.balance) u)
                        in
                        let info = {old_info with balance} in
                        Some
                          (String.of_bytes
                             (Tezosx.Tezos_runtime.encode_account_info info))
                    | Error _ -> Some (new_info u))
                | None -> Some (new_info u));
              block_number;
            };
        ]
  in
  List.iter_es worker_wait_for_request patch_requests

let patch_state ?block_number ~key ~value () =
  worker_wait_for_request
    (Patch_state
       {commit = true; key; patch = Fun.const (Some value); block_number})

let potential_observer_reorg evm_node_endpoint blueprint_with_events =
  worker_wait_for_request
    (Potential_observer_reorg {evm_node_endpoint; blueprint_with_events})

let next_block_info timestamp number =
  worker_wait_for_request (Next_block_info {timestamp; number})

let execute_single_transaction tx hash =
  worker_wait_for_request (Execute_single_transaction {tx; hash})

let shutdown () =
  let open Lwt_result_syntax in
  bind_worker @@ fun w ->
  let*! () = Evm_context_events.shutdown () in
  let*! () = Worker.shutdown w in
  return_unit

let check_history_mode = State.check_history_mode
