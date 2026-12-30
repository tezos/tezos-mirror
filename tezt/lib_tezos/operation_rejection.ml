(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Parametric checker shared by every test that exercises an operation the
   protocol plugin is meant to reject. The plugin may reject such operations at
   several stages of the node pipeline; each stage is asserted here against a
   named expectation (see the [.mli]), the "allowed to progress" ones defaulting
   to "rejected".

   The stages, in the order they are checked:

   - injection: can the operation be injected at all ([injectable]).
   - simulation on top of head: the [run_operation] and [simulate_operation]
     RPCs ([passes_simulation]) and the [preapply/operations] RPC
     ([passes_preapply_operations]). After each such RPC the node is pinged to
     confirm handling the operation did not crash it.
   - propagation: after a mempool flush (triggered by baking an empty block),
     would [pre_filter] keep the operation [validated] so peers gossip it
     ([propagated]).
   - forging: the synchronous [octez-client bake for] path and, unless
     [daemon:false], the [octez-baker] daemon ([included_in_block]). Both must
     leave the operation out AND keep producing valid blocks -- an operation
     whose APPLICATION aborts (e.g. a proof replay raising an Irmin exception)
     would otherwise take the baker's own node down.

   The node is pinged after each simulation RPC, and a final liveness check
   confirms it still answers RPCs at the end of the sequence.

   With [filter_off:true] the expectations are those of a node WITHOUT the
   filter under test: the operation must go through every stage a plugin
   filter acts on. See the [.mli]. *)

(* Build an external operations pool holding exactly the pending operation
   [oph], in the [{branch; contents; signature}] shape both the client's
   [--operations-pool] and the baker daemon's [--operations-pool] expect. The
   operation is looked up in both [validated] and [branch_delayed] so the baker
   is forced to consider it whatever [pre_filter] decided. *)
let write_operations_pool ~oph client =
  let* pending =
    Client.RPC.call client @@ RPC.get_chain_mempool_pending_operations ()
  in
  let entries =
    (JSON.(pending |-> "validated" |> as_list)
    @ JSON.(pending |-> "branch_delayed" |> as_list))
    |> List.filter (fun o -> JSON.(o |-> "hash" |> as_string) = oph)
    |> List.map (fun o ->
           let field name = (name, JSON.(o |-> name |> unannotate)) in
           `O [field "branch"; field "contents"; field "signature"])
  in
  let pool_file = Temp.file "operations_pool.json" in
  write_file
    pool_file
    ~contents:
      (JSON.encode (JSON.annotate ~origin:"operations_pool" (`A entries))) ;
  Lwt.return (pool_file, List.length entries)

(* [with_timeout seconds promise ~on_timeout] is [promise], or [on_timeout ()]
   if [promise] is still pending after [seconds]. *)
let with_timeout seconds promise ~on_timeout =
  Lwt.pick
    [
      promise;
      (let* () = Lwt_unix.sleep seconds in
       on_timeout ());
    ]

(* Every class of the mempool, for failure messages. *)
let show_mempool (mempool : Mempool.t) =
  let show name hashes = sf "%s=[%s]" name (String.concat "," hashes) in
  String.concat
    " "
    [
      show "validated" mempool.validated;
      show "branch_delayed" mempool.branch_delayed;
      show "branch_refused" mempool.branch_refused;
      show "refused" mempool.refused;
      show "outdated" mempool.outdated;
      show "unprocessed" mempool.unprocessed;
    ]

(* Return the manager-operation hashes of block [block] (default head). *)
let manager_operation_hashes ?block client =
  let* block = Client.RPC.call client @@ RPC.get_chain_block ?block () in
  Lwt.return
    (JSON.(block |-> "operations" |=> 3 |> as_list)
    |> List.map (fun o -> JSON.(o |-> "hash" |> as_string)))

(* Assert the node is still alive and serving RPCs. Handling a poisoned
   operation (e.g. a proof replay raising an exception) must be caught by the
   node, never crash it: a real RPC round-trip after each such call proves the
   node survived and stays responsive. *)
let assert_responsive ~node ~what ~stage =
  Lwt.catch
    (fun () ->
      let* (_ : string) = Node.RPC.call node (RPC.get_chain_block_hash ()) in
      Lwt.return_unit)
    (fun exn ->
      Test.fail
        "The node stopped answering RPCs after %s while handling the %s \
         operation (%s). Handling this operation must never take the node down \
         nor make it unresponsive."
        stage
        what
        (Printexc.to_string exn))

(* A single [POST] on top of head is deemed to REJECT the operation when it
   answers with a non-200 status (a protocol/plugin error or an escaping
   exception) or when it answers 200 but the operation's application did not
   succeed (its [operation_result] status is not ["applied"]). *)
let response_rejects (response : JSON.t RPC_core.response) =
  response.code <> 200
  ||
  let body = JSON.encode response.body in
  (not (body =~ rex {re|"status":\s*"applied"|re}))
  || body =~ rex {re|"status":\s*"(failed|backtracked|skipped)"|re}

(* Run one apply-on-head [rpc] and assert [passes] against the outcome. [rpc_name]
   labels it; [error] optionally checks the rejection body. Without [error],
   an expected rejection is accepted whatever its reason (any non-200 answer,
   any failed application), which is said in the log. *)
let check_apply_rpc ~node ~what ~rpc_name ~passes ?error rpc =
  let* response = Node.RPC.call_json node rpc in
  let body = JSON.encode response.body in
  let rejected = response_rejects response in
  if passes then
    if rejected then
      Test.fail
        "Expected the %s operation to pass %s, but it was rejected (HTTP %d): \
         %s"
        what
        rpc_name
        response.code
        body
    else Log.info "OK (%s): the %s operation passes." rpc_name what
  else if not rejected then
    Test.fail
      "Expected the %s operation to be rejected by %s, but it passed (HTTP \
       %d): %s"
      what
      rpc_name
      response.code
      body
  else (
    (match error with
    | Some rex_ ->
        if not (body =~ rex_) then
          Test.fail
            "The %s operation was rejected by %s (HTTP %d) but the error did \
             not match the expected message. body: %s"
            what
            rpc_name
            response.code
            body
    | None ->
        Log.warn
          "No expected error given for %s: the reason why the %s operation is \
           rejected (HTTP %d) is NOT checked."
          rpc_name
          what
          response.code) ;
    Log.info
      "OK (%s): the %s operation is rejected (HTTP %d)."
      rpc_name
      what
      response.code) ;
  (* The RPC returned; make sure it did not take the node down with it. *)
  assert_responsive ~node ~what ~stage:rpc_name

(* Stage: apply the operation on top of head through the three RPCs a client
   uses to simulate an operation. [run_operation] and [simulate_operation] go
   through the plugin's simulation hook; [preapply/operations] applies with the
   protocol directly (no plugin hook), so an operation the plugin rejects at
   simulation may still be a clean -- or a genuinely aborting -- application
   here: hence a separate [passes_preapply_operations] expectation. *)
let check_simulation ~protocol ~node ~client ~what ?simulation_error
    ?preapply_error ~passes_simulation ~passes_preapply_operations op =
  let* run_input = Operation.make_run_operation_input op client in
  (* [run_operation] and [simulate_operation] share the same input and output;
     [simulate_operation] merely projects gas to a future block. *)
  let* () =
    check_apply_rpc
      ~node
      ~what
      ~rpc_name:"run_operation"
      ~passes:passes_simulation
      ?error:simulation_error
      (RPC.post_chain_block_helpers_scripts_run_operation (Data run_input))
  in
  let* () =
    check_apply_rpc
      ~node
      ~what
      ~rpc_name:"simulate_operation"
      ~passes:passes_simulation
      ?error:simulation_error
      (RPC.post_chain_block_helpers_scripts_simulate_operation
         ~data:(Data run_input)
         ())
  in
  let* signature = Operation.sign ~protocol op client in
  let preapply_input =
    Operation.make_preapply_operation_input ~protocol ~signature op
  in
  check_apply_rpc
    ~node
    ~what
    ~rpc_name:"preapply/operations"
    ~passes:passes_preapply_operations
    ?error:preapply_error
    (RPC.post_chain_block_helpers_preapply_operations
       ~data:(Data (`A [preapply_input]))
       ())

(* What a baker prints (client) or emits (daemon) when it could not load the
   external operations pool. It then forges without it, so an operation absent
   from the block would say nothing: both forging stages fail on these. The
   messages hold no character that is special in a regular expression. *)
let pool_load_failures =
  [
    ("invalid_json_file", "is not a valid JSON file");
    ("no_operations_found_in_file", "no operations found in file");
    ("cannot_fetch_operations", "cannot fetch operations");
  ]

(* The client prints the events of the baker as text wrapped at any space,
   each line behind a timestamp: a message may be spread over several lines.
   Remove the timestamps and put the output back on one line, so that a
   message can be searched for as it is declared. *)
let unwrap_client_output output =
  String.split_on_char '\n' output
  |> List.map (replace_string (rex {|^\w+ +\d+ +[\d:.]+: *|}) ~by:"")
  |> String.concat " "
  |> replace_string ~all:true (rex " +") ~by:" "

(* The baker reports each operation it leaves out of a block because its
   validation or the plugin's block-operation check failed (event
   [invalid_operation_filtered]). This is the only positive sign that the baker
   considered the operation and filtered it. *)
let filtered_by_baker_message oph = "filtered invalid operation " ^ oph

(* How to word an operation left out of a block: with the baker's own report
   when there is one, as merely "not included" otherwise -- its absence alone
   does not tell why. *)
let log_not_included ~stage ~what ~oph ~filtered =
  if filtered then
    Log.info
      "OK (%s): the baker reported the %s operation %s as filtered and left it \
       out."
      stage
      what
      oph
  else
    Log.warn
      "(%s) the %s operation %s is not included, but the baker did not report \
       filtering it: the reason why it is left out is NOT checked."
      stage
      what
      oph

(* How long the node is given to switch to a block [bake for] injected. *)
let bake_for_level_timeout = 30.

(* Stage: the synchronous [octez-client bake for] path. Forge one block from an
   external pool holding exactly [op], on the node's own context, and require
   the node to switch to it (a crashed node fails the level wait). *)
let check_client_bake ~node ~client ~keys ~what ~included_in_block ~oph
    pool_file =
  let* level_before = Node.get_level node in
  let process =
    Client.spawn_bake_for
      ~keys
      ~ignore_node_mempool:true
      ~mempool:pool_file
      ~context_path:(Node.data_dir node)
      client
  in
  let* status = Process.wait process
  and* stdout = Lwt_io.read (Process.stdout process)
  and* stderr = Lwt_io.read (Process.stderr process) in
  let output = stdout ^ "\n" ^ stderr in
  let messages = unwrap_client_output output in
  (match status with
  | WEXITED 0 -> ()
  | WEXITED _ | WSIGNALED _ | WSTOPPED _ ->
      Test.fail
        "'bake for' failed while forging from a pool holding the %s operation \
         %s. The baker must leave out an operation it cannot include, not fail \
         on it. Output: %s"
        what
        oph
        output) ;
  List.iter
    (fun (event, message) ->
      if messages =~ rex message then
        Test.fail
          "'bake for' could not load the operations pool %s (%s): it never saw \
           the %s operation %s, so this stage says nothing. Output: %s"
          pool_file
          event
          what
          oph
          output)
    pool_load_failures ;
  let* level_after =
    with_timeout
      bake_for_level_timeout
      (Lwt.catch
         (fun () -> Node.wait_for_level node (level_before + 1))
         (fun exn ->
           Test.fail
             "The node did not switch to the block 'bake for' just injected \
              (%s). The %s operation %s must not take the baker's own node \
              down."
             (Printexc.to_string exn)
             what
             oph))
      ~on_timeout:(fun () ->
        Test.fail
          "The node did not switch to the block 'bake for' just injected \
           within %.0fs (pool holding the %s operation %s)."
          bake_for_level_timeout
          what
          oph)
  in
  let* manager_ops = manager_operation_hashes client in
  let included = List.mem oph manager_ops in
  if included_in_block && not included then
    Test.fail
      "Expected the %s operation %s to be included by 'bake for' in the block \
       at level %d, but it was left out. Output of 'bake for': %s"
      what
      oph
      level_after
      output
  else if (not included_in_block) && included then
    Test.fail
      "The %s operation %s was included by 'bake for' in the block at level \
       %d; it was expected to be left out."
      what
      oph
      level_after ;
  if included_in_block then
    Log.info
      "OK (bake for): the %s operation %s was included in the block at level \
       %d."
      what
      oph
      level_after
  else (
    Log.info
      "OK (bake for): the block at level %d was produced cleanly without the \
       %s operation %s."
      level_after
      what
      oph ;
    log_not_included
      ~stage:"bake for"
      ~what
      ~oph
      ~filtered:(messages =~ rex (filtered_by_baker_message oph))) ;
  Lwt.return_unit

(* Bake one block holding no manager operation, leaving the node mempool
   untouched: the new head makes the prevalidator flush, so [pre_filter] runs on
   every pending operation. *)
let bake_empty_block ~node ~client ~keys =
  Client.bake_for_and_wait
    ~node
    ~keys
    ~ignore_node_mempool:true
    ~mempool:(Client.empty_mempool_file ())
    client

(* How long the prevalidator is given to flush after a new head. *)
let flush_timeout = 30.

(* Stage: propagation -- would peers gossip the operation? An empty block is
   baked so that the mempool is flushed on a new head and [pre_filter] runs
   through the full pipeline. Only an operation still classified [validated]
   afterwards would be propagated; anything reclassified
   ([branch_delayed]/[refused]/...) would not. Note this differs from
   injectability: the injection fast-path can admit an operation that
   [pre_filter] later declines to propagate. The operation is not consumed, so
   the forging stages can still be checked afterwards.

   The mempool is only read once the prevalidator has completed its [Flush]
   request: the head switch alone does not tell that the flush has run, and
   reading earlier would show the classification of the previous head, or the
   operation as [unprocessed]. The request completes after the operations the
   flush kept have been classified again. *)
let check_propagation ~node ~client ~keys ~what ~propagated ~oph =
  let flushed = Node.wait_for_request ~request:`Flush node in
  let* () = bake_empty_block ~node ~client ~keys in
  let* () =
    with_timeout flush_timeout flushed ~on_timeout:(fun () ->
        Test.fail
          "The prevalidator of %s did not report a completed flush within \
           %.0fs of the new head, so the propagation of the %s operation %s \
           cannot be checked. The node must emit its events at level [info] or \
           lower for the [prevalidator] section."
          (Node.name node)
          flush_timeout
          what
          oph)
  in
  let* mempool = Mempool.get_mempool client in
  let still_validated = List.mem oph mempool.validated in
  let classes () = show_mempool mempool in
  if propagated && not still_validated then
    Test.fail
      "Expected the %s operation %s to remain 'validated' (propagated) after \
       the mempool flush. %s"
      what
      oph
      (classes ())
  else if (not propagated) && still_validated then
    Test.fail
      "Expected the %s operation %s to no longer be 'validated' (not \
       propagated) after the mempool flush. %s"
      what
      oph
      (classes ())
  else
    Log.info
      "OK (propagation): the %s operation %s %s after the flush."
      what
      oph
      (if propagated then "stays 'validated' (would be gossiped)"
       else "is no longer 'validated' (not gossiped)") ;
  Lwt.return_unit

(* The level of the head, read from the node itself rather than from the
   events Tezt has processed so far. *)
let head_level client =
  let* header = Client.RPC.call client @@ RPC.get_chain_block_header () in
  Lwt.return JSON.(header |-> "level" |> as_int)

(* How long the baker daemon is given to forge two blocks. *)
let daemon_timeout = 90.

(* How far ahead of wall-clock the head may be when the daemon starts: the
   daemon has to wait that long before its first bake. *)
let max_head_advance = 30.

(* Stage: the [octez-baker] daemon path. Feed the daemon the same external pool
   and require the chain to keep advancing (the node survives) while the
   operation is kept out of / kept in every block it forges. *)
let check_baker_daemon ~node ~client ~keys ~what ~included_in_block ~oph
    pool_file =
  (* Bring the head up to wall-clock before the daemon runs. The chain was
     activated in the past and advanced with minimal timestamps, so its head
     lags wall-clock; a live daemon schedules bakes at real time and, from a
     lagging head, would compute a huge round and idle. Baking at the real
     (non-minimal) timestamp jumps the head to ~now -- but only lands at a small
     round when the activation was recent (see the [~timestamp] the daemon-
     enabled tests pass), which is why this must be paired with such an
     activation. We bake empty blocks so the pending operation is untouched.
     A head that cannot be brought close to wall-clock is a problem of the
     test setup: it fails here, with a message that says so, rather than as a
     daemon that does not bake. *)
  let empty_pool = Client.empty_mempool_file () in
  let head_lag_s () =
    let* header = Client.RPC.call client @@ RPC.get_chain_block_header () in
    let ts = JSON.(header |-> "timestamp" |> as_string) in
    match Client.Time.of_notation_opt ts with
    | None -> Test.fail "Could not parse head timestamp %s" ts
    | Some ts ->
        Lwt.return (Ptime.diff (Client.Time.now ()) ts |> Ptime.Span.to_float_s)
  in
  let rec catch_up n =
    let* lag = head_lag_s () in
    if lag > 2. then
      if n >= 20 then
        Test.fail
          "Baker daemon stage, test setup: the head still lags wall-clock by \
           %.1fs after %d blocks baked at the real timestamp. This is \
           unrelated to the %s operation: activate the chain only a little in \
           the past, or pass [~daemon:false]."
          lag
          n
          what
      else
        let* () =
          Client.bake_for_and_wait
            ~node
            ~minimal_timestamp:false
            ~keys
            ~ignore_node_mempool:true
            ~mempool:empty_pool
            client
        in
        catch_up (n + 1)
    else if lag < -.max_head_advance then
      Test.fail
        "Baker daemon stage, test setup: the head is %.1fs ahead of \
         wall-clock, so a live daemon would not bake in the test window. This \
         is unrelated to the %s operation: bake fewer blocks with minimal \
         timestamps before the check, or pass [~daemon:false]."
        (-.lag)
        what
    else (
      Log.info
        "OK (daemon setup): head is close to wall-clock (lag %.1fs) after %d \
         blocks."
        lag
        n ;
      Lwt.return_unit)
  in
  let* () = catch_up 0 in
  let* start_level = head_level client in
  let* () = Node.wait_for_ready node in
  let baker =
    Agnostic_baker.create
      ~delegates:keys
        (* The node may run in private mode and lag the just-rebuilt binaries;
           the daemon must not refuse to start over a node-version mismatch. *)
      ~node_version_check_bypass:true
      ~operations_pool:pool_file
      node
      client
  in
  (* Watch, from before the daemon starts, what it says of the pool and of the
     operation. *)
  let pool_failure = ref None in
  let filtered = ref false in
  Agnostic_baker.on_event baker (fun {name; value; _} ->
      if
        List.exists
          (fun (event, _message) -> name = event ^ ".v0")
          pool_load_failures
      then pool_failure := Some (name ^ ": " ^ JSON.encode value)
      else if
        name = "invalid_operation_filtered.v0"
        && JSON.(value |-> "op" |> as_string_opt) = Some oph
      then filtered := true) ;
  let check_pool_loaded () =
    Option.iter
      (fun failure ->
        Test.fail
          "The baker daemon could not load the operations pool %s (%s): it \
           never saw the %s operation %s, so this stage says nothing."
          pool_file
          failure
          what
          oph)
      !pool_failure
  in
  let* () = Agnostic_baker.run ~event_level:`Notice baker in
  let* () = Agnostic_baker.wait_for_ready baker in
  let target = start_level + 2 in
  let* (_ : int) =
    with_timeout
      daemon_timeout
      (Node.wait_for_level node target)
      ~on_timeout:(fun () ->
        check_pool_loaded () ;
        Test.fail
          "The baker daemon did not advance the chain to level %d within \
           %.0fs, fed with a pool holding the %s operation %s. Either the \
           operation took the baker's node down or locked the baker on a \
           proposal that cannot be applied, or the daemon could not schedule a \
           bake in that time (head too far from wall-clock, not enough voting \
           power in [keys]): see the logs of the baker."
          target
          daemon_timeout
          what
          oph)
  in
  let* () = Agnostic_baker.terminate baker in
  check_pool_loaded () ;
  (* Inspect every block the daemon forged, up to the head it left behind:
     it may have forged more than the two blocks waited for. *)
  let* last_level = head_level client in
  let rec scan level found =
    if level <= start_level then Lwt.return found
    else
      let* ops = manager_operation_hashes ~block:(string_of_int level) client in
      scan (level - 1) (found || List.mem oph ops)
  in
  let* included = scan last_level false in
  if included_in_block && not included then
    Test.fail
      "Expected the baker daemon to include the %s operation %s in a block \
       (levels %d..%d), but it never did."
      what
      oph
      (start_level + 1)
      last_level
  else if (not included_in_block) && included then
    Test.fail
      "The baker daemon included the %s operation %s in a block (levels \
       %d..%d); it was expected to be left out."
      what
      oph
      (start_level + 1)
      last_level ;
  if included_in_block then
    Log.info
      "OK (baker daemon): the chain advanced to level %d and the %s operation \
       %s was included."
      last_level
      what
      oph
  else (
    Log.info
      "OK (baker daemon): the chain advanced to level %d without the %s \
       operation %s in any block."
      last_level
      what
      oph ;
    log_not_included ~stage:"baker daemon" ~what ~oph ~filtered:!filtered) ;
  Lwt.return_unit

let check ?(filter_off = false) ?(injectable = true) ?(propagated = false)
    ?(passes_simulation = false) ?(passes_preapply_operations = false)
    ?(included_in_block = false) ?(daemon = true) ?injection_error
    ?simulation_error ?preapply_error ~protocol ~node ~client ~keys ~what op =
  (* Without the filter under test, the stages a plugin filter acts on let the
     operation through: their expectations are overridden to "allowed to
     progress". [injectable] and [passes_preapply_operations] are left as the
     caller wrote them: operation validation and the application by the
     protocol do not depend on a plugin filter, so an operation they refuse is
     refused with or without it. *)
  let propagated = filter_off || propagated in
  let passes_simulation = filter_off || passes_simulation in
  let included_in_block = filter_off || included_in_block in
  (* Only manager operations are supported: the simulation stage reads the
     [status] of a manager operation result and the forging stages look the
     operation up in the manager validation pass. Any other operation would
     pass or fail these stages for reasons unrelated to what they check. *)
  (match Operation.kind op with
  | Manager -> ()
  | Consensus _ | Anonymous | Voting ->
      Test.fail
        "Operation_rejection.check only supports manager operations, but the \
         %s operation is not one."
        what) ;
  if filter_off then
    Log.warn
      "filter_off: characterising the %s operation WITHOUT its filter; it is \
       expected to be propagated, to pass the simulation RPCs and to be \
       included in a block by 'bake for'. Remove [~filter_off:true] once the \
       filter is implemented."
      what ;
  (* (1) Injectability -- can the operation be injected at all? Local injection
     uses the fast-path that bypasses [pre_filter], so an operation the plugin
     would not gossip is still typically injectable; but an operation refused by
     operation validation itself is not. When it is not injectable there is
     nothing downstream to check, so we assert the failure and stop.

     [Operation.inject] is not used here: without [~error] it first waits for
     the prevalidator to complete the injection request, which never happens
     for a refused injection. The injection RPC is spawned instead and its
     failure is checked on the process itself, so that an accepted injection
     fails the test. *)
  if not injectable then (
    if Option.is_none injection_error then
      Log.warn
        "No [injection_error] given: the reason why the %s operation is \
         refused at injection is NOT checked."
        what ;
    let* runnable = Operation.spawn_inject op client in
    let process = runnable.Runnable.value in
    let* status = Process.wait process in
    (match status with
    | WEXITED 0 ->
        Test.fail
          "Expected the %s operation to be refused at injection, but it was \
           accepted."
          what
    | WEXITED _ | WSIGNALED _ | WSTOPPED _ -> ()) ;
    let* () = Process.check_error ?msg:injection_error process in
    Log.info "OK (injection): the %s operation is refused at injection." what ;
    Lwt.return_unit)
  else
    let* (`OpHash oph) = Operation.inject op client in
    let* mempool = Mempool.get_mempool client in
    if
      not (List.mem oph mempool.validated || List.mem oph mempool.branch_delayed)
    then
      Test.fail
        "Expected the %s operation %s to be pending right after injection (the \
         injection fast-path bypasses pre_filter). %s"
        what
        oph
        (show_mempool mempool) ;
    Log.info "OK (injection): the %s operation %s was injected." what oph ;
    (* (2) Simulation / preapply on top of head. *)
    let* () =
      check_simulation
        ~protocol
        ~node
        ~client
        ~what
        ?simulation_error
        ?preapply_error
        ~passes_simulation
        ~passes_preapply_operations
        op
    in
    (* Snapshot the pool before any bake consumes or the flush reclassifies it. *)
    let* pool_file, pool_len = write_operations_pool ~oph client in
    Check.((pool_len = 1) int)
      ~error_msg:
        (Printf.sprintf
           "Expected to find exactly the %s operation %s pending in the \
            mempool, got %%L matching operations."
           what
           oph) ;
    (* (3) Propagation, on a flush that does not consume the operation. *)
    let* () = check_propagation ~node ~client ~keys ~what ~propagated ~oph in
    (* (4) Forging via the synchronous client path. *)
    let* () =
      check_client_bake
        ~node
        ~client
        ~keys
        ~what
        ~included_in_block
        ~oph
        pool_file
    in
    (* (5) Forging via the baker daemon. Skipped when [daemon:false] -- a live
     daemon cannot schedule a bake on a chain whose head has been fast-forwarded
     far ahead of wall-clock (e.g. many cycles baked with minimal timestamps).
     The synchronous [bake for] path above already exercised the same
     [operation_selection] gate. Also skipped when the operation is expected
     in a block: [bake for] has just included it, so it cannot be included
     again. *)
    let* () =
      if included_in_block then (
        Log.info
          "SKIP (baker daemon): the %s operation %s was already included by \
           'bake for'."
          what
          oph ;
        Lwt.return_unit)
      else if daemon then
        check_baker_daemon
          ~node
          ~client
          ~keys
          ~what
          ~included_in_block
          ~oph
          pool_file
      else (
        Log.info
          "SKIP (baker daemon): not exercised for the %s operation (head sits \
           far from wall-clock, so a live daemon does not bake in the test \
           window)."
          what ;
        Lwt.return_unit)
    in
    (* Final liveness check: the node survived the whole sequence and still
     answers RPCs. *)
    assert_responsive ~node ~what ~stage:"the full rejection sequence"
