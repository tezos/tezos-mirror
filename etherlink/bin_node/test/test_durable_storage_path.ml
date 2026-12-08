(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>              *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Bin_evm_node
    Invocation:   cd etherlink/bin_node/test/ ;
                  dune exec ./test_durable_storage_path.exe
    Subject:      Storage-version gating of the trace paths
                  ([Durable_storage_path.Trace] and [Http_trace]) and of
                  the gas backlog path, of the sequencer state and pool
                  address paths, of the installer path of the ticketer,
                  of the Michelson big maps, and the current block
                  header and sequencer key locations. *)

open Evm_node_lib_dev

let check_path ~storage_version got expected =
  Check.(
    (got = expected)
      string
      ~error_msg:(sf "V%d: expected %%R, got %%L" storage_version))

let test_trace_input () =
  List.iter
    (fun (storage_version, expected) ->
      check_path
        ~storage_version
        (Durable_storage_path.Trace.input ~storage_version)
        expected)
    [
      (59, "/evm/trace/input");
      (60, "/base/trace/input");
      (69, "/base/trace/input");
      (70, "/base/trace/input");
      (72, "/base/trace/input");
    ]

let test_trace_root () =
  List.iter
    (fun (storage_version, transaction_hash, expected) ->
      check_path
        ~storage_version
        (Durable_storage_path.Trace.root_indexed_by_hash
           ~storage_version
           ~transaction_hash)
        expected)
    [
      (59, None, "/evm/trace");
      (60, None, "/base/trace");
      (69, Some "ab", "/base/trace/ab");
      (70, None, "/evm/world_state/trace");
      (70, Some "ab", "/evm/world_state/trace/ab");
      (71, None, "/evm/world_state/trace");
      (71, Some "ab", "/evm/world_state/trace/ab");
      (72, None, "/common_world_state/trace");
      (72, Some "ab", "/common_world_state/trace/ab");
    ]

let test_http_trace_for_tx () =
  List.iter
    (fun (storage_version, expected) ->
      check_path
        ~storage_version
        (Durable_storage_path.Http_trace.for_tx
           ~storage_version
           ~transaction_hash:"ab")
        expected)
    [
      (59, "/evm/world_state/__http_trace/traces/ab");
      (60, "/base/__http_trace/traces/ab");
      (69, "/base/__http_trace/traces/ab");
      (70, "/evm/world_state/__http_trace/traces/ab");
      (71, "/evm/world_state/__http_trace/traces/ab");
      (72, "/common_world_state/__http_trace/traces/ab");
    ]

let test_backlog () =
  List.iter
    (fun (storage_version, expected) ->
      check_path
        ~storage_version
        (Durable_storage_path.backlog ~storage_version)
        expected)
    [
      (59, "/evm/world_state/fees/backlog");
      (72, "/evm/world_state/fees/backlog");
      (73, "/common_world_state/fees/backlog");
    ]

let test_current_block_header_locations () =
  Check.(
    (Durable_storage_path.BlockHeader.locations
    = ["/common_world_state/current_block_header"; "/base/current_block_header"]
    )
      (list string)
      ~error_msg:"expected %R, got %L")

let check_versioned_paths path cases =
  List.iter
    (fun (storage_version, expected) ->
      check_path ~storage_version (path ~storage_version) expected)
    cases

let test_sequencer_key () =
  check_versioned_paths
    Durable_storage_path.sequencer_key
    [
      (50, "/evm/sequencer");
      (51, "/evm/world_state/sequencer");
      (74, "/evm/world_state/sequencer");
      (75, "/common_world_state/sequencer");
    ]

let test_sequencer_upgrade () =
  check_versioned_paths
    Durable_storage_path.sequencer_upgrade
    [
      (50, "/evm/sequencer_upgrade");
      (51, "/evm/world_state/sequencer_upgrade");
      (74, "/evm/world_state/sequencer_upgrade");
      (75, "/common_world_state/sequencer_upgrade");
    ]

let test_sequencer_change_counter () =
  check_versioned_paths
    Durable_storage_path.sequencer_change_counter
    [
      (74, "/evm/world_state/sequencer_change_counter");
      (75, "/common_world_state/sequencer_change_counter");
    ]

let test_sequencer_pool_address () =
  check_versioned_paths
    Durable_storage_path.sequencer_pool_address
    [
      (57, "/evm/sequencer_pool_address");
      (58, "/evm/world_state/sequencer_pool_address");
      (75, "/evm/world_state/sequencer_pool_address");
      (76, "/common_world_state/sequencer_pool_address");
    ]

let ticketer_paths =
  ["/evm/ticketer"; "/evm/world_state/ticketer"; "/common_world_state/ticketer"]

let test_installer_ticketer () =
  List.iter
    (fun (storage_version, expected) ->
      let output = Temp.file (sf "installer_v%d.yaml" storage_version) in
      let result =
        Lwt_main.run
          (Kernel_config.make
             ~storage_version
             ~eth_bootstrap_balance:Z.zero
             ~tez_bootstrap_balance:
               Evm_node_lib_dev_tezlink.Tezos_types.Tez.zero
             ~ticketer:("ticketer", "KT1DWVsu4Jtu2ficZ1qtNheGPunm5YVniegT")
             ~output
             ())
      in
      (match result with
      | Ok () -> ()
      | Error err -> Test.fail "V%d: %a" storage_version pp_print_trace err) ;
      let content = read_file output in
      List.iter
        (fun path ->
          let present = content =~ rex ("to: " ^ path ^ "\\n") in
          Check.(
            (present = String.equal path expected)
              bool
              ~error_msg:
                (sf
                   "V%d: presence of %s expected %%R, got %%L"
                   storage_version
                   path)))
        ticketer_paths)
    [
      (11, "/evm/ticketer");
      (12, "/evm/world_state/ticketer");
      (76, "/evm/world_state/ticketer");
      (77, "/common_world_state/ticketer");
    ]

let test_sequencer_key_locations () =
  Check.(
    (Durable_storage_path.sequencer_key_locations
    = [
        "/common_world_state/sequencer";
        "/evm/world_state/sequencer";
        "/evm/sequencer";
      ])
      (list string)
      ~error_msg:"expected %R, got %L")

let test_evm_version_path () =
  List.iter
    (fun (storage_version, expected) ->
      check_path
        ~storage_version
        (Durable_storage_path.evm_version ~storage_version)
        expected)
    [
      (57, "/evm/evm_version");
      (58, "/evm/world_state/evm_version");
      (72, "/evm/world_state/evm_version");
    ]

let test_big_map_paths () =
  let open Evm_node_lib_dev_tezlink.Tezlink_imports in
  let id = Imported_context.Big_map.Id.parse_z (Z.of_int 42) in
  let key_hash = Imported_protocol.Script_expr_hash.hash_string ["key"] in
  let (`Hex key_hex) =
    Hex.of_bytes (Imported_protocol.Script_expr_hash.to_bytes key_hash)
  in
  let check_big_map_paths path suffix =
    check_versioned_paths
      path
      [
        (79, "/tez/tez_accounts/big_map/42/" ^ suffix);
        (80, "/tez/big_maps/42/" ^ suffix);
      ]
  in
  check_big_map_paths
    (fun ~storage_version ->
      Durable_storage_path.tezos_big_map_key_type ~storage_version id)
    "key_type" ;
  check_big_map_paths
    (fun ~storage_version ->
      Durable_storage_path.tezos_big_map_value_type ~storage_version id)
    "value_type" ;
  check_big_map_paths
    (fun ~storage_version ->
      Durable_storage_path.tezos_big_map_total_bytes ~storage_version id)
    "total_bytes" ;
  check_big_map_paths
    (fun ~storage_version ->
      Durable_storage_path.tezos_big_map_value ~storage_version id key_hash)
    key_hex

let tests =
  [
    ( "durable_storage_path",
      [
        ("tracer input", `Quick, test_trace_input);
        ("trace root", `Quick, test_trace_root);
        ("http trace per transaction", `Quick, test_http_trace_for_tx);
        ("gas backlog", `Quick, test_backlog);
        ( "current block header locations",
          `Quick,
          test_current_block_header_locations );
        ("sequencer key", `Quick, test_sequencer_key);
        ("sequencer upgrade", `Quick, test_sequencer_upgrade);
        ("sequencer change counter", `Quick, test_sequencer_change_counter);
        ("sequencer key locations", `Quick, test_sequencer_key_locations);
        ("sequencer pool address", `Quick, test_sequencer_pool_address);
        ("installer path of the ticketer", `Quick, test_installer_ticketer);
        ("evm version", `Quick, test_evm_version_path);
        ("Michelson big maps", `Quick, test_big_map_paths);
      ] );
  ]

let () = Alcotest.run ~__FILE__ "durable_storage_path" tests

let () = Test.run ()
