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

(* Testing
   -------
   Component:    Baker
   Invocation:   dune exec tezt/tests/main.exe -- --file baker_test.ml
   Subject:      Run the baker while performing a lot of transfers
*)

let team = Tag.layer1

let hooks = Tezos_regression.hooks

let log_step counter msg =
  let color = Log.Color.(bold ++ FG.blue) in
  let prefix = "step" ^ string_of_int counter in
  Log.info ~color ~prefix msg

let title_abaab ~abaab title =
  Format.asprintf "%s (abaab: %s)" title (if abaab then "on" else "off")

let abaab_threshold ~abaab ~protocol =
  let pair_to_ratio (num, den) =
    let str = "all_bakers_attest_activation_threshold" in
    [([str; "numerator"], `Int num); ([str; "denominator"], `Int den)]
  in
  if Protocol.number protocol < 024 then []
  else if abaab then pair_to_ratio (0, 1)
  else pair_to_ratio (2, 1)

let alpha_new_cache ~protocol ~consensus_rights_delay =
  if Protocol.number protocol >= 025 then
    [
      ( ["cache_swrr_selected_distribution_cycles"],
        `Int (consensus_rights_delay + 3) );
    ]
  else []

let bootstrap1, bootstrap2, bootstrap3, bootstrap4, bootstrap5 =
  Constant.(bootstrap1, bootstrap2, bootstrap3, bootstrap4, bootstrap5)

let public_key_hashes =
  List.map (fun (account : Account.key) -> account.public_key_hash)

(* [fetch_baking_rights client lvl] calls the baking_rights RPC and returns the
   result as an association list. The list associates each round number with the
   public key hash of the delegate holding baking rights for that round. *)
let fetch_baking_rights client level =
  let* baking_rights_json =
    Client.RPC.call client @@ RPC.get_chain_block_helper_baking_rights ~level ()
  in
  return
  @@ List.map
       JSON.(
         fun json ->
           let round = json |-> "round" |> as_int in
           let delegate_pkh = json |-> "delegate" |> as_string in
           (round, delegate_pkh))
       JSON.(as_list baking_rights_json)

let fetch_round ?block client =
  Client.RPC.call client @@ RPC.get_chain_block_helper_round ?block ()

let check_node_version_check_bypass_test =
  Protocol.register_test
    ~__FILE__
    ~title:"baker node version check bypass test"
    ~tags:[team; "node"; "baker"]
    ~supports:Protocol.(From_protocol 021)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client = Client.init_with_protocol `Client ~protocol () in
  let baker =
    Agnostic_baker.create ~node_version_check_bypass:true node client
  in
  let check_bypassed_event_promise =
    Agnostic_baker.wait_for baker "node_version_check_bypass.v0" (fun _ ->
        Some ())
  in
  let* () = Agnostic_baker.run baker in
  let* () = check_bypassed_event_promise in
  unit

let check_node_version_allowed_test =
  Protocol.register_test
    ~__FILE__
    ~title:"baker node version allowed test"
    ~tags:[team; "node"; "baker"]
    ~supports:Protocol.(From_protocol 022)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client = Client.init_with_protocol `Client ~protocol () in
  let* _baker =
    Agnostic_baker.init
      ~node_version_allowed:"octez-v7894.789:1a991a03"
      node
      client
  in
  unit

let check_node_version_no_commit_allowed_test =
  Protocol.register_test
    ~__FILE__
    ~title:"baker node version no commit allowed test"
    ~tags:[team; "node"; "baker"]
    ~supports:Protocol.(From_protocol 022)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client = Client.init_with_protocol `Client ~protocol () in
  let* _baker =
    Agnostic_baker.init ~node_version_allowed:"octez-v7894.789" node client
  in
  unit

let baker_reward_test =
  Protocol.register_regression_test
    ~__FILE__
    ~title:"Baker rewards"
    ~tags:[team; "baker"; "rewards"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
    (fun protocol ->
      let* parameter_file =
        Protocol.write_parameter_file
          ~base:(Either.Right (protocol, Some Constants_mainnet))
          []
      in
      let* node, client =
        Client.init_with_protocol
          `Client
          ~protocol
          ~timestamp:Now
          ~parameter_file
          ()
      in
      let level_2_promise = Node.wait_for_level node 2 in
      let* baker = Agnostic_baker.init node client in
      Log.info "Wait for new head." ;
      Agnostic_baker.log_events baker ;
      let* _ = level_2_promise in
      let* _ =
        Client.RPC.call ~hooks client @@ RPC.get_chain_block_metadata ()
      in
      unit)

let baker_test protocol ~keys =
  let* parameter_file =
    Protocol.write_parameter_file
      ~overwrite_bootstrap_accounts:(Some (List.map (fun k -> (k, None)) keys))
      ~base:(Right (protocol, None))
      []
  in
  let* node, client =
    Client.init_with_protocol
      ~keys:(Constant.activator :: keys)
      `Client
      ~protocol
      ~timestamp:Now
      ~parameter_file
      ()
  in
  let level_2_promise = Node.wait_for_level node 2 in
  let level_3_promise = Node.wait_for_level node 3 in
  let* baker = Agnostic_baker.init node client in
  Log.info "Wait for new head." ;
  Agnostic_baker.log_events baker ;
  let* _ = level_2_promise in
  Log.info "New head arrive level 2" ;
  let* _ = level_3_promise in
  Log.info "New head arrive level 3" ;
  Lwt.return client

let baker_simple_test =
  Protocol.register_test
    ~__FILE__
    ~title:"baker test"
    ~tags:[team; "node"; "baker"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* _ =
    baker_test protocol ~keys:(Account.Bootstrap.keys |> Array.to_list)
  in
  unit

let baker_stresstest =
  Protocol.register_test
    ~__FILE__
    ~title:"baker stresstest"
    ~tags:[team; "node"; "baker"; "stresstest"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client =
    Client.init_with_protocol `Client ~protocol () ~timestamp:Now
  in
  let* _ = Agnostic_baker.init node client in
  let* _ = Node.wait_for_level node 3 in
  (* Use a large tps, to have failing operations too *)
  let* () = Client.stresstest ~tps:25 ~transfers:100 client in
  Lwt.return_unit

(* Force the baker to apply operations after validating them *)
let baker_stresstest_apply =
  Protocol.register_test
    ~__FILE__
    ~title:"baker stresstest with forced application"
    ~tags:[team; "node"; "baker"; "stresstest"; "apply"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client =
    Client.init_with_protocol `Client ~protocol () ~timestamp:Now
  in
  let* _ = Agnostic_baker.init ~force_apply_from_round:0 node client in
  let* _ = Node.wait_for_level node 3 in
  (* Use a large tps, to have failing operations too *)
  let* () = Client.stresstest ~tps:25 ~transfers:100 client in
  unit

let bls_baker_test =
  Protocol.register_test
    ~__FILE__
    ~title:"BLS baker test"
    ~tags:[team; "node"; "baker"; "bls"]
    ~supports:Protocol.(From_protocol 22)
  @@ fun protocol ->
  let* client0 = Client.init_mockup ~protocol () in
  Log.info "Generate BLS keys for client" ;
  let* keys =
    Lwt_list.map_s
      (fun i ->
        Client.gen_and_show_keys
          ~alias:(sf "bootstrap_bls_%d" i)
          ~sig_alg:"bls"
          client0)
      (Base.range 1 5)
  in
  let* parameter_file =
    Protocol.write_parameter_file
      ~overwrite_bootstrap_accounts:(Some (List.map (fun k -> (k, None)) keys))
      ~base:(Right (protocol, None))
      []
  in
  let* _node, client =
    Client.init_with_node ~keys:(Constant.activator :: keys) `Client ()
  in
  let activate_process =
    Client.spawn_activate_protocol
      ~protocol
      ~timestamp:Now
      ~parameter_file
      client
  in
  Process.check activate_process

let baker_remote_test =
  Protocol.register_test
    ~__FILE__
    ~title:"Baker in RPC-only mode"
    ~tags:[team; "baker"; "remote"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let* node, client =
    Client.init_with_protocol `Client ~protocol () ~timestamp:Now
  in
  let* _ = Agnostic_baker.init ~remote_mode:true node client in
  let* _ = Node.wait_for_level node 3 in
  unit

let baker_check_consensus_branch ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:(title_abaab ~abaab "Baker check branch in consensus operations")
    ~tags:[team; "baker"; "grandparent"; "parent"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  Log.info "Init client and node with protocol %s" (Protocol.name protocol) ;
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, None))
      (abaab_threshold ~abaab ~protocol)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ()
      ~timestamp:Now
  in

  let target_level = 5 in
  Log.info "Start a baker and bake until level %d" target_level ;
  let* baker = Agnostic_baker.init node client in
  let* _ = Node.wait_for_level node target_level in
  let* () = Agnostic_baker.kill baker in

  Log.info "Retrieve mempool" ;
  let* mempool =
    Client.RPC.call client
    @@ RPC.get_chain_mempool_pending_operations ~outdated:false ()
  in

  Log.info "Check that consensus operations are branched on grandparent block" ;
  let ops = JSON.(mempool |-> "validated" |> as_list) in
  assert (not ([] = ops)) ;
  Tezos_base__TzPervasives.List.iter_s
    (fun op ->
      let branch = JSON.(op |-> "branch" |> as_string) in
      let content = JSON.(op |-> "contents" |> as_list |> List.hd) in
      let level = JSON.(content |-> "level" |> as_int) in

      let* target_branch =
        Client.RPC.call client
        @@ RPC.get_chain_block_header ~block:(string_of_int (level - 2)) ()
      in
      let target_branch = JSON.(target_branch |-> "hash" |> as_string) in

      Tezt.Check.(
        (target_branch = branch)
          string
          ~error_msg:"Consensus operation should be branch on block %L, got %R") ;
      unit)
    ops

(** Test that blocks are applied only if round >= [force_apply_from_round]. *)
let force_apply_from_round ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:(title_abaab ~abaab "Baker check force apply from round")
    ~tags:[team; "baker"; "force_apply_from_round"]
    ~supports:Protocol.(From_protocol 021)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  log_step 1 "initialize a node and a client with protocol" ;
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, None))
      (abaab_threshold ~abaab ~protocol)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ()
      ~timestamp:Now
  in

  log_step 2 "wait for level 1" ;
  let* _ = Node.wait_for_level node 1 in

  log_step 3 "find suitable delegate and rounds" ;
  let force_apply_from_round = 3 in
  let* baking_rights_at_level_3 = fetch_baking_rights client 2 in
  (* pick the delegate that has baking rights at level 3 round 1 *)
  let delegate = List.assoc 1 baking_rights_at_level_3 in
  (* find the smallest level (>= 4) where [delegate] first baking round is
     greater or equal than [force_apply_from_round]. *)
  let rec loop level =
    let* baking_rights = fetch_baking_rights client level in
    match
      List.find_opt (fun (_, delegate') -> delegate = delegate') baking_rights
    with
    | Some (round, _) when round >= force_apply_from_round ->
        return (level, round)
    | _ -> loop (succ level)
  in
  let* level, round = loop 4 in
  Log.info
    "delegate %s has baking rights for level 3 round 1 and level %d round %d"
    delegate
    level
    round ;

  log_step
    5
    "spawn a baker with delegate %s and force_apply_from_round %d"
    delegate
    force_apply_from_round ;
  let* baker =
    Agnostic_baker.init
      ~force_apply_from_round
      ~delegates:[delegate]
      node
      client
  in

  (* fail if a block is applied at a round < [force_apply_from_round] *)
  Agnostic_baker.on_event baker (fun Agnostic_baker.{name; value; _} ->
      if name = "forging_block.v0" then
        let round = JSON.(value |-> "round" |> as_int) in
        let level = JSON.(value |-> "level" |> as_int) in
        let force_apply = JSON.(value |-> "force_apply" |> as_bool) in
        if force_apply && round < force_apply_from_round then
          Test.fail
            "block at level %d round %d shouldn't have been applied"
            level
            round) ;

  (* a promise that resolves on event forging_block when
     (force_apply = true && round = [round] && level = [level]) *)
  let forced_application_promise =
    Agnostic_baker.wait_for baker "forging_block.v0" (fun json ->
        let round' = JSON.(json |-> "round" |> as_int) in
        let level' = JSON.(json |-> "level" |> as_int) in
        let force_apply = JSON.(json |-> "force_apply" |> as_bool) in
        if force_apply && level = level' && round = round' then Some ()
        else None)
  in

  let* _ = Node.wait_for_level node level in
  log_step
    6
    "level %d round %d has been baked, check that block has been forged with \
     force_apply = true"
    level
    round ;

  (* promise should be fulfilled *)
  if Lwt.state forced_application_promise <> Lwt.Return () then
    Tezt.Test.fail
      "level %d has been baked at round >= %d and block wasn't forged with \
       force_apply = true"
      level
      round ;
  unit

(* [check_aggregate ~expected_committee aggregate_json] fails if the set of
   committee members in [aggregate_json] differs from [expected_committee]. *)
let check_aggregate ~expected_committee aggregate_json =
  let expected_committee =
    public_key_hashes expected_committee |> List.sort String.compare
  in
  let contents = JSON.(aggregate_json |-> "contents" |> as_list |> List.hd) in
  let committee =
    JSON.(contents |-> "metadata" |-> "committee" |> as_list)
    |> List.map JSON.(fun json -> json |-> "delegate" |> as_string)
    |> List.sort String.compare
  in
  if not (List.equal String.equal committee expected_committee) then
    let pp = Format.(pp_print_list ~pp_sep:pp_print_cut pp_print_string) in
    Test.fail
      "@[<v 0>Wrong commitee@,@[<v 2>expected:@,%a@]@,@[<v 2>found:@,%a@]@]"
      pp
      expected_committee
      pp
      committee

let fetch_consensus_operations ?block client =
  let* json =
    Client.RPC.call client
    @@ RPC.get_chain_block_operations_validation_pass
         ?block
         ~validation_pass:0
         ()
  in
  return JSON.(as_list json)

type kind = Attestation | Preattestation

let pp_kind fmt = function
  | Attestation -> Format.fprintf fmt "attestation"
  | Preattestation -> Format.fprintf fmt "preattestation"

(* [check_non_aggregated_consensus_operations kind ~expected found] fails if the
   set of delegates in the consensus operations list [found] differs from the
   set [expected]. See [check_consensus_operations]. *)
let check_non_aggregated_consensus_operations kind ~expected found =
  match (expected, found) with
  | None, _ -> ()
  | Some expected, _ ->
      let sorted_expected =
        public_key_hashes expected |> List.sort String.compare
      in
      let sorted_found =
        found
        |> List.map
             JSON.(
               fun operation ->
                 operation |-> "contents" |> as_list |> List.hd |-> "metadata"
                 |-> "delegate" |> as_string)
        |> List.sort String.compare
      in
      if not (List.equal String.equal sorted_expected sorted_found) then
        let pp = Format.(pp_print_list ~pp_sep:pp_print_cut pp_print_string) in
        Test.fail
          "@[<v 0>Wrong %a set@,@[<v 2>expected:@,%a@]@,@[<v 2>found:@,%a@]@]"
          pp_kind
          kind
          pp
          sorted_expected
          pp
          sorted_found

let check_aggregated_consensus_operation kind ~expected found =
  match (expected, found) with
  | _, _ :: _ :: _ -> Test.fail "Multiple %as_aggregate found" pp_kind kind
  | None, _ -> ()
  | Some _, [] -> Test.fail "No %as_aggregate found" pp_kind kind
  | Some expected_committee, [aggregate_json] ->
      let expected_committee =
        public_key_hashes expected_committee |> List.sort String.compare
      in
      let contents =
        JSON.(aggregate_json |-> "contents" |> as_list |> List.hd)
      in
      let committee =
        JSON.(contents |-> "metadata" |-> "committee" |> as_list)
        |> List.map JSON.(fun json -> json |-> "delegate" |> as_string)
        |> List.sort String.compare
      in
      if not (List.equal String.equal committee expected_committee) then
        let pp = Format.(pp_print_list ~pp_sep:pp_print_cut pp_print_string) in
        Test.fail
          "@[<v 0>Wrong %a commitee@,\
           @[<v 2>expected:@,\
           %a@]@,\
           @[<v 2>found:@,\
           %a@]@]"
          pp_kind
          kind
          pp
          expected_committee
          pp
          committee

let check_dal ~expected ~attestations_aggregates ~attestations =
  match expected with
  | None -> ()
  | Some expected ->
      let open JSON in
      let aggregated_delegates_with_dal =
        match attestations_aggregates with
        | _ :: _ :: _ -> Test.fail "Multiple attestations_aggregate found"
        | [] -> []
        | [json] ->
            let contents = json |-> "contents" |> as_list |> List.hd in
            (* Filter delegates with DAL *)
            List.fold_left2
              (fun acc committee_json metadata_json ->
                match committee_json |-> "dal_attestation" |> as_string_opt with
                | Some dal_attestation_as_string ->
                    let delegate = metadata_json |-> "delegate" |> as_string in
                    (delegate, dal_attestation_as_string) :: acc
                | None -> acc)
              []
              (contents |-> "committee" |> as_list)
              (contents |-> "metadata" |-> "committee" |> as_list)
      in
      let unaggregated_delegates_with_dal =
        (* Filter attestations with dal *)
        List.filter_map
          (fun json ->
            let contents = json |-> "contents" |> as_list |> List.hd in
            match contents |-> "dal_attestation" |> as_string_opt with
            | Some dal_attestation_as_string ->
                let delegate =
                  contents |-> "metadata" |-> "delegate" |> as_string
                in
                Some (delegate, dal_attestation_as_string)
            | None -> None)
          attestations
      in
      let delegates_with_dal =
        aggregated_delegates_with_dal @ unaggregated_delegates_with_dal
      in
      let cmp (d, _) (d', _) = String.compare d d' in
      let sorted_found = List.sort cmp delegates_with_dal in
      let sorted_expected =
        List.map
          (fun (account, dal) -> (account.Account.public_key_hash, dal))
          expected
        |> List.sort cmp
      in
      let eq (d, dal) (d', dal') = String.equal d d' && String.equal dal dal' in
      if not (List.equal eq sorted_found sorted_expected) then
        let pp_tuple fmt (delegate, dal_attestation) =
          Format.fprintf fmt "(%s, %s)" delegate dal_attestation
        in
        let pp = Format.(pp_print_list ~pp_sep:pp_print_cut pp_tuple) in
        Test.fail
          "@[<v 0>Wrong dal attestation set@,\
           @[<v 2>expected:@,\
           %a@]@,\
           @[<v 2>found:@,\
           %a@]@]"
          pp
          sorted_expected
          pp
          sorted_found

(** Fetch consensus operations and check that they match the expected contents.
    Defaults to "head" if no [block] is provided. *)
let check_consensus_operations ?expected_attestations_committee
    ?expected_preattestations_committee ?expected_preattestations
    ?expected_attestations ?expected_dal_attestations ?block client =
  let* consensus_operations = fetch_consensus_operations ?block client in
  (* Partition the consensus operations list by kind *)
  let ( attestations_aggregates,
        preattestations_aggregates,
        attestations,
        preattestations ) =
    List.fold_left
      (fun ( attestations_aggregates,
             preattestations_aggregates,
             attestations,
             preattestations )
           operation
         ->
        let kind =
          JSON.(
            operation |-> "contents" |> as_list |> List.hd |-> "kind"
            |> as_string)
        in
        match kind with
        | "attestations_aggregate" ->
            ( operation :: attestations_aggregates,
              preattestations_aggregates,
              attestations,
              preattestations )
        | "preattestations_aggregate" ->
            ( attestations_aggregates,
              operation :: preattestations_aggregates,
              attestations,
              preattestations )
        | "attestation" | "attestation_with_dal" ->
            ( attestations_aggregates,
              preattestations_aggregates,
              operation :: attestations,
              preattestations )
        | "preattestation" ->
            ( attestations_aggregates,
              preattestations_aggregates,
              attestations,
              operation :: preattestations )
        | _ -> Test.fail "check_consensus_operations: unexpected operation")
      ([], [], [], [])
      consensus_operations
  in
  (* Checking attestations_aggregate *)
  let () =
    check_aggregated_consensus_operation
      Attestation
      ~expected:expected_attestations_committee
      attestations_aggregates
  in
  (* Checking preattestations_aggregate *)
  let () =
    check_aggregated_consensus_operation
      Preattestation
      ~expected:expected_preattestations_committee
      preattestations_aggregates
  in
  (* Checking attestations *)
  let () =
    check_non_aggregated_consensus_operations
      Attestation
      ~expected:expected_attestations
      attestations
  in
  (* Checking preattestations *)
  let () =
    check_non_aggregated_consensus_operations
      Preattestation
      ~expected:expected_preattestations
      preattestations
  in
  let () =
    check_dal
      ~expected:expected_dal_attestations
      ~attestations_aggregates
      ~attestations
  in
  unit

let simple_attestation_aggregation ~abaab ~remote_mode protocol =
  log_step 1 "Initialize a node and a client with protocol" ;
  let consensus_rights_delay = 1 in
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, None))
      ([
         (* Diminish some constants to activate consensus keys faster *)
         (["blocks_per_cycle"], `Int 4);
         (["nonce_revelation_threshold"], `Int 1);
       ]
       @ abaab_threshold ~abaab ~protocol
      |> Protocol.parameters_with_custom_consensus_rights_delay
           ~protocol
           ~consensus_rights_delay)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ()
      ~timestamp:Now
  in
  log_step 2 "Wait for level 1" ;
  let* _ = Node.wait_for_level node 1 in
  log_step 3 "Generate fresh BLS consensus keys for bootstrap1 to bootstrap3" ;
  let* b1 = Client.update_fresh_consensus_key ~algo:"bls" bootstrap1 client in
  let* b2 = Client.update_fresh_consensus_key ~algo:"bls" bootstrap2 client in
  let* b3 = Client.update_fresh_consensus_key ~algo:"bls" bootstrap3 client in
  let delegates =
    Account.Bootstrap.keys |> Array.to_list
    |> List.append [b1; b2; b3]
    |> List.map (fun (account : Account.key) -> account.Account.alias)
  in
  (* Expected committee that should be found in attestations aggregate *)
  let expected_attestations_committee = [bootstrap1; bootstrap2; bootstrap3] in
  (* Expected attestations that should be found non-aggregated *)
  let expected_attestations = [bootstrap4; bootstrap5] in
  (* Testing the "bake for" command *)
  log_step 4 "Bake for until level 10" ;
  (* Baking until level 10 ensures that the BLS consensus keys are activated *)
  let* () = Client.bake_for_and_wait ~count:9 ~keys:delegates client in
  log_step 5 "Check consensus operations" ;
  let* () =
    check_consensus_operations
      ~expected_attestations_committee
      ~expected_attestations
      client
  in
  (* Testing the "bake for" command with minimal timestamp *)
  log_step 6 "Bake for with minimal timestamp until level 12" ;
  let* () =
    Client.bake_for_and_wait
      ~minimal_timestamp:true
      ~count:2
      ~keys:delegates
      client
  in
  log_step 7 "Check consensus operations" ;
  let* () =
    check_consensus_operations
      ~expected_attestations_committee
      ~expected_attestations
      client
  in
  (* Testing the baker automaton *)
  log_step 8 "Start a baker and wait until level 14" ;
  let* _baker = Agnostic_baker.init ~remote_mode ~delegates node client in
  let* _ = Node.wait_for_level node 14 in
  log_step 9 "Check consensus operations" ;
  let* () =
    check_consensus_operations
      ~expected_attestations_committee
      ~expected_attestations
      client
  in
  unit

(* Test that the baker aggregates eligible attestations.*)
let simple_attestations_aggregation_local_context ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:(title_abaab ~abaab "Simple attestations aggregation local context")
    ~tags:[team; "baker"; "attestation"; "aggregation"; "local"]
    ~supports:Protocol.(From_protocol 023)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  simple_attestation_aggregation ~abaab ~remote_mode:false protocol

(* Test that the baker aggregates eligible attestations.*)
let simple_attestations_aggregation_remote_node ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:(title_abaab ~abaab "Simple attestations aggregation remote node")
    ~tags:[team; "baker"; "attestation"; "aggregation"; "remote"]
    ~supports:Protocol.(From_protocol 023)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  simple_attestation_aggregation ~abaab ~remote_mode:true protocol

let prequorum_check_levels ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:(title_abaab ~abaab "prequorum monitoring check operations level")
    ~tags:[team; "prequorum"; "monitoring"; "check"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let parameter_file =
    Protocol.parameter_file ~constants:Constants_mainnet protocol
  in
  (* Using custom constants to make the test run faster *)
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Left parameter_file)
      ([(["minimal_block_delay"], `String "4")]
      @ abaab_threshold ~abaab ~protocol)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  let* _ = Node.wait_for_level node 1 in
  let delegate = Constant.bootstrap1 in
  let* baker =
    Agnostic_baker.init
      ~event_level:`Debug
      ~delegates:[Constant.activator.public_key_hash]
      node
      client
  in
  Agnostic_baker.log_events ~max_length:1000 baker ;
  let* current_level =
    Client.bake_for_and_wait_level
      ~node
      ~keys:(public_key_hashes Constant.all_secret_keys)
      ~count:3
      client
  in
  let previous_level = current_level - 1 in
  let next_level = current_level + 1 in
  let* block_payload_hash =
    let* json = Client.RPC.call client @@ RPC.get_chain_block_header () in
    return @@ JSON.(json |-> "payload_hash" |> as_string)
  in
  let preattest_for ~delegate level =
    let* slot =
      Operation.Consensus.get_attestation_slot ~level ~protocol ~delegate client
    in
    let* _ =
      Operation.Consensus.preattest_for
        ~slot
        ~level
        ~block_payload_hash
        ~round:0
        ~protocol
        delegate
        client
    in
    unit
  in
  let wait_for_preattestations_received () =
    Agnostic_baker.wait_for
      baker
      "preattestations_received.v0"
      JSON.(
        fun json ->
          let count = json |-> "count" |> as_int in
          let delta = json |-> "delta_power" |> as_int in
          let voting_power = json |-> "voting_power" |> as_int in
          let preattestations = json |-> "preattestations" |> as_int in
          Some (count, delta, voting_power, preattestations))
  in
  let wait_for_non_relevant_operation_received () =
    Agnostic_baker.wait_for baker "non_relevant_operation_received.v0" (fun _ ->
        Some ())
  in
  Log.info "Injecting a preattestation for level %d round 0" current_level ;
  (* Listen for the next preattestations_received event and inject a
     preattestation for the current level. The preattestation is expected to be
     accounted in the prequorum monitoring. *)
  let waiter = wait_for_preattestations_received () in
  let* () = preattest_for ~delegate current_level in
  let* count, delta, voting_power, preattestations = waiter in
  if count <> 1 || delta = 0 || voting_power = 0 || preattestations <> 1 then
    Test.fail "Prequorum is expected to progress" ;
  Log.info "Injecting a preattestation for level %d round 0" previous_level ;
  (* Same process but we inject a preattestation for the previous level. This
     time, the preattestation is not expected to be accounted in the prequorum
     monitoring. *)
  let waiter = wait_for_non_relevant_operation_received () in
  let* () = preattest_for ~delegate previous_level in
  let* () = waiter in
  Log.info "Injecting a preattestation for level %d round 0" next_level ;
  (* Same for next level. Again, the preattestation is not expected to be
     accounted in the prequorum monitoring. *)
  let waiter = wait_for_non_relevant_operation_received () in
  let* () = preattest_for ~delegate next_level in
  let* () = waiter in
  let delegate2 = Constant.bootstrap2 in
  Log.info "Injecting a preattestation for level %d round 0" current_level ;
  (* Listen for the next preattestations_received event and inject a
     preattestation for delegate2 for the current level. The preattestation is
     expected to be accounted in the prequorum monitoring. *)
  let waiter = wait_for_preattestations_received () in
  let* () = preattest_for ~delegate:delegate2 current_level in
  let* count', delta', voting_power', preattestations' = waiter in
  if
    count' <> 1 || delta' = 0
    || voting_power' <= voting_power
    || preattestations' <> 2
  then Test.fail "Prequorum is expected to progress" ;
  unit

let z_of_bool_vector dal_attestation =
  let aux (acc, n) b =
    let bit = if b then 1 else 0 in
    (acc lor (bit lsl n), n + 1)
  in
  Array.fold_left aux (0, 0) dal_attestation |> fst |> Z.of_int

let attestations_aggregation_on_reproposal ~abaab ~remote_mode protocol =
  let consensus_rights_delay = 1 in
  let consensus_committee_size = 256 in
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, None))
      ([
         (* Using custom consensus constants to be able to trigger reproposals *)
         (["consensus_committee_size"], `Int consensus_committee_size);
         (["consensus_threshold_size"], `Int 70);
         (* Diminish some constants to activate consensus keys faster,
           and make round durations as small as possible *)
         (["minimal_block_delay"], `String "4");
         (["delay_increment_per_round"], `String "0");
         (["blocks_per_cycle"], `Int 4);
         (["nonce_revelation_threshold"], `Int 1);
       ]
       @ abaab_threshold ~abaab ~protocol
      |> Protocol.parameters_with_custom_consensus_rights_delay
           ~protocol
           ~consensus_rights_delay)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~additional_revealed_bootstrap_account_count:1
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  let* _ = Node.wait_for_level node 1 in
  (* Setup bootstrap6 as an additional delegate *)
  let* bootstrap6 = Client.show_address ~alias:"bootstrap6" client in
  Log.info
    "Generate BLS keys and assign them as consensus keys for bootstrap 1 to 3" ;
  let* consensus_key1 =
    Client.update_fresh_consensus_key ~algo:"bls" bootstrap1 client
  in
  let* consensus_key2 =
    Client.update_fresh_consensus_key ~algo:"bls" bootstrap2 client
  in
  let* consensus_key3 =
    Client.update_fresh_consensus_key ~algo:"bls" bootstrap3 client
  in
  let keys =
    public_key_hashes
      [
        consensus_key1;
        consensus_key2;
        consensus_key3;
        bootstrap1;
        bootstrap2;
        bootstrap3;
        bootstrap4;
      ]
  in
  let* () = Client.bake_for_and_wait ~keys client in
  let* companion_key1 =
    Client.update_fresh_companion_key ~algo:"bls" bootstrap1 client
  in
  let* companion_key2 =
    Client.update_fresh_companion_key ~algo:"bls" bootstrap2 client
  in
  let* companion_key3 =
    Client.update_fresh_companion_key ~algo:"bls" bootstrap3 client
  in
  Log.info "Bake until BLS consensus keys are activated" ;
  let* _ = Client.bake_for_and_wait ~keys ~count:8 client in
  (* Bootstrap5 does not have enough voting power to progress independently. We
     manually inject consensus operations to control the progression of
     consensus. *)
  Log.info "Launch a baker with bootstrap5" ;
  let* _baker =
    Agnostic_baker.init
      ~remote_mode
      ~delegates:[Constant.bootstrap5.public_key_hash]
      node
      client
  in
  let* _ = Client.bake_for_and_wait ~keys client in
  let base_level = 11 in
  (* BLS consensus keys are now activated. We feed the node with just enough
     consensus operations for the baker to bake a block at [base_level + 1]. *)
  let* round = fetch_round client in
  let* branch =
    Operation.Consensus.get_branch ~attested_level:base_level client
  in
  let* block_payload_hash =
    Operation.Consensus.get_block_payload_hash
      ~block:(string_of_int base_level)
      client
  in
  Log.info
    "Injecting consensus for bootstrap1 at level %d round %d@."
    base_level
    round ;
  let* dal_parameters = Dal_common.Parameters.from_client client in
  let* dal_attestation =
    Dal_common.Attestations.encode_for_one_lag
      protocol
      (Node.as_rpc_endpoint node)
      dal_parameters
    @@ Array.init 16 (fun _ -> true)
  in
  let* () =
    Operation.Consensus.(
      let* slot =
        get_attestation_slot
          ~level:base_level
          ~protocol
          ~consensus_key:consensus_key1
          client
      in
      let* _ =
        preattest_for
          ~protocol
          ~branch
          ~slot
          ~level:base_level
          ~round
          ~block_payload_hash
          consensus_key1
          client
      in
      let* _ =
        attest_for
          ~protocol
          ~branch
          ~slot
          ~level:base_level
          ~round
          ~block_payload_hash
          ~dal_attestation
          ~companion_key:companion_key1
          consensus_key1
          client
      in
      unit)
  in
  let* _ = Node.wait_for_level node (base_level + 1) in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1]
      ~expected_attestations:[bootstrap5]
      client
  in
  (* The baker running bootstrap5 doesn't have enough voting power to progress
     alone. Since we won't attest any block at [base_level + 1], it will keep
     baking blocks for [base_level + 1] as round increases. *)
  Log.info "Attesting level %d round %d with bootstrap2 & 4" base_level round ;
  (* Inject additional attestations for [base_level]. These attestations are
     expected to be included in the coming [base_level + 1] proposal. In
     particular, bootstrap2 attestation is expected to be incorporated into the
     aggregation. Since the baker didn't witnessed a prequorum, it is expected
     to bake a fresh proposal. *)
  let* () =
    Lwt_list.iter_s
      Operation.Consensus.(
        fun ((consensus_key, companion_key) : Account.key * Account.key option)
          ->
          let* slot =
            get_attestation_slot
              ~level:base_level
              ~protocol
              ~consensus_key
              client
          in
          let* _ =
            attest_for
              ~protocol
              ~branch
              ~slot
              ~level:base_level
              ~round
              ~block_payload_hash
              ~dal_attestation
              ?companion_key
              consensus_key
              client
          in
          unit)
      [(consensus_key2, Some companion_key2); (bootstrap4, None)]
  in
  let* _ = Node.wait_for_branch_switch ~level:(base_level + 1) node in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1; bootstrap2]
      ~expected_attestations:[bootstrap4; bootstrap5]
      client
  in
  Log.info
    "Preattesting the latest block at level %d with bootstrap1 & 2"
    (base_level + 1) ;
  (* We preattest the latest block at level [base_level + 1] with enough voting
     power to trigger a prequorum. Consequently, the baker is expected to lock
     on the preattested payload and only bake reproposals. *)
  let* () =
    let* round = fetch_round client in
    let* branch =
      Operation.Consensus.get_branch ~attested_level:(base_level + 1) client
    in
    let* block_payload_hash =
      Operation.Consensus.get_block_payload_hash client
    in
    Log.info
      "Preattesting level %d round %d with branch %s"
      (base_level + 1)
      round
      branch ;
    Lwt_list.iter_s
      Operation.Consensus.(
        fun (consensus_key : Account.key) ->
          let* slot =
            get_attestation_slot
              ~level:(base_level + 1)
              ~protocol
              ~consensus_key
              client
          in
          let* _ =
            preattest_for
              ~protocol
              ~branch
              ~slot
              ~level:(base_level + 1)
              ~round
              ~block_payload_hash
              consensus_key
              client
          in
          unit)
      [consensus_key1; consensus_key2; bootstrap4]
  in
  (* Inject additional attestations for [base_level]. These attestations are
     expected to be included in the coming [base_level + 1] reproposals. In
     particular, bootstrap3 attestation is expected to be incorporated into the
     aggregation. *)
  Log.info "Attesting level %d round %d with bootstrap3 & 6" base_level round ;
  let* () =
    Lwt_list.iter_s
      Operation.Consensus.(
        fun ((consensus_key, companion_key) : Account.key * Account.key option)
          ->
          let* slot =
            get_attestation_slot
              ~level:base_level
              ~protocol
              ~consensus_key
              client
          in
          let* _ =
            attest_for
              ~protocol
              ~branch
              ~slot
              ~level:base_level
              ~round
              ~block_payload_hash
              ~dal_attestation
              ?companion_key
              consensus_key
              client
          in
          unit)
      [(consensus_key3, Some companion_key3); (bootstrap6, None)]
  in
  let* _ = Node.wait_for_branch_switch ~level:(base_level + 1) node in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1; bootstrap2; bootstrap3]
      ~expected_preattestations_committee:[bootstrap1; bootstrap2]
      ~expected_attestations:[bootstrap4; bootstrap5; bootstrap6]
      ~expected_preattestations:[bootstrap4; bootstrap5]
      ~expected_dal_attestations:
        [
          (bootstrap1, dal_attestation);
          (bootstrap2, dal_attestation);
          (bootstrap3, dal_attestation);
          (bootstrap4, dal_attestation);
          (bootstrap6, dal_attestation);
        ]
      client
  in
  unit

(* Test that the baker correctly aggregates eligible attestations on reproposals.*)
let attestations_aggregation_on_reproposal_local_context ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:
      (title_abaab
         ~abaab
         "Attestations aggregation on reproposal local context")
    ~tags:[team; "baker"; "attestation"; "aggregation"; "reproposal"; "local"]
    ~supports:Protocol.(From_protocol 023)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  attestations_aggregation_on_reproposal ~abaab ~remote_mode:false protocol

let attestations_aggregation_on_reproposal_remote_node ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:
      (title_abaab ~abaab "Attestations aggregation on reproposal remote node")
    ~tags:[team; "baker"; "attestation"; "aggregation"; "reproposal"; "remote"]
    ~supports:Protocol.(From_protocol 023)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  attestations_aggregation_on_reproposal ~abaab ~remote_mode:true protocol

let aggregated_operations_retrival_from_block_content ~abaab =
  Protocol.register_test
    ~__FILE__
    ~title:
      (title_abaab
         ~abaab
         "Aggregated operations are retrieved from the block content")
    ~tags:[team; "baker"; "aggregation"; "reproposal"; "retrival"]
    ~supports:Protocol.(From_protocol 023)
  @@ fun protocol ->
  log_step 1 "Initialize a node and a client with protocol" ;
  let consensus_rights_delay = 1 in
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, None))
      ([
         (* Diminish some constants to activate consensus keys faster *)
         (["blocks_per_cycle"], `Int 4);
         (["nonce_revelation_threshold"], `Int 1);
       ]
       @ abaab_threshold ~abaab ~protocol
      |> Protocol.parameters_with_custom_consensus_rights_delay
           ~protocol
           ~consensus_rights_delay)
  in
  let* node, client =
    Client.init_with_protocol `Client ~protocol ~parameter_file ()
  in
  log_step 2 "Wait for level 1" ;
  let* _ = Node.wait_for_level node 1 in
  log_step 3 "Generate fresh BLS consensus keys for bootstrap1 to bootstrap3" ;
  let* b1 = Client.update_fresh_consensus_key ~algo:"bls" bootstrap1 client in
  let* b2 = Client.update_fresh_consensus_key ~algo:"bls" bootstrap2 client in
  let* b3 = Client.update_fresh_consensus_key ~algo:"bls" bootstrap3 client in
  let delegates =
    Account.Bootstrap.keys |> Array.to_list
    |> List.append [b1; b2; b3]
    |> List.map (fun (account : Account.key) -> account.Account.alias)
  in
  (* Expected committee that should be found in aggregations *)
  let expected_aggregated_committee = [bootstrap1; bootstrap2; bootstrap3] in
  (* Expected delegates that should be found non-aggregated *)
  let expected_non_aggregated = [bootstrap4; bootstrap5] in
  log_step 4 "Bake for until level 10" ;
  (* Baking until level 10 ensures that the BLS consensus keys are activated *)
  let* () = Client.bake_for_and_wait ~count:9 ~keys:delegates client in
  log_step 5 "Check consensus operations" ;
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:expected_aggregated_committee
      ~expected_attestations:expected_non_aggregated
      client
  in
  (* The bake for command bakes a block with handmade (aggregated) attestations
     that are not injected in the node. To repropose with these operations, the
     baker must retrieve them from the block content. *)
  let* () =
    Client.repropose_for_and_wait ~key:delegates ~minimal_timestamp:true client
  in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:expected_aggregated_committee
      ~expected_attestations:expected_non_aggregated
      client
  in
  let* () =
    Client.repropose_for_and_wait
      ~key:delegates
      ~force_reproposal:true
      ~minimal_timestamp:true
      client
  in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:expected_aggregated_committee
      ~expected_attestations:expected_non_aggregated
      ~expected_preattestations_committee:expected_aggregated_committee
      ~expected_preattestations:expected_non_aggregated
      client
  in
  (* Same as the bake_for command, the repropose_for ~force_reproposal:true
      bakes a block with handmade (aggregated) preattestations. To include them
     in a new reproposal, the baker must retrieve them from the block content. *)
  let* () =
    Client.repropose_for_and_wait ~key:delegates ~minimal_timestamp:true client
  in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:expected_aggregated_committee
      ~expected_attestations:expected_non_aggregated
      ~expected_preattestations_committee:expected_aggregated_committee
      ~expected_preattestations:expected_non_aggregated
      client
  in
  unit

let with_timeout ~timeout ~on_timeout f =
  Lwt.catch
    (fun () -> Lwt_unix.with_timeout timeout f)
    (function Lwt_unix.Timeout -> on_timeout () | e -> Lwt.reraise e)

let unable_to_reach_node_mempool =
  Protocol.register_test
    ~__FILE__
    ~title:"Baker shuts down when unable to reach the node mempool"
    ~tags:[team; "operation_worker"; "shutdown"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
    ~supports:Protocol.(From_protocol 023)
  @@ fun protocol ->
  log_step 1 "Initialize a node with the mempool disabled" ;
  let* node, client =
    Client.init_with_protocol
      ~nodes_args:[Connections 0; Synchronisation_threshold 0; Disable_mempool]
      `Client
      ~timestamp:Now
      ~protocol
      ()
  in
  log_step 2 "Run a baker" ;
  let* baker = Agnostic_baker.init node client in
  log_step 3 "Wait for baker termination" ;
  (* Saves some CI time by failing after 2 minutes if the baker fails to
     shutdown as expected.*)
  with_timeout
    ~timeout:120.
    ~on_timeout:(fun () ->
      Test.fail
        "The baker failed to shut down after being unable to reach the node \
         mempool for 2 minutes.")
    (fun () -> Agnostic_baker.wait_for_termination baker)

let stream_is_refreshed_on_timeout =
  Protocol.register_test
    ~__FILE__
    ~title:"Operation stream is refreshed on timeout"
    ~tags:[team; "operation_worker"; "timeout"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
    ~supports:Protocol.(From_protocol 023)
  @@ fun protocol ->
  log_step 1 "Initialize a node with mainnet constants" ;
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Either.Right (protocol, Some Constants_mainnet))
      []
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  log_step 2 "Run a baker" ;
  let* baker =
    Agnostic_baker.init
      ~delegates:Constant.[activator.public_key_hash]
      node
      client
  in
  log_step 3 "Bake 2 levels" ;
  let* () =
    Client.bake_for_and_wait ~keys:[] ~minimal_timestamp:true ~count:2 client
  in
  (* Since the node will neither switch heads nor forward new operations, the
     operation worker is expected to refresh the monitor_operations stream after
     the equivalent of two rounds of inactivity. *)
  log_step 4 "Wait for stream_timeout event" ;
  let wait_for_stream_timeout () =
    Agnostic_baker.wait_for
      baker
      "monitor_operations_stream_timeout.v0"
      (fun _ -> Some ())
  in
  let* waiter =
    Lwt.choose
      [
        (let* () = wait_for_stream_timeout () in
         return `Stream_timeout);
        (* Saves some CI time by failing after 2 minutes if the baker fails to
           refresh the stream as expected.*)
        (let* () = Lwt_unix.sleep 120. in
         return `Timeout);
      ]
  in
  match waiter with
  | `Stream_timeout -> unit
  | `Timeout ->
      Test.fail
        "The baker did not refresh the streamed RPC after prolonged inactivity \
         from the mempool"

let test_reproposal_at_abaab_activation_level =
  Protocol.register_test
    ~__FILE__
    ~title:"Attestations aggregation on reproposal at abaab activation level"
    ~tags:
      [
        team;
        "baker";
        "attestation";
        "aggregation";
        "reproposal";
        "remote";
        "abaab";
      ]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let consensus_rights_delay = 1 in
  let consensus_committee_size = 256 in
  let algo = Tezos_crypto.Signature.Bls in
  let consensus_key1 = Account.generate_new_key ~algo ~alias:"consensus_key1" in
  let consensus_key2 = Account.generate_new_key ~algo ~alias:"consensus_key2" in
  let consensus_key3 = Account.generate_new_key ~algo ~alias:"consensus_key3" in
  let overwrite_bootstrap_accounts =
    Some
      [
        ( bootstrap1,
          Some
            {
              Protocol.default_bootstrap_parameters with
              consensus_key = Some consensus_key1;
            } );
        ( bootstrap2,
          Some
            {
              Protocol.default_bootstrap_parameters with
              consensus_key = Some consensus_key2;
            } );
        ( bootstrap3,
          Some
            {
              Protocol.default_bootstrap_parameters with
              consensus_key = Some consensus_key3;
            } );
        (bootstrap4, None);
        (bootstrap5, None);
      ]
  in
  let* parameter_file =
    Protocol.write_parameter_file
      ~overwrite_bootstrap_accounts
      ~base:(Right (protocol, None))
      ([
         (* Using custom consensus constants to be able to trigger reproposals *)
         (["consensus_committee_size"], `Int consensus_committee_size);
         (["consensus_threshold_size"], `Int 70);
         (* Diminish some constants to activate consensus keys faster,
           and make round durations as small as possible *)
         (["minimal_block_delay"], `String "4");
         (["delay_increment_per_round"], `String "0");
         (["blocks_per_cycle"], `Int 4);
         (* [blocks_per_cycle] is too short in this testing scenario,
           so we increase [tolerated_inactivity_period] *)
         (["tolerated_inactivity_period"], `Int 99);
         (["nonce_revelation_threshold"], `Int 1);
         (* We start with 6 bootstrap accounts, 3 with a tz4 consensus key,
           a 4th one will activate his later, triggering abaab. *)
         (["all_bakers_attest_activation_threshold"; "numerator"], `Int 4);
         (["all_bakers_attest_activation_threshold"; "denominator"], `Int 6);
       ]
      |> Protocol.parameters_with_custom_consensus_rights_delay
           ~protocol
           ~consensus_rights_delay)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~additional_revealed_bootstrap_account_count:1
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  let* _ = Node.wait_for_level node 1 in
  (* Register the consensus keys in the client *)
  let* () =
    Client.import_secret_key
      client
      consensus_key1.secret_key
      ~alias:consensus_key1.alias
  in
  let* () =
    Client.import_secret_key
      client
      consensus_key2.secret_key
      ~alias:consensus_key2.alias
  in
  let* () =
    Client.import_secret_key
      client
      consensus_key3.secret_key
      ~alias:consensus_key3.alias
  in
  (* Check tz4 ratio *)
  let* ratio = Client.RPC.call client @@ RPC.get_tz4_baker_number_ratio () in
  assert (String.equal (JSON.as_string ratio) "50.00%") ;
  (* Setup bootstrap6 as an additional delegate with a tz4 ck *)
  let* bootstrap6 = Client.show_address ~alias:"bootstrap6" client in
  let* _consensus_key6 =
    Client.update_fresh_consensus_key ~algo:"bls" bootstrap6 client
  in
  let keys =
    public_key_hashes
      [
        consensus_key1;
        consensus_key2;
        consensus_key3;
        bootstrap1;
        bootstrap2;
        bootstrap3;
        bootstrap4;
      ]
  in
  let* () = Client.bake_for_and_wait ~keys ~count:5 client in
  (* Check abaab activation_level
     Activation of last tz4 at beginning of cycle 2: level 9 *)
  let* ctxt =
    Client.RPC.call client @@ RPC.get_chain_block_context_raw ~value_path:[] ()
  in
  let activation_level =
    JSON.(ctxt |-> "all_bakers_attest_first_level" |-> "level" |> as_int)
  in
  assert (activation_level = 9) ;
  (* Bootstrap5 does not have enough voting power to progress independently. We
     manually inject consensus operations to control the progression of
     consensus. *)
  Log.info "Launch a baker with bootstrap5" ;
  let* _baker =
    Agnostic_baker.init
      ~delegates:[Constant.bootstrap5.public_key_hash]
      node
      client
  in
  let* _ = Client.bake_for_and_wait ~keys ~count:2 client in
  let base_level = activation_level - 1 in
  let* current_level =
    Client.RPC.call client @@ RPC.get_chain_block_helper_current_level ()
  in
  assert (base_level = current_level.level) ;
  (* BLS consensus keys are now activated. We feed the node with just enough
     consensus operations for the baker to bake a block at [base_level + 1]. *)
  let* round = fetch_round client in
  let* branch =
    Operation.Consensus.get_branch ~attested_level:base_level client
  in
  let* block_payload_hash =
    Operation.Consensus.get_block_payload_hash
      ~block:(string_of_int base_level)
      client
  in
  Log.info
    "Injecting consensus for bootstrap1 at level %d round %d@."
    base_level
    round ;
  let* () =
    Operation.Consensus.(
      let* slot =
        get_attestation_slot
          ~level:base_level
          ~protocol
          ~consensus_key:consensus_key1
          client
      in
      let* _ =
        preattest_for
          ~protocol
          ~branch
          ~slot
          ~level:base_level
          ~round
          ~block_payload_hash
          consensus_key1
          client
      in
      let* _ =
        attest_for
          ~protocol
          ~branch
          ~slot
          ~level:base_level
          ~round
          ~block_payload_hash
          consensus_key1
          client
      in
      unit)
  in
  let* _ = Node.wait_for_level node (base_level + 1) in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1]
      ~expected_attestations:[bootstrap5]
      client
  in
  (* The baker running bootstrap5 doesn't have enough voting power to progress
     alone. Since we won't attest any block at [base_level + 1], it will keep
     baking blocks for [base_level + 1] as round increases. *)
  Log.info "Attesting level %d round %d with bootstrap2 & 4" base_level round ;
  (* Inject additional attestations for [base_level]. These attestations are
     expected to be included in the coming [base_level + 1] proposal. In
     particular, bootstrap2 attestation is expected to be incorporated into the
     aggregation. Since the baker didn't witnessed a prequorum, it is expected
     to bake a fresh proposal. *)
  let* () =
    Lwt_list.iter_s
      Operation.Consensus.(
        fun ((consensus_key, companion_key) : Account.key * Account.key option)
          ->
          let* slot =
            get_attestation_slot
              ~level:base_level
              ~protocol
              ~consensus_key
              client
          in
          let* _ =
            attest_for
              ~protocol
              ~branch
              ~slot
              ~level:base_level
              ~round
              ~block_payload_hash
              ?companion_key
              consensus_key
              client
          in
          unit)
      [(consensus_key2, None); (bootstrap4, None)]
  in
  let* _ = Node.wait_for_branch_switch ~level:(base_level + 1) node in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1; bootstrap2]
      ~expected_attestations:[bootstrap4; bootstrap5]
      client
  in
  Log.info
    "Preattesting the latest block at level %d with bootstrap1 & 2"
    (base_level + 1) ;
  (* We preattest the latest block at level [base_level + 1] with enough voting
     power to trigger a prequorum. Consequently, the baker is expected to lock
     on the preattested payload and only bake reproposals. *)
  let* () =
    let* round = fetch_round client in
    let* branch =
      Operation.Consensus.get_branch ~attested_level:(base_level + 1) client
    in
    let* block_payload_hash =
      Operation.Consensus.get_block_payload_hash client
    in
    Log.info
      "Preattesting level %d round %d with branch %s"
      (base_level + 1)
      round
      branch ;
    Lwt_list.iter_s
      Operation.Consensus.(
        fun (consensus_key : Account.key) ->
          let* slot =
            get_attestation_slot
              ~level:(base_level + 1)
              ~protocol
              ~consensus_key
              client
          in
          let* _ =
            preattest_for
              ~protocol
              ~branch
              ~slot
              ~level:(base_level + 1)
              ~round
              ~block_payload_hash
              consensus_key
              client
          in
          unit)
      [consensus_key1; consensus_key2; bootstrap4]
  in
  (* Inject additional attestations for [base_level]. These attestations are
     expected to be included in the coming [base_level + 1] reproposals. In
     particular, bootstrap3 attestation is expected to be incorporated into the
     aggregation. *)
  Log.info "Attesting level %d round %d with bootstrap3 & 6" base_level round ;
  let* () =
    Lwt_list.iter_s
      Operation.Consensus.(
        fun ((consensus_key, companion_key) : Account.key * Account.key option)
          ->
          let* slot =
            get_attestation_slot
              ~level:base_level
              ~protocol
              ~consensus_key
              client
          in
          let* _ =
            attest_for
              ~protocol
              ~branch
              ~slot
              ~level:base_level
              ~round
              ~block_payload_hash
              ?companion_key
              consensus_key
              client
          in
          unit)
      [(consensus_key3, None); (bootstrap6, None)]
  in
  let* _ = Node.wait_for_branch_switch ~level:(base_level + 1) node in
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1; bootstrap2; bootstrap3]
      ~expected_preattestations_committee:[bootstrap1; bootstrap2]
      ~expected_attestations:[bootstrap4; bootstrap5; bootstrap6]
      ~expected_preattestations:[bootstrap4; bootstrap5]
      client
  in
  (* Check tz4 ratio *)
  let* ratio = Client.RPC.call client @@ RPC.get_tz4_baker_number_ratio () in
  assert (String.equal (JSON.as_string ratio) "66.66%") ;
  unit

let baker_shutdown_on_node_shutdown =
  Protocol.register_test
    ~__FILE__
    ~title:"Baker shutdown on node shutdown"
    ~tags:[team; "baker"; "shutdown"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  Log.info "Init client and node with protocol %s" (Protocol.name protocol) ;
  let* node, client =
    Client.init_with_protocol `Client ~protocol ~timestamp:Now ()
  in
  Log.info "Wait for level 1" ;
  let* _ = Node.wait_for_level node 1 in
  Log.info "Starts an agnostic baker" ;
  let* baker = Agnostic_baker.init ~delegates:[] node client in
  Log.info "Wait 5 levels" ;
  let* _ = Node.wait_for_level node 5 in
  Log.info "Kill the node and wait for baker termination" ;
  let* () = Node.kill node in
  let timeout = (* arbitrary value *) 1. in
  with_timeout
    ~timeout
    ~on_timeout:(fun () ->
      Test.fail
        "The baker failed to shutdown after being disconnected from the node \
         for over %f seconds."
        timeout)
    (fun () -> Agnostic_baker.wait_for_termination baker)

let test_abaab_with_small_baker =
  Protocol.register_test
    ~__FILE__
    ~title:"All bakers attest with a small baker"
    ~tags:[team; "baker"; "attestation"; "abaab"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let consensus_rights_delay = 1 in
  let consensus_committee_size = 256 in
  let consensus_key1 =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Bls
      ~alias:"consensus_key1"
  in
  let consensus_key2 =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Bls
      ~alias:"consensus_key2"
  in
  let overwrite_bootstrap_accounts =
    Some
      [
        (* Initial big baker with BLS *)
        ( bootstrap1,
          Some
            {
              Protocol.default_bootstrap_parameters with
              balance = Some 800_000_000_000_000L;
              consensus_key = Some consensus_key1;
            } );
        (* Initial small baker. Its BLS key will be activated later. *)
        ( bootstrap2,
          Some
            {
              Protocol.default_bootstrap_parameters with
              balance = Some 12_000_000_000L;
            } );
      ]
  in
  let* parameter_file =
    Protocol.write_parameter_file
      ~overwrite_bootstrap_accounts
      ~base:(Right (protocol, None))
      ([
         (* We ask for all bakers to actually include their attestations *)
         (["consensus_committee_size"], `Int consensus_committee_size);
         (["consensus_threshold_size"], `Int consensus_committee_size);
         (* Diminish some constants to activate consensus keys faster,
           and make round durations as small as possible *)
         (["minimal_block_delay"], `String "4");
         (["delay_increment_per_round"], `String "0");
         (["blocks_per_cycle"], `Int 4);
         (* [blocks_per_cycle] is too short in this testing scenario,
           so we increase [tolerated_inactivity_period] *)
         (["tolerated_inactivity_period"], `Int 99);
         (["nonce_revelation_threshold"], `Int 2);
         (* We start with 2 bootstrap accounts, one with a tz4 consensus key,
           the other baker will register its BLS key later, triggering abaab. *)
         (["all_bakers_attest_activation_threshold"; "numerator"], `Int 2);
         (["all_bakers_attest_activation_threshold"; "denominator"], `Int 3);
       ]
      |> Protocol.parameters_with_custom_consensus_rights_delay
           ~protocol
           ~consensus_rights_delay)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  let* _ = Node.wait_for_level node 1 in
  (* Register the consensus keys in the client *)
  let* () =
    Client.import_secret_key
      client
      consensus_key1.secret_key
      ~alias:consensus_key1.alias
  in
  let* () =
    Client.import_secret_key
      client
      consensus_key2.secret_key
      ~alias:consensus_key2.alias
  in
  (* Check tz4 ratio *)
  let* ratio = Client.RPC.call client @@ RPC.get_tz4_baker_number_ratio () in
  assert (String.equal (JSON.as_string ratio) "50.00%") ;
  Log.info
    "Launch an agnostic  baker with both bootstraps and their consensus keys" ;
  let* _baker =
    Agnostic_baker.init
      ~delegates:
        [
          Constant.bootstrap1.public_key_hash;
          consensus_key1.public_key_hash;
          Constant.bootstrap2.public_key_hash;
          consensus_key2.public_key_hash;
        ]
      node
      client
  in
  let* base_level = Node.get_level node in
  let* base_level = Node.wait_for_level node (base_level + 1) in
  Log.info "Check attestations before abaab" ;
  (* We bake for 10 blocks. Assuming constant stake, the probability that bootstrap2 includes an
     attestation in all of them is
     Pb1 = power_bootstrap1 = 800Mtz * (1/10 + (1/2 * 9/10)) = 11/20 * 800M
     Pb2 = power_bootstrap2 = 11/20 * 12Ktz
     p(b2 has at least an attestation for a block) = 1 - (Pb1/(Pb1 + Pb2)) ^ num_slot
                                                   =~ 3.8 * 10^-3
     p(b2 has at least one block with no attestation within 10 given blocks)
        = 1 - p(b2 has an attestation for a block) ^ 10
        =~ 1 - 6.4 * 10^-25
        =~ 1
   *)
  let rec check_bootstrap2_absent previous_level =
    let* current_level = Node.wait_for_level node (previous_level + 1) in
    if current_level > base_level + 10 then
      Test.fail
        "Unexpected outcome: bootstrap2 (small baker) has been observed \
         attesting for 10 consecutive levels while abaab was not active" ;
    let* b2_in_block =
      Operation_core.Consensus.get_attestation_slot_opt
        ~level:current_level
        ~protocol
        ~delegate:bootstrap2
        client
      |> Lwt.map Option.is_some
    in
    (* bootstrap1 is the only BLS attestation, and it is expected to attest every block.
          p(b1 has no attestation in a block) = (Pb2/(Pb1 + Pb2)) ^ num_slot =~ 1.19 * 10^-1235
          p(b1 has at least one block with no attestation within 10 given blocks) =~ 10^-1234
    *)
    let* () =
      check_consensus_operations
        ~block:(string_of_int current_level)
        ~expected_attestations_committee:[bootstrap1]
        ~expected_attestations:(if b2_in_block then [bootstrap2] else [])
        client
    in
    if b2_in_block then check_bootstrap2_absent current_level else return ()
  in
  let* () = check_bootstrap2_absent base_level in
  let* _ = Node.wait_for_level node (base_level + 10) in
  (* Check that bootstrap2 is still active despite rarely attesting *)
  let* deactivated =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_delegate_deactivated
         bootstrap2.public_key_hash
  in
  assert (not (JSON.as_bool deactivated)) ;
  (* Set bootstrap2's consensus key to BLS, triggering abaab *)
  let* () =
    Client.update_consensus_key
      ~src:bootstrap2.alias
      ~pk:consensus_key2.alias
      client
  in
  (* Wait for the abaab activation level to be set.
     The consensus key update takes effect after [consensus_rights_delay]
     cycles, so we poll at each new block until the activation is scheduled. *)
  let rec wait_for_abaab_activation previous_level =
    let* current_level = Node.wait_for_level node (previous_level + 1) in
    let* activation_level_json =
      Client.RPC.call client @@ RPC.get_abaab_activation_level ()
    in
    if JSON.is_null activation_level_json then
      wait_for_abaab_activation current_level
    else
      let activation_level =
        JSON.(activation_level_json |-> "level" |> as_int)
      in
      return activation_level
  in
  let* current_level = Node.get_level node in
  let* activation_level = wait_for_abaab_activation current_level in
  (* Verify that all bakers now use tz4 keys *)
  let* ratio = Client.RPC.call client @@ RPC.get_tz4_baker_number_ratio () in
  Log.info "tz4 ratio at abaab scheduling: %s" (JSON.as_string ratio) ;
  assert (String.equal (JSON.as_string ratio) "50.00%") ;
  Log.info "Waiting for abaab activation at level %d" activation_level ;
  (* Wait for activation_level + 1: the block at level L contains attestations
     for level L-1, so the first post-abaab attestations appear at L+1. *)
  let* _ = Node.wait_for_level node (activation_level + 1) in
  let* ratio = Client.RPC.call client @@ RPC.get_tz4_baker_number_ratio () in
  Log.info "tz4 ratio at abaab activation: %s" (JSON.as_string ratio) ;
  assert (String.equal (JSON.as_string ratio) "100.00%") ;
  (* Check attestations at activation level *)
  Log.info "Check attestations after abaab" ;
  let* () =
    check_consensus_operations
      ~expected_attestations_committee:[bootstrap1; bootstrap2]
      ~expected_attestations:[]
      client
  in
  (* Check attestations for 10 more blocks *)
  let rec check_bootstrap2_present previous_level remaining =
    if remaining <= 0 then return ()
    else
      let* current_level = Node.wait_for_level node (previous_level + 1) in
      let* () =
        check_consensus_operations
          ~expected_attestations_committee:[bootstrap1; bootstrap2]
          ~expected_attestations:[]
          client
      in
      check_bootstrap2_present current_level (remaining - 1)
  in
  check_bootstrap2_present (activation_level + 1) 10

let multi_node_inconsistent_chain_id =
  Protocol.register_test
    ~__FILE__
    ~title:"Multi node inconsistent chain id"
    ~tags:[team; "baker"; "extra_nodes"; "sanity_check"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  Log.info "Start node1 with sandbox protocol" ;
  let* node1, client1 =
    Client.init_with_protocol
      `Client
      ~protocol
      ~timestamp:Now
      ~nodes_args:[Synchronisation_threshold 0]
      ()
  in
  Log.info
    "Start node2 on a different chain (ghostnet genesis, not connected to \
     node1)" ;
  let node2 = Node.create [Synchronisation_threshold 0; No_bootstrap_peers] in
  let* () = Node.config_init node2 [] in
  let* () =
    Node.Config_file.update
      node2
      (Node.Config_file.set_ghostnet_sandbox_network ())
  in
  let* () = Node.run node2 [] in
  let* () = Node.wait_for_ready node2 in
  Log.info
    "Start baker with node1 as primary and node2 (different chain) as extra" ;
  let* baker =
    Agnostic_baker.init
      ~delegates:[]
      ~remote_mode:true
      ~extra_nodes:[Node.as_rpc_endpoint node2]
      node1
      client1
  in
  Log.info "Baker should terminate due to chain_id mismatch" ;
  let timeout = 10. in
  with_timeout
    ~timeout
    ~on_timeout:(fun () ->
      Test.fail
        "Baker did not shut down within %f seconds despite chain_id mismatch"
        timeout)
    (fun () -> Agnostic_baker.wait_for_termination baker)

let multi_node_staggered_crash =
  Protocol.register_test
    ~__FILE__
    ~title:"Multi node staggered crash"
    ~tags:[team; "baker"; "extra_nodes"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  Log.info "Init client and node with protocol %s" (Protocol.name protocol) ;
  let* node1, client1 =
    Client.init_with_protocol
      `Client
      ~protocol
      ~timestamp:Now
      ~nodes_args:[Synchronisation_threshold 0; Connections 1]
      ()
  in
  let* node2, client2 =
    Client.init_with_node
      ~nodes_args:[Synchronisation_threshold 0; Connections 1]
      `Client
      ()
  in
  let* () = Client.Admin.connect_address ~peer:node1 client2 in
  let* () = Client.Admin.connect_address ~peer:node2 client1 in
  let* _ = Node.wait_for_level node2 1 in
  Log.info "Start agnostic baker with node1 as primary and node2 as extra" ;
  let node1_endpoint = Node.as_rpc_endpoint node1 in
  let node2_endpoint = Node.as_rpc_endpoint node2 in
  let baker =
    Agnostic_baker.create
      ~delegates:[]
      ~remote_mode:true
      ~extra_nodes:[node2_endpoint]
      node1
      client1
  in
  let node1_start_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_start
      ~endpoint:node1_endpoint
      baker
  in
  let node2_start_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_start
      ~endpoint:node2_endpoint
      baker
  in
  let* () = Agnostic_baker.run baker
  and* () = Agnostic_baker.wait_for_ready baker
  and* () = node1_start_waiter
  and* () = node2_start_waiter in
  Log.info "Wait 5 levels" ;
  let* _ = Node.wait_for_level node1 5 in
  let crash_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_crash
      ~endpoint:node1_endpoint
      baker
  in
  let retry_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_retry
      ~timeout:60.
      ~endpoint:node1_endpoint
      baker
  in
  Log.info "Wait for supervisor to crash and retry connecting to node1" ;
  let* () = crash_waiter and* () = retry_waiter and* () = Node.kill node1 in

  let termination_waiter = Agnostic_baker.wait_for_termination baker in
  Log.info "Wait for baker to shut down" ;
  let* () = Node.kill node2
  and* () =
    let timeout = 30. in
    with_timeout
      ~timeout
      ~on_timeout:(fun () ->
        Test.fail
          "The baker failed to shutdown after being disconnected from all \
           nodes for over %f seconds."
          timeout)
      (fun () -> termination_waiter)
  in
  unit

let multi_node_crash_resilience =
  Protocol.register_test
    ~__FILE__
    ~title:"Multi node crash resilience"
    ~tags:[team; "baker"; "extra_nodes"]
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  Log.info "Init client and node with protocol %s" (Protocol.name protocol) ;
  let* node1, client1 =
    Client.init_with_protocol
      `Client
      ~protocol
      ~timestamp:Now
      ~nodes_args:[Synchronisation_threshold 0; Connections 1]
      ()
  in
  let* node2, client2 =
    Client.init_with_node
      ~nodes_args:[Synchronisation_threshold 0; Connections 1]
      `Client
      ()
  in
  (* Connect nodes together *)
  let* () = Client.Admin.connect_address ~peer:node1 client2 in
  let* () = Client.Admin.connect_address ~peer:node2 client1 in
  let* _ = Node.wait_for_level node2 1 in
  Log.info "Start agnostic baker with node1 as primary and node2 as extra" ;
  let node1_endpoint = Node.as_rpc_endpoint node1 in
  let node2_endpoint = Node.as_rpc_endpoint node2 in
  let baker =
    Agnostic_baker.create
      ~delegates:[]
      ~remote_mode:true
      ~extra_nodes:[node2_endpoint]
      node1
      client1
  in
  let node1_start_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_start
      ~endpoint:node1_endpoint
      baker
  in
  let node2_start_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_start
      ~endpoint:node2_endpoint
      baker
  in
  let* () = Agnostic_baker.run baker
  and* () = Agnostic_baker.wait_for_ready baker
  and* () = node1_start_waiter
  and* () = node2_start_waiter in
  Log.info "Wait 5 levels" ;
  let* _ = Node.wait_for_level node1 5 in
  (* Kill node1: baker should fall back to node2 *)
  Log.info "Kill node1" ;
  let* () = Node.kill node1 in
  Log.info "Wait for node2 to progress for 5 levels while node1 is down" ;
  let* level = Node.get_level node2 in
  let* _ = Node.wait_for_level node2 (level + 5) in
  (* Restart node1 and reconnect: baker should resume using node1 too *)
  Log.info "Restart node1 and wait for baker to reconnect its automaton" ;
  let* () = Node.run node1 [Synchronisation_threshold 0; Connections 1] in
  let* () = Node.wait_for_ready node1 in
  let node1_automaton_start_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_start
      ~endpoint:node1_endpoint
      baker
  in
  let* () = Client.Admin.connect_address ~peer:node2 client1 in
  let* () = Client.Admin.connect_address ~peer:node1 client2 in
  (* The supervisor restarts crashed automatons *)
  let* () = node1_automaton_start_waiter in
  Log.info "Kill node2: baker should fall back to node1" ;
  let* () = Node.kill node2 in
  Log.info "Wait for node1 to progress for 5 levels while node2 is down" ;
  let* level = Node.get_level node1 in
  let* _ = Node.wait_for_level node1 (level + 5) in
  (* Restart node2 and reconnect *)
  Log.info "Restart node2 and wait for baker to reconnect its automaton" ;
  let* () = Node.run node2 [Synchronisation_threshold 0; Connections 1] in
  let* () = Node.wait_for_ready node2 in
  let node2_automaton_start_waiter =
    Agnostic_baker.wait_for_supervisor_automaton_start
      ~endpoint:node2_endpoint
      baker
  in
  let* () = Client.Admin.connect_address ~peer:node1 client2 in
  let* () = Client.Admin.connect_address ~peer:node2 client1 in
  let* () = node2_automaton_start_waiter in
  (* Kill both nodes: baker must shut down *)
  Log.info "Kill both nodes and wait for baker to shut down" ;
  let supervisor_shutdown_waiter =
    Agnostic_baker.wait_for_supervisor_all_automatons_down baker
  in
  let termination_waiter = Agnostic_baker.wait_for_termination baker in
  let* () = Node.kill node1 in
  let* () = Node.kill node2 in
  let timeout =
    (* The supervisor waits delay_between_restarts=20s before giving up *) 30.
  in
  with_timeout
    ~timeout
    ~on_timeout:(fun () ->
      Test.fail
        "The baker failed to shutdown after being disconnected from all nodes \
         for over %f seconds."
        timeout)
    (fun () ->
      let* () = supervisor_shutdown_waiter in
      termination_waiter)

let register_with_abaab ~abaab ~protocols =
  baker_check_consensus_branch ~abaab protocols ;
  force_apply_from_round ~abaab protocols ;
  simple_attestations_aggregation_local_context ~abaab protocols ;
  simple_attestations_aggregation_remote_node ~abaab protocols ;
  prequorum_check_levels ~abaab protocols ;
  attestations_aggregation_on_reproposal_local_context ~abaab protocols ;
  attestations_aggregation_on_reproposal_remote_node ~abaab protocols ;
  aggregated_operations_retrival_from_block_content ~abaab protocols

(* Within-batch preattestation quorum amplification.

   A delegate's voting power must be counted at most once towards a prequorum,
   even when several signature-distinct copies of the same preattestation reach
   the baker in one quorum-monitor update. This exercises the real baker daemon:
   [octez-client bake for] is immune (it counts power via a deduplicating
   [List.sort_uniq]); the defect lives in the operation worker's continuous
   [update_pqc_monitoring], which only the running daemon uses. *)

module Amplification = struct
  (* Predicts the payload hash of an empty block at [round] on top of
     [predecessor_hash]. Mirrors [Block_payload_repr.hash] for an empty
     operation list. The construction ([Block_payload_hash.hash_bytes] over the
     predecessor, round and empty operations-list hash) is identical across
     protocols, so computing it via the Alpha protocol module also predicts the
     payload of a frozen-protocol block. A wrong prediction would make the baker
     count zero preattestations, failing the test loudly. *)
  let empty_payload_hash ~predecessor_hash ~round =
    let predecessor_hash =
      Tezos_crypto.Hashed.Block_hash.of_b58check_exn predecessor_hash
    in
    let payload_round =
      match Tezos_protocol_alpha.Protocol.Round_repr.of_int round with
      | Ok round -> round
      | Error _ -> Test.fail "Cannot build round %d" round
    in
    Tezos_protocol_alpha.Protocol.Block_payload_repr.hash
      ~predecessor_hash
      ~payload_round
      []
    |> Tezos_protocol_alpha.Protocol.Block_payload_hash.to_b58check

  let account_for_pkh accounts pkh =
    match
      List.find_opt
        (fun (account : Account.key) ->
          String.equal account.public_key_hash pkh)
        accounts
    with
    | Some account -> account
    | None -> Test.fail "No generated account matches baking right %s" pkh

  let baking_rights_by_round ?all client ~level ~max_round =
    let* json =
      Client.RPC.call client
      @@ RPC.get_chain_block_helper_baking_rights ?all ~level ~max_round ()
    in
    return
    @@ List.map
         JSON.(
           fun item ->
             (item |-> "round" |> as_int, item |-> "delegate" |> as_string))
         JSON.(json |> as_list)

  let attesting_power client ~level (account : Account.key) =
    let* json =
      Client.RPC.call client
      @@ RPC.get_chain_block_helper_attestation_rights
           ~level
           ~delegate:account.public_key_hash
           ()
    in
    match JSON.(json |> as_list) with
    | level_rights :: _ -> (
        match JSON.(level_rights |-> "delegates" |> as_list) with
        | delegate_rights :: _ ->
            return JSON.(delegate_rights |-> "attesting_power" |> as_int)
        | [] ->
            Test.fail
              "No attestation rights for %s at level %d"
              account.public_key_hash
              level)
    | [] ->
        Test.fail
          "No attestation-rights entry for %s at level %d"
          account.public_key_hash
          level
end

(* Preload several signature-distinct copies of one delegate's preattestation
   into a single node, then check the baker counts that delegate's voting power
   exactly once when it initializes prequorum monitoring over the accumulated
   pool. *)
let preattestation_quorum_no_amplification =
  Protocol.register_test
    ~__FILE__
    ~title:"baker counts duplicate preattestations once"
    ~tags:
      [
        team; "baker"; "preattestation"; "prequorum"; "amplification"; "security";
      ]
    ~supports:(Protocol.From_protocol 025)
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol ->
  let open Amplification in
  let target_level = 2 in
  let target_round = 0 in
  Log.info "Start a single node and generate five equal-stake P256 delegates" ;
  let* node =
    Node.init
      ~name:"amplification-node"
      ~event_sections_levels:[("prevalidator", `Debug)]
      [Synchronisation_threshold 0; Connections 0]
  in
  let* client = Client.init ~endpoint:(Node node) () in
  let* delegates =
    Client.stresstest_gen_keys
      ~alias_prefix:"amplification_tz3"
      ~sig_algo:"p256"
      5
      client
  in
  let* parameter_file =
    Protocol.write_parameter_file
      ~overwrite_bootstrap_accounts:
        (Some (List.map (fun key -> (key, None)) delegates))
      ~base:(Right (protocol, Some Protocol.Constants_mainnet))
      [
        (* Round 0 must outlast the setup below (copies injection, baker
           start-up), otherwise the attacker's proposal arrives after the round
           ended and the baker monitors its own round-1 proposal instead. *)
        (["minimal_block_delay"], `String "4");
        (["delay_increment_per_round"], `String "1");
      ]
  in
  let* () =
    Client.activate_protocol ~timestamp:Now ~parameter_file ~protocol client
  in
  let* _ = Node.wait_for_level node 1 in
  Log.info "Select the round-%d proposer as attacker" target_round ;
  let* rights =
    baking_rights_by_round client ~level:target_level ~max_round:target_round
  in
  let right_at round =
    match List.assoc_opt round rights with
    | Some pkh -> pkh
    | None -> Test.fail "No baking right for round %d" round
  in
  let attacker = account_for_pkh delegates (right_at target_round) in
  (* The victim baker runs every delegate except the attacker. None of them
     proposes at [target_round] = 0 (that is the attacker's slot), so the
     attacker's block is the one they monitor. *)
  let honest_delegates =
    List.filter
      (fun (account : Account.key) ->
        not (String.equal account.public_key_hash attacker.public_key_hash))
      delegates
  in
  let* attacker_power = attesting_power client ~level:target_level attacker in
  let* constants =
    Client.RPC.call client @@ RPC.get_chain_block_context_constants ()
  in
  let consensus_threshold =
    JSON.(constants |-> "consensus_threshold_size" |> as_int)
  in
  (* Choose the largest number of copies that stays strictly below the quorum
     threshold, so both the vulnerable and fixed bakers stay in the
     "preattestations received" (below quorum) branch: only the reported count
     and power differ. *)
  let variant_count = (consensus_threshold - 1) / attacker_power in
  if variant_count < 2 then
    Test.fail
      "Attacker power %d too large to preload >= 2 sub-threshold copies \
       (threshold %d)"
      attacker_power
      consensus_threshold ;
  let* predecessor_hash =
    Client.RPC.call client @@ RPC.get_chain_block_hash ()
  in
  let predicted_payload_hash =
    empty_payload_hash ~predecessor_hash ~round:target_round
  in
  let* slot =
    Operation.Consensus.get_attestation_slot
      ~level:target_level
      ~protocol
      ~delegate:attacker
      client
  in
  let* branch =
    Operation.Consensus.get_branch ~attested_level:target_level client
  in
  let preattestation =
    Operation.Consensus.preattestation
      ~slot
      ~level:target_level
      ~round:target_round
      ~block_payload_hash:predicted_payload_hash
  in
  Log.info
    "Force-inject %d signature-distinct copies of the attacker's preattestation"
    variant_count ;
  let* hashes =
    Lwt_list.map_s
      (fun _ ->
        let* operation =
          Operation.Consensus.operation
            ~branch
            ~signer:attacker
            preattestation
            client
        in
        let* (`OpHash hash) = Operation.inject ~force:true operation client in
        return hash)
      (List.init variant_count Fun.id)
  in
  if List.length (List.sort_uniq String.compare hashes) <> variant_count then
    Test.fail
      "P256 signing did not produce %d distinct operation hashes"
      variant_count ;
  Log.info "Start the victim baker with the honest delegates" ;
  let baker =
    Agnostic_baker.create
      ~name:"amplification-baker"
      ~delegates:
        (List.map
           (fun (account : Account.key) -> account.alias)
           honest_delegates)
      node
      client
  in
  Agnostic_baker.log_events baker ;
  let ready = Agnostic_baker.wait_for_ready baker in
  let* () = Agnostic_baker.run ~event_level:`Debug baker and* () = ready in
  (* The first [preattestations_received] event comes from the initial monitor
     pass over the accumulated pool (the preloaded copies), before the honest
     delegates preattest. *)
  let received =
    Agnostic_baker.wait_for baker "preattestations_received.v0" (fun json ->
        Some
          ( JSON.(json |-> "count" |> as_int),
            JSON.(json |-> "delta_power" |> as_int),
            JSON.(json |-> "voting_power" |> as_int) ))
  in
  let reached_target = Node.wait_for_level node target_level in
  let propose =
    Client.spawn_propose_for
      ~protocol
      ~key:[attacker.alias]
      ~minimal_timestamp:true
      client
  in
  let* () = Process.check propose
  and* _ = reached_target
  and* count, delta_power, voting_power = received in
  if
    count <> 1
    || delta_power <> attacker_power
    || voting_power <> attacker_power
  then
    Test.fail
      "Baker counted %d copies of one delegate's slot (delta_power=%d \
       voting_power=%d); expected 1 copy worth %d"
      count
      delta_power
      voting_power
      attacker_power ;
  Log.info
    "Baker counted the attacker's %d preloaded copies as a single vote worth %d"
    variant_count
    attacker_power ;
  unit

(* Attestations for a payload other than the proposal's must not count towards
   its quorum. This exercises the one-shot [bake for --minimal-timestamp]
   path. We flood the mempool with attestations for a bogus payload (enough to
   exceed the threshold) and check the baker still refuses to bake for lack of
   voting power. *)
let attestation_quorum_ignores_wrong_payload =
  Protocol.register_test
    ~__FILE__
    ~title:"attesting power ignores wrong-payload attestations"
    ~tags:[team; "baker"; "attestation"; "quorum"; "payload"; "security"]
    ~supports:(Protocol.From_protocol 025)
  @@ fun protocol ->
  let open Amplification in
  (* A payload hash that differs from any real block's. *)
  let wrong_payload = "vh1g87ZG6scSYxKhspAUzprQVuLAyoa5qMBKcUfjgnQGnFb3dJcG" in
  (* Mainnet constants so the five equal-stake bootstrap delegates each hold
     about a fifth of the committee: one is below the quorum threshold, four are
     above it. *)
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Protocol.Constants_mainnet))
      [
        (["minimal_block_delay"], `String "1");
        (["delay_increment_per_round"], `String "0");
      ]
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  let all_delegates =
    [
      Constant.bootstrap1;
      Constant.bootstrap2;
      Constant.bootstrap3;
      Constant.bootstrap4;
      Constant.bootstrap5;
    ]
  in
  Log.info "Bake one block so the head is a regular (non-genesis) proposal" ;
  let* () =
    Client.bake_for_and_wait
      ~keys:(List.map (fun (a : Account.key) -> a.alias) all_delegates)
      client
  in
  let* attested_level = Client.level client in
  let next_level = attested_level + 1 in
  let* head_payload = Operation.Consensus.get_block_payload_hash client in
  if String.equal head_payload wrong_payload then
    Test.fail "Bogus payload accidentally matches the head payload" ;
  let* round = Node.RPC.call node @@ RPC.get_chain_block_helper_round () in
  let* branch = Operation.Consensus.get_branch ~attested_level client in
  (* The delegate that will try to bake [next_level]: on its own it is below the
     consensus threshold. *)
  let* rights = baking_rights_by_round client ~level:next_level ~max_round:0 in
  let proposer =
    account_for_pkh
      all_delegates
      (match rights with
      | (0, pkh) :: _ -> pkh
      | _ -> Test.fail "no round-0 proposer")
  in
  let others =
    List.filter
      (fun (a : Account.key) ->
        not (String.equal a.public_key_hash proposer.public_key_hash))
      all_delegates
  in
  let* constants =
    Node.RPC.call node @@ RPC.get_chain_block_context_constants ()
  in
  let consensus_threshold =
    JSON.(constants |-> "consensus_threshold_size" |> as_int)
  in
  let* proposer_power = attesting_power client ~level:attested_level proposer in
  let* others_powers =
    Lwt_list.map_s (attesting_power client ~level:attested_level) others
  in
  let others_power = List.fold_left ( + ) 0 others_powers in
  if proposer_power >= consensus_threshold then
    Test.fail "Proposer alone already reaches the quorum threshold" ;
  if others_power < consensus_threshold then
    Test.fail "Wrong-payload attestations do not reach the threshold" ;
  Log.info
    "Flood %d wrong-payload attestations (power %d >= threshold %d) for level \
     %d"
    (List.length others)
    others_power
    consensus_threshold
    attested_level ;
  let* (_ : string list) =
    Lwt_list.map_s
      (fun (delegate : Account.key) ->
        let* slot =
          Operation.Consensus.get_attestation_slot
            ~level:attested_level
            ~protocol
            ~delegate
            client
        in
        let attestation =
          Operation.Consensus.attestation
            ~slot
            ~level:attested_level
            ~round
            ~block_payload_hash:wrong_payload
            ()
        in
        let* operation =
          Operation.Consensus.operation
            ~branch
            ~signer:delegate
            attestation
            client
        in
        let* (`OpHash hash) = Operation.inject ~force:true operation client in
        return hash)
      others
  in
  Log.info
    "Bake for the sub-threshold proposer: it must refuse for lack of voting \
     power (only its own %d, wrong-payload attestations excluded)"
    proposer_power ;
  Client.spawn_bake_for
    ~protocol
    ~keys:[proposer.alias]
    ~minimal_timestamp:true
    client
  |> Process.check_error ~msg:(rex "enough voting power")

(* [with_holding_signer_proxy ~signer ~level ~round ~release f] runs [f] with
   the URI of an HTTP proxy in front of the remote signer [signer]. The proxy
   forwards every request, but holds the signature request of the attestation
   at [level] and [round] until [release] is resolved. [f] also receives a
   promise resolved when the proxy starts holding that request. *)
let with_holding_signer_proxy ~signer ~level ~round ~release f =
  let held, held_resolver = Lwt.wait () in
  (* The signed bytes of an attestation are its watermark, that is the magic
     byte 0x13 and the 4-byte chain id, followed by the operation: the 32-byte
     branch, the 1-byte tag, the 2-byte slot, the 4-byte level and the 4-byte
     round. *)
  let is_held_attestation body =
    (* The body is the JSON string of the hexadecimal bytes to sign. *)
    let hex = String.trim body in
    let hex =
      if String.length hex >= 2 && hex.[0] = '"' then
        String.sub hex 1 (String.length hex - 2)
      else hex
    in
    let int_at ~offset ~length =
      int_of_string ("0x" ^ String.sub hex (2 * offset) (2 * length))
    in
    String.length hex >= 2 * 48
    && String.sub hex 0 2 = "13"
    && int_at ~offset:40 ~length:4 = level
    && int_at ~offset:44 ~length:4 = round
  in
  let signer_uri = Signer.uri signer in
  let callback _conn request body =
    let open Cohttp in
    let open Cohttp_lwt_unix in
    let* body = Cohttp_lwt.Body.to_string body in
    let* () =
      if Request.meth request = `POST && is_held_attestation body then (
        Log.info
          "Signer proxy: hold the (%d, %d) attestation signature"
          level
          round ;
        Lwt.wakeup_later held_resolver () ;
        let* () = release in
        Log.info
          "Signer proxy: release the (%d, %d) attestation signature"
          level
          round ;
        unit)
      else unit
    in
    let target =
      Uri.with_query
        (Uri.with_path signer_uri (Uri.path (Request.uri request)))
        (Uri.query (Request.uri request))
    in
    let content_type = Header.init_with "Content-Type" "application/json" in
    let* response, response_body =
      Client.call
        ~headers:content_type
        ~body:(Cohttp_lwt.Body.of_string body)
        (Request.meth request)
        target
    in
    let* response_body = Cohttp_lwt.Body.to_string response_body in
    Server.respond_string
      ~headers:content_type
      ~status:(Response.status response)
      ~body:response_body
      ()
  in
  let port = Port.fresh () in
  let stop, stopper = Lwt.wait () in
  let server =
    Cohttp_lwt_unix.Server.create
      ~stop
      ~mode:(`TCP (`Port port))
      (Cohttp_lwt_unix.Server.make ~callback ())
  in
  Lwt.finalize
    (fun () ->
      f (Uri.make ~scheme:"http" ~host:Constant.default_host ~port ()) ~held)
    (fun () ->
      Lwt.wakeup_later stopper () ;
      server)

(* An attestation must be backed by a prequorum at its own round: a baker
   attests (L, r) only once it has locked on the payload at round r.

   A single baker runs one delegate [victim], whose key is held by a remote
   signer behind a proxy controlled by the test; the test plays the four other
   delegates by injecting their preattestations. At the victim's first proposal
   round [r0] they preattest, so the victim sees a prequorum and locks at [r0],
   but nobody else attests, so there is no quorum.
   At the victim's next proposal round [r1] it reproposes the locked payload and
   signs a preattestation and an attestation for it. The proxy holds the
   signature of that attestation until the victim's baker ends round [r1], so
   the attestation is ready only after End_of_round [r1], while the [r1]
   reproposal is still the latest proposal.

   - Without a prequorum at [r1], the victim is still locked at [r0] only and
     must not inject its (L, r1) attestation.
   - With a prequorum at [r1] (the control), the victim locks at [r1] and
     injects it. *)
let attestation_backed_by_prequorum_at_its_round ~prequorum_at_reproposal =
  let title =
    if prequorum_at_reproposal then
      "baker injects a late reproposal attestation backed by a prequorum"
    else "baker does not inject an attestation without a prequorum at its round"
  in
  Protocol.register_test
    ~__FILE__
    ~title
    ~tags:[team; "baker"; "attestation"; "prequorum"; "lock"; "reproposal"]
    ~supports:(Protocol.From_protocol 026)
    ~uses:(fun _protocol ->
      [Constant.octez_agnostic_baker; Constant.octez_signer])
  @@ fun protocol ->
  let open Amplification in
  let level = 2 in
  (* Rounds are long enough for the test's preattestations to reach the victim
     within the round. *)
  let round_duration = 8 in
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Protocol.Constants_mainnet))
      [
        (["minimal_block_delay"], `String (string_of_int round_duration));
        (["delay_increment_per_round"], `String "0");
        (* Keep the nonce revelation period, and hence the VDF difficulty it
           requires, within the mainnet [vdf_difficulty] despite the longer
           block delay. *)
        (["nonce_revelation_threshold"], `Int 200);
      ]
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ~timestamp:Now
      ()
  in
  let delegates = Array.to_list Account.Bootstrap.keys in
  (* Only the victim bakes, so a round of [level] has a proposal only if the
     victim holds its baking right. Take the delegate whose second right comes
     earliest. *)
  let* rights = baking_rights_by_round ~all:true client ~level ~max_round:20 in
  let victim, r0, r1 =
    List.filter_map
      (fun (delegate : Account.key) ->
        let rounds =
          List.filter_map
            (fun (round, pkh) ->
              if String.equal pkh delegate.public_key_hash then Some round
              else None)
            rights
          |> List.sort Int.compare
        in
        match rounds with r0 :: r1 :: _ -> Some (delegate, r0, r1) | _ -> None)
      delegates
    |> List.sort (fun (_, _, r1) (_, _, r1') -> Int.compare r1 r1')
    |> function
    | first :: _ -> first
    | [] -> Test.fail "No delegate has two baking rights at level %d" level
  in
  let others =
    List.filter
      (fun (account : Account.key) ->
        not (String.equal account.public_key_hash victim.public_key_hash))
      delegates
  in
  Log.info
    "Victim %s proposes at level %d, rounds %d and %d"
    victim.alias
    level
    r0
    r1 ;
  let* constants =
    Node.RPC.call node @@ RPC.get_chain_block_context_constants ()
  in
  let consensus_threshold =
    JSON.(constants |-> "consensus_threshold_size" |> as_int)
  in
  let* victim_power = attesting_power client ~level victim in
  let* others_powers = Lwt_list.map_s (attesting_power client ~level) others in
  let others_power = List.fold_left ( + ) 0 others_powers in
  if victim_power >= consensus_threshold then
    Test.fail "The victim alone reaches the consensus threshold" ;
  if others_power < consensus_threshold then
    Test.fail "The other delegates do not reach the consensus threshold" ;
  let* branch = Operation.Consensus.get_branch ~attested_level:level client in
  let* others_slots =
    Lwt_list.map_s
      (fun delegate ->
        let* slot =
          Operation.Consensus.get_attestation_slot
            ~level
            ~protocol
            ~delegate
            client
        in
        return (delegate, slot))
      others
  in
  let preattest_with_others ~round ~block_payload_hash =
    Log.info
      "Preattest (%d, %d) with the other delegates (power %d, threshold %d)"
      level
      round
      others_power
      consensus_threshold ;
    Lwt_list.iter_p
      (fun (delegate, slot) ->
        let* (`OpHash _) =
          Operation.Consensus.preattest_for
            ~protocol
            ~branch
            ~slot
            ~level
            ~round
            ~block_payload_hash
            delegate
            client
        in
        unit)
      others_slots
  in
  let baker =
    Agnostic_baker.create
      ~name:"victim-baker"
      ~delegates:[victim.alias]
      node
      client
  in
  Agnostic_baker.log_events baker ;
  let vote_at ~kind ~round json =
    let vote = JSON.(json |-> "unsigned_consensus_vote") in
    let content = JSON.(vote |-> "consensus_content") in
    String.equal JSON.(vote |-> "operation_kind" |> as_string) kind
    && JSON.(content |-> "level" |> as_int) = level
    && JSON.(content |-> "round" |> as_int) = round
  in
  let wait_for_injected_attestation ~round =
    Agnostic_baker.wait_for baker "consensus_operation_injected.v0" (fun json ->
        if
          vote_at
            ~kind:"attestation"
            ~round
            JSON.(json |-> "operation_information")
        then Some ()
        else None)
  in
  let wait_for_forged_attestation ~round =
    Agnostic_baker.wait_for baker "new_forge_event.v0" (fun json ->
        match JSON.(json |-> "signed_attestation" |> as_opt) with
        | Some vote when vote_at ~kind:"attestation" ~round vote -> Some ()
        | _ -> None)
  in
  let wait_for_discarded_attestation ~round =
    Agnostic_baker.wait_for
      baker
      "discarding_attestation_not_locked_at_its_round.v0"
      (fun json ->
        if
          vote_at
            ~kind:"attestation"
            ~round
            JSON.(json |-> "operation_information")
        then
          Some
            JSON.(
              json |-> "locked_round_if_any" |> as_opt
              |> Option.map (fun lock -> lock |-> "round" |> as_int))
        else None)
  in
  let wait_for_end_of_round ~round =
    let end_of_round json =
      if
        JSON.(json |-> "level" |> as_int) = level
        && JSON.(json |-> "current_round" |> as_int) = round
      then Some ()
      else None
    in
    Lwt.pick
      [
        Agnostic_baker.wait_for baker "proposal_slot.v0" end_of_round;
        Agnostic_baker.wait_for baker "no_proposal_slot.v0" end_of_round;
      ]
  in
  let r0_attestation_injected = wait_for_injected_attestation ~round:r0 in
  let r1_end_of_round = wait_for_end_of_round ~round:r1 in
  let r1_attestation_forged = wait_for_forged_attestation ~round:r1 in
  let r1_attestation_injected = wait_for_injected_attestation ~round:r1 in
  let r1_attestation_discarded = wait_for_discarded_attestation ~round:r1 in
  let* signer = Signer.init ~keys:[victim] () in
  with_holding_signer_proxy ~signer ~level ~round:r1 ~release:r1_end_of_round
  @@ fun proxy_uri ~held ->
  Log.info "Sign with the victim's key through the signer proxy" ;
  let* () =
    Client.import_signer_key
      ~force:true
      ~signer:proxy_uri
      ~public_key_hash:victim.public_key_hash
      ~alias:victim.alias
      client
  in
  Log.info "Start the victim's baker" ;
  let ready = Agnostic_baker.wait_for_ready baker in
  let* () = Agnostic_baker.run ~event_level:`Info baker and* () = ready in
  let* _ = Node.wait_for_level node level in
  let* round = fetch_round client in
  if round <> r0 then
    Test.fail
      "Expected the victim's proposal at round %d, got round %d"
      r0
      round ;
  let* block_payload_hash = Operation.Consensus.get_block_payload_hash client in
  let* () = preattest_with_others ~round:r0 ~block_payload_hash in
  (* The victim injects its round-[r0] attestation only once it has seen the
     prequorum, so this also tells that it is locked at [r0]. *)
  let* () = r0_attestation_injected in
  Log.info "The victim locked at (%d, %d), with no quorum" level r0 ;
  let* _ = Node.wait_for_branch_switch ~level node in
  let* round = fetch_round client in
  if round <> r1 then
    Test.fail "Expected the victim's reproposal at round %d, got %d" r1 round ;
  let* reproposal_payload_hash =
    Operation.Consensus.get_block_payload_hash client
  in
  if not (String.equal reproposal_payload_hash block_payload_hash) then
    Test.fail "The round-%d proposal is not a reproposal" r1 ;
  let* () =
    if prequorum_at_reproposal then
      preattest_with_others ~round:r1 ~block_payload_hash
    else unit
  in
  let* () =
    Lwt.pick
      [
        r1_attestation_forged;
        (let* () = Lwt_unix.sleep (float_of_int (2 * round_duration)) in
         Test.fail "The victim did not sign its (%d, %d) attestation" level r1);
      ]
  in
  if Lwt.is_sleeping held || Lwt.is_sleeping r1_end_of_round then
    Test.fail
      "The signer proxy did not hold the victim's (%d, %d) attestation until \
       the end of round %d"
      level
      r1
      r1 ;
  (* The forged attestation is either injected or discarded in the step that
     handles it, so one of the two events below follows it. *)
  let* outcome =
    Lwt.pick
      [
        (let* () = r1_attestation_injected in
         return `Injected);
        (let* locked_round = r1_attestation_discarded in
         return (`Discarded locked_round));
        (let* () = Lwt_unix.sleep (float_of_int round_duration) in
         Test.fail
           "The victim neither injected nor discarded its (%d, %d) attestation"
           level
           r1);
      ]
  in
  match (prequorum_at_reproposal, outcome) with
  | false, `Injected ->
      Test.fail
        "The victim injected its (%d, %d) attestation without a prequorum at \
         round %d: it is only locked at round %d"
        level
        r1
        r1
        r0
  | false, `Discarded locked_round ->
      Check.((locked_round = Some r0) (option int))
        ~error_msg:"The victim should be locked at round %R, but is at %L" ;
      Log.info "The victim discarded its unbacked (%d, %d) attestation" level r1 ;
      unit
  | true, `Discarded _ ->
      Test.fail
        "The victim discarded its (%d, %d) attestation although it is locked \
         at round %d"
        level
        r1
        r1
  | true, `Injected ->
      Log.info "The victim injected its backed (%d, %d) attestation" level r1 ;
      unit

(* === BLS48-581 (tz7) consensus keys === *)

(* [check_aggregates ~expected client] checks that the attestations of the
   head block are aggregated into one aggregate per BLS scheme, whose
   committees are [expected] (in any order), and that [expected_attestations]
   are not aggregated. *)
let check_aggregates_per_scheme ~expected ~expected_attestations client =
  let* consensus_operations = fetch_consensus_operations client in
  let kind operation =
    JSON.(
      operation |-> "contents" |> as_list |> List.hd |-> "kind" |> as_string)
  in
  let committee operation =
    JSON.(
      operation |-> "contents" |> as_list |> List.hd |-> "metadata"
      |-> "committee" |> as_list)
    |> List.map JSON.(fun json -> json |-> "delegate" |> as_string)
    |> List.sort String.compare
  in
  let found =
    List.filter
      (fun op -> String.equal (kind op) "attestations_aggregate")
      consensus_operations
    |> List.map committee
    |> List.sort (List.compare String.compare)
  in
  let expected =
    List.map
      (fun committee -> public_key_hashes committee |> List.sort String.compare)
      expected
    |> List.sort (List.compare String.compare)
  in
  Check.((found = expected) (list (list string)) ~__LOC__)
    ~error_msg:"Expected aggregates of committees %R, got %L" ;
  check_non_aggregated_consensus_operations
    Attestation
    ~expected:(Some expected_attestations)
    (List.filter
       (fun op ->
         match kind op with
         | "attestation" | "attestation_with_dal" -> true
         | _ -> false)
       consensus_operations) ;
  unit

(* As [simple_attestation_aggregation], with tz7 consensus keys: with
   [~mixed:false], bootstrap1 to bootstrap3 have tz7 consensus keys, whose
   attestations are aggregated into one aggregate; with [~mixed:true],
   bootstrap1 and bootstrap2 have tz4 keys and bootstrap3 and bootstrap4 tz7
   keys, so that blocks have two aggregates, one per scheme. *)
let tz7_attestation_aggregation ?(signer = false) ~mixed ~remote_mode protocol =
  log_step 1 "Initialize a node and a client with tz7 consensus keys allowed" ;
  let consensus_rights_delay = 1 in
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, None))
      ([
         (["blocks_per_cycle"], `Int 4);
         (["nonce_revelation_threshold"], `Int 1);
         (["tz7_consensus_key_enable"], `Bool true);
         (* A BLS48-581 signature takes tens of milliseconds and the baker
            signs one consensus operation at a time: with 1-second blocks,
            the last tz7 attestations may miss the next block. *)
         (["minimal_block_delay"], `String "4");
       ]
       @ abaab_threshold ~abaab:true ~protocol
      |> Protocol.parameters_with_custom_consensus_rights_delay
           ~protocol
           ~consensus_rights_delay)
  in
  let* node, client =
    Client.init_with_protocol
      `Client
      ~protocol
      ~parameter_file
      ()
      ~timestamp:Now
  in
  let* _ = Node.wait_for_level node 1 in
  log_step 2 "Set fresh consensus keys" ;
  let update algo delegate =
    Client.update_fresh_consensus_key ~algo delegate client
  in
  let* keys, expected, expected_attestations =
    if mixed then
      let* b1 = update "bls" bootstrap1 in
      let* b2 = update "bls" bootstrap2 in
      let* b3 = update "bls48" bootstrap3 in
      let* b4 = update "bls48" bootstrap4 in
      return
        ( [b1; b2; b3; b4],
          [[bootstrap1; bootstrap2]; [bootstrap3; bootstrap4]],
          [bootstrap5] )
    else
      let* b1 = update "bls48" bootstrap1 in
      let* b2 = update "bls48" bootstrap2 in
      let* b3 = update "bls48" bootstrap3 in
      return
        ( [b1; b2; b3],
          [[bootstrap1; bootstrap2; bootstrap3]],
          [bootstrap4; bootstrap5] )
  in
  let delegates =
    Account.Bootstrap.keys |> Array.to_list |> List.append keys
    |> List.map (fun (account : Account.key) -> account.Account.alias)
  in
  let* () =
    if signer then (
      log_step 3 "Move the consensus keys to a remote signer" ;
      let* signer = Signer.init ~keys () in
      Lwt_list.iter_s
        (fun (key : Account.key) ->
          Client.import_signer_key
            ~force:true
            ~alias:key.alias
            ~public_key_hash:key.public_key_hash
            ~signer:(Signer.uri signer)
            client)
        keys)
    else unit
  in
  log_step 3 "Bake for until level 10, once the consensus keys are active" ;
  let* () = Client.bake_for_and_wait ~count:9 ~keys:delegates client in
  let* () =
    check_aggregates_per_scheme ~expected ~expected_attestations client
  in
  log_step 4 "Start a baker and wait until level 14" ;
  let* _baker = Agnostic_baker.init ~remote_mode ~delegates node client in
  let* _ = Node.wait_for_level node 14 in
  check_aggregates_per_scheme ~expected ~expected_attestations client

let tz7_attestations_aggregation_with_signer =
  Protocol.register_test
    ~__FILE__
    ~title:"tz7 attestations aggregation with a remote signer"
    ~tags:
      [team; "baker"; "attestation"; "aggregation"; "bls48"; "tz7"; "signer"]
    ~supports:Protocol.(From_protocol (number Alpha))
    ~uses:(fun _protocol ->
      [Constant.octez_agnostic_baker; Constant.octez_signer])
  @@ fun protocol ->
  tz7_attestation_aggregation
    ~signer:true
    ~mixed:true
    ~remote_mode:false
    protocol

let tz7_attestations_aggregation ~mixed ~remote_mode =
  Protocol.register_test
    ~__FILE__
    ~title:
      (sf
         "%s attestations aggregation %s"
         (if mixed then "tz4 and tz7" else "tz7")
         (if remote_mode then "remote node" else "local context"))
    ~tags:
      [
        team;
        "baker";
        "attestation";
        "aggregation";
        "bls48";
        "tz7";
        (if remote_mode then "remote" else "local");
      ]
    ~supports:Protocol.(From_protocol (number Alpha))
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
  @@ fun protocol -> tz7_attestation_aggregation ~mixed ~remote_mode protocol

let register ~protocols =
  attestation_quorum_ignores_wrong_payload protocols ;
  List.iter
    (fun (mixed, remote_mode) ->
      tz7_attestations_aggregation ~mixed ~remote_mode protocols)
    [(false, false); (false, true); (true, false); (true, true)] ;
  tz7_attestations_aggregation_with_signer protocols ;
  check_node_version_check_bypass_test protocols ;
  check_node_version_allowed_test protocols ;
  check_node_version_no_commit_allowed_test protocols ;
  baker_simple_test protocols ;
  baker_reward_test protocols ;
  baker_stresstest protocols ;
  baker_stresstest_apply protocols ;
  bls_baker_test protocols ;
  baker_remote_test protocols ;
  unable_to_reach_node_mempool protocols ;
  stream_is_refreshed_on_timeout protocols ;
  test_reproposal_at_abaab_activation_level protocols ;
  test_abaab_with_small_baker protocols ;
  register_with_abaab ~abaab:false ~protocols ;
  register_with_abaab ~abaab:true ~protocols ;
  baker_shutdown_on_node_shutdown protocols ;
  multi_node_inconsistent_chain_id protocols ;
  multi_node_staggered_crash protocols ;
  multi_node_crash_resilience protocols ;
  preattestation_quorum_no_amplification protocols ;
  attestation_backed_by_prequorum_at_its_round
    ~prequorum_at_reproposal:false
    protocols ;
  attestation_backed_by_prequorum_at_its_round
    ~prequorum_at_reproposal:true
    protocols
