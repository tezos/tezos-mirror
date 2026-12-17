(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Client (manager operation commands of stateful accounts)
   Invocation:   dune exec tezt/tests/main.exe -- --file stateful_cli.ml
   Subject:      The manager operation commands of the client accept a tza
                 source, and sign with the keyring of a stateful account
                 ([--key-name], default [default]) rather than with the key
                 of its address: a tza account runs them, and so does an
                 upgraded tz1 whose [default] key was rotated and whose
                 retired address key was removed from the wallet.
*)

let team = Tag.layer1

let tags = [team; "client"; "stateful"; "tza"; "key_name"]

let burn_cap = ["--burn-cap"; "2"]

let script = "parameter unit; storage unit; code {CDR; NIL operation; PAIR}"

(* Check that the head block holds [ops] manager operation contents whose
   source is [id], all of them applied (a failing operation is included
   too, backtracked or failed, and its fees taken). *)
let check_applied ?(ops = 1) client ~id ~what =
  let* json = Client.RPC.call client @@ RPC.get_chain_block_operations () in
  let contents =
    JSON.(json |=> 3 |> as_list)
    |> List.concat_map (fun op -> JSON.(op |-> "contents" |> as_list))
    |> List.filter (fun c -> JSON.(c |-> "source" |> as_string_opt) = Some id)
  in
  Check.(
    (List.length contents = ops)
      int
      ~__LOC__
      ~error_msg:
        (sf "[%s]: %%L operations of %s in the block, expected %%R" what id)) ;
  List.iter
    (fun c ->
      let status =
        JSON.(c |-> "metadata" |-> "operation_result" |-> "status" |> as_string)
      in
      Check.(
        (status = "applied")
          string
          ~__LOC__
          ~error_msg:(sf "[%s]: operation status %%L, expected %%R" what)))
    contents ;
  unit

(* No baker runs: run [args] with [--wait none], bake, and check that the
   [ops] manager operations of [id] were applied. *)
let run_included ?ops client ~id args =
  let* () =
    Client.spawn_command client (["--wait"; "none"] @ args) |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  check_applied ?ops client ~id ~what:(String.concat " " args)

let run_error client ~msg args =
  Client.spawn_command client (["--wait"; "none"] @ args)
  |> Process.check_error ~msg:(rex msg)

(* A smart contract which is not a managed contract (manager.tz) has no
   implicit manager to sign: [--key-name] cannot apply. *)
let key_name_on_kt1 =
  "Transfer from scripted contract are currently only supported for \
   \"manager\" contract"

(* A sapling contract, and a sapling key [name] with an address. *)
let setup_sapling client protocol ~name =
  let* contract =
    Client.originate_contract
      ~wait:"none"
      ~init:"{}"
      ~alias:("sapling_" ^ name)
      ~amount:Tez.zero
      ~burn_cap:(Tez.of_int 10)
      ~src:Constant.bootstrap1.alias
      ~prg:
        (sf
           "./src/%s/lib_protocol/test/integration/michelson/contracts/sapling_contract.tz"
           (Protocol.directory protocol))
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* (_ : string list) =
    Client.sapling_gen_key ~name ~unencrypted:true client
  in
  let* () =
    Client.sapling_use_key ~sapling_key:name ~contract ~memo_size:8 client
  in
  let* address, _ = Client.sapling_gen_address ~name client in
  return (contract, address)

let sapling_shield ?(args = []) client ~id ~src ~dst ~contract =
  run_included
    client
    ~id
    (["sapling"; "shield"; "10"; "from"; src; "to"; dst; "using"; contract]
    @ burn_cap @ args)

let output client args =
  Client.spawn_command client args |> Process.check_and_read_stdout

let import_fresh_key client alias =
  let key =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias
  in
  let* () = Client.import_secret_key client key.secret_key ~alias in
  return key

let setup protocol =
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Constants_test))
      [(["delegate_parameters_activation_delay"], `Int 0)]
  in
  Client.init_with_protocol ~parameter_file `Client ~protocol ()

let originate_fa12 client protocol =
  let* _alias, fa12 =
    Fa12.originate_fa12
      ~src:Constant.bootstrap1.alias
      ~admin:Constant.bootstrap1
      ~fa12_script:Fa12.fa12_reference
      client
      protocol
  in
  let* () = Client.bake_for_and_wait client in
  return fa12

let fa12_approve ?(args = []) client ~id ~fa12 ~src ~spender =
  run_included
    client
    ~id
    ([
       "from";
       "fa1.2";
       "contract";
       fa12;
       "as";
       src;
       "approve";
       "10";
       "from";
       spender;
     ]
    @ burn_cap @ args)

let deploy_multisig ?(args = []) client ~id ~alias ~src =
  run_included
    client
    ~id
    ([
       "deploy";
       "multisig";
       alias;
       "transferring";
       "10";
       "from";
       src;
       "with";
       "threshold";
       "1";
       "on";
       "public";
       "keys";
       Constant.bootstrap2.alias;
     ]
    @ burn_cap @ args)

let originate ?(args = []) client ~id ~alias ~src =
  run_included
    client
    ~id
    (["originate"; "contract"; alias; "transferring"; "0"; "from"; src]
    @ ["running"; script; "--init"; "Unit"]
    @ burn_cap @ args)

let register_constant ?(args = []) client ~id ~src value =
  run_included
    client
    ~id
    (["register"; "global"; "constant"; value; "from"; src] @ burn_cap @ args)

(* [args] is [set <limit> <src> ...] or [unset <src> ...]. The protocol
   refuses a deposits limit (automated staking is off) at simulation,
   before signing: these cases only show that the signing key of the
   source is resolved (the address key of a rotated account is not). *)
let deposits_limit_refused client args =
  let args =
    match args with
    | "set" :: limit :: src :: rest ->
        ["set"; "deposits"; "limit"; "for"; src; "to"; limit] @ rest
    | "unset" :: src :: rest ->
        ["unset"; "deposits"; "limit"; "for"; src] @ rest
    | _ -> Test.fail "deposits_limit_refused: unexpected arguments"
  in
  Client.spawn_command client (["--wait"; "none"] @ args)
  |> Process.check_error
       ~msg:(rex "Cannot set a deposits limit when automated staking off")

let sign_multisig client msig =
  let* signature =
    output
      client
      [
        "sign";
        "multisig";
        "transaction";
        "on";
        msig;
        "transferring";
        "1";
        "to";
        Constant.bootstrap3.alias;
        "using";
        "secret";
        "key";
        Constant.bootstrap2.alias;
      ]
  in
  return (String.trim signature)

let call_multisig msig ~src signature =
  [
    "from";
    "multisig";
    "contract";
    msig;
    "transfer";
    "1";
    "to";
    Constant.bootstrap3.alias;
    "on";
    "behalf";
    "of";
    src;
    "with";
    "signatures";
    signature;
  ]
  @ burn_cap

let stake_unstake_finalize client ~id ~src =
  let* () = run_included client ~id ["stake"; "100"; "for"; src] in
  let* () = run_included client ~id ["unstake"; "50"; "for"; src] in
  run_included client ~id ["finalize"; "unstake"; "for"; src]

let test_tza_manager_commands =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful cli: a tza account runs the manager operation commands"
    ~tags:(tags @ ["originate"; "stake"; "tickets"; "fa12"; "multisig"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let* (_ : Account.key) = import_fresh_key client "k1" in
  Log.info "bootstrap2 accepts external stake" ;
  let* () =
    run_included
      client
      ~id:Constant.bootstrap2.public_key_hash
      [
        "set";
        "delegate";
        "parameters";
        "for";
        Constant.bootstrap2.alias;
        "--limit-of-staking-over-baking";
        "5";
        "--edge-of-baking-over-staking";
        "0.5";
      ]
  in
  Log.info "Create the tza account acct" ;
  let* (_ : string) =
    Client.gen_keys ~alias:"ek_tza" ~sig_alg:"slhdsa" client
  in
  let* out =
    output
      client
      [
        "compute";
        "tza";
        "address";
        "from";
        "keys";
        "default=k1";
        "rescue_key=ek_tza";
        "--salt";
        "07";
      ]
  in
  let tza =
    match out =~* rex "tza address: (tza\\w+)" with
    | Some address -> address
    | None -> Test.fail "no tza address in %S" out
  in
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 1000)
      ~giver:Constant.bootstrap1.alias
      ~receiver:tza
      ~burn_cap:Tez.one
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* () =
    run_included
      client
      ~id:tza
      ([
         "init";
         "tza";
         "account";
         "acct";
         "with";
         "keys";
         "default=k1";
         "rescue_key=ek_tza";
         "--salt";
         "07";
       ]
      @ burn_cap)
  in
  let src = "acct" in
  Log.info "originate contract" ;
  let* () = originate client ~id:tza ~alias:"c_tza" ~src in
  Log.info "register global constant" ;
  let* () = register_constant client ~id:tza ~src "999" in
  Log.info "increase the paid storage" ;
  let* () =
    run_included
      client
      ~id:tza
      (["increase"; "the"; "paid"; "storage"; "of"; "c_tza"; "by"; "10"]
      @ ["bytes"; "from"; src] @ burn_cap)
  in
  Log.info "set delegate, then stake, unstake, finalize unstake" ;
  let* () =
    run_included
      client
      ~id:tza
      ["set"; "delegate"; "for"; src; "to"; Constant.bootstrap2.alias]
  in
  (* The staking parameters of bootstrap2 are active from the next cycle. *)
  let* () = Client.bake_for_and_wait ~count:12 client in
  let* () = stake_unstake_finalize client ~id:tza ~src in
  Log.info "transfer tickets" ;
  let* _alias, ticketer =
    Client.originate_contract_at
      ~amount:Tez.zero
      ~src:Constant.bootstrap1.alias
      ~init:"Unit"
      ~burn_cap:Tez.one
      client
      ["mini_scenarios"; "tickets_send"]
      protocol
  in
  let* () = Client.bake_for_and_wait client in
  let* () =
    Client.transfer
      ~burn_cap:Tez.one
      ~amount:Tez.zero
      ~giver:Constant.bootstrap1.alias
      ~receiver:ticketer
      ~arg:(sf "Pair %S 1" tza)
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* () =
    run_included
      client
      ~id:tza
      ([
         "transfer";
         "1";
         "tickets";
         "from";
         src;
         "to";
         Constant.bootstrap2.alias;
         "with";
         "entrypoint";
         "default";
         "and";
         "contents";
         "\"Ticket\"";
         "and";
         "type";
         "string";
         "and";
         "ticketer";
         ticketer;
       ]
      @ burn_cap)
  in
  Log.info "FA1.2 approve" ;
  let* fa12 = originate_fa12 client protocol in
  let* () =
    fa12_approve
      client
      ~id:tza
      ~fa12
      ~src
      ~spender:Constant.bootstrap3.public_key_hash
  in
  Log.info "A tza account is the payer of a script run and of an FA1.2 view" ;
  let* (_ : string) =
    output
      client
      [
        "run";
        "script";
        script;
        "on";
        "storage";
        "Unit";
        "and";
        "input";
        "Unit";
        "--payer";
        src;
      ]
  in
  let* (_ : string) =
    output
      client
      [
        "from";
        "fa1.2";
        "contract";
        fa12;
        "get";
        "balance";
        "for";
        Constant.bootstrap1.alias;
        "--payer";
        src;
      ]
  in
  Log.info "A tza source of the stresstest is ignored, without crashing" ;
  let* stresstest =
    Client.spawn_stresstest
      ~source_pkhs:[tza; Constant.bootstrap3.public_key_hash]
      ~transfers:1
      client
  in
  let* err = Process.check_and_read_stderr stresstest in
  Check.(
    (err =~ rex "tza accounts are not supported by the stresstest")
      ~error_msg:"expected the tza source to be ignored: %L") ;
  Log.info "An FA1.2 transfer from a smart contract is refused" ;
  let* () =
    run_error
      client
      ~msg:"c_tza"
      ([
         "from";
         "fa1.2";
         "contract";
         fa12;
         "transfer";
         "1";
         "from";
         "c_tza";
         "to";
         Constant.bootstrap2.alias;
         "--as";
         src;
       ]
      @ burn_cap)
  in
  Log.info "deploy multisig" ;
  let* () = deploy_multisig client ~id:tza ~alias:"msig_tza" ~src in
  Log.info "stez deposit and redeem: refused by the protocol for a tza" ;
  (* The client accepts the tza source and resolves its key; the protocol
     refuses a tza account as a holder of sTEZ (so a tza has no sTEZ to
     redeem). *)
  let* () =
    run_error
      client
      ~msg:"cannot be used as\\s+clst_holder"
      ["stez"; "deposit"; "10"; "for"; src]
  in
  let* () =
    run_error
      client
      ~msg:"Balance of contract tza\\w+ too low"
      ["stez"; "redeem"; "5"; "for"; src]
  in
  Log.info "sapling shield and submit" ;
  let* contract, address = setup_sapling client protocol ~name:"bob" in
  let* () = sapling_shield client ~id:tza ~src ~dst:address ~contract in
  let file = Temp.file "sapling_tx" in
  let* () =
    Client.sapling_forge_transaction
      ~qty:Tez.one
      ~src_sap:"bob"
      ~dst_sap:address
      ~sapling_contract:contract
      ~file
      client
  in
  let* () =
    run_included
      client
      ~id:tza
      (["sapling"; "submit"; file; "from"; src; "using"; contract] @ burn_cap)
  in
  Log.info "A key alias takes precedence over a contract alias of the same name" ;
  let b4 = Constant.bootstrap4 in
  let* () =
    Client.spawn_command
      client
      ["remember"; "contract"; b4.alias; tza; "--force"]
    |> Process.check
  in
  let* () =
    register_constant client ~id:b4.public_key_hash ~src:b4.alias "1001"
  in
  let* () =
    originate client ~id:b4.public_key_hash ~alias:"c_b4" ~src:b4.alias
  in
  Log.info "A source given as file:<path>" ;
  let path = Temp.file "source_pkh" in
  let* () =
    Lwt_io.with_file ~mode:Output path (fun oc ->
        Lwt_io.write oc b4.public_key_hash)
  in
  let* () =
    register_constant client ~id:b4.public_key_hash ~src:("file:" ^ path) "1002"
  in
  Log.info "--key-name is refused with a smart-contract source not managed" ;
  let key_name = ["--key-name"; "default"] in
  let* () =
    run_error
      client
      ~msg:key_name_on_kt1
      (["transfer"; "1"; "from"; "c_tza"; "to"; src] @ key_name)
  in
  let* () =
    run_error
      client
      ~msg:key_name_on_kt1
      (["set"; "delegate"; "for"; "c_tza"; "to"; Constant.bootstrap2.alias]
      @ key_name)
  in
  let* () =
    run_error
      client
      ~msg:key_name_on_kt1
      (["withdraw"; "delegate"; "from"; "c_tza"] @ key_name)
  in
  run_error
    client
    ~msg:key_name_on_kt1
    ([
       "multiple";
       "transfers";
       "from";
       "c_tza";
       "using";
       sf {|[{"destination": "%s", "amount": "1"}]|} tza;
     ]
    @ key_name)

let test_rotated_upgraded_account =
  Protocol.register_test
    ~__FILE__
    ~title:
      "stateful cli: an upgraded account whose address key is retired runs the \
       manager operation commands"
    ~tags:
      (tags
      @ ["rotation"; "originate"; "delegate"; "sc_rollup"; "multisig"; "fa12"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let account = Constant.bootstrap5 in
  let pkh = account.public_key_hash in
  Log.info "Upgrade %s, rotate its default key, forget its address key" pkh ;
  let* (_ : string) = Client.gen_keys ~alias:"ek5" ~sig_alg:"slhdsa" client in
  let* () =
    run_included
      client
      ~id:pkh
      ([
         "upgrade";
         account.alias;
         "to";
         "stateful";
         "account";
         "with";
         "rescue";
         "key";
         "ek5";
       ]
      @ burn_cap @ ["--yes"])
  in
  let* rot = import_fresh_key client "rot" in
  let* alt = import_fresh_key client "alt" in
  let* () =
    run_included
      client
      ~id:pkh
      ([
         "set";
         "keys";
         "for";
         account.alias;
         "to";
         "default=" ^ rot.public_key_hash;
         "alt=" ^ alt.public_key_hash;
       ]
      @ burn_cap)
  in
  let* () =
    Client.spawn_command client ["forget"; "address"; account.alias; "--force"]
    |> Process.check
  in
  (* The retired key is gone: the source is given by its address. *)
  let src = pkh in
  let* fa12 = originate_fa12 client protocol in
  Log.info "originate contract" ;
  let* () = originate client ~id:pkh ~alias:"c_b5" ~src in
  Log.info "register global constant" ;
  let* () = register_constant client ~id:pkh ~src "998" in
  Log.info "set and unset deposits limit" ;
  let* () = deposits_limit_refused client ["set"; "100000"; src] in
  let* () = deposits_limit_refused client ["unset"; src] in
  Log.info "A delegate cannot withdraw its delegation" ;
  let* () =
    run_error
      client
      ~msg:"Delegate deletion is forbidden"
      ["withdraw"; "delegate"; "from"; src]
  in
  Log.info "stake, unstake, finalize unstake" ;
  let* () = stake_unstake_finalize client ~id:pkh ~src in
  Log.info "send smart rollup message" ;
  let* () =
    run_included
      client
      ~id:pkh
      ["send"; "smart"; "rollup"; "message"; "text:[\"hello\"]"; "from"; src]
  in
  Log.info "deploy and call a multisig" ;
  let* () = deploy_multisig client ~id:pkh ~alias:"msig_b5" ~src in
  let* signature = sign_multisig client "msig_b5" in
  let* () =
    run_included client ~id:pkh (call_multisig "msig_b5" ~src signature)
  in
  Log.info "FA1.2 approve" ;
  let* () =
    fa12_approve client ~id:pkh ~fa12 ~src ~spender:Constant.bootstrap4.alias
  in
  Log.info "Without the secret key of default, sign with --key-name alt" ;
  let* () =
    Client.spawn_command client ["forget"; "address"; "rot"; "--force"]
    |> Process.check
  in
  let* () =
    Client.spawn_command
      client
      (["--wait"; "none"; "register"; "global"; "constant"; "997"; "from"; src]
      @ burn_cap)
    |> Process.check_error
  in
  let key_name = ["--key-name"; "alt"] in
  Log.info
    "A managed contract (manager.tz) whose manager is %s is operated with \
     --key-name alt"
    pkh ;
  let* managed, _ =
    Client.originate_contract_at
      ~wait:"none"
      ~alias:"managed_b5"
      ~init:(sf {|"%s"|} pkh)
      ~amount:(Tez.of_int 100)
      ~src:Constant.bootstrap1.alias
      ~burn_cap:Tez.one
      client
      ["entrypoints"; "manager"]
      protocol
  in
  let* () = Client.bake_for_and_wait client in
  (* The manager signs, with its keyring: [default] (rot) is not in the
     wallet any more. *)
  let* () =
    Client.spawn_command
      client
      ([
         "--wait";
         "none";
         "transfer";
         "1";
         "from";
         managed;
         "to";
         Constant.bootstrap3.alias;
       ]
      @ burn_cap)
    |> Process.check_error
  in
  let* () =
    run_included
      client
      ~id:pkh
      (["transfer"; "1"; "from"; managed; "to"; Constant.bootstrap3.alias]
      @ burn_cap @ key_name)
  in
  let* () =
    run_included
      client
      ~id:pkh
      (["set"; "delegate"; "for"; managed; "to"; Constant.bootstrap2.alias]
      @ key_name)
  in
  let* () =
    run_included
      client
      ~id:pkh
      (["withdraw"; "delegate"; "from"; managed] @ key_name)
  in
  let* () =
    run_included
      client
      ~id:pkh
      ([
         "multiple";
         "transfers";
         "from";
         managed;
         "using";
         sf
           {|[{"destination": "%s", "amount": "1"}]|}
           Constant.bootstrap3.public_key_hash;
       ]
      @ burn_cap @ key_name)
  in
  let* () = register_constant ~args:key_name client ~id:pkh ~src "997" in
  let* () = originate ~args:key_name client ~id:pkh ~alias:"c_alt" ~src in
  let* () = deposits_limit_refused client (["set"; "200000"; src] @ key_name) in
  let* () =
    run_included
      client
      ~id:pkh
      (["send"; "smart"; "rollup"; "message"; "text:[\"alt\"]"; "from"; src]
      @ key_name)
  in
  let* () =
    run_included client ~id:pkh (["stake"; "10"; "for"; src] @ key_name)
  in
  let* () = deposits_limit_refused client (["unset"; src] @ key_name) in
  let* ck = import_fresh_key client "ck" in
  let* () =
    run_included
      client
      ~id:pkh
      (["set"; "consensus"; "key"; "for"; src; "to"; ck.alias] @ key_name)
  in
  let* () =
    fa12_approve
      ~args:key_name
      client
      ~id:pkh
      ~fa12
      ~src
      ~spender:Constant.bootstrap1.alias
  in
  let* () =
    deploy_multisig ~args:key_name client ~id:pkh ~alias:"msig_alt" ~src
  in
  let* signature = sign_multisig client "msig_alt" in
  let* () =
    run_included
      client
      ~id:pkh
      (call_multisig "msig_alt" ~src signature @ key_name)
  in
  Log.info "sapling shield and unshield with --key-name" ;
  let* contract, address = setup_sapling client protocol ~name:"carol" in
  let* () =
    sapling_shield ~args:key_name client ~id:pkh ~src ~dst:address ~contract
  in
  let* () =
    run_included
      client
      ~id:pkh
      (["sapling"; "unshield"; "1"; "from"; "carol"; "to"; src; "using"]
      @ [contract] @ burn_cap @ key_name)
  in
  Log.info
    "An account which is not a delegate registers as one, signing with \
     --key-name alt while its address key is not in the wallet" ;
  (* A delegate's [default] key must be the key of its address: the keyring
     keeps it, but the operation is signed by [alt]. *)
  let* nd = import_fresh_key client "nd" in
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 10_000)
      ~giver:Constant.bootstrap1.alias
      ~receiver:nd.alias
      ~burn_cap:Tez.one
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* () =
    run_included
      client
      ~id:nd.public_key_hash
      ["reveal"; "key"; "for"; nd.alias]
  in
  let* (_ : string) = Client.gen_keys ~alias:"ek_nd" ~sig_alg:"slhdsa" client in
  let* () =
    run_included
      client
      ~id:nd.public_key_hash
      ([
         "upgrade";
         nd.alias;
         "to";
         "stateful";
         "account";
         "with";
         "rescue";
         "key";
         "ek_nd";
       ]
      @ burn_cap @ ["--yes"])
  in
  let* () =
    run_included
      client
      ~id:nd.public_key_hash
      ([
         "set";
         "keys";
         "for";
         nd.alias;
         "to";
         "default=" ^ nd.public_key_hash;
         "alt=" ^ alt.public_key_hash;
       ]
      @ burn_cap)
  in
  let* () =
    Client.spawn_command client ["forget"; "address"; nd.alias; "--force"]
    |> Process.check
  in
  run_included
    client
    ~id:nd.public_key_hash
    (["register"; "key"; nd.public_key_hash; "as"; "delegate"] @ key_name)

(* A delegate upgraded to a stateful account, whose [default] key was
   rotated and whose address key and [default] key are not in the wallet,
   votes with the key named by [--key-name]. Voting periods last one cycle,
   so that the delegate, which does not bake, still has voting rights in
   the exploration period. *)
let test_votes_with_key_name =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful cli: a stateful delegate votes with --key-name"
    ~tags:(tags @ ["voting"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Constants_test))
      [(["cycles_per_voting_period"], `Int 1)]
  in
  let* _node, client =
    Client.init_with_protocol ~parameter_file `Client ~protocol ()
  in
  let account = Constant.bootstrap5 in
  let pkh = account.public_key_hash in
  let* (_ : string) = Client.gen_keys ~alias:"ek5" ~sig_alg:"slhdsa" client in
  let* () =
    run_included
      client
      ~id:pkh
      ([
         "upgrade";
         account.alias;
         "to";
         "stateful";
         "account";
         "with";
         "rescue";
         "key";
         "ek5";
       ]
      @ burn_cap @ ["--yes"])
  in
  let* rot = import_fresh_key client "rot" in
  let* alt = import_fresh_key client "alt" in
  let* () =
    run_included
      client
      ~id:pkh
      ([
         "set";
         "keys";
         "for";
         account.alias;
         "to";
         "default=" ^ rot.public_key_hash;
         "alt=" ^ alt.public_key_hash;
       ]
      @ burn_cap)
  in
  let* () =
    Lwt_list.iter_s
      (fun alias ->
        Client.spawn_command client ["forget"; "address"; alias; "--force"]
        |> Process.check)
      [account.alias; "rot"]
  in
  let src = pkh in
  let key_name = ["--key-name"; "alt"] in
  Log.info "submit a proposal, then a ballot, with --key-name alt" ;
  let proposal = Protocol.demo_counter_hash in
  let submit args =
    Client.spawn_command
      client
      ([
         "--wait"; "none"; "submit"; "proposals"; "for"; src; proposal; "--force";
       ]
      @ args)
  in
  (* [default] is not in the wallet. *)
  let* () = submit [] |> Process.check_error in
  let* () = submit key_name |> Process.check in
  let* () = Client.bake_for_and_wait client in
  let* proposals =
    Client.RPC.call client @@ RPC.get_chain_block_votes_proposals ()
  in
  let proposals =
    JSON.as_list proposals |> List.map (fun p -> JSON.(p |=> 0 |> as_string))
  in
  Check.((proposals = [proposal]) (list string))
    ~error_msg:"the proposals are %L, expected %R" ;
  Log.info "and votes on it with --key-name alt" ;
  let rec bake_until_exploration () =
    let* period =
      Client.RPC.call client @@ RPC.get_chain_block_votes_current_period ()
    in
    if JSON.(period |-> "voting_period" |-> "kind" |> as_string) = "exploration"
    then unit
    else
      let* () = Client.bake_for_and_wait client in
      bake_until_exploration ()
  in
  let* () = bake_until_exploration () in
  let ballot args =
    Client.spawn_command
      client
      (["--wait"; "none"; "submit"; "ballot"; "for"; src; proposal; "yea"]
      @ args)
  in
  let* () = ballot [] |> Process.check_error in
  let* () = ballot key_name |> Process.check in
  let* () = Client.bake_for_and_wait client in
  let* ballots =
    Client.RPC.call client @@ RPC.get_chain_block_votes_ballot_list ()
  in
  let ballots =
    JSON.as_list ballots
    |> List.map (fun b ->
           JSON.(b |-> "pkh" |> as_string, b |-> "ballot" |> as_string))
  in
  Check.((ballots = [(pkh, "yay")]) (list (tuple2 string string)))
    ~error_msg:"the ballots are %L, expected %R" ;
  unit

(* The source of the keyring commands resolves key aliases first: a
   contract alias of the same name (here, of a tza account) does not shadow
   it, so that the commands do not act on another account. *)
let test_alias_collision =
  Protocol.register_test
    ~__FILE__
    ~title:
      "stateful cli: a contract alias does not shadow a key alias in keyring \
       commands"
    ~tags:(tags @ ["alias"; "rescue_key"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let account = Constant.bootstrap4 in
  let pkh = account.public_key_hash in
  let* (_ : string) = Client.gen_keys ~alias:"ek4" ~sig_alg:"slhdsa" client in
  let* () =
    run_included
      client
      ~id:pkh
      (["upgrade"; account.alias; "to"; "stateful"; "account"; "with"]
      @ ["rescue"; "key"; "ek4"] @ burn_cap @ ["--yes"])
  in
  let* out =
    Client.spawn_command
      client
      [
        "compute";
        "tza";
        "address";
        "from";
        "keys";
        "default=" ^ Constant.bootstrap1.alias;
        "rescue_key=ek4";
        "--salt";
        "02";
      ]
    |> Process.check_and_read_stdout
  in
  let tza =
    match out =~* rex "tza address: (tza\\w+)" with
    | Some tza -> tza
    | None -> Test.fail "no tza address in %S" out
  in
  let* () =
    Client.spawn_command client ["remember"; "contract"; account.alias; tza]
    |> Process.check
  in
  let* listed =
    Client.spawn_command client ["list"; "keys"; "for"; account.alias]
    |> Process.check_and_read_stdout
  in
  Check.(
    (listed =~ rex ("Source " ^ pkh))
      ~error_msg:"[list keys for] resolved another account: %L") ;
  Log.info "key: and contract: designate the key and the contract alias" ;
  let* listed =
    Client.spawn_command client ["list"; "keys"; "for"; "key:" ^ account.alias]
    |> Process.check_and_read_stdout
  in
  Check.(
    (listed =~ rex ("Source " ^ pkh))
      ~error_msg:"[key:] resolved another account: %L") ;
  (* The tza account is not committed: it has no keyring. *)
  let* () =
    Client.spawn_command
      client
      ["list"; "keys"; "for"; "contract:" ^ account.alias]
    |> Process.check_error ~msg:(rex ("Source " ^ tza ^ " is not a stateful"))
  in
  let tza_file = Temp.file "tza_address" in
  let* () =
    Lwt_io.with_file ~mode:Output tza_file (fun oc -> Lwt_io.write_line oc tza)
  in
  let* () =
    Client.spawn_command client ["list"; "keys"; "for"; "file:" ^ tza_file]
    |> Process.check_error ~msg:(rex ("Source " ^ tza ^ " is not a stateful"))
  in
  Log.info "init tza account refuses an alias which is a key alias" ;
  let* () =
    Client.spawn_command
      client
      ([
         "--wait";
         "none";
         "init";
         "tza";
         "account";
         Constant.bootstrap3.alias;
         "with";
         "keys";
         "default=" ^ Constant.bootstrap1.alias;
         "rescue_key=ek4";
         "--salt";
         "02";
       ]
      @ burn_cap)
    |> Process.check_error
         ~msg:
           (rex ("A key alias named " ^ Constant.bootstrap3.alias ^ " exists"))
  in
  unit

(* An upgraded account whose keyring holds an SLH-DSA key signs a transfer
   with it ([--key-name]): the client signs the keys of the schemes which
   signature version 3 does not support with version 4. *)
let test_slhdsa_key_name =
  Protocol.register_test
    ~__FILE__
    ~title:
      "stateful cli: an upgraded account signs a transfer with an SLH-DSA key \
       of its keyring"
    ~tags:(tags @ ["slhdsa"; "transfer"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let account = Constant.bootstrap5 in
  let pkh = account.public_key_hash in
  Log.info "Upgrade %s, add an SLH-DSA key slh to its keyring" pkh ;
  let* (_ : string) = Client.gen_keys ~alias:"ek5" ~sig_alg:"slhdsa" client in
  let* () =
    run_included
      client
      ~id:pkh
      (["upgrade"; account.alias; "to"; "stateful"; "account"; "with"]
      @ ["rescue"; "key"; "ek5"] @ burn_cap @ ["--yes"])
  in
  let* () =
    Client.spawn_command client ["gen"; "keys"; "slh"; "--sig"; "slhdsa"]
    |> Process.check
  in
  let* slh = Client.show_address ~alias:"slh" client in
  Check.(
    (slh.public_key_hash =~ rex "^tz6")
      ~error_msg:"expected an SLH-DSA key hash, got %L") ;
  let* () =
    run_included
      client
      ~id:pkh
      (["set"; "keys"; "for"; account.alias; "to"]
      @ ["default=" ^ pkh; "slh=" ^ slh.public_key_hash]
      @ burn_cap)
  in
  Log.info "Transfer signed with --key-name slh" ;
  let* balance =
    Client.get_balance_for ~account:Constant.bootstrap2.alias client
  in
  let* () =
    run_included
      client
      ~id:pkh
      (["transfer"; "3"; "from"; account.alias; "to"]
      @ [Constant.bootstrap2.alias; "--key-name"; "slh"]
      @ burn_cap)
  in
  let* balance' =
    Client.get_balance_for ~account:Constant.bootstrap2.alias client
  in
  Check.(
    (Tez.to_mutez balance' = Tez.to_mutez balance + 3_000_000)
      int
      ~__LOC__
      ~error_msg:"the balance of the receiver is %L, expected %R") ;
  unit

(* An account whose key is not revealed upgrades in one command: the client
   adds a Reveal to the batch, before the call to the upgrader. With a given
   fee, it does not, and the command fails. *)
let test_upgrade_unrevealed =
  Protocol.register_test
    ~__FILE__
    ~title:
      "stateful cli: an account whose key is not revealed upgrades in one \
       command"
    ~tags:(tags @ ["upgrade"; "reveal"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let* fresh = import_fresh_key client "fresh" in
  let pkh = fresh.public_key_hash in
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 100)
      ~giver:Constant.bootstrap1.alias
      ~receiver:fresh.alias
      ~burn_cap:Tez.one
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* manager_key =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_contract_manager_key ~id:pkh ()
  in
  Check.(
    (JSON.is_null manager_key = true)
      bool
      ~__LOC__
      ~error_msg:"the key of the fresh account is revealed") ;
  let* (_ : string) =
    Client.gen_keys ~alias:"ek_fresh" ~sig_alg:"slhdsa" client
  in
  Log.info "With a fee, the client does not add the Reveal" ;
  let* () =
    run_error
      client
      ~msg:"Requested operation requires to perform a public key revelation"
      (["upgrade"; fresh.alias; "to"; "stateful"; "account"; "with"]
      @ ["rescue"; "key"; "ek_fresh"; "--fee"; "1"]
      @ burn_cap @ ["--yes"])
  in
  Log.info "Upgrade %s, whose key is not revealed" pkh ;
  let* () =
    run_included
      client
      ~ops:2
      ~id:pkh
      (["upgrade"; fresh.alias; "to"; "stateful"; "account"; "with"]
      @ ["rescue"; "key"; "ek_fresh"]
      @ burn_cap @ ["--yes"])
  in
  let* json = Client.RPC.call client @@ RPC.get_chain_block_operations () in
  let kinds =
    JSON.(json |=> 3 |> as_list)
    |> List.concat_map (fun op -> JSON.(op |-> "contents" |> as_list))
    |> List.filter (fun c -> JSON.(c |-> "source" |> as_string_opt) = Some pkh)
    |> List.map (fun c -> JSON.(c |-> "kind" |> as_string))
  in
  Check.(
    (kinds = ["reveal"; "transaction"])
      (list string)
      ~__LOC__
      ~error_msg:"the operation of the upgrade holds %L, expected %R") ;
  let* keys = output client ["list"; "keys"; "for"; fresh.alias] in
  List.iter
    (fun name ->
      Check.(
        (keys =~ rex name)
          ~error_msg:"[list keys for] prints %L, expected a key named %R"))
    ["default"; "rescue_key"] ;
  unit

(* [upgrade] prints the acknowledgment statement and asks on stdin whether to
   sign it: no answer or a no injects nothing, [--yes] skips the question. *)
let test_upgrade_question =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful cli: upgrade shows the acknowledgment and asks to sign it"
    ~tags:(tags @ ["upgrade"; "acknowledgment"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let account = Constant.bootstrap2 in
  let pkh = account.public_key_hash in
  let* (_ : string) = Client.gen_keys ~alias:"ek_q" ~sig_alg:"slhdsa" client in
  let upgrade_of alias =
    ["upgrade"; alias; "to"; "stateful"; "account"]
    @ ["with"; "rescue"; "key"; "ek_q"]
    @ burn_cap
  in
  let upgrade = upgrade_of account.alias in
  let spawn ?(alias = account.alias) ?(args = []) input =
    let process, stdin =
      Client.spawn_command_with_stdin
        client
        (["--wait"; "none"] @ upgrade_of alias @ args)
    in
    let* () = Lwt_io.write stdin input in
    let* () = Lwt_io.close stdin in
    return process
  in
  let statement = "Acknowledgment statement: Tezos: upgrade account " ^ pkh in
  Log.info "Without the secret key in the wallet, it fails before the question" ;
  let watch_only =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"watch_only_q"
  in
  let* () =
    Client.add_address
      client
      ~alias:watch_only.alias
      ~src:watch_only.public_key_hash
  in
  let* process = spawn ~alias:watch_only.alias "" in
  let* () =
    Process.check_error ~msg:(rex "Unknown (secret|public) key") process
  in
  Log.info "Without an answer on stdin, the upgrade fails" ;
  let* process = spawn "" in
  let* () = Process.check_error ~msg:(rex "pass --yes") process in
  Log.info "With a no, the upgrade is canceled" ;
  let* process = spawn "n\n" in
  let* () = Process.check_error ~msg:(rex "upgrade canceled") process in
  Log.info "With --yes, no question is asked, the statement is printed" ;
  let* process = spawn ~args:["--yes"; "--dry-run"] "" in
  let* out = Process.check_and_read_stdout process in
  Check.(
    (out =~ rex statement) ~error_msg:"[upgrade --yes] prints %L, expected %R") ;
  Check.(
    (out =~! rex "\\(y/N\\)") ~error_msg:"[upgrade --yes] asks the question: %L") ;
  let* () = Client.bake_for_and_wait client in
  let* () = check_applied ~ops:0 client ~id:pkh ~what:"no upgrade" in
  Log.info "An unknown answer asks again; a yes upgrades" ;
  let* process = spawn "maybe\ny\n" in
  let* out = Process.check_and_read_stdout process in
  Check.((out =~ rex statement) ~error_msg:"[upgrade] prints %L, expected %R") ;
  let* () = Client.bake_for_and_wait client in
  let* () = check_applied client ~id:pkh ~what:(String.concat " " upgrade) in
  let* keys = output client ["list"; "keys"; "for"; account.alias] in
  Check.(
    (keys =~ rex "rescue_key")
      ~error_msg:"[list keys for] prints %L, expected a key named %R") ;
  Log.info "A stateful account fails before the question" ;
  let* process = spawn "" in
  let* () =
    Process.check_error ~msg:(rex "is a stateful account already") process
  in
  unit

let register ~protocols =
  test_tza_manager_commands protocols ;
  test_rotated_upgraded_account protocols ;
  test_votes_with_key_name protocols ;
  test_alias_collision protocols ;
  test_slhdsa_key_name protocols ;
  test_upgrade_unrevealed protocols ;
  test_upgrade_question protocols
