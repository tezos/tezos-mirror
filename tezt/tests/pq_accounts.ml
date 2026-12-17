(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Protocol, client (post-quantum accounts)
   Invocation:   dune exec tezt/tests/main.exe -- --file pq_accounts.ml
   Subject:      End-to-end flow: an implicit account upgrades in place to
                 a stateful account with an SLH-DSA rescue key, which never
                 signs and which only [set keys] replaces.
*)

let team = Tag.layer1

let seed c =
  String.concat "" (List.init 32 (fun _ -> Printf.sprintf "%02x" (Char.code c)))

let rescue_key client account =
  let* json =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_contract_rescue_key ~id:account ()
  in
  return (JSON.as_string json)

(* No baker runs: operations are baked with [bake_for_and_wait]. *)
let client_command client args =
  Client.spawn_command client (["--wait"; "none"] @ args) |> Process.check

let client_output client args =
  Client.spawn_command client args |> Process.check_and_read_stdout

(* Run a client command which prompts for a password [prompts] times. *)
let client_command_with_password client ~password ~prompts args =
  let process, stdin =
    Client.spawn_command_with_stdin client (["--wait"; "none"] @ args)
  in
  let* () =
    Lwt_list.iter_s
      (fun () -> Lwt_io.write_line stdin password)
      (List.init prompts (fun _ -> ()))
  in
  let* () = Lwt_io.close stdin in
  Process.check process

let test_pq_accounts =
  Protocol.register_test
    ~__FILE__
    ~title:"post-quantum accounts: rescue keys"
    ~tags:[team; "client"; "rescue_key"; "slhdsa"]
    ~supports:(Protocol.From_protocol 026)
  @@ fun protocol ->
  let* _node, client =
    Client.init_with_protocol
      ~parameter_file:
        (Protocol.parameter_file ~constants:Constants_test protocol)
      `Client
      ~protocol
      ()
  in
  let bootstrap1 = Constant.bootstrap1 in
  (* A block of Alpha before bootstrap1 is a stateful account. *)
  let* () = Client.bake_for_and_wait client in
  Log.info "A rescue key must be an SLH-DSA key" ;
  let upgrade ?(args = []) account rescue_key =
    Client.spawn_command
      client
      (args
      @ [
          "--wait";
          "none";
          "upgrade";
          account;
          "to";
          "stateful";
          "account";
          "with";
          "rescue";
          "key";
          rescue_key;
          "--burn-cap";
          "1";
          "--yes";
        ])
  in
  let* (_ : string) = Client.gen_keys ~alias:"not_slhdsa" client in
  let* () =
    upgrade bootstrap1.alias "not_slhdsa"
    |> Process.check_error ~msg:(rex "is not a SLH-DSA-SHA2-128s key")
  in
  Log.info "bootstrap1 upgrades in place, with an encrypted rescue key" ;
  let password = "rescue-password" in
  let* () =
    client_command_with_password
      client
      ~password
      ~prompts:2
      ["gen"; "keys"; "ek1"; "--sig"; "slhdsa"; "--encrypted"]
  in
  let* () =
    client_command_with_password
      client
      ~password
      ~prompts:1
      [
        "upgrade";
        bootstrap1.alias;
        "to";
        "stateful";
        "account";
        "with";
        "rescue";
        "key";
        "ek1";
        "--burn-cap";
        "1";
        "--yes";
      ]
  in
  let* () = Client.bake_for_and_wait client in
  let* ek1 = Client.show_address ~alias:"ek1" client in
  let* rescue = rescue_key client bootstrap1.public_key_hash in
  Check.(
    (rescue = ek1.public_key)
      string
      ~__LOC__
      ~error_msg:"the rescue key is %L, expected %R") ;
  Log.info "The rescue key cannot sign" ;
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "transfer";
        "1";
        "from";
        bootstrap1.alias;
        "to";
        Constant.bootstrap2.alias;
        "--key-name";
        "rescue_key";
        "--burn-cap";
        "1";
      ]
    |> Process.check_error ~msg:(rex "which cannot sign")
  in
  Log.info "A keyring keeps a rescue key" ;
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "remove";
        "key";
        "rescue_key";
        "from";
        bootstrap1.alias;
        "--burn-cap";
        "1";
      ]
    |> Process.check_error ~msg:(rex "The keyring has no key named")
  in
  Log.info "The rescue key of an account is replaced with set keys" ;
  let* (_ : string) = Client.gen_keys ~alias:"ek3" ~sig_alg:"slhdsa" client in
  let set_keys keys =
    client_command
      client
      (["set"; "keys"; "for"; bootstrap1.alias; "to"]
      @ keys @ ["--burn-cap"; "1"])
  in
  let* () =
    set_keys ["default=" ^ bootstrap1.public_key_hash; "rescue_key=ek3"]
  in
  let* () = Client.bake_for_and_wait client in
  let* ek3 = Client.show_address ~alias:"ek3" client in
  let* rescue = rescue_key client bootstrap1.public_key_hash in
  Check.(
    (rescue = ek3.public_key)
      string
      ~__LOC__
      ~error_msg:"the rescue key is %L, expected %R") ;
  Log.info "set keys keeps the rescue key unless it names one" ;
  let* (_ : string) = Client.gen_keys ~alias:"other" client in
  let* () = set_keys ["default=" ^ bootstrap1.public_key_hash; "other=other"] in
  let* () = Client.bake_for_and_wait client in
  let* rescue = rescue_key client bootstrap1.public_key_hash in
  Check.(
    (rescue = ek3.public_key)
      string
      ~__LOC__
      ~error_msg:"the rescue key is %L, expected %R") ;
  unit

(* An implicit account upgrades with a plain contract call to the
   upgrader: [show upgrade parameter] prints the call, which a generic
   [transfer ... --entrypoint upgrade --arg ...] makes. Any wallet able to
   call a smart contract can thus upgrade. *)
let test_upgrade_by_contract_call =
  Protocol.register_test
    ~__FILE__
    ~title:"post-quantum accounts: upgrade by a call to the upgrader"
    ~tags:[team; "client"; "upgrader"; "rescue_key"]
    ~supports:(Protocol.From_protocol 026)
  @@ fun protocol ->
  let* node, client =
    Client.init_with_protocol
      ~parameter_file:
        (Protocol.parameter_file ~constants:Constants_test protocol)
      `Client
      ~protocol
      ()
  in
  let fresh = Client.create ~endpoint:(Node node) () in
  Log.info "A seed is given in a file or at a prompt instead of in argv" ;
  let seed_file = Temp.file "seed" in
  let* () =
    Lwt_io.with_file ~mode:Output seed_file (fun oc ->
        Lwt_io.write_line oc (seed 'p'))
  in
  let* () =
    client_command
      fresh
      ["gen"; "keys"; "k_file"; "--seed"; "file:" ^ seed_file]
  in
  let* () =
    client_command client ["gen"; "keys"; "k_hex"; "--seed"; seed 'p']
  in
  let* k_file = Client.show_address ~alias:"k_file" fresh in
  let* k_hex = Client.show_address ~alias:"k_hex" client in
  Check.(
    (k_file.public_key_hash = k_hex.public_key_hash)
      string
      ~__LOC__
      ~error_msg:"the key of a seed file is %L, expected %R") ;
  let account = Constant.bootstrap3 in
  let* () = client_command client ["gen"; "keys"; "ek3"; "--sig"; "slhdsa"] in
  Log.info
    "Without an acknowledgment (watch-only account), the parameter is not built" ;
  let* () = client_command client ["gen"; "keys"; "ek_wo"; "--sig"; "slhdsa"] in
  let* () =
    Client.spawn_command
      client
      ["forget"; "address"; Constant.bootstrap4.alias; "--force"]
    |> Process.check
  in
  Log.info
    "An alias re-pointed to another address keeps its former keys: they sign \
     no acknowledgment" ;
  let* () = client_command client ["gen"; "keys"; "stale"] in
  let* () =
    Client.spawn_command
      client
      [
        "add"; "address"; "stale"; Constant.bootstrap4.public_key_hash; "--force";
      ]
    |> Process.check
  in
  let* () =
    client_command client ["gen"; "keys"; "ek_stale"; "--sig"; "slhdsa"]
  in
  let* out =
    client_output
      client
      [
        "show";
        "upgrade";
        "parameter";
        "for";
        "stale";
        "with";
        "rescue";
        "key";
        "ek_stale";
      ]
  in
  Check.(
    (out =~ rex "Parameter: \\(none")
      ~error_msg:"expected no parameter with the keys of another address: %L") ;
  (* Nor do they stand for the key of the new address in a keyring. *)
  let* () =
    Client.spawn_command
      client
      [
        "compute";
        "tza";
        "address";
        "from";
        "keys";
        "default=stale";
        "--salt";
        "00";
      ]
    |> Process.check_error ~msg:(rex "stale wallet entry")
  in
  let* () =
    Client.spawn_command client ["forget"; "address"; "stale"; "--force"]
    |> Process.check
  in
  let* () =
    Client.add_address
      client
      ~alias:"watch_only"
      ~src:Constant.bootstrap4.public_key_hash
  in
  let* out =
    client_output
      client
      [
        "show";
        "upgrade";
        "parameter";
        "for";
        "watch_only";
        "with";
        "rescue";
        "key";
        "ek_wo";
      ]
  in
  Check.(
    (out =~ rex "Parameter: \\(none")
      ~error_msg:"expected no parameter without an acknowledgment: %L") ;
  Log.info
    "The acknowledgment statement is signed as a payload, as a wallet does \
     (sign bytes)" ;
  let* out =
    client_output
      client
      [
        "show";
        "upgrade";
        "acknowledgment";
        "for";
        account.alias;
        "with";
        "rescue";
        "key";
        "ek3";
      ]
  in
  let statement =
    match out =~* rex "Statement: (.+)" with
    | Some statement -> statement
    | None -> Test.fail "no acknowledgment statement in %S" out
  in
  Check.(
    (statement
    =~ rex
         ("Tezos: upgrade account " ^ account.public_key_hash
        ^ " on chain \\w+ to a stateful account with rescue key \\w+\\. The \
           rescue key cannot recover a lost key\\. It can be used to recover \
           the funds of this account if the network deprecates an insecure \
           signature scheme\\."))
      ~error_msg:"unexpected acknowledgment statement: %L") ;
  let acknowledgment_bytes =
    match out =~* rex "Bytes: (0x05[0-9a-f]+)" with
    | Some bytes -> bytes
    | None -> Test.fail "no acknowledgment bytes in %S" out
  in
  let* signed =
    client_output
      client
      ["sign"; "bytes"; acknowledgment_bytes; "for"; account.alias]
  in
  let acknowledgment =
    match signed =~* rex "Signature: (\\w+)" with
    | Some signature -> signature
    | None -> Test.fail "no signature in %S" signed
  in
  (* A signature of other bytes (here the statement without the [0x05]
     prefix of packed data) is refused before the rescue key signs its
     proof. *)
  let* wrong =
    client_output
      client
      [
        "sign";
        "bytes";
        "0x"
        ^ String.sub
            acknowledgment_bytes
            4
            (String.length acknowledgment_bytes - 4);
        "for";
        account.alias;
      ]
  in
  let wrong =
    match wrong =~* rex "Signature: (\\w+)" with
    | Some signature -> signature
    | None -> Test.fail "no signature in %S" wrong
  in
  let* () =
    Client.spawn_command
      client
      [
        "show";
        "upgrade";
        "parameter";
        "for";
        account.alias;
        "with";
        "rescue";
        "key";
        "ek3";
        "--acknowledgment-signature";
        wrong;
      ]
    |> Process.check_error
         ~msg:(rex "not a signature of the acknowledgment statement")
  in
  let* out =
    client_output
      client
      [
        "show";
        "upgrade";
        "parameter";
        "for";
        account.alias;
        "with";
        "rescue";
        "key";
        "ek3";
        "--acknowledgment-signature";
        acknowledgment;
      ]
  in
  let upgrader =
    match out =~* rex "Upgrader: (KT1\\w+)" with
    | Some upgrader -> upgrader
    | None -> Test.fail "no upgrader address in %S" out
  in
  let parameter =
    match out =~* rex "Parameter: (.+)" with
    | Some parameter -> parameter
    | None -> Test.fail "no upgrader parameter in %S" out
  in
  let* rpc_upgrader =
    Client.RPC.call client
    @@ RPC_core.make
         GET
         [
           "chains";
           "main";
           "blocks";
           "head";
           "context";
           "upgrader";
           "contract_hash";
         ]
         JSON.as_string
  in
  Check.((rpc_upgrader = upgrader) string)
    ~error_msg:"upgrader address: RPC %L, client %R" ;
  Log.info "A generic contract call upgrades %s" account.alias ;
  let* () =
    client_command
      client
      [
        "transfer";
        "0";
        "from";
        account.alias;
        "to";
        upgrader;
        "--entrypoint";
        "upgrade";
        "--arg";
        parameter;
        "--burn-cap";
        "1";
      ]
  in
  let* () = Client.bake_for_and_wait client in
  let* rescue = rescue_key client account.public_key_hash in
  let* ek3 = Client.show_address ~alias:"ek3" client in
  Check.(
    (rescue = ek3.public_key)
      string
      ~__LOC__
      ~error_msg:"the rescue key is %L, expected %R") ;
  let* keys =
    Client.RPC.call client
    @@ RPC_core.make
         GET
         [
           "chains";
           "main";
           "blocks";
           "head";
           "context";
           "contracts";
           account.public_key_hash;
           "authenticator_keys";
         ]
         Fun.id
  in
  Check.(
    (JSON.encode keys =~ rex account.public_key)
      ~error_msg:"the keyring does not hold the key of the account: %L") ;
  Log.info "Upgraded, %s transfers" account.alias ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:account.alias
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap:Tez.one
      client
  in
  Client.bake_for_and_wait client

let test_large_operation_with_a_small_signature =
  Protocol.register_test
    ~__FILE__
    ~title:
      "post-quantum accounts: an Ed25519 signed operation of 50 kB is included"
    ~tags:[team; "client"; "max_operation_data_length"]
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client =
    Client.init_with_protocol
      ~parameter_file:
        (Protocol.parameter_file ~constants:Constants_test protocol)
      `Client
      ~protocol
      ()
  in
  let source = Constant.bootstrap2 in
  let* sink =
    Client.originate_contract
      ~alias:"bytes_sink"
      ~amount:Tez.zero
      ~src:Constant.bootstrap1.alias
      ~prg:"parameter bytes; storage nat; code {CAR; SIZE; NIL operation; PAIR}"
      ~init:"0"
      ~burn_cap:Tez.one
      client
  in
  let* () = Client.bake_for_and_wait client in
  let size = 50_000 in
  let* () =
    Client.transfer
      ~amount:Tez.zero
      ~giver:source.alias
      ~receiver:sink
      ~arg:("0x" ^ String.make (2 * size) '0')
      ~burn_cap:Tez.one
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* storage = Client.contract_storage sink client in
  Check.(
    (String.trim storage = string_of_int size)
      string
      ~__LOC__
      ~error_msg:"The contract received %L bytes, expected %R") ;
  unit

let register ~protocols =
  test_large_operation_with_a_small_signature protocols ;
  let protocols = List.filter (fun p -> p = Protocol.V027) protocols in
  test_pq_accounts protocols ;
  test_upgrade_by_contract_call protocols
