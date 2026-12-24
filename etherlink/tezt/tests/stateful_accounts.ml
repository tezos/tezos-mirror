(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Etherlink / TezosX stateful accounts
    Invocation:   dune exec etherlink/tezt/tests/main.exe -- --file stateful_accounts.ml
    Subject:      Upgrade of the implicit accounts of the Michelson runtime to
                  stateful accounts, their keyrings, and the signatures that
                  their EVM aliases accept.
*)

open Test_helpers

let upgrader = "KT1UpgradeToStatefuLAccountNow2YZN5k"

type setup = {
  sequencer : Evm_node.t;
  client_tezlink : Client.t;  (** A client of the Michelson runtime. *)
  chain_id : string;  (** The chain id of the Michelson runtime. *)
}

let register_test ~title ~tags ?(enable_stateful_accounts = true) body =
  register_sandbox
    ~__FILE__
    ~uses_client:true
    ~kernel:Latest
    ~title
    ~tags:(["tezosx"; "michelson_runtime"; "stateful_accounts"] @ tags)
    ~with_runtimes:[Tezos]
    ~enable_stateful_accounts
    ~tez_bootstrap_accounts:Evm_node.tez_default_bootstrap_accounts
  @@ fun sequencer ->
  let* client_tezlink = tezlink_client sequencer in
  let* chain_id =
    Client.RPC.call_via_endpoint client_tezlink @@ RPC.get_chain_chain_id ()
  in
  body {sequencer; client_tezlink; chain_id}

(* ------------------------------------------------------------------------ *)
(* Signatures                                                               *)
(* ------------------------------------------------------------------------ *)

(** [sign ~signer bytes] signs [bytes] with the key of [signer], without
    watermark. *)
let sign ~signer bytes =
  Tezos_crypto.Signature.to_b58check (Account.sign_bytes ~signer bytes)

(** A fresh SLH-DSA key, the scheme of rescue keys. *)
let fresh_rescue_key () =
  Account.generate_new_key
    ~algo:Tezos_crypto.Signature.Slhdsa
    ~alias:"rescue_key"

(** [proof_of_possession ~chain_id ~owner key] proves that [owner] holds [key]
    on [chain_id], built independently of the kernel. *)
let proof_of_possession ~chain_id ~(owner : Account.key) (key : Account.key) =
  let open Tezos_crypto in
  sign
    ~signer:key
    (Bytes.concat
       Bytes.empty
       [
         Bytes.of_string "Tezos proof of possession";
         Hashed.Chain_id.(to_bytes (of_b58check_exn chain_id));
         Signature.Public_key_hash.(
           to_bytes (of_b58check_exn owner.public_key_hash));
         Data_encoding.Binary.to_bytes_exn
           Signature.Public_key.encoding
           (Signature.Public_key.of_b58check_exn key.public_key);
       ])

(** The Michelson [PACK] of the string [s]. *)
let pack_string s =
  let length = Bytes.create 4 in
  Bytes.set_int32_be length 0 (Int32.of_int (String.length s)) ;
  Bytes.concat
    Bytes.empty
    [Bytes.of_string "\x05\x01"; length; Bytes.of_string s]

(** [acknowledgment ~chain_id ~owner ~signer rescue_key] is the signature by
    [signer] of the consent of [owner] to its upgrade on [chain_id] with
    [rescue_key]. *)
let acknowledgment ~chain_id ~(owner : Account.key) ?(signer = owner)
    (rescue_key : Account.key) =
  let statement =
    sf
      "Tezos: upgrade account %s on chain %s to a stateful account with rescue \
       key %s. The rescue key cannot recover a lost key. It can be used to \
       recover the funds of this account if the network deprecates an insecure \
       signature scheme."
      owner.public_key_hash
      chain_id
      rescue_key.public_key
  in
  sign ~signer (pack_string statement)

(* ------------------------------------------------------------------------ *)
(* Operations                                                               *)
(* ------------------------------------------------------------------------ *)

(** [call setup ~source ~dest ~entrypoint arg_data] injects a call from
    [source] to [entrypoint] of [dest], produces a block, and returns the
    result of the operation. *)
let call {sequencer; client_tezlink; _} ?(amount = 0) ~(source : Account.key)
    ~dest ~entrypoint arg_data =
  let* arg = Client.convert_data_to_json ~data:arg_data client_tezlink in
  let* branch =
    Client.RPC.call_via_endpoint client_tezlink @@ RPC.get_chain_block_hash ()
  in
  let* operation =
    Operation.Manager.(
      operation
        ~branch
        [
          make
            ~fee:100_000
            ~gas_limit:200_000
            ~storage_limit:5_000
            ~source
            (call ~dest ~arg ~entrypoint ~amount ());
        ])
      client_tezlink
  in
  let* op = inject_op_and_produce_block ~client_tezlink ~sequencer operation in
  return JSON.(op |-> "contents" |=> 0 |-> "metadata" |-> "operation_result")

let status result = JSON.(result |-> "status" |> as_string)

let check_applied ~__LOC__ result =
  let status = status result in
  Check.(
    (status = "applied") string ~__LOC__ ~error_msg:"Expected status %R, got %L") ;
  unit

(** Checks that [result] failed with an error which mentions [error]. *)
let check_failed ~__LOC__ ~error result =
  let status = status result in
  Check.(
    (status = "failed") string ~__LOC__ ~error_msg:"Expected status %R, got %L") ;
  let errors = JSON.(result |-> "errors" |> encode) in
  Check.(
    (errors =~ rex (Re.Str.quote error))
      ~error_msg:"Expected errors %L to mention %R") ;
  unit

(** [upgrade setup ~source ?proof ?acknowledgment rescue_key] calls the
    upgrader for [source], with a valid proof and acknowledgment by default. *)
let upgrade ({chain_id; _} as setup) ?amount ~(source : Account.key) ?proof
    ?acknowledgment:ack (rescue_key : Account.key) =
  let proof =
    match proof with
    | Some proof -> proof
    | None -> proof_of_possession ~chain_id ~owner:source rescue_key
  in
  let ack =
    match ack with
    | Some ack -> ack
    | None -> acknowledgment ~chain_id ~owner:source rescue_key
  in
  call
    setup
    ?amount
    ~source
    ~dest:upgrader
    ~entrypoint:"upgrade"
    (sf {|Pair "%s" (Pair "%s" "%s")|} rescue_key.public_key proof ack)

(** [keyring_call setup ?source account entrypoint arg] calls [entrypoint] of
    the keyring of [account], from [account] by default. *)
let keyring_call setup ?(source : Account.key option) (account : Account.key)
    entrypoint arg =
  call
    setup
    ~source:(Option.value source ~default:account)
    ~dest:account.public_key_hash
    ~entrypoint
    arg

(** [remove_key setup ?source account name] calls [%remove_key] of the keyring
    of [account], from [account] by default. *)
let remove_key setup ?source account name =
  keyring_call setup ?source account "remove_key" (sf "%S" name)

(** [named_key ~chain_id ~owner ?proof name key] is the Michelson
    [pair string (pair key signature)] of [key] named [name], with the proof
    of possession of [key] for [owner] by default. *)
let named_key ~chain_id ~(owner : Account.key) ?proof name (key : Account.key) =
  let proof =
    match proof with
    | Some proof -> proof
    | None -> proof_of_possession ~chain_id ~owner key
  in
  sf {|Pair "%s" (Pair "%s" "%s")|} name key.public_key proof

let add_key ({chain_id; _} as setup) ?source ?proof (account : Account.key) name
    key =
  keyring_call
    setup
    ?source
    account
    "add_key"
    (named_key ~chain_id ~owner:account ?proof name key)

let set_keys setup ?source (account : Account.key) named_keys =
  keyring_call
    setup
    ?source
    account
    "set_keys"
    (sf "{ %s }" (String.concat " ; " named_keys))

let fresh_key ?(algo = Tezos_crypto.Signature.Ed25519) () =
  Account.generate_new_key ~algo ~alias:"key"

(* ------------------------------------------------------------------------ *)
(* Signatures checked on the EVM side                                       *)
(* ------------------------------------------------------------------------ *)

let verify_tezos_signature = "0xff0000000000000000000000000000000000000a"

(** [materialize_alias setup account] makes [account] send tez to the EVM
    runtime, which materializes its alias, and returns the address of the
    alias. *)
let materialize_alias ({sequencer; _} as setup) (account : Account.key) =
  let open Rpc.Syntax in
  let* result =
    call
      setup
      ~amount:1_000_000
      ~source:account
      ~dest:gateway_address
      ~entrypoint:"call"
      {|Pair "http://ethereum/0x1111111111111111111111111111111111111111" (Pair {} (Pair 0x (Pair 1 None)))|}
  in
  let* () = check_applied ~__LOC__ result in
  let*@ alias =
    Rpc.Tezosx.tez_getTezosEthereumAddress account.public_key_hash sequencer
  in
  return alias

(** The raw signature of [bytes] by [signer], without envelope. *)
let bare_signature ~signer bytes =
  Tezos_crypto.Signature.to_bytes (Account.sign_bytes ~signer bytes)

(** The envelope of a signature by the [default] key: [0x01] then
    the [PACK] of its bytes. *)
let envelope signature =
  Bytes.cat
    (Bytes.of_string "\x01\x05\x0a")
    (Data_encoding.Binary.to_bytes_exn Data_encoding.bytes signature)

(** Checks that the precompile [verifyTezosSignature] answers [expected] for
    the key of [account]. *)
let check_verify_tezos_signature ~__LOC__ {sequencer; _}
    ~(account : Account.key) ~hash signature expected =
  let open Rpc.Syntax in
  let public_key =
    Data_encoding.Binary.to_bytes_exn
      Tezos_crypto.Signature.Public_key.encoding
      (Tezos_crypto.Signature.Public_key.of_b58check_exn account.public_key)
  in
  let* calldata =
    Cast.calldata
      ~args:[hex_of_bytes public_key; hex_of_bytes hash; hex_of_bytes signature]
      "verifyTezosSignature(bytes,bytes32,bytes)"
  in
  let*@ answer =
    Rpc.call ~to_:verify_tezos_signature ~data:calldata sequencer
  in
  let expected = add_0x (hex_256_of_int (Bool.to_int expected)) in
  Check.(
    (answer = expected)
      string
      ~__LOC__
      ~error_msg:"Expected verifyTezosSignature to return %R, got %L") ;
  unit

(* ------------------------------------------------------------------------ *)
(* Tests                                                                    *)
(* ------------------------------------------------------------------------ *)

let test_upgrade () =
  register_test
    ~title:"Upgrade an implicit account to a stateful account"
    ~tags:["upgrader"]
  @@ fun setup ->
  let account = Constant.bootstrap1 in
  let rescue_key = fresh_rescue_key () in
  Log.info "Without a keyring, the account has no keyring entrypoint" ;
  let* result = remove_key setup account "nope" in
  let* () = check_failed ~__LOC__ ~error:"no_such_entrypoint" result in
  Log.info "Upgrade %s" account.public_key_hash ;
  let* result = upgrade setup ~source:account rescue_key in
  let* () = check_applied ~__LOC__ result in
  Log.info "The keyring is {default; rescue_key}, and keeps both keys" ;
  let* result = remove_key setup account "nope" in
  let* () = check_failed ~__LOC__ ~error:"unknown_key_name" result in
  let* result = remove_key setup account "default" in
  let* () =
    check_failed ~__LOC__ ~error:"contract.manager.missing_default_key" result
  in
  let* result = remove_key setup account "rescue_key" in
  let* () = check_failed ~__LOC__ ~error:"rescue_key.missing" result in
  Log.info "The account upgrades once" ;
  let* result = upgrade setup ~source:account (fresh_rescue_key ()) in
  let* () = check_failed ~__LOC__ ~error:"upgrader.already_stateful" result in
  Log.info "The account still signs its operations with its key" ;
  let* result =
    call
      setup
      ~source:account
      ~dest:Constant.bootstrap2.public_key_hash
      ~entrypoint:"default"
      ~amount:1_000_000
      "Unit"
  in
  check_applied ~__LOC__ result

let test_refused_upgrades () =
  register_test
    ~title:"The upgrader refuses an invalid upgrade"
    ~tags:["upgrader"; "negative"]
  @@ fun ({chain_id; _} as setup) ->
  let account = Constant.bootstrap1 in
  let rescue_key = fresh_rescue_key () in
  Log.info "An acknowledgment signed by another key" ;
  let* result =
    upgrade
      setup
      ~source:account
      ~acknowledgment:
        (acknowledgment
           ~chain_id
           ~owner:account
           ~signer:Constant.bootstrap2
           rescue_key)
      rescue_key
  in
  let* () =
    check_failed
      ~__LOC__
      ~error:"upgrader.invalid_acknowledgment_signature"
      result
  in
  Log.info "An acknowledgment of another rescue key" ;
  let* result =
    upgrade
      setup
      ~source:account
      ~acknowledgment:
        (acknowledgment ~chain_id ~owner:account (fresh_rescue_key ()))
      rescue_key
  in
  let* () =
    check_failed
      ~__LOC__
      ~error:"upgrader.invalid_acknowledgment_signature"
      result
  in
  Log.info "A proof of possession of another rescue key" ;
  let* result =
    upgrade
      setup
      ~source:account
      ~proof:
        (proof_of_possession ~chain_id ~owner:account (fresh_rescue_key ()))
      rescue_key
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator: invalid_keyring_proof" result
  in
  Log.info "A proof of possession for another account" ;
  let* result =
    upgrade
      setup
      ~source:account
      ~proof:
        (proof_of_possession ~chain_id ~owner:Constant.bootstrap2 rescue_key)
      rescue_key
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator: invalid_keyring_proof" result
  in
  Log.info "A call with tez" ;
  let* result = upgrade setup ~amount:1 ~source:account rescue_key in
  let* () = check_failed ~__LOC__ ~error:"upgrader.non_zero_amount" result in
  Log.info "The refused upgrades left no keyring" ;
  let* result = upgrade setup ~source:account rescue_key in
  check_applied ~__LOC__ result

let test_upgrader_disabled () =
  register_test
    ~title:"No upgrader without stateful accounts"
    ~tags:["upgrader"; "disabled"]
    ~enable_stateful_accounts:false
  @@ fun setup ->
  let* result =
    upgrade setup ~source:Constant.bootstrap1 (fresh_rescue_key ())
  in
  check_failed ~__LOC__ ~error:upgrader result

(** The keys named in the storage of the keyring in [result], in order. *)
let keyring_of_result result =
  JSON.(result |-> "storage" |> as_list)
  |> List.map (fun named ->
         let name = JSON.(named |-> "args" |=> 0 |-> "string" |> as_string) in
         let key = JSON.(named |-> "args" |=> 1 |-> "bytes" |> as_string) in
         ( name,
           Tezos_crypto.Signature.Public_key.to_b58check
             (Data_encoding.Binary.of_bytes_exn
                Tezos_crypto.Signature.Public_key.encoding
                (Hex.to_bytes (`Hex key))) ))

let check_keyring ~__LOC__ result expected =
  let* () = check_applied ~__LOC__ result in
  let keyring = keyring_of_result result in
  let expected =
    List.map
      (fun (name, (key : Account.key)) -> (name, key.public_key))
      expected
  in
  Check.(
    (keyring = expected)
      (list (tuple2 string string))
      ~__LOC__
      ~error_msg:"Expected the keyring %R, got %L") ;
  unit

let test_add_and_remove_keys () =
  register_test
    ~title:"Add and remove the keys of a stateful account"
    ~tags:["keyring"; "add_key"; "remove_key"]
  @@ fun setup ->
  let account = Constant.bootstrap1 in
  let rescue_key = fresh_rescue_key () in
  let* result = upgrade setup ~source:account rescue_key in
  let* () = check_applied ~__LOC__ result in
  let k2 = fresh_key ~algo:Tezos_crypto.Signature.P256 () in
  let k3 = fresh_key ~algo:Tezos_crypto.Signature.Secp256k1 () in
  Log.info "Add keys, in front of the keyring" ;
  let* result = add_key setup account "k2" k2 in
  let* () =
    check_keyring
      ~__LOC__
      result
      [("k2", k2); ("default", account); ("rescue_key", rescue_key)]
  in
  let* result = add_key setup account "k3" k3 in
  let* () =
    check_keyring
      ~__LOC__
      result
      [("k3", k3); ("k2", k2); ("default", account); ("rescue_key", rescue_key)]
  in
  Log.info "Remove a key, keeping the order of the others" ;
  let* result = remove_key setup account "k2" in
  let* () =
    check_keyring
      ~__LOC__
      result
      [("k3", k3); ("default", account); ("rescue_key", rescue_key)]
  in
  let* result = remove_key setup account "k2" in
  let* () = check_failed ~__LOC__ ~error:"unknown_key_name" result in
  Log.info "A name is used once" ;
  let* result = add_key setup account "default" (fresh_key ()) in
  check_failed ~__LOC__ ~error:"contract.manager.duplicate_key_name" result

let test_set_keys () =
  register_test
    ~title:"Replace the keys of a stateful account"
    ~tags:["keyring"; "set_keys"]
  @@ fun ({chain_id; _} as setup) ->
  let account = Constant.bootstrap1 in
  let* result = upgrade setup ~source:account (fresh_rescue_key ()) in
  let* () = check_applied ~__LOC__ result in
  let default = fresh_key () in
  let rescue_key = fresh_rescue_key () in
  let k2 = fresh_key ~algo:Tezos_crypto.Signature.P256 () in
  let named = named_key ~chain_id ~owner:account in
  Log.info "Replace every key, the rescue key included" ;
  let* result =
    set_keys
      setup
      account
      [named "default" default; named "rescue_key" rescue_key; named "k2" k2]
  in
  let* () =
    check_keyring
      ~__LOC__
      result
      [("default", default); ("rescue_key", rescue_key); ("k2", k2)]
  in
  (* TODO: https://linear.app/tezos/issue/ENG-795
     Sign with the new default key once it authenticates the operations. *)
  Log.info "The manager key still signs the operations" ;
  let* result = remove_key setup account "k2" in
  let* () =
    check_keyring
      ~__LOC__
      result
      [("default", default); ("rescue_key", rescue_key)]
  in
  Log.info "A keyring keeps a default key and a rescue key" ;
  let* result =
    set_keys setup account [named "rescue_key" rescue_key; named "k2" k2]
  in
  let* () =
    check_failed ~__LOC__ ~error:"contract.manager.missing_default_key" result
  in
  let* result =
    set_keys setup account [named "default" default; named "k2" k2]
  in
  check_failed ~__LOC__ ~error:"rescue_key.missing" result

let test_refused_keyring_calls () =
  register_test
    ~title:"A keyring refuses invalid changes of its keys"
    ~tags:["keyring"; "negative"]
  @@ fun ({chain_id; _} as setup) ->
  let account = Constant.bootstrap1 in
  let rescue_key = fresh_rescue_key () in
  let* result = upgrade setup ~source:account rescue_key in
  let* () = check_applied ~__LOC__ result in
  let key = fresh_key () in
  Log.info "A proof of possession of another key" ;
  let* result =
    add_key
      setup
      ~proof:(proof_of_possession ~chain_id ~owner:account (fresh_key ()))
      account
      "k2"
      key
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator: invalid_keyring_proof" result
  in
  Log.info "A proof of possession for another account" ;
  let* result =
    add_key
      setup
      ~proof:(proof_of_possession ~chain_id ~owner:Constant.bootstrap2 key)
      account
      "k2"
      key
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator: invalid_keyring_proof" result
  in
  let* result =
    set_keys
      setup
      account
      [
        named_key ~chain_id ~owner:account "default" key;
        named_key
          ~chain_id
          ~owner:account
          ~proof:
            (proof_of_possession
               ~chain_id
               ~owner:Constant.bootstrap2
               rescue_key)
          "rescue_key"
          rescue_key;
      ]
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator: invalid_keyring_proof" result
  in
  Log.info "Another account changes the keys" ;
  let* result = add_key setup ~source:Constant.bootstrap2 account "k2" key in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator.admin_not_self_call" result
  in
  let* result =
    remove_key setup ~source:Constant.bootstrap2 account "default"
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator.admin_not_self_call" result
  in
  let* result =
    set_keys
      setup
      ~source:Constant.bootstrap2
      account
      [
        named_key ~chain_id ~owner:account "default" key;
        named_key ~chain_id ~owner:account "rescue_key" rescue_key;
      ]
  in
  let* () =
    check_failed ~__LOC__ ~error:"authenticator.admin_not_self_call" result
  in
  Log.info "The refused calls left the keyring unchanged" ;
  let* result = add_key setup account "k2" key in
  check_keyring
    ~__LOC__
    result
    [("k2", key); ("default", account); ("rescue_key", rescue_key)]

let test_signatures_of_a_stateful_account () =
  register_test
    ~title:"The EVM alias checks signatures with the keyring of the account"
    ~tags:["eip1271"; "alias"; "verify_tezos_signature"]
  @@ fun ({sequencer; chain_id; _} as setup) ->
  let account = Constant.bootstrap1 in
  let other = Constant.bootstrap2 in
  let* alias = materialize_alias setup account in
  let hash =
    Hex.to_bytes
      (`Hex "64b58ce5683684531652feb45eb41f30ef7ebae57a440d942ca0579b7309ff83")
  in
  let other_hash = Bytes.make 32 '\x01' in
  let bare = bare_signature ~signer:account hash in
  let enveloped = envelope bare in
  let check_alias = check_is_valid_signature sequencer ~alias in
  let check_precompile = check_verify_tezos_signature setup ~hash in
  Log.info "Without keyring, the key of the account signs without envelope" ;
  let* () = check_alias ~__LOC__ ~hash bare true in
  let* () = check_alias ~__LOC__ ~hash enveloped false in
  let* () = check_precompile ~__LOC__ ~account bare true in
  Log.info "Upgrade %s" account.public_key_hash ;
  let rescue_key = fresh_rescue_key () in
  let* result = upgrade setup ~source:account rescue_key in
  let* () = check_applied ~__LOC__ result in
  Log.info "With a keyring, only an envelope by one of its keys is valid" ;
  let* () = check_alias ~__LOC__ ~hash enveloped true in
  let* () = check_alias ~__LOC__ ~hash bare false in
  let* () = check_alias ~__LOC__ ~hash:other_hash enveloped false in
  let* () =
    check_alias
      ~__LOC__
      ~hash
      (envelope (bare_signature ~signer:other hash))
      false
  in
  Log.info "The precompile checks the given key alone, whatever the keyring" ;
  let* () = check_precompile ~__LOC__ ~account bare true in
  let* () =
    check_precompile ~__LOC__ ~account (bare_signature ~signer:other hash) false
  in
  Log.info "A key removed from the keyring no longer signs for the alias" ;
  let default = fresh_key () in
  let named = named_key ~chain_id ~owner:account in
  let* result =
    set_keys
      setup
      account
      [named "default" default; named "rescue_key" rescue_key]
  in
  let* () = check_applied ~__LOC__ result in
  let* () = check_alias ~__LOC__ ~hash enveloped false in
  let* () = check_alias ~__LOC__ ~hash bare false in
  let* () =
    check_alias
      ~__LOC__
      ~hash
      (envelope (bare_signature ~signer:default hash))
      true
  in
  check_precompile ~__LOC__ ~account bare true

let () =
  test_upgrade () ;
  test_refused_upgrades () ;
  test_upgrader_disabled () ;
  test_add_and_remove_keys () ;
  test_set_keys () ;
  test_refused_keyring_calls () ;
  test_signatures_of_a_stateful_account ()
