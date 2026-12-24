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
                  stateful accounts, and their keyrings.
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

(** [remove_key setup account name] calls [%remove_key] of the keyring of
    [account]. *)
let remove_key setup (account : Account.key) name =
  call
    setup
    ~source:account
    ~dest:account.public_key_hash
    ~entrypoint:"remove_key"
    (sf "%S" name)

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

let () =
  test_upgrade () ;
  test_refused_upgrades () ;
  test_upgrader_disabled ()
