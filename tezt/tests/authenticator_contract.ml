(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Stateful accounts (Alpha)
   Invocation:   dune exec tezt/tests/main.exe -- --file authenticator_contract.ml
   Subject:      End-to-end tests of stateful accounts: implicit accounts
                 are unchanged; an upgraded or tza account is authorized by
                 its keyring, a native contract at its address, managed
                 with the client commands; the [%authenticate_manager]
                 view; key name checks; error ids; authorization gas.
*)

let team = Tag.layer1

let tags extra =
  [team; "client"; "authenticator"; "authenticator_contract"] @ extra

(* ------------------------------------------------------------------------ *)
(* Scenario harness                                                          *)
(* ------------------------------------------------------------------------ *)

(** Activate Alpha and return a client with a node attached. *)
let setup protocol =
  let parameter_file =
    Protocol.parameter_file ~constants:Constants_test protocol
  in
  Client.init_with_protocol ~parameter_file `Client ~protocol ()

let burn_cap = Tez.parse_floating "0.1"

(* Test fee large enough to clear the baker's prefilter for the large
   Mldsa44 signatures. *)
let transfer_fee = Tez.parse_floating "0.005"

(** Read the on-chain counter of a contract as an [int]. *)
let get_counter ~id client =
  let* json =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_contract_counter ~id ()
  in
  return (JSON.as_int json)

(** Read the manager-key RPC as a JSON value. Returns [`Null] if the account
    is not revealed. *)
let get_manager_key ~id client =
  Client.RPC.call client
  @@ RPC.get_chain_block_context_contract_manager_key ~id ()

(* Rescue key aliases must be fresh: one per upgrade. *)
let rescue_key_counter = ref 0

(** Upgrade the implicit account [src] (an alias, whose key is revealed) to
    a stateful account: generate a fresh SLH-DSA rescue key, run [upgrade
    <src> to stateful account with rescue key <ek>] (its keyring then holds
    its key as ["default"], and the rescue key), and bake; with [keys], then
    run [set keys for <src> to <keys>] (signed by a named key, keeping the
    rescue key), and bake. *)
let upgrade ?(keys = []) ~src client =
  incr rescue_key_counter ;
  let ek = sf "ek_%s_%d" src !rescue_key_counter in
  let* (_ : string) = Client.gen_keys ~alias:ek ~sig_alg:"slhdsa" client in
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "upgrade";
        src;
        "to";
        "stateful";
        "account";
        "with";
        "rescue";
        "key";
        ek;
        "--burn-cap";
        "1";
        "--yes";
      ]
    |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  match keys with
  | [] -> unit
  | _ :: _ ->
      let* () =
        Client.spawn_command
          client
          (["--wait"; "none"; "set"; "keys"; "for"; src; "to"]
          @ keys @ ["--burn-cap"; "1"])
        |> Process.check
      in
      Client.bake_for_and_wait client

(** Read the authenticator hash RPC of [id] as JSON. *)
let get_authenticator_hash ~id client =
  Client.rpc
    Client.GET
    [
      "chains";
      "main";
      "blocks";
      "head";
      "context";
      "contracts";
      id;
      "authenticator_hash";
    ]
    client

(* ------------------------------------------------------------------------ *)
(* Scenario: single key — reveal + transfer                                  *)
(* ------------------------------------------------------------------------ *)

let test_reveal_and_single_key_transfer =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: reveal fresh tz1 and single-key transfer"
    ~tags:(tags ["single_key"; "reveal"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let fresh =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"fresh_single"
  in
  Log.info "Import fresh key %s (%s)" fresh.alias fresh.public_key_hash ;
  let* () =
    Client.import_secret_key client fresh.secret_key ~alias:fresh.alias
  in
  Log.info "Fund fresh account with 10 tez from bootstrap1" ;
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 10)
      ~giver:Constant.bootstrap1.alias
      ~receiver:fresh.alias
      ~burn_cap
      client
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "Account should be un-revealed before first spend" ;
  let* manager_before = get_manager_key ~id:fresh.public_key_hash client in
  Check.is_true
    (JSON.is_null manager_before)
    ~__LOC__
    ~error_msg:"Expected unrevealed manager_key (null), got %L" ;
  Log.info "Reveal the fresh account" ;
  let*! () = Client.reveal ~src:fresh.alias client in
  let* () = Client.bake_for_and_wait client in
  let* manager_after = get_manager_key ~id:fresh.public_key_hash client in
  Check.is_true
    (not (JSON.is_null manager_after))
    ~__LOC__
    ~error_msg:"Expected manager_key to be set after reveal, got %L" ;
  Log.info "Single-key transfer from the now-revealed account" ;
  let* counter_before = get_counter ~id:fresh.public_key_hash client in
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:fresh.alias
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* counter_after = get_counter ~id:fresh.public_key_hash client in
  Check.(
    (counter_after = counter_before + 1)
      int
      ~__LOC__
      ~error_msg:
        "Counter should advance by 1 after single-key transfer: %L -> %R") ;
  unit

(* An implicit account which never upgraded keeps working as before: no
   keyring, no authenticator hash, plain signatures by its manager key. *)
let test_legacy_account_unchanged =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: a legacy implicit account is unchanged"
    ~tags:(tags ["legacy"; "single_key"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap2 in
  let* counter_before = get_counter ~id:src.public_key_hash client in
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src.alias
      ~receiver:Constant.bootstrap3.alias
      ~burn_cap
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* counter_after = get_counter ~id:src.public_key_hash client in
  Check.(
    (counter_after = counter_before + 1)
      int
      ~__LOC__
      ~error_msg:"Counter should advance by 1: %L -> %R") ;
  let* keys =
    Client.rpc
      Client.GET
      [
        "chains";
        "main";
        "blocks";
        "head";
        "context";
        "contracts";
        src.public_key_hash;
        "authenticator_keys";
      ]
      client
  in
  Check.is_true
    (JSON.is_null keys)
    ~__LOC__
    ~error_msg:"Expected no keyring for a legacy account, got %L" ;
  let* hash = get_authenticator_hash ~id:src.public_key_hash client in
  Check.is_true
    (JSON.is_null hash)
    ~__LOC__
    ~error_msg:"Expected no authenticator hash for a legacy account, got %L" ;
  let* manager_key = get_manager_key ~id:src.public_key_hash client in
  Check.(
    (JSON.as_string manager_key = src.public_key)
      string
      ~__LOC__
      ~error_msg:"Expected the manager key %R, got %L") ;
  unit

let test_counter_replay_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: same-counter replay rejected"
    ~tags:(tags ["negative"; "replay"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let* counter_start = get_counter ~id:src_pkh client in
  let next = counter_start + 1 in
  Log.info "Transfer with explicit counter %d" next ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~counter:next
      client
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "Re-injecting with the same counter %d must fail" next ;
  let process =
    Client.spawn_transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~counter:next
      client
  in
  let* _ = Process.check_error ~msg:(rex "[Cc]ounter") process in
  unit

(* ------------------------------------------------------------------------ *)
(* Scenario: counter-gap rejection — skipped counter rejected                *)
(* ------------------------------------------------------------------------ *)

let test_counter_gap_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: skipped counter (gap) rejected"
    ~tags:(tags ["negative"; "counter"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let* counter_start = get_counter ~id:src_pkh client in
  let gap = counter_start + 5 in
  Log.info "Transfer with non-sequential counter %d must fail" gap ;
  let process =
    Client.spawn_transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~counter:gap
      client
  in
  let* _ = Process.check_error ~msg:(rex "[Cc]ounter") process in
  unit

(* ======================================================================= *)
(* The keyring, a native contract                                          *)
(* ======================================================================= *)
(* The keyring of a stateful account is a native contract at its address:  *)
(* its [%authenticate_manager] view may be called by any contract, its     *)
(* admin entrypoints only by the account itself.                           *)
(* ------------------------------------------------------------------------ *)

let error_ids_pin_path =
  "./tezt/tests/authenticator_contract_fixtures/reg_protocol_error_ids.json"

(* For tests that reject the call before checking the proof. *)
let no_proof = Tezos_crypto.Signature.(to_b58check zero)

(* Build the bytes independently of the protocol and the wallet. *)
let keyring_proof_b58 ~chain_id ~(owner : Account.key) (key : Account.key) =
  let open Tezos_crypto in
  let sk = Account.require_unencrypted_secret_key ~__LOC__ key.secret_key in
  let msg =
    Bytes.concat
      Bytes.empty
      [
        Bytes.of_string "Tezos proof of possession";
        Hashed.Chain_id.(to_bytes (of_b58check_exn chain_id));
        Signature.Public_key_hash.(
          to_bytes (of_b58check_exn owner.public_key_hash));
        Data_encoding.Binary.to_bytes_exn
          Signature.Public_key.encoding
          (Signature.Public_key.of_b58check_exn key.public_key);
      ]
  in
  let proof =
    match Signature.Secret_key.of_b58check_exn sk with
    | Bls sk ->
        Signature.of_bls
          (Signature.Bls.of_bytes_exn (Signature.Bls.pop_prove_message ~msg sk))
    | sk -> Signature.sign sk msg
  in
  Signature.to_b58check proof

let render_key_list ?(proof = fun _ -> no_proof) keys =
  match keys with
  | [] -> "{}"
  | _ ->
      keys
      |> List.map (fun (n, pk) ->
             Format.asprintf {|Pair "%s" "%s" "%s"|} n pk (proof pk))
      |> String.concat " ; " |> Format.asprintf "{ %s }"

(** Witness shape passed to the view via [render_view_input]. The
    view's input type is [pair bytes bytes] =
    [(unsigned_bytes, opaque_envelope)]; the envelope's leading
    byte selects the verification scheme:

    - [Alone s]:   tag [0x01] || PACK(signature) — [s] is a b58check.
    - [Named n s]: tag [0x02] || PACK(pair string signature). *)
type sig_case = Alone of string | Named of string * string

module Proto = Tezos_protocol_alpha.Protocol

(* Hand-build PACK output for a Micheline value: protocol-side PACK
   prepends [0x05] and serialises the canonical Micheline form via
   [Script_repr.expr_encoding]. We reproduce that here so direct-view
   tests exercise exactly the same wire shape the live integration
   path produces. *)
let pack_michelson_value v =
  let canonical = Tezos_micheline.Micheline.strip_locations v in
  let encoded =
    Data_encoding.Binary.to_bytes_exn Proto.Script_repr.expr_encoding canonical
  in
  Bytes.cat (Bytes.of_string "\x05") encoded

let signature_b58_to_bytes s =
  Data_encoding.Binary.to_bytes_exn
    Tezos_crypto.Signature.encoding
    (Tezos_crypto.Signature.of_b58check_exn s)

let envelope_for_alone s =
  let open Tezos_micheline.Micheline in
  let sig_bytes = signature_b58_to_bytes s in
  let packed = pack_michelson_value (Bytes ((), sig_bytes)) in
  Bytes.cat (Bytes.of_string "\x01") packed

let envelope_for_named n s =
  let open Tezos_micheline.Micheline in
  let sig_bytes = signature_b58_to_bytes s in
  let pair_v =
    Prim
      ( (),
        Proto.Michelson_v1_primitives.D_Pair,
        [String ((), n); Bytes ((), sig_bytes)],
        [] )
  in
  let packed = pack_michelson_value pair_v in
  Bytes.cat (Bytes.of_string "\x02") packed

let render_view_input ~bytes_hex sig_case =
  let envelope_bytes =
    match sig_case with
    | Alone s -> envelope_for_alone s
    | Named (n, s) -> envelope_for_named n s
  in
  let envelope_hex = Hex.show (Hex.of_bytes envelope_bytes) in
  let strip_0x s =
    if String.length s >= 2 && Char.equal s.[0] '0' && Char.equal s.[1] 'x' then
      String.sub s 2 (String.length s - 2)
    else s
  in
  let unsigned_hex = strip_0x bytes_hex in
  Format.asprintf {|Pair 0x%s 0x%s|} unsigned_hex envelope_hex

(** Read an entire file into a string. *)
let read_file path =
  let ic = open_in path in
  let n = in_channel_length ic in
  let buf = Bytes.create n in
  really_input ic buf 0 n ;
  close_in ic ;
  Bytes.unsafe_to_string buf

(** [contains_substring hay needle] — robust substring test used for
    storage snapshot and ABI assertions. *)
let contains_substring hay needle =
  let nlen = String.length needle and hlen = String.length hay in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub hay i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

(* An upgrade writes the storage of the keyring (a native contract) under
   [/context/raw/json/authenticator/index/<pkh>/storage]. *)
let test_authenticator_namespace_populated_at_install =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: Storage.Authenticator is populated at upgrade"
    ~tags:(tags ["contract"; "storage"; "implicit_address"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let pkh = Constant.bootstrap1.public_key_hash in
  let* () = upgrade ~src:Constant.bootstrap1.alias client in
  let* storage_dump =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_raw_json
         ~path:["authenticator"; "index"; pkh; "storage"]
         ()
  in
  if JSON.is_null storage_dump then
    Test.fail
      "Expected Storage.Authenticator.Storage[%s] to be populated after \
       upgrade, got null."
      pkh ;
  unit

(* A contract calling the [%authenticate_manager] view of an address. *)
let view_caller =
  "{ parameter (pair address (pair bytes bytes)) ; storage unit ; code { CAR ; \
   UNPAIR ; SWAP ; VIEW \"authenticate_manager\" unit ; ASSERT_SOME ; NIL \
   operation ; PAIR } }"

(** Upgrade [owner] with the keyring [keys] (pairs of a name and an alias),
    and originate a [view_caller]. Returns its address. *)
let setup_view ~owner ~keys client =
  let* () =
    upgrade
      ~keys:(List.map (fun (name, alias) -> name ^ "=" ^ alias) keys)
      ~src:owner.Account.alias
      client
  in
  let* caller =
    Client.originate_contract
      ~alias:"view_caller"
      ~amount:Tez.zero
      ~src:Constant.bootstrap5.alias
      ~prg:view_caller
      ~init:"Unit"
      ~burn_cap:(Tez.of_int 1)
      client
  in
  let* () = Client.bake_for_and_wait client in
  return caller

let spawn_call_view ~caller ~owner ~input client =
  Client.spawn_transfer
    ~amount:Tez.zero
    ~giver:Constant.bootstrap5.alias
    ~receiver:caller
    ~arg:(sf "Pair %S (%s)" owner.Account.public_key_hash input)
    ~burn_cap:(Tez.of_int 1)
    client

let bytes_to_sign = "0x01"

let test_view_single_pk_accept =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: view accepts Signature_alone with default pk"
    ~tags:(tags ["contract"; "view"; "single_key"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 and signer = Constant.bootstrap2 in
  let* caller = setup_view ~owner ~keys:[("default", signer.alias)] client in
  let* signature =
    Client.sign_bytes ~signer:signer.alias ~data:bytes_to_sign client
  in
  let input = render_view_input ~bytes_hex:bytes_to_sign (Alone signature) in
  spawn_call_view ~caller ~owner ~input client |> Process.check

let test_view_single_pk_reject_wrong_sig =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: view rejects Signature_alone with wrong sig"
    ~tags:(tags ["contract"; "view"; "single_key"; "negative"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* caller =
    setup_view ~owner ~keys:[("default", Constant.bootstrap2.alias)] client
  in
  let* wrong_sig =
    Client.sign_bytes
      ~signer:Constant.bootstrap3.alias
      ~data:bytes_to_sign
      client
  in
  let input = render_view_input ~bytes_hex:bytes_to_sign (Alone wrong_sig) in
  spawn_call_view ~caller ~owner ~input client
  |> Process.check_error ~msg:(rex "authenticator: bad_signature")

let test_view_multi_pk_by_name_accept =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: view accepts For_auth (name, sig) by name"
    ~tags:(tags ["contract"; "view"; "multi_key"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let k3 = Constant.bootstrap3 in
  let* caller =
    setup_view
      ~owner
      ~keys:
        [
          ("default", owner.alias);
          ("k2", Constant.bootstrap2.alias);
          ("k3", k3.alias);
        ]
      client
  in
  let* sig_k3 = Client.sign_bytes ~signer:k3.alias ~data:bytes_to_sign client in
  let input =
    render_view_input ~bytes_hex:bytes_to_sign (Named ("k3", sig_k3))
  in
  spawn_call_view ~caller ~owner ~input client |> Process.check

let test_view_multi_pk_unknown_name_reject =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: view rejects For_auth with unknown name"
    ~tags:(tags ["contract"; "view"; "multi_key"; "negative"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 and signer = Constant.bootstrap2 in
  let* caller =
    setup_view
      ~owner
      ~keys:[("default", owner.alias); ("k2", signer.alias)]
      client
  in
  let* sig_ =
    Client.sign_bytes ~signer:signer.alias ~data:bytes_to_sign client
  in
  let input =
    render_view_input ~bytes_hex:bytes_to_sign (Named ("does_not_exist", sig_))
  in
  spawn_call_view ~caller ~owner ~input client
  |> Process.check_error ~msg:(rex "authenticator: unknown_key_name")

(* ------------------------------------------------------------------------ *)
(* Admin entrypoints, called by the account itself                          *)
(* ------------------------------------------------------------------------ *)

let spawn_self_call ~owner ~entrypoint ~arg client =
  Client.spawn_transfer
    ~amount:Tez.zero
    ~giver:owner.Account.alias
    ~receiver:owner.public_key_hash
    ~entrypoint
    ~arg
    ~burn_cap:(Tez.of_int 1)
    client

(** Read the keyring of the stateful account [pkh], through the
    [/contracts/<pkh>/authenticator_keys] RPC. *)
let get_validator_keys ~pkh client =
  let* json =
    Client.rpc
      Client.GET
      [
        "chains";
        "main";
        "blocks";
        "head";
        "context";
        "contracts";
        pkh;
        "authenticator_keys";
      ]
      client
  in
  if JSON.is_null json then
    Test.fail "Expected authenticator_keys for %s, got null" pkh ;
  return
    (List.map
       (fun entry ->
         ( JSON.(entry |-> "name" |> as_string),
           JSON.(entry |-> "public_key" |> as_string) ))
       (JSON.as_list json))

(** Read the rescue key of the stateful account [pkh], through the
    [/contracts/<pkh>/rescue_key] RPC. *)
let get_rescue_key ~pkh client =
  let* json =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_contract_rescue_key ~id:pkh ()
  in
  return (JSON.as_string json)

let test_set_keys_replaces_full_list =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: %set_keys replaces the full list"
    ~tags:(tags ["contract"; "admin"; "set_keys"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  let* chain_id = Client.RPC.call client (RPC.get_chain_chain_id ()) in
  let* rescue_alias =
    Client.gen_keys ~alias:"new_rescue" ~sig_alg:"slhdsa" client
  in
  let* rescue = Client.show_address ~alias:rescue_alias client in
  let signers =
    [
      ("default", Constant.bootstrap3);
      ("b", Constant.bootstrap4);
      ("rescue_key", rescue);
    ]
  in
  let new_keys =
    List.map (fun (name, (k : Account.key)) -> (name, k.public_key)) signers
  in
  let proof pk =
    let _, key =
      List.find
        (fun (_, (k : Account.key)) -> String.equal pk k.public_key)
        signers
    in
    keyring_proof_b58 ~chain_id ~owner key
  in
  let* () =
    spawn_self_call
      ~owner
      ~entrypoint:"set_keys"
      ~arg:(render_key_list ~proof new_keys)
      client
    |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  let* keys = get_validator_keys ~pkh:owner.public_key_hash client in
  Check.(
    (keys = new_keys)
      (list (tuple2 string string))
      ~__LOC__
      ~error_msg:"Expected the keyring %R, got %L") ;
  unit

(* At an implicit address, the protocol gates the admin entrypoints on
   [sender == destination] before the script runs: a third party is
   bounced with [authenticator.admin_not_self_call]. *)
let test_admin_entrypoint_requires_self_call_at_implicit =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: admin entrypoints at implicit addresses require \
       a self-call"
    ~tags:(tags ["contract"; "admin"; "set_keys"; "negative"; "auth"; "tza"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let* () = upgrade ~src:Constant.bootstrap1.alias client in
  let process =
    Client.spawn_transfer
      ~amount:Tez.zero
      ~giver:Constant.bootstrap2.alias (* NOT the destination account *)
      ~receiver:Constant.bootstrap1.public_key_hash
      ~entrypoint:"set_keys"
      ~arg:(render_key_list [("a", Constant.bootstrap3.public_key)])
      ~burn_cap:(Tez.of_int 1)
      client
  in
  let* _ = Process.check_error ~msg:(rex "Admin_not_self_call") process in
  unit

let test_set_keys_rejects_empty_list =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: %set_keys with [] rejected"
    ~tags:(tags ["contract"; "admin"; "set_keys"; "negative"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  spawn_self_call ~owner ~entrypoint:"set_keys" ~arg:(render_key_list []) client
  |> Process.check_error ~msg:(rex "authenticator: empty_key_list")

let test_set_keys_rejects_too_many_keys =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: %set_keys caps list at MAX_KEYS=10"
    ~tags:(tags ["contract"; "admin"; "set_keys"; "negative"; "limits"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  let eleven =
    ("default", owner.public_key)
    :: List.init 10 (fun i ->
           (Format.asprintf "k%d" i, Constant.bootstrap2.public_key))
  in
  spawn_self_call
    ~owner
    ~entrypoint:"set_keys"
    ~arg:(render_key_list eleven)
    client
  |> Process.check_error ~msg:(rex "authenticator: too_many_keys")

(* After an upgrade, the keyring is [default; rescue_key]. The rescue key
   cannot sign, so removing [default] is refused. *)
let test_remove_key_last_key_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: %remove_key of the only signing key rejected"
    ~tags:(tags ["contract"; "admin"; "remove_key"; "negative"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  spawn_self_call ~owner ~entrypoint:"remove_key" ~arg:{|"default"|} client
  |> Process.check_error ~msg:(rex {|The keyring has no key named "default"|})

(* ======================================================================= *)
(* Key management through the client commands, end-to-end                  *)
(* ======================================================================= *)
(* These tests change the keyring of an account with the [set keys for],  *)
(* [add key] and [remove key] client commands, and check that the next    *)
(* manager operations are authorized by the new keyring.                  *)
(* ------------------------------------------------------------------------ *)

(** Whether [pkh] is a stateful account: the [authenticator_hash] RPC
    returns [null] for the other accounts. *)
let is_authenticator_installed ~pkh client =
  let* json =
    Client.rpc
      Client.GET
      [
        "chains";
        "main";
        "blocks";
        "head";
        "context";
        "contracts";
        pkh;
        "authenticator_hash";
      ]
      client
  in
  return (not (JSON.is_null json))

(** Call the plugin RPC
    [/chains/main/blocks/head/context/contracts/<id>/authenticator_keys].
    Returns [None] if the JSON is null (source has no authenticator),
    or [Some] of a list of [(name, pk_b58)] pairs decoded server-side. *)
let get_authenticator_keys_rpc ~id client =
  let* json =
    Client.rpc
      Client.GET
      [
        "chains";
        "main";
        "blocks";
        "head";
        "context";
        "contracts";
        id;
        "authenticator_keys";
      ]
      client
  in
  if JSON.is_null json then return None
  else
    return
      (Some
         (List.map
            (fun entry ->
              ( JSON.(entry |-> "name" |> as_string),
                JSON.(entry |-> "public_key" |> as_string) ))
            (JSON.as_list json)))

(* The authenticator's admin entrypoints grow the contract's Michelson
   storage when keys are added; allow the client to burn enough storage
   in tests by default. *)
let admin_burn_cap = Tez.parse_floating "0.5"

(** Spawn [octez-client add key <name>=<pkh> for <src>], or
    [octez-client add key <pkh> for <src>] without [name]. The [--wait none]
    leg short-circuits the client's default confirmation wait; the test bakes
    afterwards via [Client.bake_for_and_wait]. *)
let spawn_add_key ?fee ?key_name ?(burn_cap = admin_burn_cap) ?name ~pkh ~src
    client =
  let named_key =
    match name with Some name -> Format.sprintf "%s=%s" name pkh | None -> pkh
  in
  Client.spawn_command
    client
    (["--wait"; "none"; "add"; "key"; named_key; "for"; src]
    @ ["--burn-cap"; Tez.to_string burn_cap]
    @ Cli_arg.optional_arg "fee" Tez.to_string fee
    @ Cli_arg.optional_arg "key-name" Fun.id key_name)

let add_key ?fee ?key_name ?burn_cap ~name ~pkh ~src client =
  spawn_add_key ?fee ?key_name ?burn_cap ~name ~pkh ~src client |> Process.check

(** Spawn [octez-client remove key <name> from <src>]. *)
let spawn_remove_key ?fee ?key_name ?(burn_cap = admin_burn_cap) ~name ~src
    client =
  Client.spawn_command
    client
    (["--wait"; "none"; "remove"; "key"; name; "from"; src]
    @ ["--burn-cap"; Tez.to_string burn_cap]
    @ Cli_arg.optional_arg "fee" Tez.to_string fee
    @ Cli_arg.optional_arg "key-name" Fun.id key_name)

let remove_key ?fee ?key_name ?burn_cap ~name ~src client =
  spawn_remove_key ?fee ?key_name ?burn_cap ~name ~src client |> Process.check

(** Spawn [octez-client set keys for <src> to <name1>=<pkh1> ...]. *)
let spawn_set_keys ?fee ?key_name ?(burn_cap = admin_burn_cap) ~src ~keys client
    =
  let rendered =
    List.map (fun (name, pkh) -> Format.sprintf "%s=%s" name pkh) keys
  in
  Client.spawn_command
    client
    (["--wait"; "none"; "set"; "keys"; "for"; src; "to"]
    @ rendered
    @ ["--burn-cap"; Tez.to_string burn_cap]
    @ Cli_arg.optional_arg "fee" Tez.to_string fee
    @ Cli_arg.optional_arg "key-name" Fun.id key_name)

let set_keys ?fee ?key_name ?burn_cap ~src ~keys client =
  spawn_set_keys ?fee ?key_name ?burn_cap ~src ~keys client |> Process.check

(* ------------------------------------------------------------------------ *)
(* The upgrade deletes the Storage.Contract.Manager[pkh] slot. The keyring  *)
(* at Storage.Authenticator.Storage[pkh] is the single source of truth for  *)
(* the account's signing keys; the manager-key RPC still answers — its      *)
(* handler routes through the authenticator's keyring                        *)
(* ([Contract_manager_storage.get_manager_key /                              *)
(* read_keyring_pk_from_authenticator]) so wallets and indexers that only   *)
(* know about manager_key continue to work.                                  *)
(* ------------------------------------------------------------------------ *)
let test_manager_slot_deleted_at_install =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: Manager[pkh] slot deleted at upgrade"
    ~tags:(tags ["contract"; "storage"; "manager_slot"; "item_4"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let bootstrap1_default_pk = Constant.bootstrap1.public_key in
  let* () = upgrade ~src client in
  (* Post-install, the manager-key RPC must still answer (otherwise
     downstream tooling like the wallet's "is this account revealed?"
     check breaks). The plugin handler routes through the
     authenticator's keyring when the source has an installed
     authenticator (the legacy [Manager[pkh]] slot is gone — that's
     C4's invariant). *)
  let* manager_key = get_manager_key ~id:src_pkh client in
  if JSON.is_null manager_key then
    Test.fail
      "Expected manager_key RPC to return the keyring's default key for an \
       installed account, got null." ;
  Check.(
    (JSON.as_string manager_key = bootstrap1_default_pk)
      string
      ~__LOC__
      ~error_msg:
        "Expected manager_key RPC to return bootstrap1's default key (%R), got \
         %L") ;
  (* Stronger pin: replace the keyring's [default] with a new key via
     [set_keys]. If [Manager[pkh]] had survived, the legacy slot would
     still hold the original [bootstrap1_default_pk] and the manager-key
     RPC would return it. After C4, the slot is gone; the RPC routes
     through the authenticator's keyring and surfaces the new key. *)
  let new_key =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"only"
  in
  let* () = Client.import_secret_key client new_key.secret_key ~alias:"only" in
  let* () = set_keys ~src ~keys:[("default", new_key.public_key_hash)] client in
  let* () = Client.bake_for_and_wait client in
  let* manager_key_after = get_manager_key ~id:src_pkh client in
  Check.(
    (JSON.as_string manager_key_after = new_key.public_key)
      string
      ~__LOC__
      ~error_msg:
        "Expected manager_key RPC to route through the rotated keyring's \
         default entry (%R); if you got the original bootstrap default %L \
         back, the Manager[pkh] slot was not deleted at upgrade") ;
  unit

(* ------------------------------------------------------------------------ *)
(* tza account lifecycle through the client commands                       *)
(* ------------------------------------------------------------------------ *)

(* End-to-end flow against a live node: derive the counterfactual address
   off-chain ([compute tza address]), pre-fund it with a plain transfer,
   commit it ([init tza account] — fees from its own balance), then
   operate it through its keyring:
   plain transfer, %add_key self-call, named-key transfer, and the
   sender == destination admin gate bouncing a third party. *)
let test_tza_account_lifecycle =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: tza account lifecycle"
    ~tags:(tags ["tza"; "init_account"; "end_to_end"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let k1 =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"k1"
  in
  let* () = Client.import_secret_key client k1.secret_key ~alias:k1.alias in
  let k2 =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"k2"
  in
  let* () = Client.import_secret_key client k2.secret_key ~alias:k2.alias in
  let* (_ : string) =
    Client.gen_keys ~alias:"ek_tza" ~sig_alg:"slhdsa" client
  in
  Log.info "Compute the counterfactual address off-chain" ;
  let* compute_out =
    Client.spawn_command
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
        "00ff";
      ]
    |> Process.check_and_read_stdout
  in
  let tza =
    match compute_out =~* rex "tza address: (tza\\w+)" with
    | Some addr -> addr
    | None -> Test.fail "could not parse a tza address from %S" compute_out
  in
  Check.(
    (String.length tza = 36)
      int
      ~__LOC__
      ~error_msg:"expected a 36-character tza address, got length %L") ;
  Log.info "Pre-fund %s" tza ;
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 10)
      ~giver:Constant.bootstrap1.alias
      ~receiver:tza
      ~burn_cap
      client
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "init tza account requires the salt the address was computed with" ;
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "init";
        "tza";
        "account";
        "acct";
        "with";
        "keys";
        "default=k1";
        "rescue_key=ek_tza";
        "--burn-cap";
        "0.5";
      ]
    |> Process.check_error ~msg:(rex "Argument --salt is required")
  in
  Log.info "--key-name is refused for an account which is not stateful" ;
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "transfer";
        "1";
        "from";
        Constant.bootstrap2.alias;
        "to";
        Constant.bootstrap3.alias;
        "--key-name";
        "default";
      ]
    |> Process.check_error
         ~msg:(rex "--key-name only applies to stateful accounts")
  in
  Log.info "Commit the account with init tza account" ;
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "init";
        "tza";
        "account";
        "acct";
        "with";
        "keys";
        "default=k1";
        "rescue_key=ek_tza";
        "--salt";
        "00ff";
        "--burn-cap";
        "0.5";
      ]
    |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "A committed account is not committed again" ;
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "init";
        "tza";
        "account";
        "acct2";
        "with";
        "keys";
        "default=k1";
        "rescue_key=ek_tza";
        "--salt";
        "00ff";
        "--burn-cap";
        "0.5";
      ]
    |> Process.check_error ~msg:(rex "is already initialized")
  in
  let* installed = is_authenticator_installed ~pkh:tza client in
  Check.is_true
    installed
    ~__LOC__
    ~error_msg:"expected the tza account to have an authenticator after init" ;
  Log.info "Operate the account: plain transfer signed by default" ;
  let* counter_before = get_counter ~id:tza client in
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:"acct"
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* counter_after = get_counter ~id:tza client in
  Check.(
    (counter_after = counter_before + 1)
      int
      ~__LOC__
      ~error_msg:"counter should advance on the tza transfer: %L -> %R") ;
  Log.info "Admin self-call: add key k2" ;
  let* () = add_key ~name:"k2" ~pkh:k2.public_key_hash ~src:"acct" client in
  let* () = Client.bake_for_and_wait client in
  let* keys = get_validator_keys ~pkh:tza client in
  Check.is_true
    (List.exists (fun (n, _) -> n = "k2") keys)
    ~__LOC__
    ~error_msg:"expected 'k2' in the keyring after add_key" ;
  Log.info "Named-key transfer signed by k2" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:"acct"
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:"k2"
      client
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "Non-self admin call is bounced by the protocol gate" ;
  let process =
    Client.spawn_transfer
      ~amount:Tez.zero
      ~giver:Constant.bootstrap2.alias
      ~receiver:tza
      ~entrypoint:"set_keys"
      ~arg:(render_key_list [("a", Constant.bootstrap3.public_key)])
      ~burn_cap:(Tez.of_int 1)
      client
  in
  let* _ = Process.check_error ~msg:(rex "Admin_not_self_call") process in
  unit

let test_add_key_then_transfer_with_new_key =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: add_key, then transfer authorised by new key"
    ~tags:(tags ["add_key"; "end_to_end"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let extra =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"alt"
  in
  let* () =
    Client.import_secret_key client extra.secret_key ~alias:extra.alias
  in
  Log.info "Upgrade bootstrap1 to a stateful account" ;
  let* () = upgrade ~src client in
  let* installed = is_authenticator_installed ~pkh:src_pkh client in
  Check.is_true
    installed
    ~__LOC__
    ~error_msg:"Expected bootstrap1 to have an authenticator after upgrade" ;
  Log.info "Append %s as on-chain name 'alt' to the authenticator" extra.alias ;
  let* () = add_key ~name:"alt" ~pkh:extra.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  let* keys_after_add = get_validator_keys ~pkh:src_pkh client in
  Check.(
    (List.length keys_after_add = 3)
      int
      ~__LOC__
      ~error_msg:"Expected 3 keys after add_key, got %L") ;
  Check.is_true
    (List.exists (fun (n, _) -> n = "alt") keys_after_add)
    ~__LOC__
    ~error_msg:"Expected 'alt' key in storage after add_key" ;
  Log.info "Transfer signed with the new key (--key-name alt)" ;
  let* counter_before = get_counter ~id:src_pkh client in
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:"alt"
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* counter_after = get_counter ~id:src_pkh client in
  Check.(
    (counter_after = counter_before + 1)
      int
      ~__LOC__
      ~error_msg:
        "Counter should advance when transfer is signed with the new on-chain \
         key 'alt': %L -> %R") ;
  unit

(** After [remove key], a transfer signed under that name is rejected: the
    key is no longer in the keyring. *)
let test_remove_key_then_signature_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: remove_key, then transfer signed by removed key \
       is rejected"
    ~tags:(tags ["remove_key"; "end_to_end"; "negative"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  (* Wallet alias must match the on-chain key name: [--key-name X] uses
     X both to look up the signing key in the wallet and to name the key
     in the signature. *)
  let extra =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"aux"
  in
  let* () =
    Client.import_secret_key client extra.secret_key ~alias:extra.alias
  in
  Log.info "Add a second key 'aux' so that remove_key is allowed (>1 keys)" ;
  let* () = add_key ~name:"aux" ~pkh:extra.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  Log.info "Remove the 'aux' key via the client command" ;
  let* () = remove_key ~name:"aux" ~src client in
  let* () = Client.bake_for_and_wait client in
  let* keys_after_remove = get_validator_keys ~pkh:src_pkh client in
  Check.is_false
    (List.exists (fun (n, _) -> n = "aux") keys_after_remove)
    ~__LOC__
    ~error_msg:"'aux' should be gone after remove_key" ;
  Log.info "Transfer signed with the now-removed key must be rejected" ;
  let process =
    Client.spawn_transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:"aux"
      client
  in
  let* _ =
    Process.check_error ~msg:(rex "unknown_key_name|no key named") process
  in
  unit

(** The full loop with [set keys for]: a keyring must keep a
    key named [default] (the manager key of the account), and replacing
    it rotates the key which signs by default. *)
let test_set_keys_replaces_default_then_routing =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: set keys must keep a default key; rotating \
       default routes to the new key"
    ~tags:(tags ["set_keys"; "end_to_end"; "routing"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let new_key =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"only"
  in
  let* () =
    Client.import_secret_key client new_key.secret_key ~alias:new_key.alias
  in
  Log.info "A key list without 'default' is rejected" ;
  let* _ =
    spawn_set_keys ~src ~keys:[("only", new_key.public_key_hash)] client
    |> Process.check_error ~msg:(rex "has no key named")
  in
  Log.info "Rotate 'default' to the new key" ;
  let* () = set_keys ~src ~keys:[("default", new_key.public_key_hash)] client in
  let* () = Client.bake_for_and_wait client in
  let* keys_after_set = get_validator_keys ~pkh:src_pkh client in
  Check.(
    (List.length keys_after_set = 2)
      int
      ~__LOC__
      ~error_msg:
        "Expected 2 keys (default and rescue_key) after set_keys, got %L") ;
  Log.info "A transfer is signed by the new 'default' key" ;
  let* counter_before = get_counter ~id:src_pkh client in
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* counter_after = get_counter ~id:src_pkh client in
  Check.(
    (counter_after = counter_before + 1)
      int
      ~__LOC__
      ~error_msg:
        "Counter should advance after transfer signed with the rotated default \
         key: %L -> %R") ;
  unit

(** The RPC
    [/chains/<chain>/blocks/<block>/context/contracts/<pkh>/authenticator_keys]
    returns the [(name, public_key)] entries of a keyring.

    Asserts:
    1. After [set keys for] installs two entries in the keyring of
       [bootstrap1], the RPC returns these two (name, pk_b58) pairs.
    2. The RPC returns [null] for an account which is not stateful. *)
let test_authenticator_keys_rpc =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: plugin RPC authenticator_keys returns decoded \
       (name, pk) entries; null for non-implicit source"
    ~tags:(tags ["rpc"; "authenticator_keys"; "plugin"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let alt_key =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"alt"
  in
  let* () =
    Client.import_secret_key client alt_key.secret_key ~alias:alt_key.alias
  in
  Log.info "set_keys installs default + alt in bootstrap1's keyring" ;
  let* () =
    set_keys
      ~src
      ~keys:
        [
          ("default", Constant.bootstrap1.public_key_hash);
          ("alt", alt_key.public_key_hash);
        ]
      client
  in
  let* () = Client.bake_for_and_wait client in
  (* [get_validator_keys] and [get_authenticator_keys_rpc] both call the
     [authenticator_keys] RPC: check that both helpers agree. *)
  let* keys_via_storage = get_validator_keys ~pkh:src_pkh client in
  let* keys_via_rpc_opt = get_authenticator_keys_rpc ~id:src_pkh client in
  let keys_via_rpc =
    match keys_via_rpc_opt with
    | Some k -> k
    | None ->
        Test.fail
          "Expected authenticator_keys RPC to return a list for bootstrap1, \
           got null"
  in
  Check.(
    (List.length keys_via_rpc = 3)
      int
      ~__LOC__
      ~error_msg:"Expected authenticator_keys RPC to return 3 entries, got %L") ;
  Check.(
    (List.sort compare keys_via_rpc = List.sort compare keys_via_storage)
      (list (tuple2 string string))
      ~__LOC__
      ~error_msg:
        "two reads of authenticator_keys disagree on the (name, pk) set: \
         rpc=%L helper=%R") ;
  let names = List.map fst keys_via_rpc in
  Check.is_true
    (List.exists (String.equal "default") names
    && List.exists (String.equal "alt") names)
    ~__LOC__
    ~error_msg:
      (Format.sprintf
         "Expected names {default, alt} in authenticator_keys RPC, got [%s]"
         (String.concat "; " names)) ;
  Log.info
    "authenticator_keys RPC against an unallocated implicit account must \
     return null (no keyring)" ;
  let unrevealed =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"unrevealed"
  in
  let* keys_for_unrevealed =
    get_authenticator_keys_rpc ~id:unrevealed.public_key_hash client
  in
  Check.is_true
    (Option.is_none keys_for_unrevealed)
    ~__LOC__
    ~error_msg:
      "Expected authenticator_keys RPC to return null for an unrevealed \
       implicit account, but got a list" ;
  unit

(** Client wrapper: [octez-client list keys for <src>] is a
    user-friendly view over the same [authenticator_keys] plugin RPC
    exercised by [test_authenticator_keys_rpc]. The command pretty-prints
    the (name, pk) entries to stdout for the populated case, and surfaces
    an error when the source is not a stateful account.

    Asserts:
    1. After [set keys for] installs two named entries on bootstrap1,
       running [octez-client list keys for bootstrap1] produces stdout
       that contains both names and both b58-encoded public keys
       (substring match — formatting is UX, not ABI).
    2. Against an unallocated implicit account the command exits non-zero
       with an error: it has no keyring. *)
let test_list_keys_client_command =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: octez-client list keys for <src> prints the \
       registered (name, pk) entries"
    ~tags:(tags ["client"; "list_keys"; "authenticator_keys"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let alt_key =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"alt_for_list"
  in
  let* () =
    Client.import_secret_key client alt_key.secret_key ~alias:alt_key.alias
  in
  Log.info "Install default + alt_for_list in bootstrap1's keyring" ;
  let* () =
    set_keys
      ~src
      ~keys:
        [
          ("default", Constant.bootstrap1.public_key_hash);
          ("alt_for_list", alt_key.public_key_hash);
        ]
      client
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "Run [list keys for %s] and capture stdout" src ;
  let process = Client.spawn_command client ["list"; "keys"; "for"; src] in
  let* stdout = Process.check_and_read_stdout process in
  let must_contain needle =
    if not (contains_substring stdout needle) then
      Test.fail
        "Expected [list keys for] stdout to contain %S, got:\n%s"
        needle
        stdout
  in
  must_contain "default" ;
  must_contain "alt_for_list" ;
  must_contain Constant.bootstrap1.public_key ;
  must_contain alt_key.public_key ;
  Log.info "Run [list keys for] against a tz1 which is not a stateful account" ;
  let unrevealed =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"unrevealed_for_list"
  in
  let* () =
    Client.import_secret_key
      client
      unrevealed.secret_key
      ~alias:unrevealed.alias
  in
  let process =
    Client.spawn_command client ["list"; "keys"; "for"; unrevealed.alias]
  in
  let* _ = Process.check_error ~msg:(rex "is not a stateful account") process in
  unit

(** The client validates [<name>=<key>] pairs locally before
    submitting any operation: a name containing the For_auth wire-format
    separator [.] is rejected at parse time. The error must surface as
    [authenticator.invalid_key_name] (the protocol-registered id), so
    wallets and indexers can match on it. *)
let test_add_key_rejects_name_with_dot =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: add_key with '.' in name is rejected"
    ~tags:(tags ["add_key"; "negative"; "key_name_format"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let extra =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"someone"
  in
  let* () =
    Client.import_secret_key client extra.secret_key ~alias:extra.alias
  in
  let process =
    spawn_add_key
      ~name:"bad.name"
      ~pkh:extra.public_key_hash
      ~src:Constant.bootstrap1.alias
      client
  in
  let* _ =
    Process.check_error
      ~msg:(rex "[Ii]nvalid_key_name|outside the allowed set")
      process
  in
  unit

(** A key given without a name is rejected locally, even when it starts
    with a prefix of the client such as [alias:], which must not be read
    as a key name. *)
let test_add_key_requires_a_name =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: add_key without a name is rejected"
    ~tags:(tags ["add_key"; "negative"; "key_name_format"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let extra =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"someone"
  in
  let* () =
    Client.import_secret_key client extra.secret_key ~alias:extra.alias
  in
  Lwt_list.iter_s
    (fun key ->
      let process =
        spawn_add_key ~pkh:key ~src:Constant.bootstrap1.alias client
      in
      let* _ = Process.check_error ~msg:(rex "keys must have a name") process in
      unit)
    [
      extra.public_key_hash;
      "alias:" ^ extra.alias;
      "text:" ^ extra.public_key_hash;
    ]

(** Length cap: a name of 32+ bytes is rejected. *)
let test_add_key_rejects_overlong_name =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: add_key with over-long name is rejected"
    ~tags:(tags ["add_key"; "negative"; "key_name_format"; "limits"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let extra =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"longname"
  in
  let* () =
    Client.import_secret_key client extra.secret_key ~alias:extra.alias
  in
  (* 32 bytes — exceeds [max_key_name_bytes = 31]. *)
  let too_long = String.make 32 'a' in
  let process =
    spawn_add_key
      ~name:too_long
      ~pkh:extra.public_key_hash
      ~src:Constant.bootstrap1.alias
      client
  in
  let* _ =
    Process.check_error ~msg:(rex "[Ii]nvalid_key_name|longer than") process
  in
  unit

(** [remove key] also bounces invalid names locally without
    submitting a no-op transaction. *)
let test_remove_key_rejects_invalid_name =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: remove_key with invalid name is rejected"
    ~tags:(tags ["remove_key"; "negative"; "key_name_format"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let process =
    spawn_remove_key ~name:"bad=name" ~src:Constant.bootstrap1.alias client
  in
  let* _ =
    Process.check_error
      ~msg:(rex "[Ii]nvalid_key_name|outside the allowed set")
      process
  in
  unit

(* ------------------------------------------------------------------------ *)
(* On-chain validator: same allowlist enforced by the keyring, so that a    *)
(* hand-crafted Transaction that bypasses the client also gets rejected.    *)
(* ------------------------------------------------------------------------ *)

(** Bypassing the client's [parse_named_key] check, send the contract a
    [%add_key] payload directly with a name in the input. The on-chain
    validator must FAILWITH ["authenticator: invalid_key_name"]. *)
let test_onchain_add_key_rejects_invalid_name name_input title_suffix =
  Protocol.register_test
    ~__FILE__
    ~title:("authenticator_contract: on-chain %add_key rejects " ^ title_suffix)
    ~tags:(tags ["contract"; "admin"; "add_key"; "negative"; "key_name_format"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  let arg =
    Format.asprintf
      {|Pair "%s" "%s" "%s"|}
      name_input
      Constant.bootstrap2.public_key
      no_proof
  in
  let process =
    Client.spawn_transfer
      ~amount:Tez.zero
      ~giver:owner.alias
      ~receiver:owner.public_key_hash
      ~entrypoint:"add_key"
      ~arg
      ~burn_cap:(Tez.of_int 1)
      client
  in
  let* _ =
    Process.check_error ~msg:(rex "authenticator: invalid_key_name") process
  in
  unit

let test_onchain_add_key_rejects_name_with_dot =
  test_onchain_add_key_rejects_invalid_name "bad.name" "name with '.'"

let test_onchain_add_key_rejects_overlong_name =
  test_onchain_add_key_rejects_invalid_name
    (String.make 32 'a')
    "over-long name"

let test_onchain_add_key_rejects_empty_name =
  test_onchain_add_key_rejects_invalid_name "" "empty name"

(** Cross-check: the same set of bad names is rejected by both the
    client and the keyring's [%add_key] (both use
    [Authenticator_repr.check_key_name_format]). *)
let test_both_paths_reject_same_bad_names =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: client and on-chain validators agree on bad \
       names"
    ~tags:
      (tags
         [
           "contract";
           "admin";
           "key_name_format";
           "negative";
           "regression";
           "both_paths";
         ])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  (* ['='] is excluded here because the client's [<name>=<key>] argument
     parser splits on the first [=] before the OCaml allowlist runs;
     the CLI rejection is about the key rather than "invalid_key_name",
     and the [=] case is already covered by
     [test_remove_key_rejects_invalid_name]. *)
  let bad_names =
    [
      ("dot", "bad.name");
      ("colon", "bad:name");
      ("space", "bad name");
      ("slash", "bad/name");
      ("non_ascii_dollar", "$abc");
      ("over_long", String.make 32 'a');
    ]
  in
  let extra =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"agree_alt"
  in
  let* () =
    Client.import_secret_key client extra.secret_key ~alias:extra.alias
  in
  Lwt_list.iter_s
    (fun (label, bad_name) ->
      Log.info
        "Both-paths agreement: %s = %S must be rejected by both validators"
        label
        bad_name ;
      (* (a) Client-side path: parse_named_key bounces locally with the
         protocol's [authenticator.invalid_key_name] error id. *)
      let client_proc =
        spawn_add_key
          ~name:bad_name
          ~pkh:extra.public_key_hash
          ~src:Constant.bootstrap1.alias
          client
      in
      let* _ =
        Process.check_error
          ~msg:(rex "[Ii]nvalid_key_name|outside the allowed set")
          client_proc
      in
      (* (b) On-chain path: a hand-crafted Transaction targeting %add_key
         with the same name is rejected by the keyring. *)
      let arg =
        Format.asprintf
          {|Pair "%s" "%s" "%s"|}
          bad_name
          extra.public_key
          no_proof
      in
      let onchain_proc =
        Client.spawn_transfer
          ~amount:Tez.zero
          ~giver:owner.alias
          ~receiver:owner.public_key_hash
          ~entrypoint:"add_key"
          ~arg
          ~burn_cap:(Tez.of_int 1)
          client
      in
      let* _ =
        Process.check_error
          ~msg:(rex "authenticator: invalid_key_name")
          onchain_proc
      in
      unit)
    bad_names

(* ======================================================================= *)
(* Regression goldens                                                       *)
(* ======================================================================= *)
(* This pin detects drift in a protocol-level surface that wallets and    *)
(* indexers depend on: the stable set of protocol error ids the           *)
(* stateful accounts can emit. Updating it must be an                      *)
(* explicit MR change.                                                     *)
(* ------------------------------------------------------------------------ *)

(** Enumerate the source-level [~id:"..."] strings that the
    authenticator and authenticator-contract modules pass to
    [register_error_kind]. Static text grep — runs offline, no node
    required. The two registration shapes are:

    1. [register_error_kind ~id:"authenticator.invalid_key_name" ...] —
       full id is the literal.
    2. [register_variant ~id:"missing_script" ...] (in
       [authenticator_contract.ml]) where the helper prepends
       ["authenticator_contract."]. Full id =
       ["authenticator_contract." ^ literal].

    The suffix-only literals appear inside calls to [register_variant],
    so we identify them by proximity rather than parsing OCaml.

    A handful of error ids the authenticator subsystem emits are
    registered in cross-cutting modules ([validate_errors.ml] for the
    reveal-validation errors, [contract_manager_storage.ml] for
    [contract.previously_revealed_key]). We pin those by exact id;
    the test verifies each is registered in the named source file so
    that a removal or rename in those files breaks the diff. *)
let authenticator_id_set_from_source () =
  let read path =
    let ic = open_in path in
    let n = in_channel_length ic in
    let buf = Bytes.create n in
    really_input ic buf 0 n ;
    close_in ic ;
    Bytes.unsafe_to_string buf
  in
  (* [Re] regexp lib: capture string-literals after [~id:]. *)
  let re_id = Re.Pcre.re {|~id:"([^"]*)"|} |> Re.compile in
  let ids_in_file path ~prefix_for_helper =
    let src = read path in
    Re.all re_id src
    |> List.map (fun m -> Re.Group.get m 1)
    |> List.map (fun lit ->
           if String.contains lit '.' then lit
           else (* helper-shortened form *)
             prefix_for_helper ^ "." ^ lit)
  in
  let from_authenticator_namespace =
    ids_in_file
      "./src/proto_027_PtVienna/lib_protocol/authenticator.ml"
      ~prefix_for_helper:"authenticator"
    @ ids_in_file
        "./src/proto_027_PtVienna/lib_protocol/authenticator_contract.ml"
        ~prefix_for_helper:"authenticator_contract"
    @ ids_in_file
        "./src/proto_027_PtVienna/lib_protocol/authenticator_repr.ml"
        ~prefix_for_helper:"authenticator"
    @ ids_in_file
        "./src/proto_027_PtVienna/lib_protocol/upgrader.ml"
        ~prefix_for_helper:"upgrader"
  in
  let cross_cutting_ids =
    [
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.reveal_with_tza_source" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.init_account_requires_tza" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.upgrader_call_not_last" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.keyring_change_requires_named_key_signature" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.insufficient_gas_for_keyring_access" );
      ( "./src/proto_027_PtVienna/lib_protocol/contract_manager_storage.ml",
        "rescue_key.missing" );
      ( "./src/proto_027_PtVienna/lib_protocol/contract_manager_storage.ml",
        "rescue_key.invalid_scheme" );
      ( "./src/proto_027_PtVienna/lib_protocol/contract_manager_storage.ml",
        "contract.manager.duplicate_key_name" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.init_account_unknown_authenticator_code_hash" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.init_account_address_mismatch" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.init_account_already_initialized" );
      ( "./src/proto_027_PtVienna/lib_protocol/validate_errors.ml",
        "validate.operation.invalid_keyring_proof" );
      ( "./src/proto_027_PtVienna/lib_protocol/signature_policy.ml",
        "signature_policy.forbidden_tza_account" );
      ( "./src/proto_027_PtVienna/lib_protocol/contract_manager_storage.ml",
        "contract.previously_revealed_key" );
    ]
  in
  let from_cross_cutting =
    List.filter_map
      (fun (path, id) ->
        let src = read path in
        let needle = Printf.sprintf {|~id:"%s"|} id in
        if contains_substring src needle then Some id else None)
      cross_cutting_ids
  in
  from_authenticator_namespace @ from_cross_cutting
  |> List.sort_uniq String.compare

(** Read [error_ids] from the fixture as a sorted-unique list of
    strings. *)
let read_pinned_error_ids () =
  let json = JSON.parse_file error_ids_pin_path in
  JSON.(json |-> "error_ids" |> as_list)
  |> List.map JSON.as_string
  |> List.sort_uniq String.compare

let test_protocol_error_ids_pin =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: protocol error ids match golden fixture"
    ~tags:(tags ["error_ids"; "regression"])
    ~uses_node:false
  @@ fun _protocol ->
  let actual = authenticator_id_set_from_source () in
  let pinned = read_pinned_error_ids () in
  Check.(
    (actual = pinned)
      (list string)
      ~__LOC__
      ~error_msg:
        "Authenticator-namespace error ids drifted from the golden fixture. \
         Update reg_protocol_error_ids.json in the same MR if the change is \
         intentional. actual=%L pinned=%R") ;
  unit

(* ======================================================================= *)
(* Authorization gas                                                        *)
(* ======================================================================= *)
(* The largest keyring: upgrade bootstrap1, whose keyring is then
   [default; rescue_key], grow its keyring to MAX_KEYS = 10 with eight
   [%add_key] operations, then transfer with the last key of the keyring
   ([--key-name bench_k8]). The gas of the authorization grows
   with the size of the keyring; the client estimates it by simulation. *)
let test_authorization_gas_max_keys =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: authorization gas of a MAX_KEYS keyring, last \
       key"
    ~tags:(tags ["benchmark"; "gas"; "node"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let aliases = List.init 8 (fun i -> Format.sprintf "bench_k%d" (i + 1)) in
  let* () =
    Lwt_list.iter_s
      (fun alias ->
        let extra =
          Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias
        in
        let* () = Client.import_secret_key client extra.secret_key ~alias in
        Log.info
          "bench: add key %s (n_keys before = %d)"
          alias
          (List.length
             (List.filter (fun a -> String.compare a alias < 0) aliases)
          + 2) ;
        let* () = add_key ~name:alias ~pkh:extra.public_key_hash ~src client in
        Client.bake_for_and_wait client)
      aliases
  in
  Log.info "bench: transfer signed with last-of-list key bench_k8 (n_keys = 10)" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:"bench_k8"
      client
  in
  Client.bake_for_and_wait client

(* Per-scheme canary: reveal and upgrade a fresh account of the given
   scheme (its keyring holds its key as ["default"]), and submit a transfer
   authorized by its keyring, whose gas the client estimates. *)
let authorization_gas_per_algo ~algo ~tag =
  Protocol.register_test
    ~__FILE__
    ~title:
      (Format.sprintf
         "authenticator_contract: authorization gas of a stateful account with \
          a %s key"
         tag)
    ~tags:(tags ["benchmark"; "gas"; "per_algo"; tag; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let alias = "fresh_" ^ tag in
  (* ML-DSA-44 keys cannot be implicit accounts (tz5): such a key is the
     default key of the keyring of an upgraded tz1 account. *)
  let account_algo =
    match algo with
    | Tezos_crypto.Signature.Mldsa44 -> Tezos_crypto.Signature.Ed25519
    | algo -> algo
  in
  let fresh = Account.generate_new_key ~algo:account_algo ~alias in
  let* () = Client.import_secret_key client fresh.secret_key ~alias in
  let* keys =
    if account_algo = algo then return []
    else
      let key_alias = "key_" ^ tag in
      let key = Account.generate_new_key ~algo ~alias:key_alias in
      let* () =
        Client.import_secret_key client key.secret_key ~alias:key_alias
      in
      return ["default=" ^ key_alias]
  in
  Log.info
    "Fund fresh %s account (pkh=%s) with 10 tez from bootstrap1"
    tag
    fresh.public_key_hash ;
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 10)
      ~giver:Constant.bootstrap1.alias
      ~receiver:alias
      ~burn_cap
      client
  in
  let* () = Client.bake_for_and_wait client in
  Log.info "Reveal the %s account, and upgrade it" tag ;
  let*! () = Client.reveal ~src:alias client in
  let* () = Client.bake_for_and_wait client in
  let* () = upgrade ~keys ~src:alias client in
  Log.info "Transfer authorized by the keyring, with the %s key" tag ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:alias
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      client
  in
  Client.bake_for_and_wait client

let test_authorization_gas_per_algo_secp256k1 =
  authorization_gas_per_algo
    ~algo:Tezos_crypto.Signature.Secp256k1
    ~tag:"secp256k1"

let test_authorization_gas_per_algo_p256 =
  authorization_gas_per_algo ~algo:Tezos_crypto.Signature.P256 ~tag:"p256"

let test_authorization_gas_per_algo_mldsa44 =
  authorization_gas_per_algo ~algo:Tezos_crypto.Signature.Mldsa44 ~tag:"mldsa44"

(* ======================================================================= *)
(* Rejections and signature schemes, end-to-end                            *)
(* ======================================================================= *)
(* An unknown key name is rejected, and keys of every scheme which keyrings *)
(* accept sign operations.                                                   *)
(* ------------------------------------------------------------------------ *)

(** The wallet has an alias "ghost" but the source's
    keyring never registered it: the client, which resolves the signer
    of a named key from the keyring, refuses to sign. *)
let test_unknown_key_name_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: a key name absent from the keyring is rejected"
    ~tags:(tags ["keyring"; "unknown_key_name"; "negative"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let ghost =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Ed25519 ~alias:"ghost"
  in
  let* () =
    Client.import_secret_key client ghost.secret_key ~alias:ghost.alias
  in
  Log.info
    "Wallet has alias %S; source's authenticator does NOT register it"
    ghost.alias ;
  let process =
    Client.spawn_transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:ghost.alias
      client
  in
  let* _ =
    Process.check_error
      ~msg:(rex "no key named \"ghost\" in the keyring")
      process
  in
  unit

(** A Secp256k1 key of a keyring signs operations (the rest of the suite
    covers Ed25519, the scheme of the bootstrap accounts).

    Note: full malleability testing (canonical-form rejection of
    re-encoded signatures) belongs at the lib_crypto unit-test layer.
    The Tezos signature wire format is canonical and [octez-client sign
    bytes] does not produce non-canonical variants, so a Tezt scenario
    would have to byte-tweak the hex outside the supported API. *)
let test_keyring_signature_scheme =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: keyring accepts a Secp256k1 signature"
    ~tags:
      (tags
         ["keyring"; "signature"; "algo_canary"; "secp256k1"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let secp =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Secp256k1
      ~alias:"secp_alt"
  in
  let* () = Client.import_secret_key client secp.secret_key ~alias:secp.alias in
  Log.info "Add Secp256k1 key %S to bootstrap1's authenticator" secp.alias ;
  let* () = add_key ~name:secp.alias ~pkh:secp.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  Log.info "Transfer signed with the Secp256k1 key" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:secp.alias
      client
  in
  Client.bake_for_and_wait client

(** BLS counterpart of the Secp256k1 test above: an Ed25519 source
    (bootstrap1) adds a BLS key to its keyring (with its proof of
    possession, which the client signs), then a transfer signed by it
    applies. *)
let test_keyring_signature_scheme_bls =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: keyring accepts a BLS signature"
    ~tags:
      (tags ["keyring"; "signature"; "algo_canary"; "bls"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let bls =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Bls ~alias:"bls_alt"
  in
  let* () = Client.import_secret_key client bls.secret_key ~alias:bls.alias in
  Log.info "Add BLS key %S to bootstrap1's authenticator" bls.alias ;
  let* () = add_key ~name:bls.alias ~pkh:bls.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  Log.info "Transfer signed with the BLS key" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:bls.alias
      client
  in
  Client.bake_for_and_wait client

let test_remote_keyring_proofs =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: remote signer provides keyring proofs for all \
       schemes"
    ~tags:(tags ["keyring"; "key_proof"; "signer"])
    ~uses:(fun _ -> [Constant.octez_signer])
  @@ fun protocol ->
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Constants_test))
      [(["tz7_account_enable"], `Bool true)]
  in
  let* _node, client =
    Client.init_with_protocol ~parameter_file `Client ~protocol ()
  in
  let owner = Constant.bootstrap1 in
  let* () = upgrade ~src:owner.alias client in
  let keys =
    List.mapi
      (fun n algo -> Account.generate_new_key ~algo ~alias:(sf "remote%d" n))
      Tezos_crypto.Signature.
        [Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48]
  in
  let* signer =
    Signer.init
      ~launch_mode:Http
      ~keys
      ~magic_byte:"0x11,0x12,0x13"
      ~require_authentication:true
      ~allow_to_prove_possession:true
      ()
  in
  let* () = Signer.add_authorized_key signer Constant.bootstrap5 in
  let* () =
    Lwt_list.iter_s
      (fun (key : Account.key) ->
        Client.import_signer_key
          ~alias:key.alias
          ~signer:(Signer.uri signer)
          ~public_key_hash:key.public_key_hash
          client)
      keys
  in
  let entries =
    ("default", owner.public_key_hash)
    :: List.map
         (fun (key : Account.key) -> (key.alias, key.public_key_hash))
         keys
  in
  let* () =
    set_keys ~src:owner.alias ~keys:entries ~burn_cap:(Tez.of_int 5) client
  in
  let* () = Client.bake_for_and_wait client in
  let* installed = get_validator_keys ~pkh:owner.public_key_hash client in
  let* rescue = get_rescue_key ~pkh:owner.public_key_hash client in
  let expected =
    ("default", owner.public_key)
    :: List.map (fun (key : Account.key) -> (key.alias, key.public_key)) keys
    @ [("rescue_key", rescue)]
  in
  Check.(
    (installed = expected)
      (list (tuple2 string string))
      ~__LOC__
      ~error_msg:"Expected %R, got %L") ;
  unit

(** A BLS key enters a keyring with its proof of possession: the client
    signs the proofs of the BLS keys of its wallet (in [set keys], [add
    key] and [init tza account]), and cannot add a BLS key whose secret key
    it does not hold; the keyring rejects a call without the proof of a BLS
    key, or with the proof of another key, and accepts any call with the
    proof. *)
let test_keyring_bls_proof_of_possession =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: BLS keys enter keyrings with a proof of \
       possession"
    ~tags:
      (tags ["keyring"; "bls"; "proof_of_possession"; "tza"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let owner = Constant.bootstrap1 in
  let* chain_id = Client.RPC.call client (RPC.get_chain_chain_id ()) in
  let bls_proof_b58 = keyring_proof_b58 ~chain_id ~owner in
  let* () = upgrade ~src:owner.alias client in
  let bls =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Bls ~alias:"bls_w"
  in
  let* () = Client.import_secret_key client bls.secret_key ~alias:bls.alias in
  let watched =
    Account.generate_new_key ~algo:Tezos_crypto.Signature.Bls ~alias:"bls_pk"
  in
  let* () =
    Client.import_public_key
      client
      ~public_key:watched.public_key
      ~alias:watched.alias
  in
  Log.info "set keys: the client signs the proof of a BLS key of its wallet" ;
  let* () =
    set_keys
      ~src:owner.alias
      ~keys:[("default", owner.public_key_hash); ("b", bls.public_key_hash)]
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* keys = get_validator_keys ~pkh:owner.public_key_hash client in
  let* rescue = get_rescue_key ~pkh:owner.public_key_hash client in
  Check.(
    (keys
    = [
        ("default", owner.public_key);
        ("b", bls.public_key);
        ("rescue_key", rescue);
      ])
      (list (tuple2 string string))
      ~__LOC__
      ~error_msg:"Expected the keyring %R, got %L") ;
  Log.info "add key: no proof without the secret key of the BLS key" ;
  let* () =
    spawn_add_key ~name:"w" ~pkh:watched.public_key_hash ~src:owner.alias client
    |> Process.check_error ~msg:(rex "requires a signer in the wallet")
  in
  Log.info
    "The keyring rejects a proof which is not a BLS signature and the proof of \
     another key" ;
  let add_watched proof =
    spawn_self_call
      ~owner
      ~entrypoint:"add_key"
      ~arg:(sf {|Pair "w" "%s" %s|} watched.public_key proof)
      client
  in
  let* () =
    add_watched (sf {|"%s"|} no_proof)
    |> Process.check_error ~msg:(rex "authenticator: invalid_keyring_proof")
  in
  let* () =
    add_watched (sf {|"%s"|} (bls_proof_b58 bls))
    |> Process.check_error ~msg:(rex "authenticator: invalid_keyring_proof")
  in
  Log.info "A BLS proof cannot authorize an Ed25519 key" ;
  let* () =
    spawn_self_call
      ~owner
      ~entrypoint:"add_key"
      ~arg:
        (sf
           {|Pair "e" "%s" "%s"|}
           Constant.bootstrap2.public_key
           (bls_proof_b58 bls))
      client
    |> Process.check_error ~msg:(rex "authenticator: invalid_keyring_proof")
  in
  Log.info "With its proof, made elsewhere, the BLS key is added" ;
  let* () =
    add_watched (sf {|"%s"|} (bls_proof_b58 watched)) |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  let* keys = get_validator_keys ~pkh:owner.public_key_hash client in
  Check.(
    (List.map fst keys = ["w"; "default"; "b"; "rescue_key"])
      (list string)
      ~__LOC__
      ~error_msg:"Expected the key names %R, got %L") ;
  Log.info "init tza account: a tza account whose default key is a BLS key" ;
  let* (_ : string) =
    Client.gen_keys ~alias:"ek_bls_tza" ~sig_alg:"slhdsa" client
  in
  let* compute_out =
    Client.spawn_command
      client
      [
        "compute";
        "tza";
        "address";
        "from";
        "keys";
        "default=bls_w";
        "rescue_key=ek_bls_tza";
        "--salt";
        "0b";
      ]
    |> Process.check_and_read_stdout
  in
  let tza =
    match compute_out =~* rex "tza address: (tza\\w+)" with
    | Some addr -> addr
    | None -> Test.fail "could not parse a tza address from %S" compute_out
  in
  let* () =
    Client.transfer
      ~amount:(Tez.of_int 10)
      ~giver:Constant.bootstrap2.alias
      ~receiver:tza
      ~burn_cap
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* () =
    Client.spawn_command
      client
      [
        "--wait";
        "none";
        "init";
        "tza";
        "account";
        "acct_bls";
        "with";
        "keys";
        "default=bls_w";
        "rescue_key=ek_bls_tza";
        "--salt";
        "0b";
        "--burn-cap";
        "0.5";
      ]
    |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  let* rescue = Client.show_address ~alias:"ek_bls_tza" client in
  let* keys = get_validator_keys ~pkh:tza client in
  Check.(
    (keys = [("default", bls.public_key); ("rescue_key", rescue.public_key)])
      (list (tuple2 string string))
      ~__LOC__
      ~error_msg:"Expected the keyring %R, got %L") ;
  Log.info "The tza account transfers, signed by its BLS key" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:"acct_bls"
      ~receiver:Constant.bootstrap3.alias
      ~burn_cap
      ~fee:transfer_fee
      client
  in
  Client.bake_for_and_wait client

(** ML-DSA-44 counterpart of the Secp256k1 and BLS tests above, with the
    [--key-name] flow. *)
let test_keyring_signature_scheme_mldsa44 =
  Protocol.register_test
    ~__FILE__
    ~title:"authenticator_contract: keyring accepts a Mldsa44 signature"
    ~tags:
      (tags
         [
           "keyring";
           "signature";
           "algo_canary";
           "mldsa44";
           "tz5";
           "node";
           "client";
         ])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let tz5 =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Mldsa44
      ~alias:"tz5_alt"
  in
  let* () = Client.import_secret_key client tz5.secret_key ~alias:tz5.alias in
  Log.info "Add Mldsa44 key %S to bootstrap1's authenticator" tz5.alias ;
  let* () = add_key ~name:tz5.alias ~pkh:tz5.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  Log.info "Transfer signed with the Mldsa44 key" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:tz5.alias
      client
  in
  Client.bake_for_and_wait client

(** An ML-DSA-44 key of a keyring can authorise the removal of the tz1 default
    entry — the wallet's "promote tz5, retire tz1" flow. After
    [add_key tz5sub] (signed with the tz1 default) and
    [remove_key "default"] (signed with tz5sub via [--key-name]), the
    ring carries only the tz5 entry. Subsequent transfers signed with
    the tz5 sub-key continue to apply, and a default-routed transfer
    (no [--key-name], i.e. [Signature_alone] dispatched to "default")
    is rejected because "default" no longer exists in the
    authenticator's keys list. *)
let test_retire_default_signed_by_tz5 =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: a tz5 sub-key signs, but cannot remove the \
       default key"
    ~tags:
      (tags
         ["mldsa44"; "tz5"; "retire_default"; "end_to_end"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let tz5 =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Mldsa44
      ~alias:"tz5sub"
  in
  let* () = Client.import_secret_key client tz5.secret_key ~alias:tz5.alias in
  Log.info
    "Add Mldsa44 key %S as a sub-key on bootstrap1's authenticator"
    tz5.alias ;
  let* () = add_key ~name:tz5.alias ~pkh:tz5.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  Log.info "remove_key \"default\" (signed with the tz5 sub-key) is rejected" ;
  (* Tz5 signatures are large enough that the client's default fee
     estimation falls below the baker's minimal-fee floor; pass an
     explicit fee with a margin over the floor to clear the
     [octez-client]-side check before injection. *)
  let* _ =
    spawn_remove_key
      ~fee:(Tez.parse_floating "0.01")
      ~name:"default"
      ~key_name:tz5.alias
      ~src
      client
    |> Process.check_error ~msg:(rex "has no key named")
  in
  Log.info "Transfer signed with the tz5 key under its on-chain name" ;
  let* () =
    Client.transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:tz5.alias
      client
  in
  let* () = Client.bake_for_and_wait client in
  let* keys = get_validator_keys ~pkh:src_pkh client in
  Check.(
    (List.length keys = 3)
      int
      ~__LOC__
      ~error_msg:"Expected the keyring to keep its 3 keys, got %L") ;
  unit

(** Tz5 counterpart of [test_remove_key_then_signature_rejected]: after
    [remove_key] of a tz5 sub-key, a transfer signed under that name is
    rejected: the key is no longer in the keyring. *)
let test_remove_tz5_subkey_then_signature_rejected =
  Protocol.register_test
    ~__FILE__
    ~title:
      "authenticator_contract: remove a tz5 sub-key, then transfer signed by \
       the removed tz5 key is rejected"
    ~tags:(tags ["mldsa44"; "tz5"; "remove_key"; "negative"; "node"; "client"])
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let src = Constant.bootstrap1.alias in
  let* () = upgrade ~src client in
  let src_pkh = Constant.bootstrap1.public_key_hash in
  let tz5 =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Mldsa44
      ~alias:"tz5aux"
  in
  let* () = Client.import_secret_key client tz5.secret_key ~alias:tz5.alias in
  Log.info
    "Add a Mldsa44 sub-key %S so remove_key is allowed (>1 keys)"
    tz5.alias ;
  let* () = add_key ~name:tz5.alias ~pkh:tz5.public_key_hash ~src client in
  let* () = Client.bake_for_and_wait client in
  Log.info "Remove the %S key via the client command" tz5.alias ;
  let* () = remove_key ~name:tz5.alias ~src client in
  let* () = Client.bake_for_and_wait client in
  let* keys_after_remove = get_validator_keys ~pkh:src_pkh client in
  Check.is_false
    (List.exists (fun (n, _) -> n = tz5.alias) keys_after_remove)
    ~__LOC__
    ~error_msg:"%R should be gone after remove_key" ;
  Log.info "Transfer signed with the now-removed tz5 sub-key must be rejected" ;
  let process =
    Client.spawn_transfer
      ~amount:Tez.one
      ~giver:src
      ~receiver:Constant.bootstrap2.alias
      ~burn_cap
      ~fee:transfer_fee
      ~key_name:tz5.alias
      client
  in
  let* _ =
    Process.check_error ~msg:(rex "unknown_key_name|no key named") process
  in
  unit

(* ------------------------------------------------------------------------ *)
(* Registration                                                              *)
(* ------------------------------------------------------------------------ *)

let test_recredit_emptied_account ~title ~upgrade_holder =
  Protocol.register_test ~__FILE__ ~title ~tags:(tags ["recredit"])
  @@ fun protocol ->
  let holder =
    Account.generate_new_key
      ~algo:Tezos_crypto.Signature.Ed25519
      ~alias:"holder"
  in
  let* parameter_file =
    Protocol.write_parameter_file
      ~additional_bootstrap_accounts:
        [
          ( holder,
            Some
              {
                Protocol.default_bootstrap_parameters with
                balance = Some 1_000_000_000L;
              },
            false );
        ]
      ~base:(Right (protocol, Some Constants_test))
      []
  in
  let* _node, client =
    Client.init_with_protocol ~parameter_file `Client ~protocol ()
  in
  let* () =
    Client.import_secret_key client holder.secret_key ~alias:holder.alias
  in
  let pay () =
    Client.spawn_transfer
      ~wait:"none"
      ~amount:Tez.one
      ~giver:Constant.bootstrap1.alias
      ~receiver:holder.alias
      ~burn_cap:Tez.one
      client
  in
  Log.info "While it holds funds, the account is credited" ;
  let* () = pay () |> Process.check in
  let* () = Client.bake_for_and_wait client in
  let*! () = Client.reveal ~src:holder.alias client in
  let* () = Client.bake_for_and_wait client in
  let* () = if upgrade_holder then upgrade ~src:holder.alias client else unit in
  Log.info "The account empties itself" ;
  let* balance = Client.get_balance_for ~account:holder.alias client in
  let fee = Tez.of_mutez_int 1_000 in
  let* () =
    Client.spawn_transfer
      ~wait:"none"
      ~amount:Tez.(balance - fee)
      ~giver:holder.alias
      ~receiver:Constant.bootstrap2.alias
      ~fee
      client
    |> Process.check
  in
  let* () = Client.bake_for_and_wait client in
  let* balance = Client.get_balance_for ~account:holder.alias client in
  Check.((Tez.to_mutez balance = 0) int ~__LOC__)
    ~error_msg:"the balance of the account is %L mutez, expected %R" ;
  Log.info "The emptied account is credited again" ;
  let* () = pay () |> Process.check in
  let* () = Client.bake_for_and_wait client in
  let* balance = Client.get_balance_for ~account:holder.alias client in
  Check.((Tez.to_mutez balance = Tez.to_mutez Tez.one) int ~__LOC__)
    ~error_msg:"the credited balance is %L mutez, expected %R" ;
  unit

let register ~protocols =
  let protocols = List.filter (fun p -> p = Protocol.V027) protocols in
  if protocols = [] then ()
  else (
    (* Implicit accounts. *)
    test_reveal_and_single_key_transfer protocols ;
    test_legacy_account_unchanged protocols ;
    test_recredit_emptied_account
      ~title:
        "post-quantum accounts: an emptied classic account is credited again"
      ~upgrade_holder:false
      protocols ;
    test_recredit_emptied_account
      ~title:
        "post-quantum accounts: an emptied stateful account is credited again"
      ~upgrade_holder:true
      protocols ;
    test_counter_replay_rejected protocols ;
    test_counter_gap_rejected protocols ;
    (* The keyring, a native contract. *)
    test_tza_account_lifecycle protocols ;
    test_authenticator_namespace_populated_at_install protocols ;
    test_manager_slot_deleted_at_install protocols ;
    test_view_single_pk_accept protocols ;
    test_view_single_pk_reject_wrong_sig protocols ;
    test_view_multi_pk_by_name_accept protocols ;
    test_view_multi_pk_unknown_name_reject protocols ;
    test_set_keys_replaces_full_list protocols ;
    test_admin_entrypoint_requires_self_call_at_implicit protocols ;
    test_set_keys_rejects_empty_list protocols ;
    test_set_keys_rejects_too_many_keys protocols ;
    test_remove_key_last_key_rejected protocols ;
    (* End-to-end through the client commands. *)
    test_add_key_then_transfer_with_new_key protocols ;
    test_remove_key_then_signature_rejected protocols ;
    test_set_keys_replaces_default_then_routing protocols ;
    test_authenticator_keys_rpc protocols ;
    test_list_keys_client_command protocols ;
    test_add_key_rejects_name_with_dot protocols ;
    test_add_key_requires_a_name protocols ;
    test_add_key_rejects_overlong_name protocols ;
    test_remove_key_rejects_invalid_name protocols ;
    (* Key names: the client and the keyring agree. *)
    test_onchain_add_key_rejects_name_with_dot protocols ;
    test_onchain_add_key_rejects_overlong_name protocols ;
    test_onchain_add_key_rejects_empty_name protocols ;
    test_both_paths_reject_same_bad_names protocols ;
    (* Rejections and signature schemes. *)
    test_unknown_key_name_rejected protocols ;
    test_keyring_signature_scheme protocols ;
    test_keyring_signature_scheme_bls protocols ;
    test_remote_keyring_proofs protocols ;
    test_keyring_bls_proof_of_possession protocols ;
    test_keyring_signature_scheme_mldsa44 protocols ;
    (* tz5 (Mldsa44) acceptance + retirement scenarios. *)
    test_retire_default_signed_by_tz5 protocols ;
    test_remove_tz5_subkey_then_signature_rejected protocols ;
    (* Regression goldens. *)
    test_protocol_error_ids_pin protocols ;
    (* Delegates. *)
    (* Authorization gas (worst case under MAX_KEYS). *)
    test_authorization_gas_max_keys protocols ;
    (* Authorization gas of stateful accounts of each scheme. *)
    test_authorization_gas_per_algo_secp256k1 protocols ;
    test_authorization_gas_per_algo_p256 protocols ;
    test_authorization_gas_per_algo_mldsa44 protocols)
