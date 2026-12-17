(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Tezt helper [Stateful_switch]
   Invocation:   dune exec tezt/tests/main.exe -- --file stateful_switch_test.ml
   Subject:      The replay of the randomized switch of an account to a
                 stateful address: the choice is a function of the seed, a
                 forced choice is obeyed, the global [Random] is left
                 untouched, and an account upgraded and rotated by the
                 helper signs a transfer with the key of the chosen algorithm.
*)

module Signature = Tezos_crypto.Signature

let team = Tag.layer1

let tags = [team; "client"; "stateful"; "switch"]

let draw_choices ~seed ?(index = 0) ~title n =
  List.init n (fun i -> Stateful_switch.draw ~seed:(seed + i) ~index ~title ())

let draws ~seed ?index ~title n =
  List.map Stateful_switch.choice_to_string (draw_choices ~seed ?index ~title n)

(* The algorithms of the keyring of a choice. *)
let choice_algos = function
  | Stateful_switch.Keep_implicit -> []
  | Upgrade_with keyring -> Stateful_switch.keyring_algos keyring

let test_draw_is_a_function_of_the_seed () =
  Test.register
    ~__FILE__
    ~title:"stateful switch: the draw is a function of the seed"
    ~tags:(tags @ ["draw"])
    ~uses_node:false
    ~uses_client:false
  @@ fun () ->
  let title = "some test" in
  let first = draws ~seed:42 ~title 200 in
  let second = draws ~seed:42 ~title 200 in
  Check.(
    (first = second)
      (list string)
      ~__LOC__
      ~error_msg:"the same seeds drew %L, then %R") ;
  Log.info "Every choice is reachable" ;
  let many_choices = draw_choices ~seed:0 ~title 4000 in
  let many = List.map Stateful_switch.choice_to_string many_choices in
  let drawn_algos =
    List.sort_uniq compare (List.concat_map choice_algos many_choices)
  in
  if not (List.mem Stateful_switch.Keep_implicit many_choices) then
    Test.fail "none was never drawn" ;
  List.iter
    (fun algo ->
      if not (List.mem algo drawn_algos) then
        Test.fail
          "the algorithm %s was never drawn"
          (Stateful_switch.algo_to_string algo))
    (Stateful_switch.algos ()) ;
  Log.info "Every number of keys from 1 to max_keys is drawn, and no other" ;
  let counts =
    List.sort_uniq
      compare
      (List.filter_map
         (function
           | Stateful_switch.Keep_implicit -> None
           | choice -> Some (List.length (choice_algos choice)))
         many_choices)
  in
  Check.(
    (counts = List.init Stateful_switch.max_keys (fun i -> i + 1))
      (list int)
      ~__LOC__
      ~error_msg:"the keyrings drawn hold %L keys, expected %R") ;
  Log.info "Keeping the account implicit is one choice among the others" ;
  let kept = List.length (List.filter (( = ) "none") many) in
  let expected_kept =
    List.length many / (List.length (Stateful_switch.algos ()) + 1)
  in
  if abs (kept - expected_kept) > expected_kept / 4 then
    Test.fail
      "none was drawn %d times in %d draws, expected about %d"
      kept
      (List.length many)
      expected_kept ;
  Log.info "The choice depends on the rank of the call and the test" ;
  let other_index = draws ~seed:42 ~index:1 ~title 200 in
  let other_title = draws ~seed:42 ~title:"another test" 200 in
  Check.(
    (first <> other_index)
      (list string)
      ~__LOC__
      ~error_msg:"two calls of a test drew the same choices %L") ;
  Check.(
    (first <> other_title)
      (list string)
      ~__LOC__
      ~error_msg:"two tests drew the same choices %L") ;
  unit

let test_draw_leaves_the_global_random_alone () =
  Test.register
    ~__FILE__
    ~title:"stateful switch: the draw does not use the global Random"
    ~tags:(tags @ ["draw"])
    ~uses_node:false
    ~uses_client:false
  @@ fun () ->
  Random.init 7 ;
  let expected = List.init 10 (fun _ -> Random.bits ()) in
  Random.init 7 ;
  ignore (draws ~seed:1 ~title:"t" 100) ;
  let actual = List.init 10 (fun _ -> Random.bits ()) in
  Check.(
    (expected = actual)
      (list int)
      ~__LOC__
      ~error_msg:"the draws shifted the global Random: %L, expected %R") ;
  unit

let test_requests () =
  Test.register
    ~__FILE__
    ~title:"stateful switch: the requests of the environment"
    ~tags:(tags @ ["request"])
    ~uses_node:false
    ~uses_client:false
  @@ fun () ->
  let open Stateful_switch in
  let check s expected =
    let actual = request_of_string s in
    if actual <> expected then Test.fail "request_of_string %S is unexpected" s
  in
  check "random" (Some Random) ;
  check "none" (Some (Forced Keep_implicit)) ;
  check "slhdsa" (Some (Forced (Upgrade_with (single Signature.Slhdsa)))) ;
  check "bls" (Some (Forced (Upgrade_with (single Signature.Bls)))) ;
  check
    "mldsa44+bls+slhdsa"
    (Some
       (Forced
          (Upgrade_with
             {default = Signature.Mldsa44; extra = [Signature.Bls; Slhdsa]}))) ;
  check "slhdsa:sha2-128s" None ;
  check "rsa" None ;
  check "bls+" None ;
  check "+bls" None ;
  check "bls+rsa" None ;
  check (String.concat "+" (List.init 10 (fun _ -> "bls"))) None ;
  if request_of_string (String.concat "+" (List.init 9 (fun _ -> "bls"))) = None
  then Test.fail "a keyring of nine signing keys and a rescue key is refused" ;
  List.iter
    (fun algo ->
      let s = algo_to_string algo in
      if algo_of_string s <> Some algo then
        Test.fail "the algorithm %s does not round-trip" s)
    (Stateful_switch.algos ()) ;
  (* A keyring writes back as it was read. *)
  List.iter
    (fun choice ->
      let s = choice_to_string choice in
      if request_of_string s <> Some (Forced choice) then
        Test.fail "the choice %s does not round-trip" s)
    (draw_choices ~seed:3 ~title:"t" 200) ;
  unit

(* The list of exclusions names tests which exist: a renamed or removed test
   leaves its entry behind otherwise. *)
let test_exclusions () =
  Test.register
    ~__FILE__
    ~title:"stateful switch: the exclusions name existing tests"
    ~tags:(tags @ ["exclusions"])
    ~uses_node:false
    ~uses_client:false
  @@ fun () ->
  let contains haystack needle =
    let n = String.length needle and h = String.length haystack in
    let rec at i =
      i + n <= h && (String.sub haystack i n = needle || at (i + 1))
    in
    at 0
  in
  List.iter
    (fun {Stateful_switch_exclusions.file; title; reason} ->
      if reason = "" then Test.fail "no reason for %s: %s" file title ;
      let path = Filename.concat "tezt/tests" file in
      if not (Sys.file_exists path) then
        Test.fail "the excluded file %s does not exist" path ;
      if not (contains (read_file path) (Printf.sprintf "%S" title)) then
        Test.fail "the excluded test %s: %s does not exist" file title)
    Stateful_switch_exclusions.all ;
  unit

let setup protocol =
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Constants_test))
      [(["delegate_parameters_activation_delay"], `Int 0)]
  in
  Client.init_with_protocol ~parameter_file `Client ~protocol ()

let balance client (account : Account.key) =
  let* b = Client.get_balance_for ~account:account.public_key_hash client in
  return (Tez.to_mutez b)

(* The size in bytes of the signatures of an algorithm: the key of the account
   signs the operation, and the generic signature of the RPC has no prefix of
   its algorithm, so its size tells it. *)
let signature_size = function
  | Signature.Ed25519 | Secp256k1 | P256 -> 64
  | Bls -> 96
  | Mldsa44 -> 2420
  | Slhdsa -> 7856
  | Bls48 -> Signature.Bls48.size

(* The signature of the last operation of the head, in the manager pass. *)
let last_manager_signature client =
  let* json = Client.RPC.call client @@ RPC.get_chain_block_operations () in
  let manager = JSON.(json |=> 3 |> as_list) in
  match List.rev manager with
  | [] -> Test.fail "no manager operation in the head"
  | op :: _ ->
      (* The signature of an operation of a stateful account names the key
         of the keyring which signed, and the authenticator it was made for. *)
      let signature = JSON.(op |-> "signature") in
      Check.(
        (JSON.(signature |-> "key_name" |> as_string) = "default")
          string
          ~error_msg:"the operation is signed by the key %L, expected %R") ;
      return JSON.(signature |-> "signature" |> as_string)

let tag_of_algo algo =
  String.map
    (function ':' | '-' -> '_' | c -> c)
    (Stateful_switch.algo_to_string algo)

let test_forced_choice =
  let register algo =
    Protocol.register_test
      ~__FILE__
      ~title:
        (Printf.sprintf
           "stateful switch: a transfer signed with the %s default key of an \
            upgraded account"
           (Stateful_switch.algo_to_string algo))
      ~tags:(tags @ ["forced"; tag_of_algo algo])
      ~supports:(Protocol.Between_protocols (027, 027))
    @@ fun protocol ->
    let* _node, client = setup protocol in
    let account = Constant.bootstrap1 in
    let receiver = Constant.bootstrap3 in
    let baker = Constant.bootstrap2 in
    let* key =
      Stateful_switch.maybe_switch_to_stateful
        ~choice:(Upgrade_with (Stateful_switch.single algo))
        ~protocol
        client
        account
    in
    Check.(
      (key.public_key_hash = account.public_key_hash)
        string
        ~error_msg:"the address changed: %L, expected %R") ;
    Check.(
      (key.public_key <> account.public_key)
        string
        ~error_msg:"the default key is still the key of the address") ;
    Log.info "The address key is forgotten: only the keyring signs" ;
    let* () =
      Client.spawn_command
        client
        ["forget"; "address"; account.alias; "--force"]
      |> Process.check
    in
    let* before = balance client receiver in
    let* () =
      Client.transfer
        ~wait:"none"
        ~amount:(Tez.of_int 3)
        ~giver:account.public_key_hash
        ~receiver:receiver.alias
        client
    in
    (* The alias of the baker key of the account was forgotten. *)
    let* () = Client.bake_for_and_wait ~keys:[baker.alias] client in
    let* after = balance client receiver in
    Check.(
      (after = before + 3_000_000)
        int
        ~error_msg:"the receiver has %L mutez, expected %R") ;
    let* signature = last_manager_signature client in
    let size =
      Bytes.length
        (Tezos_crypto.Signature.to_bytes
           (Tezos_crypto.Signature.of_b58check_exn signature))
    in
    Log.info "The signature has %d bytes" size ;
    Check.(
      (size = signature_size algo)
        int
        ~error_msg:"the signature has %L bytes, expected %R") ;
    unit
  in
  fun protocols ->
    List.iter (fun algo -> register algo protocols) (Stateful_switch.algos ())

let test_keep_implicit =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful switch: a forced none keeps the account implicit"
    ~tags:(tags @ ["forced"; "none"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let account = Constant.bootstrap1 in
  let* level = Client.level client in
  let* key =
    Stateful_switch.maybe_switch_to_stateful
      ~choice:Keep_implicit
      ~protocol
      client
      account
  in
  let* level' = Client.level client in
  Check.((level = level') int ~error_msg:"the level moved: %L, expected %R") ;
  Check.(
    (key = account)
      Account.key_typ
      ~error_msg:"the account changed: %L, expected %R") ;
  unit

(* The environment variables replay the choice of a seed: the choice
   is drawn, then forced with the same value. *)
let test_replay =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful switch: a logged seed replays its choice"
    ~tags:(tags @ ["replay"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let account = Constant.bootstrap1 in
  let title = Test.current_test_title () in
  (* A seed which draws an upgrade. *)
  let rec find seed =
    match Stateful_switch.draw ~seed ~index:0 ~title () with
    | Upgrade_with _ as choice -> (seed, choice)
    | Keep_implicit -> find (seed + 1)
  in
  let seed, choice = find 0 in
  Log.info "seed %d draws %s" seed (Stateful_switch.choice_to_string choice) ;
  let* _node, client = setup protocol in
  let* key =
    Stateful_switch.maybe_switch_to_stateful
      ~seed
      ~request:Random
      ~protocol
      client
      account
  in
  Check.(
    (key.public_key <> account.public_key)
      string
      ~error_msg:"the seed did not upgrade the account (key %L)") ;
  let* shown =
    Client.show_address ~alias:("stateful_" ^ account.alias ^ "_0") client
  in
  Check.(
    (shown.public_key = key.public_key)
      string
      ~error_msg:"the key of the account is %R, expected %L") ;
  unit

(* With a running baker the helper bakes nothing: it waits for the baker to
   include the two operations of the switch. *)
let test_baker_running =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful switch: a running baker includes the operations"
    ~tags:(tags @ ["baker"])
    ~uses:(fun _protocol -> [Constant.octez_agnostic_baker])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* parameter_file =
    Protocol.write_parameter_file
      ~base:(Right (protocol, Some Constants_test))
      [(["delegate_parameters_activation_delay"], `Int 0)]
  in
  let* node, client =
    Client.init_with_protocol
      ~parameter_file
      ~timestamp:Now
      `Client
      ~protocol
      ()
  in
  let account = Constant.bootstrap1 in
  let* _baker = Agnostic_baker.init node client in
  let* level = Client.level client in
  let* key =
    Stateful_switch.maybe_switch_to_stateful
      ~confirmation:Baker_running
      ~choice:(Upgrade_with (Stateful_switch.single Mldsa44))
      ~protocol
      client
      account
  in
  let* level' = Client.level client in
  Check.((key.public_key <> account.public_key) string)
    ~error_msg:"the default key is still the key of the address" ;
  Check.((level' >= level + 2) int)
    ~error_msg:"the level is %L, expected at least %R" ;
  let receiver = Constant.bootstrap3 in
  let* () =
    Client.transfer
      ~wait:"1"
      ~amount:(Tez.of_int 3)
      ~giver:account.alias
      ~receiver:receiver.alias
      client
  in
  unit

(* One seed replays every call of a test: the calls share the seed of the
   test, and each makes its own draw, from its rank in the test. *)
let test_replay_all_calls =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful switch: a logged seed replays every call of a test"
    ~tags:(tags @ ["replay"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let title = Test.current_test_title () in
  let upgrades seed index =
    match Stateful_switch.draw ~seed ~index ~title () with
    | Upgrade_with _ -> true
    | Keep_implicit -> false
  in
  (* A seed whose first call upgrades and whose second call does not: the
     second call does not repeat the draw of the first. *)
  let rec find seed =
    if upgrades seed 0 && not (upgrades seed 1) then seed else find (seed + 1)
  in
  let seed = find 0 in
  Log.info "seed %d upgrades the first call only" seed ;
  let* _node, client = setup protocol in
  let switch (account : Account.key) =
    Stateful_switch.maybe_switch_to_stateful
      ~seed
      ~request:Random
      ~protocol
      client
      account
  in
  let* first = switch Constant.bootstrap1 in
  let* second = switch Constant.bootstrap2 in
  Check.(
    (first.public_key <> Constant.bootstrap1.public_key)
      string
      ~error_msg:"the first call did not upgrade its account (key %L)") ;
  Check.(
    (second.public_key = Constant.bootstrap2.public_key)
      string
      ~error_msg:"the second call upgraded its account (key %L)") ;
  unit

(* Check the rescue key generated for this account and return its signing keys. *)
let signing_keys_of client (account : Account.key) =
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
  let entries =
    JSON.as_list keys
    |> List.map (fun entry ->
           ( JSON.(entry |-> "name" |> as_string),
             JSON.(entry |-> "public_key" |> as_string) ))
  in
  let rescue, signing =
    List.partition (fun (name, _) -> String.equal name "rescue_key") entries
  in
  let* expected =
    Client.show_address ~alias:("rescue_" ^ account.alias) client
  in
  Check.(
    (List.map snd rescue = [expected.public_key])
      (list string)
      ~__LOC__
      ~error_msg:"the rescue keys are %L, expected %R") ;
  return signing

let keyring_string = "mldsa44+bls+slhdsa"

(* A forced keyring of several keys is installed as it was asked: the first
   key is [default], the others are named k1, k2..., and the account signs
   with [default] when its address key is forgotten. *)
let test_keyring =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful switch: a forced keyring of three keys is installed"
    ~tags:(tags @ ["forced"; "keyring"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let account = Constant.bootstrap1 in
  let receiver = Constant.bootstrap3 in
  let baker = Constant.bootstrap2 in
  let request =
    match Stateful_switch.request_of_string keyring_string with
    | Some request -> request
    | None -> Test.fail "the keyring %s is not parsed" keyring_string
  in
  let* key =
    Stateful_switch.maybe_switch_to_stateful ~request ~protocol client account
  in
  let* keyring = signing_keys_of client account in
  Check.(
    (List.map fst keyring = ["default"; "k1"; "k2"])
      (list string)
      ~__LOC__
      ~error_msg:"the names of the keyring are %L, expected %R") ;
  let* generated =
    Lwt_list.map_s
      (fun i ->
        Client.show_address ~alias:(sf "stateful_%s_%d" account.alias i) client)
      [0; 1; 2]
  in
  Check.(
    (List.map snd keyring
    = List.map (fun (key : Account.key) -> key.public_key) generated)
      (list string)
      ~__LOC__
      ~error_msg:"the keys of the keyring are %L, expected %R") ;
  Check.(
    (key.public_key = (List.hd generated).public_key)
      string
      ~__LOC__
      ~error_msg:"the returned key is %L, expected the default key %R") ;
  List.iter2
    (fun (_, public_key) prefix ->
      if not (String.starts_with ~prefix public_key) then
        Test.fail "the key %s does not start with %s" public_key prefix)
    keyring
    ["mdpk"; "BLpk"; "SLpk"] ;
  Log.info "The address key is forgotten: only the keyring signs" ;
  let* () =
    Client.spawn_command client ["forget"; "address"; account.alias; "--force"]
    |> Process.check
  in
  let* before = balance client receiver in
  let* () =
    Client.transfer
      ~wait:"none"
      ~amount:(Tez.of_int 3)
      ~giver:account.public_key_hash
      ~receiver:receiver.alias
      client
  in
  let* () = Client.bake_for_and_wait ~keys:[baker.alias] client in
  let* after = balance client receiver in
  Check.(
    (after = before + 3_000_000)
      int
      ~error_msg:"the receiver has %L mutez, expected %R") ;
  unit

(* The switch of several accounts costs two blocks, whatever their number. *)
let test_grouped_blocks =
  Protocol.register_test
    ~__FILE__
    ~title:"stateful switch: three accounts are switched in two blocks"
    ~tags:(tags @ ["forced"; "grouped"])
    ~supports:(Protocol.Between_protocols (027, 027))
  @@ fun protocol ->
  let* _node, client = setup protocol in
  let accounts =
    [Constant.bootstrap1; Constant.bootstrap2; Constant.bootstrap3]
  in
  let* level = Client.level client in
  let* keys =
    Stateful_switch.maybe_switch_accounts_keys
      ~choice:(Upgrade_with (Stateful_switch.single Ed25519))
      ~protocol
      client
      accounts
  in
  let* level' = Client.level client in
  Check.(
    (level' = level + 2)
      int
      ~__LOC__
      ~error_msg:"the level is %L, expected %R: two blocks for three accounts") ;
  Check.(
    (List.map (fun (key : Account.key) -> key.public_key_hash) keys
    = List.map (fun (key : Account.key) -> key.public_key_hash) accounts)
      (list string)
      ~error_msg:"the accounts returned are %L, expected %R") ;
  let* () =
    Lwt_list.iter_s
      (fun (account : Account.key) ->
        let* keyring = signing_keys_of client account in
        Check.(
          (List.map fst keyring = ["default"])
            (list string)
            ~error_msg:"the names of the keyring are %L, expected %R") ;
        unit)
      accounts
  in
  Log.info "Nothing is run when all the accounts stay implicit" ;
  let* (_ : Account.key list) =
    Stateful_switch.maybe_switch_accounts_keys
      ~choice:Keep_implicit
      ~protocol
      client
      accounts
  in
  let* level'' = Client.level client in
  Check.(
    (level'' = level')
      int
      ~__LOC__
      ~error_msg:"the level moved to %L, expected %R") ;
  unit

let register ~protocols =
  test_keyring protocols ;
  test_grouped_blocks protocols ;
  test_baker_running protocols ;
  test_draw_is_a_function_of_the_seed () ;
  test_draw_leaves_the_global_random_alone () ;
  test_requests () ;
  test_exclusions () ;
  test_forced_choice protocols ;
  test_keep_implicit protocols ;
  test_replay protocols ;
  test_replay_all_calls protocols
