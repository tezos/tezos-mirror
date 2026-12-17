(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

module Signature = Tezos_crypto.Signature

(* No wildcard: a new algorithm breaks the build here. *)
let algo_to_string : Signature.algo -> string = function
  | Ed25519 -> "ed25519"
  | Secp256k1 -> "secp256k1"
  | P256 -> "p256"
  | Bls -> "bls"
  | Mldsa44 -> "mldsa44"
  | Slhdsa -> "slhdsa"
  | Bls48 -> "bls48"

(* BLS48-581 (tz7) keys are behind the [tz7_account_enable] constant of the
   protocol: while it is unset, the keyring refuses them, so the switch does
   not draw them. *)
let algos ?(tz7_account_enable = false) () =
  if tz7_account_enable then Signature.algos
  else
    List.filter
      (function Signature.Bls48 -> false | _ -> true)
      Signature.algos

let algo_of_string s =
  List.find_opt
    (fun algo -> String.equal (algo_to_string algo) s)
    Signature.algos

type keyring = {default : Signature.algo; extra : Signature.algo list}

type choice = Keep_implicit | Upgrade_with of keyring

let single algo = {default = algo; extra = []}

(* One of the ten slots is reserved for the rescue key. *)
let max_signing_keys = 9

let max_keys = 3

let keyring_algos {default; extra} = default :: extra

let keyring_to_string keyring =
  String.concat "+" (List.map algo_to_string (keyring_algos keyring))

let keyring_of_string s =
  let algos = List.map algo_of_string (String.split_on_char '+' s) in
  if List.exists Option.is_none algos then None
  else
    match List.filter_map Fun.id algos with
    | default :: extra when List.compare_length_with extra max_signing_keys < 0
      ->
        Some {default; extra}
    | [] | _ :: _ -> None

let choice_to_string = function
  | Keep_implicit -> "none"
  | Upgrade_with keyring -> keyring_to_string keyring

(* The private random state of a draw: a function of the seed, the rank of
   the call in the test and the test only. The rank, unlike an address or an
   alias, is the same at each run of the same test. *)
let rng ~seed ~index ~title =
  Random.State.make [|seed; index; Hashtbl.hash title|]

let draw_algo algos rng =
  List.nth algos (Random.State.int rng (List.length algos))

(* [Keep_implicit] and each kind of algorithm are equally likely; the keyring
   of an upgrade holds 1 to [max_keys] keys, of independent algorithms. *)
let draw ?(max_keys = max_keys) ?tz7_account_enable ~seed ~index ~title () =
  let algos = algos ?tz7_account_enable () in
  let rng = rng ~seed ~index ~title in
  let n = List.length algos in
  if Random.State.int rng (n + 1) = 0 then Keep_implicit
  else
    let count = 1 + Random.State.int rng max_keys in
    match List.init count (fun _ -> draw_algo algos rng) with
    | default :: extra -> Upgrade_with {default; extra}
    | [] -> Keep_implicit

type request = Random | Forced of choice

let request_of_string s =
  match String.lowercase_ascii s with
  | "random" -> Some Random
  | "none" -> Some (Forced Keep_implicit)
  | s ->
      Option.map
        (fun keyring -> Forced (Upgrade_with keyring))
        (keyring_of_string s)

let request_to_string = function
  | Random -> "random"
  | Forced choice -> choice_to_string choice

type confirmation = Bake_for | Baker_running

let env_seed () =
  match Sys.getenv_opt "TEZT_STATEFUL_SEED" with
  | None | Some "" -> None
  | Some s -> (
      match int_of_string_opt s with
      | Some seed -> Some seed
      | None -> Test.fail "TEZT_STATEFUL_SEED is not an integer: %S" s)

let env_request () =
  match Sys.getenv_opt "TEZT_STATEFUL_SWITCH" with
  | None | Some "" -> Random
  | Some s -> (
      match request_of_string s with
      | Some request -> request
      | None ->
          Test.fail
            "TEZT_STATEFUL_SWITCH is not one of random, none, or a keyring: \
             algorithms (ed25519, secp256k1, p256, bls, mldsa44, slhdsa) \
             joined by +, the first being the default key: %S"
            s)

(* The seed, and where it comes from. *)
let seed_of_env_or_fresh () =
  match env_seed () with
  | Some seed -> seed
  | None -> Random.State.bits (Random.State.make_self_init ())

(* The seed of the running test, drawn at its first call, and the number of
   calls it made. Reset before each test, so the seed is fresh at each run
   and the ranks start at 0. *)
type test_draws = {seed : int; mutable calls : int}

let test_draws : test_draws option ref = ref None

let () = Test.declare_reset_function (fun () -> test_draws := None)

(* The seed of the test and the rank of this call in it. *)
let next_draw () =
  match !test_draws with
  | Some draws ->
      let index = draws.calls in
      draws.calls <- index + 1 ;
      (draws.seed, index)
  | None ->
      let seed = seed_of_env_or_fresh () in
      test_draws := Some {seed; calls = 1} ;
      (seed, 0)

let resolve ~tz7_account_enable ~seed ~index ~title = function
  | Random -> draw ~tz7_account_enable ~seed ~index ~title ()
  | Forced choice -> choice

(* Whether the client is a mockup client, whose default synchronous mode
   bakes the operations it injects. *)
let is_mockup client =
  match Client.get_mode client with
  | Mockup -> true
  | Client _ | Light _ | Proxy _ -> false

(* Run the client commands [commands], one operation each, and confirm them
   all at once: with [Bake_for], they are injected one after the other and a
   single block is baked; with a running baker, they are injected together and
   each waits for its inclusion; with a mockup client, injecting bakes. *)
let run_all client ~confirmation ?bake_keys commands =
  let mockup = is_mockup client in
  let command args wait =
    Client.spawn_command client (wait @ args @ ["--burn-cap"; "2"])
  in
  match (confirmation, mockup, commands) with
  | _, _, [] -> unit
  | _, true, _ ->
      Lwt_list.iter_s (fun args -> command args [] |> Process.check) commands
  | Bake_for, false, _ ->
      let* () =
        Lwt_list.iter_s
          (fun args -> command args ["--wait"; "none"] |> Process.check)
          commands
      in
      Client.bake_for_and_wait ?keys:bake_keys client
  | Baker_running, false, _ ->
      let processes =
        List.map (fun args -> command args ["--wait"; "1"]) commands
      in
      Lwt_list.iter_p Process.check processes

(* The keys of the keyring of [account], generated in the wallet. The first
   one is the default key. *)
let generate_keys client ~(account : Account.key) keyring =
  Lwt_list.mapi_s
    (fun i algo ->
      let alias = sf "stateful_%s_%d" account.alias i in
      let* (_ : string) =
        Client.gen_keys ~force:true ~alias ~sig_alg:(algo_to_string algo) client
      in
      Client.show_address ~alias client)
    (keyring_algos keyring)

(* Switch the accounts [upgrades] to stateful addresses, with the given
   keyrings, in two groups of operations: all the upgrades, then all the
   changes of keyring. The level advances by two blocks, whatever the number
   of accounts. *)
let upgrade client ~confirmation ?bake_keys upgrades =
  let* prepared =
    Lwt_list.map_s
      (fun ((account : Account.key), keyring) ->
        let rescue = "rescue_" ^ account.alias in
        let* (_ : string) =
          Client.gen_keys ~force:true ~alias:rescue ~sig_alg:"slhdsa" client
        in
        let* keys = generate_keys client ~account keyring in
        return (account, rescue, keys))
      upgrades
  in
  let* () =
    run_all
      client
      ~confirmation
      ?bake_keys
      (List.map
         (fun ((account : Account.key), rescue, _keys) ->
           [
             "upgrade";
             account.alias;
             "to";
             "stateful";
             "account";
             "with";
             "rescue";
             "key";
             rescue;
             "--yes";
           ])
         prepared)
  in
  let* () =
    run_all
      client
      ~confirmation
      ?bake_keys
      (List.map
         (fun ((account : Account.key), _rescue, keys) ->
           (* The first key is the default key, the others are named k1, k2... *)
           let named =
             List.mapi
               (fun i (key : Account.key) ->
                 let name = if i = 0 then "default" else sf "k%d" i in
                 name ^ "=" ^ key.public_key_hash)
               keys
           in
           ["set"; "keys"; "for"; account.alias; "to"] @ named)
         prepared)
  in
  return
    (List.map
       (fun ((account : Account.key), _rescue, keys) ->
         match keys with
         | (key : Account.key) :: _ ->
             {
               account with
               public_key = key.public_key;
               secret_key = key.secret_key;
             }
         | [] -> account)
       prepared)

(* The choice of the next call, resolved and logged. *)
let draw_choice ?seed ?request ?choice ~tz7_account_enable
    (account : Account.key) =
  let title = Test.current_test_title () in
  let test_seed, index = next_draw () in
  let seed = Option.value seed ~default:test_seed in
  let request =
    match (choice, request) with
    | Some choice, _ -> Forced choice
    | None, Some request -> request
    | None, None -> env_request ()
  in
  let choice = resolve ~tz7_account_enable ~seed ~index ~title request in
  Log.info
    "stateful switch: test=%s call=%d account=%s seed=%d choice=%s"
    title
    index
    account.alias
    seed
    (choice_to_string choice) ;
  (* The request, not the choice of this call: the same variables replay
     every call of the test. *)
  Log.info
    "stateful switch: replay with TEZT_STATEFUL_SEED=%d TEZT_STATEFUL_SWITCH=%s"
    seed
    (request_to_string request) ;
  choice

let maybe_switch_accounts_keys ?(confirmation = Bake_for) ?bake_keys ?seed
    ?request ?choice ~protocol client accounts =
  (* Only protocol V (027) has stateful accounts. *)
  if Protocol.number protocol <> 027 then return accounts
  else
    (* The draw follows the constants of the chain: it does not choose a
         key the keyring would refuse. *)
    let* constants =
      Client.RPC.call client @@ RPC.get_chain_block_context_constants ()
    in
    let tz7_account_enable =
      JSON.(constants |-> "tz7_account_enable" |> as_bool_opt)
      |> Option.value ~default:false
    in
    (* One draw per account, in order. *)
    let choices =
      List.map
        (fun account ->
          ( account,
            draw_choice ?seed ?request ?choice ~tz7_account_enable account ))
        accounts
    in
    let upgrades =
      List.filter_map
        (fun (account, choice) ->
          match choice with
          | Keep_implicit -> None
          | Upgrade_with keyring -> Some (account, keyring))
        choices
    in
    let* switched = upgrade client ~confirmation ?bake_keys upgrades in
    (* The keys to sign with, in the order of [accounts]. *)
    let switched =
      List.map2
        (fun (account : Account.key) key -> (account.alias, key))
        (List.map fst upgrades)
        switched
    in
    return
      (List.map
         (fun (account : Account.key) ->
           Option.value (List.assoc_opt account.alias switched) ~default:account)
         accounts)

let maybe_switch_to_stateful ?confirmation ?bake_keys ?seed ?request ?choice
    ~protocol client account =
  let* keys =
    maybe_switch_accounts_keys
      ?confirmation
      ?bake_keys
      ?seed
      ?request
      ?choice
      ~protocol
      client
      [account]
  in
  match keys with [key] -> return key | _ -> return account

let maybe_switch_accounts ?confirmation ?bake_keys ~protocol client accounts =
  let* (_ : Account.key list) =
    maybe_switch_accounts_keys
      ?confirmation
      ?bake_keys
      ~protocol
      client
      accounts
  in
  unit
