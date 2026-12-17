(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Randomized switch of a test account to a stateful address.

    Most Tezt tests only exercise implicit accounts (tz1..tz4). A stateful
    address changes who may sign for an account: once upgraded, the keys of
    its keyring sign, not the key of the address. Instead of duplicating the
    tests, {!maybe_switch_to_stateful} is called at the start of a test, and
    decides at random whether the manager accounts of the test become
    stateful addresses, and with which signature algorithms (a keyring of one
    to {!max_keys} keys). The test and its assertions stay unchanged.

    {b Every test that signs manager operations with an account of the
    bootstrap set, through the client, should call {!maybe_switch_to_stateful}
    for that account before anything else}, unless a reason is recorded in
    the list of exclusions of [tezt/tests/stateful_switch_exclusions.ml].

    {2 Replay}

    The helper logs one line per call:
    {v
    stateful switch: test=<title> call=<i> account=<alias> seed=<n> choice=<choice>
    v}
    followed by the environment variables that replay it. Each call makes a
    draw of its own. The choice is a function of the seed of the test, the
    rank [i] of the call in the test (0 for its first call) and the test
    title, drawn from a private [Random.State]: the global [Random] of the
    test is not used (Tezt seeds it with a fixed value per test) and is left
    untouched. The rank, unlike an address, is the same at each run, so one
    seed replays every call of a test, as long as the test makes its calls
    in a fixed order (one after the other, not concurrently).

    - [TEZT_STATEFUL_SEED=<n>] fixes the seed. When unset, a fresh seed is
      drawn at the first call of each test, at each run, and logged.
    - [TEZT_STATEFUL_SWITCH=random] (the default) draws the choice;
      [none] keeps the accounts implicit; a keyring is written as its
      algorithms joined by [+], the first being the [default] key, for
      instance [ed25519], [slhdsa] or [mldsa44+bls+slhdsa].

    {2 Grouping}

    {!maybe_switch_accounts_keys} switches several accounts at once: the
    upgrades of all the accounts are injected, then confirmed together, then
    the changes of keyring of all the accounts, confirmed together. It costs
    two blocks, whatever the number of accounts, and none when all of them
    stay implicit. *)

(** The signature algorithms allowed in a keyring are those of
    {!Tezos_crypto.Signature.algo}. Algorithms are written as the argument of
    the [--sig] option of the client: [ed25519], [secp256k1], [p256], [bls],
    [mldsa44] and [slhdsa]. *)

(** [algos ?tz7_account_enable ()] are the algorithms the switch draws:
    those of {!Tezos_crypto.Signature.algos}, without BLS48-581 (tz7) unless
    [tz7_account_enable] (default [false]), the constant of the protocol
    which lets keyrings hold such keys. *)
val algos : ?tz7_account_enable:bool -> unit -> Tezos_crypto.Signature.algo list

(** The value of the [--sig] argument of the client for an algorithm. *)
val algo_to_string : Tezos_crypto.Signature.algo -> string

(** [algo_of_string s] is the inverse of {!algo_to_string}. *)
val algo_of_string : string -> Tezos_crypto.Signature.algo option

(** The keys of the keyring of an upgraded account: [default] is the key named
    [default], which signs; [extra] are the keys named [k1], [k2]... in this
    order. A keyring holds at least one key. *)
type keyring = {
  default : Tezos_crypto.Signature.algo;
  extra : Tezos_crypto.Signature.algo list;
}

(** The keyring of a single key. *)
val single : Tezos_crypto.Signature.algo -> keyring

(** The number of keys of a drawn keyring is uniform in [1..max_keys]. *)
val max_keys : int

(** The algorithms of a keyring, the default key first. *)
val keyring_algos : keyring -> Tezos_crypto.Signature.algo list

(** The algorithms of the keyring joined by [+], in the spelling of
    {!algo_to_string}, for instance [mldsa44+bls+slhdsa]. *)
val keyring_to_string : keyring -> string

(** [keyring_of_string s] is the inverse of {!keyring_to_string}; at most nine
    signing keys fit alongside the mandatory rescue key. *)
val keyring_of_string : string -> keyring option

type choice =
  | Keep_implicit  (** The account stays an implicit account. *)
  | Upgrade_with of keyring  (** The account is upgraded with this keyring. *)

(** [none] for [Keep_implicit], otherwise {!keyring_to_string}. *)
val choice_to_string : choice -> string

(** [draw ?max_keys ?tz7_account_enable ~seed ~index ~title ()] is the choice of the call of rank
    [index] (from 0) of the test [title]. [Keep_implicit] and each algorithm
    of [algos ?tz7_account_enable ()] are drawn uniformly as the first step
    (with 6 algorithms, [Keep_implicit] is one seventh); an upgrade then draws
    the number of keys uniformly in [1..max_keys] (default {!max_keys}), and
    the algorithm of each key independently and uniformly. A pure function: it uses a private
    [Random.State] seeded from its arguments. *)
val draw :
  ?max_keys:int ->
  ?tz7_account_enable:bool ->
  seed:int ->
  index:int ->
  title:string ->
  unit ->
  choice

(** What [TEZT_STATEFUL_SWITCH] asks for. *)
type request = Random  (** Draw the choice with {!draw}. *) | Forced of choice

(** [request_of_string s] parses the value of [TEZT_STATEFUL_SWITCH]. *)
val request_of_string : string -> request option

(** [request_to_string request] is the value of [TEZT_STATEFUL_SWITCH] which
    asks for [request]. *)
val request_to_string : request -> string

(** How the operations of the switch (the upgrades, then the changes of
    keyring) are confirmed. *)
type confirmation =
  | Bake_for
      (** No baker runs: the operations of a group are injected, then the
          helper bakes one block ([bake_for_and_wait]). With a mockup client,
          in its default synchronous mode, injecting an operation bakes it:
          nothing more is done. *)
  | Baker_running
      (** A baker runs and includes the operations: the helper waits for
          the inclusion of each ([--wait 1]) and bakes nothing. *)

(** [maybe_switch_accounts_keys ?confirmation ?bake_keys ?seed ?request ?choice
    ~protocol client accounts] switches each of [accounts], manager accounts
    of the wallet of [client], to a stateful address, depending on its choice,
    and returns the accounts to sign with, in the same order.

    There is one draw per account, in order (one rank each, see the replay
    section). The choice is [choice] when given, for every account; otherwise
    it is resolved from [request] and [seed], which default to
    [TEZT_STATEFUL_SWITCH] and the seed of the test. The arguments [seed] and
    [request] are for the tests of the helper itself: the environment is
    shared by the tests that run concurrently. Nothing is run, and the
    accounts are returned unchanged, for a protocol other than Alpha, where
    stateful addresses do not exist.

    The upgraded accounts get an SLH-DSA rescue key, are upgraded in place,
    get the keys of their keyring and set it with one operation (which keeps
    the rescue key), the first key being [default] and the others [k1],
    [k2]... The wallet entry of the address
    is kept. The client then signs for the account with its [default] key, so
    a test that goes through the client does not change. The upgrades of all
    the accounts are injected and confirmed together, then the changes of
    keyring: with [Bake_for] the level advances by two blocks, whatever the
    number of accounts, and by none when all stay implicit. The accounts pay
    the fees of their two operations and consume two counters.

    The returned key keeps the alias and the public key hash of the account;
    its public and secret keys are those of the new [default] key (the
    account unchanged when it stays implicit). Tests which sign on the Tezt
    side (for example with [Operation.Manager ~signer]) should sign with the
    returned key. [confirmation] defaults to [Bake_for].

    [bake_keys] are the aliases of the keys which bake the blocks of the
    switch ([--keys] of [bake for]); by default the client chooses, bootstrap1.
    Use it for a test which checks the balance of bootstrap1, whose rewards
    would change it. It has no effect with [Baker_running], where the helper
    bakes nothing. *)
val maybe_switch_accounts_keys :
  ?confirmation:confirmation ->
  ?bake_keys:string list ->
  ?seed:int ->
  ?request:request ->
  ?choice:choice ->
  protocol:Protocol.t ->
  Client.t ->
  Account.key list ->
  Account.key list Lwt.t

(** [maybe_switch_to_stateful ... account] is {!maybe_switch_accounts_keys}
    for the single account [account]. *)
val maybe_switch_to_stateful :
  ?confirmation:confirmation ->
  ?bake_keys:string list ->
  ?seed:int ->
  ?request:request ->
  ?choice:choice ->
  protocol:Protocol.t ->
  Client.t ->
  Account.key ->
  Account.key Lwt.t

(** Same as {!maybe_switch_accounts_keys}, dropping the returned keys: for the
    tests that sign through the client only. *)
val maybe_switch_accounts :
  ?confirmation:confirmation ->
  ?bake_keys:string list ->
  protocol:Protocol.t ->
  Client.t ->
  Account.key list ->
  unit Lwt.t
