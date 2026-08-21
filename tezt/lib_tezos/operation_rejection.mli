(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Shared, parametric checker for operations the protocol plugin is meant to
    reject.

    Such an operation is checked against every stage of the node pipeline where
    the plugin may reject it. Each stage is a named parameter; the "allowed to
    progress" ones default to [false] (expected REJECTED here):

    - [injectable] (defaults to [true]): the operation can be injected. Local
      injection uses the fast-path that bypasses [pre_filter], so an operation
      the plugin would not propagate is still typically injectable; only an
      operation refused by operation validation itself is not. When [false], the
      injection is asserted to fail and no further stage is checked.
    - [propagated]: after a mempool flush, [pre_filter] keeps the operation
      [validated], so peers would gossip it. This is distinct from injectability:
      the fast-path can admit an operation that [pre_filter] later declines to
      propagate. Note operation validation does not replay PVM proofs, so some
      plugin rejections leave the operation propagated: those set
      [propagated:true].
    - [passes_simulation]: the [run_operation] and [simulate_operation] RPCs
      (used by the client to simulate an operation before injection, both going
      through the plugin's simulation hook) accept the operation.
    - [passes_preapply_operations]: the [preapply/operations] RPC accepts the
      operation. Unlike the two above, it applies with the protocol directly,
      with no plugin hook, so an operation the plugin rejects at simulation may
      still apply cleanly here (e.g. a dust stake, valid for the protocol but
      minting no pseudotoken) or abort here (e.g. a proof replay raising an
      exception).
    - [included_in_block]: the operation is forged into a block. This is checked
      on BOTH baking paths -- the synchronous [octez-client bake for] and the
      [octez-baker] daemon -- and each path additionally asserts that the
      baker's own node keeps producing valid blocks (an operation whose
      application aborts must never take the node down).
    - [daemon] (defaults to [true]): also run the [octez-baker] daemon stage.
      Before starting the daemon the head is baked up to wall-clock with
      real-timestamp [bake for]s (the chain is activated in the past and
      advanced with minimal timestamps, so a live daemon, which schedules at
      real time, would otherwise compute a huge round and idle). For this to
      land at a small round the test must activate the chain only a little in
      the past (e.g. [~timestamp:(Client.Ago 25s)]); the default ~1y activation
      would still produce an enormous round. Set to [false] for setups whose
      head cannot be brought to wall-clock cheaply (e.g. many cycles baked with
      minimal timestamps push it far ahead); the synchronous [bake for] path
      still exercises the same [operation_selection] gate.

    [simulation_error] optionally asserts that the [run_operation] /
    [simulate_operation] rejection body matches a given message (ignored when
    [passes_simulation] is [true]).

    [op] must be injectable and, on a clean mempool, be the only pending
    operation (the checker forges from an external pool holding exactly it).
    [keys] are the baker/delegate aliases used by both baking paths. *)
val check :
  ?injectable:bool ->
  ?propagated:bool ->
  ?passes_simulation:bool ->
  ?passes_preapply_operations:bool ->
  ?included_in_block:bool ->
  ?daemon:bool ->
  ?simulation_error:rex ->
  protocol:Protocol.t ->
  node:Node.t ->
  client:Client.t ->
  keys:string list ->
  what:string ->
  Operation.t ->
  unit Lwt.t
