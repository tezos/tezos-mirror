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
      injection is asserted to fail and no further stage is checked;
      [injection_error] optionally asserts that the error printed by the
      refused injection matches a given message (a warning is logged when it
      is not given, the reason of the refusal being then unchecked).
    - [propagated]: after a mempool flush (an empty block is baked to trigger
      it, so the operation is not consumed), [pre_filter] keeps the operation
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
    - [included_in_block]: the operation is forged into a block. When it is
      expected to be kept out, this is checked on BOTH baking paths -- the
      synchronous [octez-client bake for] and the [octez-baker] daemon -- and
      each path additionally asserts that the baker's own node keeps producing
      valid blocks (an operation whose application aborts must never take the
      node down). When it is expected to be included, [bake for] must include
      it and the daemon stage is skipped.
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

    [filter_off] (defaults to [false]) characterises the problem BEFORE its
    filter exists. When [true], the expectations of the stages a plugin filter
    acts on are overridden to "allowed to progress", whatever the caller
    wrote: the operation must be [propagated], pass the simulation RPCs
    ([passes_simulation]) and be included in a block by [bake for]
    ([included_in_block]). It does not touch [injectable] nor
    [passes_preapply_operations], which do not go through a plugin filter (an
    operation refused by operation validation, or whose application by the
    protocol fails, is so with or without the filter): these keep the value
    the caller gave. As a consequence of the overridden expectations,
    [simulation_error] is ignored and the daemon stage is skipped (the
    operation is consumed by [bake for]), whatever [daemon] says. A warning is
    logged, nothing else distinguishes such a run. The intended workflow is:

    + write the test with [~filter_off:true] and the final expectations: it
      passes on a node without the filter, which shows the operation goes
      through the stages the filter is meant to act on;
    + implement the filter: the test now fails, at the first stage the filter
      acts on;
    + remove [~filter_off:true]: the test passes again and now characterises
      the expected behaviour, stage by stage.

    [simulation_error] optionally asserts that the [run_operation] /
    [simulate_operation] rejection body matches a given message (ignored when
    [passes_simulation] is [true]). [preapply_error] does the same for the
    [preapply/operations] rejection body (ignored when
    [passes_preapply_operations] is [true]). These RPCs are deemed to reject
    the operation on any non-200 answer and on any application that is not
    [applied], whatever the reason: without the corresponding matcher, a
    rejection unrelated to the filter under test (fees, gas, a malformed
    input) is accepted as well, and a warning says that the reason was not
    checked.

    [op] must be a manager operation ([check] fails at once otherwise: the
    simulation and forging stages only know how to read manager operations).
    It must be injectable and, on a clean mempool, be the only pending
    operation (the checker forges from an external pool holding exactly it).
    [keys] are the baker/delegate aliases used by both baking paths. *)
val check :
  ?filter_off:bool ->
  ?injectable:bool ->
  ?propagated:bool ->
  ?passes_simulation:bool ->
  ?passes_preapply_operations:bool ->
  ?included_in_block:bool ->
  ?daemon:bool ->
  ?injection_error:rex ->
  ?simulation_error:rex ->
  ?preapply_error:rex ->
  protocol:Protocol.t ->
  node:Node.t ->
  client:Client.t ->
  keys:string list ->
  what:string ->
  Operation.t ->
  unit Lwt.t
