(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Shared, parametric checker for operations the protocol plugin is meant to
    reject. *)

(** What is expected of a stage that either accepts the operation or rejects
    it with an error:
    - [Accepted]: the stage lets the operation through;
    - [Rejected error]: the stage rejects the operation, and what it reports
      matches [error]. The reason is part of the expectation on purpose: a
      rejection for an unrelated reason (fees, gas, a counter, a malformed
      input) does not pass for the one under test. *)
type expectation = Accepted | Rejected of rex

(** [check ~protocol ~node ~client ~keys ~what op] injects the manager
    operation [op] in [node] through [client] and checks it against every
    stage of the node pipeline where the plugin may reject it. Each stage is a
    named parameter. Those of type {!expectation} default to [Accepted]; the
    boolean ones, [propagated] and [included_in_block], default to [false]
    (expected STOPPED here):

    - [injection] (defaults to [Accepted]): the operation can be injected.
      Local injection uses the fast-path that bypasses [pre_filter], so an
      operation the plugin would not propagate is still typically injectable;
      only an operation refused by operation validation itself is not. With
      [Rejected error], the injection is asserted to fail with an error
      matching [error] (searched in what the injection RPC prints), and no
      further stage is checked.
    - [propagated]: after a mempool flush (an empty block is baked to trigger
      it, so the operation is not consumed), [pre_filter] keeps the operation
      [validated], so peers would gossip it. The mempool is read once the
      prevalidator reports the flush as completed, which requires [node] to
      emit the [prevalidator] events of level [info] (the default of
      {!Node}). This is distinct from injection: the fast-path can admit an operation that [pre_filter] later declines to
      propagate. Note operation validation does not replay PVM proofs, so some
      plugin rejections leave the operation propagated: those set
      [propagated:true].
    - [simulation] (defaults to [Accepted]): what the [run_operation] and
      [simulate_operation] RPCs (used by the client to simulate an operation
      before injection, both going through the plugin's simulation hook) do of
      the operation. Such an RPC is deemed to reject it on any non-200 answer
      and on any application that is not [applied]; with [Rejected error],
      the body of the answer of both RPCs must then match [error].
    - [preapply] (defaults to [Accepted]): the same for the
      [preapply/operations] RPC. Unlike the two above, it applies with the
      protocol directly, with no plugin hook, so an operation the plugin
      rejects at simulation may still apply cleanly here (e.g. a dust stake,
      valid for the protocol but minting no pseudotoken) or abort here (e.g. a
      proof replay raising an exception).
    - [included_in_block]: the operation is forged into a block. When it is
      expected to be kept out, this is checked on the synchronous
      [octez-client bake for] path and, with [daemon:true], on the
      [octez-baker] daemon as well, each
      fed with an external pool holding exactly the operation. Each path also
      asserts that the baker's own node survives (an operation whose
      application aborts must never take the node down): [bake for] must
      succeed and the node must switch to the one block it forges; under the
      daemon the chain must advance by two levels, and every block the daemon
      forged is inspected. Both paths fail if the baker reports that it could
      not load the pool, since it then never saw the operation. An operation
      absent from the blocks is reported as filtered only when the baker
      itself says so (its [invalid_operation_filtered] event); otherwise it is
      reported as merely not included, with a warning that the reason is
      unchecked. When the operation is expected to be included, [bake for]
      must include it and the daemon stage is skipped.
    - [daemon] (defaults to [false]): when the operation is expected to be
      kept out of the blocks, also run the [octez-baker] daemon stage. The
      synchronous [bake for] path, which always runs, exercises the same
      [operation_selection] gate; the daemon stage adds the real baker, at
      the cost of a few seconds of wall-clock time and of two requirements on
      the test that enables it. First, the test must declare the baker
      executable in its [~uses], e.g.
      [~uses:(fun _protocol -> [Constant.octez_agnostic_baker])]. Second, it
      must activate the chain only a little in the past (e.g.
      [~timestamp:(Client.Ago (Client.Time.Span.of_seconds_exn 25.))] given
      to [Client.init_with_protocol]) and bake few blocks before the check: a
      live daemon schedules its bakes at real time, so before starting it the
      head is brought up to wall-clock with [bake for]s at the real timestamp,
      which only lands at a small round when the activation is recent (the
      default activation, about one year in the past, would give an enormous
      round). A head that cannot be brought close to wall-clock -- too far
      behind, or pushed ahead by many blocks baked with minimal timestamps --
      fails the stage with a message blaming the test setup, not the
      operation.

    [filter_off] (defaults to [false]) characterises the problem BEFORE its
    filter exists. When [true], the expectations of the stages a plugin filter
    acts on are overridden to "allowed to progress", whatever the caller
    wrote: [propagated] becomes [true], [simulation] becomes [Accepted] (the
    error of a [Rejected] is then not looked at) and [included_in_block]
    becomes [true]. It does not touch [injection] nor [preapply], which do
    not go through a plugin filter (an operation refused by operation
    validation, or whose application by the protocol fails, is so with or
    without the filter): these keep the value the caller gave. As a
    consequence of [included_in_block] being overridden, the daemon stage is
    skipped (the operation is consumed by [bake for]), whatever [daemon]
    says. A warning is logged, nothing else distinguishes such a run. The
    intended workflow is:

    + write the test with [~filter_off:true] and the final expectations: it
      passes on a node without the filter, which shows the operation goes
      through the stages the filter is meant to act on;
    + implement the filter: the test now fails, at the first stage the filter
      acts on;
    + remove [~filter_off:true]: the test passes again and now characterises
      the expected behaviour, stage by stage.

    [op] must be a manager operation ([check] fails at once otherwise: the
    simulation and forging stages only know how to read manager operations).
    Unless [injection] is [Rejected _], it must be, on a clean mempool, the only
    pending operation (the checker forges from an external pool holding exactly
    it).

    [keys] are the baker/delegate aliases used by every bake of the checker
    (the empty blocks, [bake for] and the daemon). Together they must hold
    enough voting power to reach the consensus quorum on their own: no other
    baker runs, so the chain would otherwise not advance and the forging
    stages would fail for a reason unrelated to the operation.

    [what] is a short description of the operation (e.g. ["dust stake"]),
    only used to tell it apart in the logs and failure messages.

    [protocol] is the protocol [node] runs; it is used to sign the operation
    for the [preapply/operations] RPC.

    The check leaves the chain a few levels higher (one empty block, one
    [bake for] block and, with the daemon stage, the catch-up blocks and those
    of the daemon), and the operation either included in a block or still
    pending. *)
val check :
  ?filter_off:bool ->
  ?injection:expectation ->
  ?propagated:bool ->
  ?simulation:expectation ->
  ?preapply:expectation ->
  ?included_in_block:bool ->
  ?daemon:bool ->
  protocol:Protocol.t ->
  node:Node.t ->
  client:Client.t ->
  keys:string list ->
  what:string ->
  Operation.t ->
  unit Lwt.t
