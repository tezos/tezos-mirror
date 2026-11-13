(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Reporting of the divergences of an observer running a shadow kernel.

    Each blueprint applied by the observer is applied twice on the same
    pre-state: with the kernel of the node (whose result is committed as usual),
    and with the shadow kernel (whose result is always discarded). When the two
    blocks differ, their receipts are compared too, and the divergence is
    reported in the node's metrics and logs. The shadow kernel never makes the
    node fail, and as its state is never kept there is no cascading divergence:
    each block is compared on the exact same pre-state. *)

type t

(** [create ~kernel_path ~compare_state_root ~data_dir ~chain_family ~config]
    loads the shadow kernel and launches the worker applying the blueprints with
    it, with the same [data_dir], [chain_family] and PVM [config] as the node.
    The state roots of the blocks are compared only if [compare_state_root] is
    [true]: see {!Block_diff.compare_blocks}. *)
val create :
  kernel_path:Pvm_types.kernel ->
  compare_state_root:bool ->
  data_dir:string ->
  chain_family:_ L2_types.chain_family ->
  config:Pvm_types.config ->
  t tzresult Lwt.t

(** [shutdown t] stops the worker; pending shadow executions are dropped, and
    the one in progress, if any, is awaited. *)
val shutdown : t -> unit Lwt.t

(** [push_blueprint t ~pre_state ~chunks ~block ~tezos_block ~post_state]
    pushes to the worker the request to apply [chunks] on top of [pre_state]
    with the shadow kernel, and to compare the result with [block] and
    [tezos_block] (the Michelson runtime block of Tezos X, if any), the blocks
    the node produced by applying the same blueprint on [pre_state], resulting
    in [post_state] (from which the receipts of [block] are read). It returns immediately: the
    worker applies the blueprints one at a time, in order, on a domain pool of
    its own, while the node goes on with the next ones. The divergences are
    reported in the metrics, and the comparison errors are logged. The node
    never fails because of the shadow kernel: its failures are reported as
    divergences. The shadow kernel can still slow the node down: each of its
    storage accesses runs on the main thread, shared with the node.

    The blueprint is not applied, and counted as skipped, if too many requests
    are already pending in the worker (the shadow kernel being slower than the
    node), so that memory stays bounded. *)
val push_blueprint :
  t ->
  pre_state:Evm_state.t ->
  chunks:Sequencer_blueprint.unsigned_chunked_blueprint ->
  block:Ethereum_types.legacy_transaction_object Ethereum_types.block ->
  tezos_block:L2_types.Tezos_block.t option ->
  post_state:Evm_state.t ->
  unit
