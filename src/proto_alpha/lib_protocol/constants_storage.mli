(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2020-2022 Nomadic Labs <contact@nomadic-labs.com>           *)
(* Copyright (c) 2021-2022 Trili Tech, <contact@trili.tech>                  *)
(* Copyright (c) 2023 Marigold, <contact@marigold.dev>                       *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

(** This module provides functions to extract the value of protocol parameters
    from the context.
    See {!Constant_repr.parametric} for more details about these values. *)

val consensus_rights_delay : Raw_context.t -> int

val blocks_preservation_cycles : Raw_context.t -> int

val delegate_parameters_activation_delay : Raw_context.t -> int

val blocks_per_cycle : Raw_context.t -> int32

val blocks_per_commitment : Raw_context.t -> int32

val nonce_revelation_threshold : Raw_context.t -> int32

(** Governance model of the current protocol, see
    {!Constants_parametric_repr.governance_model}. *)
val governance_model :
  Raw_context.t -> Constants_parametric_repr.governance_model

val cycles_per_voting_period : Raw_context.t -> int32

val hard_gas_limit_per_operation :
  Raw_context.t -> Gas_limit_repr.Arith.integral

val hard_gas_limit_per_block : Raw_context.t -> Gas_limit_repr.Arith.integral

val cost_per_byte : Raw_context.t -> Tez_repr.t

val hard_storage_limit_per_operation : Raw_context.t -> Z.t

val proof_of_work_threshold : Raw_context.t -> int64

val minimal_stake : Raw_context.t -> Tez_repr.t

val minimal_frozen_stake : Raw_context.t -> Tez_repr.t

val vdf_difficulty : Raw_context.t -> int64

val origination_size : Raw_context.t -> int

val issuance_weights :
  Raw_context.t -> Constants_parametric_repr.issuance_weights

val quorum_min : Raw_context.t -> int32

val quorum_max : Raw_context.t -> int32

val min_proposal_quorum : Raw_context.t -> int32

val liquidity_baking_toggle_ema_threshold : Raw_context.t -> int32

val parametric : Raw_context.t -> Constants_parametric_repr.t

val sc_rollup : Raw_context.t -> Constants_parametric_repr.sc_rollup

val consensus_committee_size : Raw_context.t -> int

val consensus_threshold_size : Raw_context.t -> int

val minimal_participation_ratio : Raw_context.t -> Ratio_repr.t

val limit_of_delegation_over_baking : Raw_context.t -> int

val percentage_of_frozen_deposits_slashed_per_double_baking :
  Raw_context.t -> Percentage.t

val testnet_dictator : Raw_context.t -> Implicit_account_repr.t option

val minimal_block_delay : Raw_context.t -> Period_repr.t

val delay_increment_per_round : Raw_context.t -> Period_repr.t

val sc_rollup_arith_pvm_enable : Raw_context.t -> bool

val sc_rollup_origination_size : Raw_context.t -> int

val sc_rollup_challenge_window_in_blocks : Raw_context.t -> int

val sc_rollup_stake_amount : Raw_context.t -> Tez_repr.t

val sc_rollup_commitment_period_in_blocks : Raw_context.t -> int

val sc_rollup_max_lookahead_in_blocks : Raw_context.t -> int32

val sc_rollup_max_active_outbox_levels : Raw_context.t -> int32

val sc_rollup_max_outbox_messages_per_level : Raw_context.t -> int

val sc_rollup_number_of_sections_in_dissection : Raw_context.t -> int

val sc_rollup_max_number_of_parallel_games : Raw_context.t -> int

val sc_rollup_riscv_pvm_enable : Raw_context.t -> bool

val canonical_rollup : Raw_context.t -> Smart_rollup.Address.t option

val max_number_of_stored_cemented_commitments : Raw_context.t -> int

val sc_rollup_timeout_period_in_blocks : Raw_context.t -> int

val sc_rollup_reveal_activation_level :
  Raw_context.t -> Constants_parametric_repr.sc_rollup_reveal_activation_level

val sc_rollup_private_enable : Raw_context.t -> bool

val dal_number_of_slots : Raw_context.t -> int

val dal_number_of_shards : Raw_context.t -> int

val dal_attestation_lag : Raw_context.t -> int

val dal_attestation_lags : Raw_context.t -> int list

val dal_number_of_lags : Raw_context.t -> int

val dal_enable : Raw_context.t -> bool

val zk_rollup_enable : Raw_context.t -> bool

val zk_rollup_min_pending_to_process : Raw_context.t -> int

val zk_rollup_origination_size : Raw_context.t -> int

val zk_rollup_max_ticket_payload_size : Raw_context.t -> int

val adaptive_issuance_global_limit_of_staking_over_baking : Raw_context.t -> int

val adaptive_issuance_edge_of_staking_over_delegation : Raw_context.t -> int

val adaptive_issuance_rewards_params :
  Raw_context.t -> Constants_parametric_repr.adaptive_rewards_params

val max_slashing_threshold : Raw_context.t -> Ratio_repr.t

val max_slashing_per_block : Raw_context.t -> Percentage.t

val direct_ticket_spending_enable : Raw_context.t -> bool

val tz5_account_enable : Raw_context.t -> bool

val tz7_account_enable : Raw_context.t -> bool

val tz7_consensus_key_enable : Raw_context.t -> bool

(** Tolerated period of inactivity, in cycles, before a delegate is
    deactivated *)
val tolerated_inactivity_period : Raw_context.t -> int

val all_bakers_attest_activation_threshold : Raw_context.t -> Ratio_repr.t

val all_bakers_attest_first_level : Raw_context.t -> Level_repr.t option

(** See {!Raw_context.round_durations}. *)
val round_durations : Raw_context.t -> Round_repr.Durations.t

(** Native contracts feature flag *)
val native_contracts_enable : Raw_context.t -> bool

(** SWRR new baker lottery feature flag *)
val swrr_new_baker_lottery_enable : Raw_context.t -> bool

(** Builds a representation of all constants (fixed and parametric)
    from the context. *)
val all : Raw_context.t -> Constants_repr.t

(** The following accessors are not actual parameters, but
    pseudo-constants that are derived from the protocol parameters. *)

(** See {!Constants_repr.Derived.val-issuance_modification_delay}. *)
val issuance_modification_delay : Raw_context.t -> int

(** See {!Constants_repr.Derived.val-consensus_key_activation_delay}. *)
val consensus_key_activation_delay : Raw_context.t -> int

(** See {!Constants_repr.Derived.val-unstake_finalization_delay}. *)
val unstake_finalization_delay : Raw_context.t -> int

(** Delay, in cycles, before activation of AI after the voting EMA threshold is
   reached *)
val adaptive_issuance_activation_delay : Raw_context.t -> int

(** Number of cycles during which a misbehavior of a delegate will induce a
    slashing of the funds that are currently in its frozen deposit. *)
val slashable_deposits_period : Raw_context.t -> int
