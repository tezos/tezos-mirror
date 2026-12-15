(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2025 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Protocol ((pre)attestations)
    Invocation:   dune exec src/proto_alpha/lib_protocol/test/integration/consensus/main.exe \
                  -- --file test_scenario_attestation.ml

    Subject:      Test various scenarios with attestations, preattestations, aggregation, DAL bitset,
                  consensus and companion keys, forbidden and inactive delegates, and metadata.
*)

open Scenario

let check_delegate_attested ~check_not_found ~kind delegate =
  let open Lwt_result_syntax in
  exec_unit (fun (block, state) ->
      let delegate = State.find_account delegate state in
      let* consensus_key_info =
        (* FIXME-PA *)
        Context.Delegate.consensus_key
          (B state.grandparent)
          (Protocol.Implicit_account_repr.Forbidden.of_pkh delegate.pkh)
      in
      let consensus_key = consensus_key_info.active in
      let* consensus_key = Account.find consensus_key.consensus_key_pkh in
      let metadata = Stdlib.Option.get state.previous_metadata in
      check_attestation_metadata
        ~check_not_found
        ~kind
        delegate.pkh
        consensus_key.pkh
        metadata
        (block, state))

let check_delegate_didnt_preattest delegate =
  check_delegate_attested ~check_not_found:true ~kind:Preattestation delegate

let check_delegate_didnt_attest delegate =
  check_delegate_attested ~check_not_found:true ~kind:Attestation delegate

let check_delegate_preattested delegate =
  check_delegate_attested ~check_not_found:false ~kind:Preattestation delegate

let check_delegate_attested delegate =
  check_delegate_attested ~check_not_found:false ~kind:Attestation delegate

let check_aggregated_committee ~check_not_found ~kind delegates =
  let open Lwt_result_syntax in
  exec_unit (fun (block, state) ->
      let* delegates =
        List.map_es
          (fun delegate_name ->
            let delegate = State.find_account delegate_name state in
            let block_at_attested_level =
              match kind with
              | Preattestation ->
                  block
                  (* The preattested block is a block at the same
                     level as [block] but an earlier round. For
                     retrieving the appropriate consensus_key we only
                     care about the level so we can use [block]. *)
              | Attestation -> state.grandparent (* [block]'s predecessor *)
            in
            let* consensus_key_info =
              Context.Delegate.consensus_key
                (B block_at_attested_level)
                (* FIXME-PA *)
                (Protocol.Implicit_account_repr.Forbidden.of_pkh delegate.pkh)
            in
            return
              {
                Protocol.Alpha_context.Consensus_key.delegate =
                  (* FIXME-PA *)
                  Protocol.Implicit_account_repr.Forbidden.of_pkh delegate.pkh;
                consensus_pkh = consensus_key_info.active.consensus_key_pkh;
              })
          delegates
      in
      let metadata = Stdlib.Option.get state.previous_metadata in
      check_attestation_aggregate_metadata
        ~check_not_found
        ~kind
        ~expect_same_order:false
          (* Delegates are provided manually and may not be sorted the
             same way as when construction the aggregation. *)
        delegates
        metadata
        (block, state))

let check_aggregated_wrong_committee =
  check_aggregated_committee ~check_not_found:true

let check_aggregated_committee =
  check_aggregated_committee ~check_not_found:false

(* === Simple tests ===  *)

let test_attest_simple =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate"; "dummy"]
        ~force_attest_all:false
  --> next_block --> attest_with "delegate" --> next_block
  (* Sanity checks. The positive checks are done every time there is an attestation
     or a preattestation. *)
  --> check_delegate_attested "delegate"
  --> check_delegate_didnt_attest "dummy"

let test_preattest_simple =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate"]
        ~force_preattest_all:false
  --> set_baked_round 1 --> next_block
  --> finalize_payload ~payload_round:0 ()
  --> preattest_with "delegate" --> finalize_block
  (* Sanity checks *)
  --> check_delegate_preattested "delegate"
  --> check_delegate_didnt_preattest "dummy"

let test_preattest_less_simple =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate1"; "delegate2"]
        ~force_preattest_all:false
  --> set_baked_round 1 --> next_block --> start_payload
  --> transfer "delegate1" "delegate2" (Amount (Tez_helpers.of_mutez 100L))
  --> transfer "delegate2" "delegate1" (Amount (Tez_helpers.of_mutez 99L))
  --> finalize_payload ~payload_round:0 ()
  --> preattest_with "delegate1" --> preattest_with "delegate2"
  --> finalize_block
  (* Sanity checks *)
  --> check_delegate_preattested "delegate1"
  --> check_delegate_preattested "delegate2"

let test_attest_all =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate1"; "delegate2"]
        ~force_attest_all:true
  --> next_block (* This block does not contain attestations; check next. *)
  --> next_block
  (* Sanity checks *)
  --> check_delegate_attested "delegate1"
  --> check_delegate_attested "delegate2"
  --> check_aggregated_wrong_committee
        ~kind:Attestation
        ["delegate1"; "delegate2"]

let test_preattest_all =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate1"; "delegate2"]
        ~force_preattest_all:true
  --> set_baked_round ~payload_round:0 1
  --> next_block
  (* Sanity checks *)
  --> check_delegate_preattested "delegate1"
  --> check_delegate_preattested "delegate2"
  --> check_aggregated_wrong_committee
        ~kind:Preattestation
        ["delegate1"; "delegate2"]

let test_attest_aggreg =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate1"; "delegate2"]
        ~default_algo:Bls
        ~force_attest_all:false
  --> next_block
  --> attest_aggreg_with ["delegate1"; "delegate2"]
  --> next_block
  (* Sanity checks. Aggregated committees are always handled separately. *)
  --> check_aggregated_committee ~kind:Attestation ["delegate1"; "delegate2"]
  (* Check that bls attestations cannot be found alone, i.e. non aggregated. *)
  --> check_delegate_didnt_attest "delegate1"
  --> check_delegate_didnt_attest "delegate2"

let test_preattest_aggreg =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate1"; "delegate2"]
        ~default_algo:Bls
        ~force_preattest_all:false
  --> set_baked_round 1 --> next_block
  --> finalize_payload ~payload_round:0 ()
  --> preattest_aggreg_with ["delegate1"; "delegate2"]
  --> finalize_block
  (* Sanity checks *)
  --> check_aggregated_committee ~kind:Preattestation ["delegate1"; "delegate2"]
  (* Check that bls attestations cannot be found alone, i.e. non aggregated. *)
  --> check_delegate_didnt_preattest "delegate1"
  --> check_delegate_didnt_preattest "delegate2"

(* === Reward tests === *)

let init_constants_for_attestation_rewards =
  init_constants ()
  --> set
        S.issuance_weights
        {
          base_total_issued_per_minute = Tez_helpers.of_mutez 1_000_000_007L;
          baking_reward_fixed_portion_weight = 0;
          baking_reward_bonus_weight = 0;
          attesting_reward_weight = 1;
          seed_nonce_revelation_tip_weight = 0;
          vdf_revelation_tip_weight = 0;
          dal_rewards_weight = 0;
        }

let test_attestation_rewards =
  let abaab_activation_levels = [Some 0; None] in
  init_constants_for_attestation_rewards
  (* Default checks are disabled because rewards have been changed *)
  --> (Tag "not tz4"
       --> begin_test
             ~abaab_activation_levels
             ["delegate"]
             ~disable_default_checks:true
             ~force_attest_all:true
      |+ Tag "tz4 (solo)"
         --> begin_test
               ~abaab_activation_levels
               ["delegate"]
               ~default_algo:Bls
               ~disable_default_checks:true
               ~force_attest_all:true
      |+ Tag "tz4 (with others)"
         --> begin_test
               ~abaab_activation_levels
               ["delegate"; "bozo1"; "bozo2"]
               ~default_algo:Bls
               ~disable_default_checks:true
               ~force_attest_all:true)
  --> dawn_of_next_cycle
  --> exec_metadata (check_attestation_rewards "delegate")
  --> exec_metadata
        (check_missed_attestation_rewards ~check_not_found:true "delegate")

let test_missed_attestations_rewards =
  init_constants_for_attestation_rewards
  (* Default checks are disabled because rewards have been changed *)
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate"]
        ~disable_default_checks:true
  --> snapshot_balances "init" ["delegate"]
  --> next_block
  --> (Tag "attest once" --> attest_with "delegate" |+ Tag "no attest" --> noop)
  --> dawn_of_next_cycle
  --> exec_metadata (check_missed_attestation_rewards "delegate")
  (* Check balance of "delegate" hasn't changed *)
  --> exec_metadata (check_attestation_rewards ~check_not_found:true "delegate")

let test_missed_attestations_rewards_tz4 =
  init_constants_for_attestation_rewards
  (* Default checks are disabled because rewards have been changed *)
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate"; "bozo1"; "bozo2"]
        ~default_algo:Bls
        ~disable_default_checks:true
  --> snapshot_balances "init" ["delegate"]
  --> next_block
  --> (Tag "attest once (solo)" --> attest_aggreg_with ["delegate"]
      |+ Tag "attest once (with others)"
         --> attest_aggreg_with ["delegate"; "bozo1"; "bozo2"]
      |+ Tag "no attest" --> noop)
  --> dawn_of_next_cycle
  --> exec_metadata (check_missed_attestation_rewards "delegate")
  (* Check balance of "delegate" hasn't changed *)
  --> exec_metadata (check_attestation_rewards ~check_not_found:true "delegate")

(* === Forbidden tests === *)

let test_forbidden_delegate_tries_to_attest_but_fails_miserably =
  let expected_error (_, state) errs =
    let delegate = State.find_account "delegate" state in
    Error_helpers.expect_forbidden_delegate
      ~loc:__LOC__
      ~delegate:delegate.contract
      errs
  in
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate"; "baker"]
        ~force_preattest_all:false
        ~force_attest_all:false
  --> set_baker ~min_round:1 "baker"
  --> double_attest "delegate" --> make_denunciations () --> next_block
  (* Cannot bake *)
  --> assert_failure ~expected_error (next_block_with_baker "delegate")
  (* Cannot preattest *)
  --> assert_failure
        ~expected_error
        (finalize_payload ~payload_round:0 ()
        --> preattest_with ~payload_round:0 "delegate")
  (* Cannot attest *)
  --> assert_failure ~expected_error (attest_with "delegate" --> next_block)

let test_forbidden_delegate_tries_to_attest_but_fails_miserably_tz4_edition =
  let expected_error (_, state) errs =
    let delegate = State.find_account "delegate" state in
    Error_helpers.expect_forbidden_delegate
      ~loc:__LOC__
      ~delegate:delegate.contract
      errs
  in
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ["delegate"; "baker"; "attester"]
        ~default_algo:Bls
        ~force_preattest_all:false
        ~force_attest_all:false
  --> set_baker ~min_round:1 "baker"
  --> double_attest "delegate" --> make_denunciations () --> next_block
  (* Cannot bake *)
  --> assert_failure ~expected_error (next_block_with_baker "delegate")
  (* Cannot preattest *)
  --> assert_failure
        ~expected_error
        (finalize_payload ~payload_round:0 ()
        --> preattest_aggreg_with ~payload_round:0 ["delegate"])
  --> assert_failure
        ~expected_error
        (finalize_payload ~payload_round:0 ()
        --> preattest_aggreg_with ~payload_round:0 ["delegate"; "attester"])
  (* Cannot attest *)
  --> assert_failure
        ~expected_error
        (attest_aggreg_with ["delegate"] --> next_block)
  --> assert_failure
        ~expected_error
        (attest_aggreg_with ["delegate"; "attester"] --> next_block)

(* === (De)activation tests === *)

let test_attestations_keep_activation_status =
  let open Lwt_result_syntax in
  let accounts = ["delegate"; "baker"; "attester"] in
  let abaab_activation_levels = [Some 0; None] in
  init_constants ()
  --> (Tag "tz4, attest"
       --> begin_test
             accounts
             ~abaab_activation_levels
             ~default_algo:Bls
             ~force_preattest_all:false
             ~force_attest_all:true
      |+ Tag "tz4, preattest"
         --> begin_test
               accounts
               ~abaab_activation_levels
               ~default_algo:Bls
               ~force_preattest_all:true
               ~force_attest_all:false
      |+ Tag "non tz4, attest"
         --> begin_test
               accounts
               ~abaab_activation_levels
               ~force_preattest_all:false
               ~force_attest_all:true
      |+ Tag "non tz4, preattest"
         --> begin_test
               accounts
               ~abaab_activation_levels
               ~force_preattest_all:true
               ~force_attest_all:false)
  --> set_baker ~min_round:1 "baker"
  --> set_payload_round (Some 0)
  --> wait_n_cycles_f (fun (_, state) ->
          state.State.constants.consensus_rights_delay
          + state.State.constants.tolerated_inactivity_period + 2)
  (* Check is still activated *)
  --> exec_unit (fun (block, state) ->
          let src = State.find_account "delegate" state in
          (* FIXME-PA *)
          let* b =
            Context.Delegate.deactivated
              (B block)
              (Protocol.Implicit_account_repr.Forbidden.of_pkh src.pkh)
          in
          Assert.is_true ~loc:__LOC__ (not b))

(* === Consensus threshold tests === *)

let test_consensus_threshold =
  let req_attestations = 999 in
  init_constants ()
  (* All slots need to be attested : not a single attester must be missing *)
  --> set S.consensus_committee_size 1000
  --> set S.consensus_threshold_size req_attestations
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:
          [make "delegate_1" ~algo:Bls; make "delegate_2" ~algo:Bls]
        ["delegate_3"]
  (* Genesis cannot be attested *)
  --> next_block
  (* If everyone attests, the next block is valid *)
  --> attest_aggreg_with ["delegate_1"; "delegate_2"]
  --> attest_with "delegate_3" --> next_block
  (* If the non_tz4 address is missing, the block is invalid *)
  --> attest_aggreg_with ["delegate_1"; "delegate_2"]
  --> assert_failure
        ~loc:__LOC__
        ~expected_error:(fun _ errs ->
          Assert.expect_error ~loc:__LOC__ errs (function
            | [
                Protocol.Validate_errors.Block.Not_enough_attestations
                  {required = _; provided = _};
              ] ->
                (* TODO ABAAB: check required *)
                (* required = Int64.of_int req_attestations *)
                true
            | _ -> false))
        next_block
  --> attest_with "delegate_3" --> next_block
  (* If a tz4 address is missing, the block is also invalid *)
  --> attest_aggreg_with ["delegate_1"]
  --> attest_with "delegate_3"
  --> assert_failure
        ~loc:__LOC__
        ~expected_error:(fun _ errs ->
          Assert.expect_error ~loc:__LOC__ errs (function
            | [
                Protocol.Validate_errors.Block.Not_enough_attestations
                  {required = _; provided = _};
              ] ->
                (* TODO ABAAB: check required *)
                (* required = Int64.of_int req_attestations *)
                true
            | _ -> false))
        next_block

(* === DAL content in attestations tests === *)

(* [scheme] is the one of the consensus and companion keys of
   "delegate_1" and "delegate_2": [`Tz4], [`Tz7], or [`Mixed] (a tz4
   "delegate_1" and a tz7 "delegate_2"). *)
let include_valid_dal_content ~scheme =
  (* 32 slots *)
  let number_of_slots =
    Default_parameters.constants_mainnet.dal.number_of_slots
  in
  let attestation_lags =
    Default_parameters.constants_mainnet.dal.attestation_lags
  in
  let number_of_lags = List.length attestation_lags in
  let consensus_rights_delay =
    Default_parameters.constants_mainnet.consensus_rights_delay
  in
  (* Encode a list of slot indices into the chunk data for a single lag,
     with chunk offsets starting at bit 0 (i.e. without the prefix).
     Each 8-bit chunk is: [is_last (1 bit)][slot bits (7 bits)].
     Only as many chunks as needed to cover the highest slot are emitted. *)
  let dal_lag_content_of_slots slots =
    let max_slot = List.fold_left Int.max 0 slots in
    let chunks_needed = (max_slot / 7) + 1 in
    (* Set [is_last] on the final chunk *)
    let with_is_last = Z.shift_left Z.one ((chunks_needed - 1) * 8) in
    (* Set each slot's bit within its chunk *)
    List.fold_left
      (fun acc slot ->
        let chunk_index = slot / 7 in
        let bit_in_chunk = 1 + (slot mod 7) in
        let bit = Z.shift_left Z.one ((chunk_index * 8) + bit_in_chunk) in
        Z.logor acc bit)
      with_is_last
      slots
  in
  (* A collection of single-lag data values exercising various edge cases:
     single slot, multiple slots, last slot in a chunk ([6]), first slot
     in the second chunk ([7]), slots spanning two chunks, etc. *)
  let valid_dal_lag_content =
    List.map
      (fun indices -> dal_lag_content_of_slots indices)
      [
        [0];
        [1];
        [1; 2];
        [1; 3];
        [6] (* last slot in chunk 0 *);
        [7] (* first slot in chunk 1 — forces 2 chunks *);
        [1; 8] (* slots in different chunks *);
        [1; 2; 9] (* slots spanning 2 chunks *);
        [0; 1; 2; 3; 6; 7; 9] (* many slots across 2 chunks *);
      ]
  in
  let ceil_div a b = (a + b - 1) / b in
  (* Assemble a full attestation bitset from lag data and a prefix.
     [make_attestation ~prefix lag_data_list]. *)
  let make_attestation ~prefix lag_data_list =
    let _offset, result =
      List.fold_left
        (fun (offset, acc) lag_data ->
          let nbits = 8 * ceil_div (Z.numbits lag_data) 8 in
          (offset + nbits, Z.(logor acc (shift_left lag_data offset))))
        (number_of_lags, Z.of_int prefix)
        lag_data_list
    in
    result
  in
  let valid_dal_contents =
    [Z.zero]
    @ List.concat_map
        (fun prefix ->
          List.map
            (fun content -> make_attestation ~prefix [content])
            valid_dal_lag_content)
        [1; 2]
    @ List.map
        (fun content ->
          make_attestation ~prefix:6 [content; dal_lag_content_of_slots [0]])
        valid_dal_lag_content
  in
  let default_valid_dal_attestation =
    make_attestation ~prefix:1 [dal_lag_content_of_slots [0]]
  in
  init_constants ()
  --> set S.Dal.number_of_slots number_of_slots
  --> set S.Dal.attestation_lags attestation_lags
  --> set S.consensus_rights_delay consensus_rights_delay
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:
          (let tz4 name = make name ~algo:Bls in
           let tz7 name =
             make name ~algo:Not_Bls_or_Mldsa44 ~consensus_key:(Some Bls48)
           in
           match scheme with
           | `Tz4 -> [tz4 "delegate_1"; tz4 "delegate_2"]
           | `Tz7 -> [tz7 "delegate_1"; tz7 "delegate_2"]
           | `Mixed -> [tz4 "delegate_1"; tz7 "delegate_2"])
        ["delegate_3"]
  --> next_block
  (* setup companion keys, of the scheme of the consensus keys *)
  --> add_account
        ~algo:(match scheme with `Tz7 -> Bls48 | `Tz4 | `Mixed -> Bls)
        "companion_1"
  --> update_companion_key ~ck_name:"companion_1" "delegate_1"
  --> add_account
        ~algo:(match scheme with `Tz4 -> Bls | `Tz7 | `Mixed -> Bls48)
        "companion_2"
  --> update_companion_key ~ck_name:"companion_2" "delegate_2"
  (* Wait for companion key activation *)
  --> wait_n_cycles (consensus_rights_delay + 1)
  --> (Tag "tz4"
       --> (Tag "three dal attesters"
            --> fold_tag_f
                  (fun x ->
                    attest_aggreg_with
                      ~delegates_with_dal:
                        [
                          ("delegate_1", x);
                          ("delegate_2", default_valid_dal_attestation);
                        ]
                      []
                    --> attest_with
                          ~dal_content:default_valid_dal_attestation
                          "delegate_3")
                  Z.to_string
                  valid_dal_contents
           |+ Tag "two dal attesters"
              --> fold_tag_f
                    (fun x ->
                      attest_aggreg_with
                        ~delegates_with_dal:
                          [
                            ("delegate_1", x);
                            ("delegate_2", default_valid_dal_attestation);
                          ]
                        []
                      --> attest_with "delegate_3")
                    Z.to_string
                    valid_dal_contents
           |+ Tag "one dal attesters"
              --> fold_tag_f
                    (fun x ->
                      attest_aggreg_with
                        ~delegates_with_dal:[("delegate_1", x)]
                        ["delegate_2"]
                      --> attest_with "delegate_3")
                    Z.to_string
                    valid_dal_contents)
      |+ Tag "non tz4"
         --> fold_tag_f
               (fun x ->
                 attest_aggreg_with ["delegate_1"; "delegate_2"]
                 --> attest_with ~dal_content:x "delegate_3")
               Z.to_string
               valid_dal_contents)
  --> next_block
  --> (match scheme with
      | `Tz4 | `Tz7 ->
          check_aggregated_committee
            ~kind:Attestation
            ["delegate_1"; "delegate_2"]
      | `Mixed ->
          check_aggregated_committee ~kind:Attestation ["delegate_1"]
          --> check_aggregated_committee ~kind:Attestation ["delegate_2"])
  --> check_delegate_attested "delegate_3"

let test_include_valid_dal_content = include_valid_dal_content ~scheme:`Tz4

let test_include_valid_dal_content_tz7 = include_valid_dal_content ~scheme:`Tz7

let test_include_valid_dal_content_tz4_and_tz7 =
  include_valid_dal_content ~scheme:`Mixed

(* A tz7 consensus key with a tz4 companion key cannot attest with DAL
   content: the companion key must be of the scheme of the consensus key. *)
let test_dal_content_tz7_with_tz4_companion =
  let consensus_rights_delay =
    Default_parameters.constants_mainnet.consensus_rights_delay
  in
  let attestation_lags =
    Default_parameters.constants_mainnet.dal.attestation_lags
  in
  (* Slot 0 attested at the first lag: prefix 1, then the chunk of the lag
     with its [is_last] bit and the bit of slot 0. *)
  let dal_content =
    Z.(logor one (shift_left (of_int 3) (List.length attestation_lags)))
  in
  init_constants ()
  --> set
        S.Dal.number_of_slots
        Default_parameters.constants_mainnet.dal.number_of_slots
  --> set S.Dal.attestation_lags attestation_lags
  --> set S.consensus_rights_delay consensus_rights_delay
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:
          [
            make
              "delegate_1"
              ~algo:Not_Bls_or_Mldsa44
              ~consensus_key:(Some Bls48);
          ]
        ["delegate_2"]
  --> next_block
  --> add_account ~algo:Bls "companion_1"
  --> update_companion_key ~ck_name:"companion_1" "delegate_1"
  --> wait_n_cycles (consensus_rights_delay + 1)
  --> assert_failure
        ~loc:__LOC__
        ~expected_error:(fun _ errs ->
          Assert.expect_error ~loc:__LOC__ errs (function
            | [
                Protocol.Validate_errors.Consensus
                .Missing_companion_key_for_bls_dal
                  _;
              ] ->
                true
            | _ -> false))
        (attest_aggreg_with ~delegates_with_dal:[("delegate_1", dal_content)] []
        --> next_block)

(* === BLS48-581 (tz7) consensus keys === *)

(* Delegates with tz7 consensus keys: a tz7 key cannot be the key of an
   account, only a consensus key. *)
let begin_test_tz7 ?bootstrap_info_list ?force_attest_all ?force_preattest_all
    ?disable_default_checks names =
  begin_test
    ~abaab_activation_levels:[Some 0; None]
    ?bootstrap_info_list
    ~default_algo:Not_Bls_or_Mldsa44
    ~default_consensus_key:(Some Bls48)
    ?force_attest_all
    ?force_preattest_all
    ?disable_default_checks
    names

let test_attest_aggreg_tz7 =
  init_constants ()
  --> begin_test_tz7 ["delegate1"; "delegate2"] ~force_attest_all:false
  --> next_block
  --> attest_aggreg_with ["delegate1"; "delegate2"]
  --> next_block
  --> check_aggregated_committee ~kind:Attestation ["delegate1"; "delegate2"]
  --> check_delegate_didnt_attest "delegate1"
  --> check_delegate_didnt_attest "delegate2"

let test_preattest_aggreg_tz7 =
  init_constants ()
  --> begin_test_tz7 ["delegate1"; "delegate2"] ~force_preattest_all:false
  --> set_baked_round 1 --> next_block
  --> finalize_payload ~payload_round:0 ()
  --> preattest_aggreg_with ["delegate1"; "delegate2"]
  --> finalize_block
  --> check_aggregated_committee ~kind:Preattestation ["delegate1"; "delegate2"]
  --> check_delegate_didnt_preattest "delegate1"
  --> check_delegate_didnt_preattest "delegate2"

(* Bakers of the three kinds: a tz4 delegate, a delegate with a tz7
   consensus key, and a delegate with a non-BLS key. *)
let mixed_bakers =
  [
    make "tz4" ~algo:Bls;
    make "tz7" ~algo:Not_Bls_or_Mldsa44 ~consensus_key:(Some Bls48);
    make "tz7_bis" ~algo:Not_Bls_or_Mldsa44 ~consensus_key:(Some Bls48);
    make "classic" ~algo:Not_Bls_or_Mldsa44;
  ]

(* Each block carries a tz4 aggregate, a tz7 aggregate and a standalone
   attestation, over several cycles. *)
let test_attest_all_mixed =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:mixed_bakers
        []
        ~force_attest_all:true
  --> next_block --> next_block
  --> check_aggregated_committee ~kind:Attestation ["tz4"]
  --> check_aggregated_committee ~kind:Attestation ["tz7"; "tz7_bis"]
  --> check_delegate_attested "classic"
  --> wait_n_cycles 3
  --> check_aggregated_committee ~kind:Attestation ["tz4"]
  --> check_aggregated_committee ~kind:Attestation ["tz7"; "tz7_bis"]
  --> check_delegate_attested "classic"

let test_preattest_all_mixed =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:mixed_bakers
        []
        ~force_preattest_all:true
  --> set_baked_round ~payload_round:0 1
  --> next_block
  --> check_aggregated_committee ~kind:Preattestation ["tz4"]
  --> check_aggregated_committee ~kind:Preattestation ["tz7"; "tz7_bis"]
  --> check_delegate_preattested "classic"

(* A delegate updates its consensus key to a tz7 key; once it is active,
   it attests in the tz7 aggregate. *)
let test_update_consensus_key_to_tz7 =
  init_constants ()
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:
          [make "delegate" ~algo:Not_Bls_or_Mldsa44; make "tz4" ~algo:Bls]
        []
        ~force_attest_all:true
  --> add_account ~algo:Bls48 "ck_tz7"
  --> update_consensus_key ~ck_name:"ck_tz7" "delegate"
  --> next_block --> next_block
  (* Before the activation, it attests with its former key *)
  --> check_delegate_attested "delegate"
  --> wait_n_cycles_f (fun (_, state) ->
          state.State.constants.consensus_rights_delay + 1)
  --> next_block --> next_block
  --> check_aggregated_committee ~kind:Attestation ["delegate"]
  --> check_aggregated_committee ~kind:Attestation ["tz4"]
  --> wait_n_cycles 2

let test_attestation_rewards_tz7 =
  let abaab_activation_levels = [Some 0; None] in
  init_constants_for_attestation_rewards
  --> (Tag "tz7 (solo)"
       --> begin_test_tz7
             ["delegate"]
             ~disable_default_checks:true
             ~force_attest_all:true
      |+ Tag "tz7 (with others)"
         --> begin_test_tz7
               ["delegate"; "bozo1"; "bozo2"]
               ~disable_default_checks:true
               ~force_attest_all:true
      |+ Tag "tz7 (with tz4 and others)"
         --> begin_test
               ~abaab_activation_levels
               ~bootstrap_info_list:mixed_bakers
               ["delegate"]
               ~default_algo:Not_Bls_or_Mldsa44
               ~default_consensus_key:(Some Bls48)
               ~disable_default_checks:true
               ~force_attest_all:true)
  --> dawn_of_next_cycle
  --> exec_metadata (check_attestation_rewards "delegate")
  --> exec_metadata
        (check_missed_attestation_rewards ~check_not_found:true "delegate")

let test_missed_attestations_rewards_tz7 =
  init_constants_for_attestation_rewards
  --> begin_test_tz7 ["delegate"; "bozo1"; "bozo2"] ~disable_default_checks:true
  --> snapshot_balances "init" ["delegate"]
  --> next_block
  --> (Tag "attest once (solo)" --> attest_aggreg_with ["delegate"]
      |+ Tag "attest once (with others)"
         --> attest_aggreg_with ["delegate"; "bozo1"; "bozo2"]
      |+ Tag "no attest" --> noop)
  --> dawn_of_next_cycle
  --> exec_metadata (check_missed_attestation_rewards "delegate")
  --> exec_metadata (check_attestation_rewards ~check_not_found:true "delegate")

let test_forbidden_delegate_tries_to_attest_but_fails_miserably_tz7_edition =
  let expected_error (_, state) errs =
    let delegate = State.find_account "delegate" state in
    Error_helpers.expect_forbidden_delegate
      ~loc:__LOC__
      ~delegate:delegate.contract
      errs
  in
  init_constants ()
  --> begin_test_tz7
        ["delegate"; "baker"; "attester"]
        ~force_preattest_all:false
        ~force_attest_all:false
  --> set_baker ~min_round:1 "baker"
  --> double_attest "delegate" --> make_denunciations () --> next_block
  --> assert_failure ~expected_error (next_block_with_baker "delegate")
  --> assert_failure
        ~expected_error
        (finalize_payload ~payload_round:0 ()
        --> preattest_aggreg_with ~payload_round:0 ["delegate"; "attester"])
  --> assert_failure
        ~expected_error
        (attest_aggreg_with ["delegate"; "attester"] --> next_block)

let test_attestations_keep_activation_status_tz7 =
  let open Lwt_result_syntax in
  let accounts = ["delegate"; "baker"; "attester"] in
  init_constants ()
  --> (Tag "tz7, attest"
       --> begin_test_tz7
             accounts
             ~force_preattest_all:false
             ~force_attest_all:true
      |+ Tag "tz7, preattest"
         --> begin_test_tz7
               accounts
               ~force_preattest_all:true
               ~force_attest_all:false)
  --> set_baker ~min_round:1 "baker"
  --> set_payload_round (Some 0)
  --> wait_n_cycles_f (fun (_, state) ->
          state.State.constants.consensus_rights_delay
          + state.State.constants.tolerated_inactivity_period + 2)
  --> exec_unit (fun (block, state) ->
          let src = State.find_account "delegate" state in
          let* b =
            Context.Delegate.deactivated
              (B block)
              (Protocol.Implicit_account_repr.Forbidden.of_pkh src.pkh)
          in
          Assert.is_true ~loc:__LOC__ (not b))

(* Both aggregates count towards the consensus threshold. *)
let test_consensus_threshold_tz4_and_tz7 =
  let not_enough_attestations ~loc _ errs =
    Assert.expect_error ~loc errs (function
      | [
          Protocol.Validate_errors.Block.Not_enough_attestations
            {required = _; provided = _};
        ] ->
          true
      | _ -> false)
  in
  init_constants ()
  --> set S.consensus_committee_size 1000
  --> set S.consensus_threshold_size 999
  --> begin_test
        ~abaab_activation_levels:[Some 0; None]
        ~bootstrap_info_list:
          [
            make "tz4" ~algo:Bls;
            make "tz7" ~algo:Not_Bls_or_Mldsa44 ~consensus_key:(Some Bls48);
          ]
        []
  --> next_block --> attest_aggreg_with ["tz4"] --> attest_aggreg_with ["tz7"]
  --> next_block
  (* Without the tz7 aggregate, the block is invalid; the pending tz4
     aggregate remains pending. *)
  --> attest_aggreg_with ["tz4"]
  --> assert_failure
        ~loc:__LOC__
        ~expected_error:(not_enough_attestations ~loc:__LOC__)
        next_block
  --> attest_aggreg_with ["tz7"] --> next_block
  (* Without the tz4 aggregate, the block is invalid too. *)
  --> attest_aggreg_with ["tz7"]
  --> assert_failure
        ~loc:__LOC__
        ~expected_error:(not_enough_attestations ~loc:__LOC__)
        next_block
  --> attest_aggreg_with ["tz4"] --> next_block

let tests =
  tests_of_scenarios
  @@ [
       ("Test simple attestation", test_attest_simple);
       ("Test simple preattestation", test_preattest_less_simple);
       ("Test less simple preattestation", test_preattest_less_simple);
       ("Test attest all", test_attest_all);
       ("Test preattest all", test_preattest_all);
       ("Test attest aggreg", test_attest_aggreg);
       ("Test preattest aggreg", test_preattest_aggreg);
       ("Test attestation rewards", test_attestation_rewards);
       ("Test missed attestation rewards", test_missed_attestations_rewards);
       ( "Test missed attestation rewards (tz4)",
         test_missed_attestations_rewards_tz4 );
       ( "Test forbidden delegate cannot attest",
         test_forbidden_delegate_tries_to_attest_but_fails_miserably );
       ( "Test forbidden delegate cannot attest (tz4)",
         test_forbidden_delegate_tries_to_attest_but_fails_miserably_tz4_edition
       );
       ( "Test (pre)attestations keep delegate active",
         test_attestations_keep_activation_status );
       ("Test consensus threshold", test_consensus_threshold);
       (* TODO: invalid cases *)
       ("Test include valid dal content", test_include_valid_dal_content);
       ( "Test include valid dal content (tz7)",
         test_include_valid_dal_content_tz7 );
       ( "Test include valid dal content (tz4 and tz7)",
         test_include_valid_dal_content_tz4_and_tz7 );
       ( "Test dal content of tz7 with a tz4 companion",
         test_dal_content_tz7_with_tz4_companion );
       ("Test attest aggreg (tz7)", test_attest_aggreg_tz7);
       ("Test preattest aggreg (tz7)", test_preattest_aggreg_tz7);
       ("Test attest all (tz4, tz7 and others)", test_attest_all_mixed);
       ("Test preattest all (tz4, tz7 and others)", test_preattest_all_mixed);
       ("Test update consensus key to tz7", test_update_consensus_key_to_tz7);
       ("Test attestation rewards (tz7)", test_attestation_rewards_tz7);
       ( "Test missed attestation rewards (tz7)",
         test_missed_attestations_rewards_tz7 );
       ( "Test forbidden delegate cannot attest (tz7)",
         test_forbidden_delegate_tries_to_attest_but_fails_miserably_tz7_edition
       );
       ( "Test (pre)attestations keep delegate active (tz7)",
         test_attestations_keep_activation_status_tz7 );
       ( "Test consensus threshold (tz4 and tz7)",
         test_consensus_threshold_tz4_and_tz7 );
     ]

let () =
  register_tests ~__FILE__ ~tags:["protocol"; "scenario"; "consensus"] tests
