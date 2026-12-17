(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2022 Trili Tech  <contact@trili.tech>                       *)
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

open Protocol
open Alpha_context
open Plugin

type t = B of Block.t | I of Incremental.t

type raw_context_modifier =
  Raw_context.t -> Raw_context.t Environment.Error_monad.tzresult Lwt.t

(* Begins the construction of a block with the first available baker.
   Fails if no baker can bake the next block. *)
let get_alpha_ctxt c =
  let open Lwt_result_syntax in
  match c with
  | I i -> return (Incremental.alpha_ctxt i)
  | B b ->
      let* i = Incremental.begin_construction ~policy:(Block.Excluding []) b in
      return (Incremental.alpha_ctxt i)

let branch = function B b -> b.hash | I i -> (Incremental.predecessor i).hash

let pred_branch = function
  | B b -> b.header.shell.predecessor
  | I i -> (Incremental.predecessor i).hash

let level = function B b -> b.header.shell.level | I i -> Incremental.level i

let get_level ctxt =
  let open Result_wrap_syntax in
  let+@ res = level ctxt |> Raw_level.of_int32 in
  res

let rpc_ctxt =
  object
    method call_proto_service0 :
        'm 'q 'i 'o.
        ( ([< Tezos_rpc.Service.meth] as 'm),
          Environment.RPC_context.t,
          Environment.RPC_context.t,
          'q,
          'i,
          'o )
        Tezos_rpc.Service.t ->
        t ->
        'q ->
        'i ->
        'o tzresult Lwt.t =
      fun s pr q i ->
        match pr with
        | B b -> Block.rpc_ctxt#call_proto_service0 s b q i
        | I b -> Incremental.rpc_ctxt#call_proto_service0 s b q i

    method call_proto_service1 :
        'm 'a 'q 'i 'o.
        ( ([< Tezos_rpc.Service.meth] as 'm),
          Environment.RPC_context.t,
          Environment.RPC_context.t * 'a,
          'q,
          'i,
          'o )
        Tezos_rpc.Service.t ->
        t ->
        'a ->
        'q ->
        'i ->
        'o tzresult Lwt.t =
      fun s pr a q i ->
        match pr with
        | B bl -> Block.rpc_ctxt#call_proto_service1 s bl a q i
        | I bl -> Incremental.rpc_ctxt#call_proto_service1 s bl a q i

    method call_proto_service2 :
        'm 'a 'b 'q 'i 'o.
        ( ([< Tezos_rpc.Service.meth] as 'm),
          Environment.RPC_context.t,
          (Environment.RPC_context.t * 'a) * 'b,
          'q,
          'i,
          'o )
        Tezos_rpc.Service.t ->
        t ->
        'a ->
        'b ->
        'q ->
        'i ->
        'o tzresult Lwt.t =
      fun s pr a b q i ->
        match pr with
        | B bl -> Block.rpc_ctxt#call_proto_service2 s bl a b q i
        | I bl -> Incremental.rpc_ctxt#call_proto_service2 s bl a b q i

    method call_proto_service3 :
        'm 'a 'b 'c 'q 'i 'o.
        ( ([< Tezos_rpc.Service.meth] as 'm),
          Environment.RPC_context.t,
          ((Environment.RPC_context.t * 'a) * 'b) * 'c,
          'q,
          'i,
          'o )
        Tezos_rpc.Service.t ->
        t ->
        'a ->
        'b ->
        'c ->
        'q ->
        'i ->
        'o tzresult Lwt.t =
      fun s pr a b c q i ->
        match pr with
        | B bl -> Block.rpc_ctxt#call_proto_service3 s bl a b c q i
        | I bl -> Incremental.rpc_ctxt#call_proto_service3 s bl a b c q i
  end

type attester = Plugin.RPC.Validators.delegate = {
  delegate : Signature.Public_key_hash.t;
  consensus_key : Signature.public_key_hash;
  companion_key : Signature.Public_key_hash.t option;
  rounds : Round.t list;
  attesting_power : int64;
  attestation_slot : Slot.t;
}

let get_attesters ctxt =
  let open Lwt_result_syntax in
  let* attesters = Plugin.RPC.Validators.get rpc_ctxt ctxt in
  match attesters with
  | [{delegates; _}] -> return delegates
  | _ -> assert false

let get_attester ?manager_pkh ctxt =
  let open Lwt_result_syntax in
  let* attesters = get_attesters ctxt in
  match manager_pkh with
  | None -> return (WithExceptions.Option.get ~loc:__LOC__ (List.hd attesters))
  | Some manager_pkh ->
      List.find_opt
        (fun {delegate; _} ->
          Signature.Public_key_hash.equal delegate manager_pkh)
        attesters
      |> WithExceptions.Option.get ~loc:__LOC__
      |> return

let get_first_different_attesters ctxt =
  let open Lwt_result_syntax in
  let+ attesters = get_attesters ctxt in
  match attesters with x :: y :: _ -> (x, y) | _ -> assert false

let get_attester_n ctxt n =
  let open Lwt_result_syntax in
  let+ attesters = get_attesters ctxt in
  let attester =
    WithExceptions.Option.get ~loc:__LOC__ @@ List.nth attesters n
  in
  (* TODO ABAAB: check the rounds are used as rounds, not as attestation slots *)
  (attester.delegate, attester.rounds)

type bls_scheme = Tz4 | Tz7

let attester_has_bls_key ?(scheme = Tz4) {consensus_key; _} =
  match (scheme, (consensus_key : Signature.Public_key_hash.t)) with
  | Tz4, Bls _ | Tz7, Bls48 _ -> true
  | _ -> false

let get_attesters_with_bls_key ?scheme ctxt =
  let open Lwt_result_syntax in
  let* attesters = get_attesters ctxt in
  return (List.filter (attester_has_bls_key ?scheme) attesters)

let get_attester_with_bls_key ?scheme ctxt =
  let open Lwt_result_syntax in
  let* attesters = get_attesters ctxt in
  List.find_opt (attester_has_bls_key ?scheme) attesters
  |> WithExceptions.Option.get ~loc:__LOC__
  |> return

let get_attesting_power_for_delegate ctxt ?level pkh =
  let open Lwt_result_syntax in
  let levels = Option.map (fun level -> [level]) level in
  let* attesters = Plugin.RPC.Validators.get rpc_ctxt ?levels ctxt in
  match attesters with
  | [{delegates = attesters; _}] ->
      let rec find_slots_for_delegate = function
        | [] -> return 0L
        | {Plugin.RPC.Validators.delegate; attesting_power; _} :: t ->
            if Signature.Public_key_hash.(delegate = pkh) then
              return attesting_power
            else find_slots_for_delegate t
      in
      find_slots_for_delegate attesters
  | _ -> assert false

let get_cumulated_attesting_power_for_delegate ctxt ~levels pkh =
  let open Lwt_result_syntax in
  List.fold_left_es
    (fun accu level ->
      let+ power = get_attesting_power_for_delegate ctxt ~level pkh in
      Int64.add accu power)
    0L
    levels

let get_current_voting_power = Delegate_services.current_voting_power rpc_ctxt

let get_voting_power = Delegate_services.voting_power rpc_ctxt

let get_total_voting_power = Alpha_services.Voting.total_voting_power rpc_ctxt

let get_current_baking_power = Delegate_services.current_baking_power rpc_ctxt

let get_bakers ?filter ?cycle ctxt =
  let open Lwt_result_syntax in
  let+ bakers = Plugin.RPC.Baking_rights.get rpc_ctxt ?cycle ctxt in
  (match filter with None -> bakers | Some f -> List.filter f bakers)
  |> List.map (fun p -> p.Plugin.RPC.Baking_rights.delegate)

let get_baker ctxt ~round =
  let open Lwt_result_syntax in
  let* bakers = get_bakers ~filter:(fun x -> x.round = round) ctxt in
  (* there is only one baker for a given round *)
  match bakers with
  | [baker] -> return baker
  | _ -> assert false

let get_first_different_baker baker bakers =
  WithExceptions.Option.get ~loc:__LOC__
  @@ List.find
       (fun baker' -> Signature.Public_key_hash.( <> ) baker baker')
       bakers

let get_first_different_bakers ?(excluding = []) ctxt =
  let open Lwt_result_syntax in
  let+ bakers = get_bakers ctxt in
  let bakers =
    List.filter
      (fun baker -> not (List.mem ~equal:( = ) baker excluding))
      bakers
  in
  match bakers with
  | [] -> assert false
  | baker_1 :: other_bakers ->
      (baker_1, get_first_different_baker baker_1 other_bakers)

let get_seed_nonce_hash ctxt =
  let open Lwt_result_syntax in
  let header =
    match ctxt with B {header; _} -> header | I i -> Incremental.header i
  in
  match header.protocol_data.contents.seed_nonce_hash with
  | None -> failwith "No committed nonce"
  | Some hash -> return hash

let get_seed ctxt = Alpha_services.Seed.get rpc_ctxt ctxt

let get_seed_computation ctxt =
  Alpha_services.Seed_computation.get rpc_ctxt ctxt

let get_constants ctxt = Alpha_services.Constants.all rpc_ctxt ctxt

let default_test_constants =
  Tezos_protocol_027_PtVienna_parameters.Default_parameters.constants_test

let get_issuance_per_minute ctxt =
  Adaptive_issuance_services.current_issuance_per_minute rpc_ctxt ctxt

let get_baking_reward_fixed_portion ctxt =
  let open Lwt_result_wrap_syntax in
  let* {Constants.parametric = csts; _} = get_constants ctxt in
  let*?@ reward =
    Delegate.Rewards.For_RPC.reward_from_constants
      csts
      ~reward_kind:Baking_reward_fixed_portion
  in
  return reward

let get_bonus_reward ctxt ~attesting_power =
  let open Lwt_result_wrap_syntax in
  let* {
         Constants.parametric =
           {consensus_threshold_size; consensus_committee_size; _} as csts;
         _;
       } =
    get_constants ctxt
  in
  (* TODO ABAAB: will depend on level/feature flag *)
  let*?@ baking_reward_bonus_per_block =
    Delegate.Rewards.For_RPC.reward_from_constants
      csts
      ~reward_kind:Baking_reward_bonus_per_block
  in
  let multiplier =
    max 0 (attesting_power - consensus_threshold_size) |> Int64.of_int
  in
  let den =
    consensus_committee_size - consensus_threshold_size |> Int64.of_int
  in
  return Tez_helpers.(baking_reward_bonus_per_block /! den *! multiplier)

let get_attesting_reward ctxt ~expected_attesting_power =
  (* TODO ABAAB: will depend on level/feature flag *)
  let open Lwt_result_wrap_syntax in
  let* {Constants.parametric = csts; _} = get_constants ctxt in
  let*?@ attesting_reward_per_block =
    Delegate.Rewards.For_RPC.reward_from_constants
      csts
      ~reward_kind:Attesting_reward_per_block
  in
  let*?@ t =
    Tez.(
      attesting_reward_per_block /? Int64.of_int csts.consensus_committee_size)
  in
  let*?@ t = Tez.(t *? Int64.of_int expected_attesting_power) in
  return t

let get_liquidity_baking_subsidy ctxt =
  let open Lwt_result_wrap_syntax in
  let* {Constants.parametric = csts; _} = get_constants ctxt in
  let*?@ reward =
    Delegate.Rewards.For_RPC.liquidity_baking_subsidy_from_constants csts
  in
  return reward

let get_liquidity_baking_cpmm_address ctxt =
  Alpha_services.Liquidity_baking.get_cpmm_address rpc_ctxt ctxt

let get_adaptive_issuance_launch_cycle ctxt =
  Adaptive_issuance_services.launch_cycle rpc_ctxt ctxt

let get_total_frozen_stake ctxt =
  Adaptive_issuance_services.total_frozen_stake rpc_ctxt ctxt

let get_total_supply ctxt =
  Adaptive_issuance_services.total_supply rpc_ctxt ctxt

let get_seed_nonce_revelation_tip ctxt =
  let open Lwt_result_wrap_syntax in
  let* {Constants.parametric = csts; _} = get_constants ctxt in
  let*?@ reward =
    Delegate.Rewards.For_RPC.reward_from_constants
      csts
      ~reward_kind:Seed_nonce_revelation_tip
  in
  return reward

let get_vdf_revelation_tip ctxt =
  let open Lwt_result_wrap_syntax in
  let* {Constants.parametric = csts; _} = get_constants ctxt in
  let*?@ reward =
    Delegate.Rewards.For_RPC.reward_from_constants
      csts
      ~reward_kind:Vdf_revelation_tip
  in
  return reward

let get_ai_current_yearly_rate ctxt =
  Adaptive_issuance_services.current_yearly_rate rpc_ctxt ctxt

let get_ai_current_yearly_rate_exact ctxt =
  Adaptive_issuance_services.current_yearly_rate_exact rpc_ctxt ctxt

let get_ai_expected_issuance ctxt =
  Adaptive_issuance_services.expected_issuance rpc_ctxt ctxt

let get_denunciations ctxt =
  Alpha_services.Denunciations.denunciations rpc_ctxt ctxt

let get_denunciations_for_delegate ctxt =
  Alpha_services.Delegate.pending_denunciations rpc_ctxt ctxt

let get_consecutive_round_zero ctxt =
  Plugin.RPC.consecutive_round_zero rpc_ctxt ctxt

let estimated_shared_pending_slashed_amount ctxt =
  Alpha_services.Delegate.estimated_shared_pending_slashed_amount rpc_ctxt ctxt

let estimated_own_pending_slashed_amount ctxt pkh =
  Alpha_services.Contract.estimated_own_pending_slashed_amount
    rpc_ctxt
    ctxt
    (Implicit_account_repr.of_pkh pkh)

module Dal = struct
  let shards ctxt = Plugin.RPC.Dal.dal_shards rpc_ctxt ctxt
end

(* Voting *)

module Vote = struct
  let get_ballots ctxt = Alpha_services.Voting.ballots rpc_ctxt ctxt

  let get_ballot_list ctxt = Alpha_services.Voting.ballot_list rpc_ctxt ctxt

  let get_current_period ctxt =
    Alpha_services.Voting.current_period rpc_ctxt ctxt

  let get_current_quorum ctxt =
    Alpha_services.Voting.current_quorum rpc_ctxt ctxt

  let get_listings ctxt = Alpha_services.Voting.listings rpc_ctxt ctxt

  let get_proposals ctxt = Alpha_services.Voting.proposals rpc_ctxt ctxt

  let get_current_proposal ctxt =
    Alpha_services.Voting.current_proposal rpc_ctxt ctxt

  let get_protocol (b : Block.t) =
    Tezos_protocol_environment.Context.get_protocol b.context

  let get_delegate_proposal_count ctxt pkh =
    Alpha_services.Voting.delegate_proposal_count rpc_ctxt ctxt pkh

  let get_participation_ema (b : Block.t) =
    let open Lwt_syntax in
    let+ bytes_opt =
      Environment.Context.find b.context ["votes"; "participation_ema"]
    in
    match bytes_opt with
    | None -> assert false
    | Some bytes -> Ok (TzEndian.get_int32 bytes 0)

  let set_participation_ema (b : Block.t) ema =
    let open Lwt_syntax in
    let bytes = Bytes.make 4 '\000' in
    TzEndian.set_int32 bytes 0 ema ;
    let+ context =
      Environment.Context.add b.context ["votes"; "participation_ema"] bytes
    in
    {b with context}

  type delegate_info = Alpha_context.Vote.delegate_info = {
    voting_power : Int64.t option;
    current_ballot : Alpha_context.Vote.ballot option;
    current_proposals : Protocol_hash.t list;
    remaining_proposals : int;
  }
end

(** Retrieves the contract's full balance.

    Calls both RPCs
    [../<block_id>/contracts/<contract_id>/full_balance] and
    [../<block_id>/delegates/<pkh>/own_full_balance], and checks that
    they return the same value.

    Expected to be called only when [pkh] is a delegate, although it
    would actually work for a non-delegate [pkh] too. *)
let get_delegate_own_full_balance_and_check ~__LOC__ ctxt pkh =
  let open Lwt_result_syntax in
  let* contract_full_balance =
    Contract_services.full_balance rpc_ctxt ctxt (Contract.of_pkh pkh)
  in
  let* delegate_own_full_balance =
    Delegate_services.full_balance rpc_ctxt ctxt pkh
  in
  (* We use {!Tezt.Check.( = )} rather than {!Assert.equal_tez} to
     raise an exception rather than return an error if the equality is
     not satisfied, because it's a universal invariant. With
     {!Assert.equal_tez}, tests that expect a failure for another
     reason might succeed if they don't check the error
     properly. Moreover, this lets us use a more specific error
     message. *)
  Tezt.Check.(
    (contract_full_balance = delegate_own_full_balance)
      ~__LOC__
      (equalable Tez.pp Tez.equal)
      ~error_msg:
        "Broken RPC invariant:\n\
         ../contracts/<contract_id>/full_balance returned %L\n\
         ../delegates/<pkh>/own_full_balance") ;
  return delegate_own_full_balance

module Contract = struct
  let authenticator_hash ctxt account =
    Plugin.Contract_services.authenticator_hash rpc_ctxt ctxt account

  let pp = Alpha_context.Contract.pp

  let equal a b = Alpha_context.Contract.compare a b = 0

  let pkh = function
    | Contract.Implicit p -> (
        match Implicit_account_repr.to_pkh_opt p with
        | Some pkh -> pkh
        | None -> Stdlib.failwith "pkh: only for key-hash accounts")
    | Originated _ -> Stdlib.failwith "pkh: only for implicit contracts"

  let balance ctxt contract =
    Alpha_services.Contract.balance rpc_ctxt ctxt contract

  let frozen_bonds ctxt contract =
    Alpha_services.Contract.frozen_bonds rpc_ctxt ctxt contract

  let balance_and_frozen_bonds ctxt contract =
    Alpha_services.Contract.balance_and_frozen_bonds rpc_ctxt ctxt contract

  let staked_balance ctxt contract =
    Alpha_services.Contract.staked_balance rpc_ctxt ctxt contract

  let unstaked_frozen_balance ctxt contract =
    Alpha_services.Contract.unstaked_frozen_balance rpc_ctxt ctxt contract

  let unstaked_finalizable_balance ctxt contract =
    Alpha_services.Contract.unstaked_finalizable_balance rpc_ctxt ctxt contract

  let staking_numerator ctxt contract =
    let open Lwt_result_syntax in
    let+ pseudotokens =
      Alpha_services.Contract.staking_numerator rpc_ctxt ctxt contract
    in
    Staking_pseudotoken.Internal_for_tests.to_z pseudotokens

  let counter ctxt (contract : Contract.t) =
    match contract with
    | Originated _ -> invalid_arg "Helpers.Context.counter"
    | Implicit mgr -> Alpha_services.Contract.counter rpc_ctxt ctxt mgr

  let manager _ (contract : Contract.t) =
    match contract with
    | Originated _ -> invalid_arg "Helpers.Context.manager"
    (* FIXME-PA *)
    | Implicit pkh ->
        Account.find (Protocol.Implicit_account_repr.Forbidden.to_pkh pkh)

  let is_manager_key_revealed ctxt (contract : Contract.t) =
    let open Lwt_result_syntax in
    match contract with
    | Originated _ -> invalid_arg "Helpers.Context.is_manager_key_revealed"
    | Implicit mgr ->
        let+ res = Alpha_services.Contract.manager_key rpc_ctxt ctxt mgr in
        res <> None

  let delegate ctxt contract =
    Alpha_services.Contract.delegate rpc_ctxt ctxt contract

  let delegate_opt ctxt contract =
    Alpha_services.Contract.delegate_opt rpc_ctxt ctxt contract

  let full_balance ?(__LOC__ = __LOC__) ctxt contract =
    let open Lwt_result_syntax in
    let* delegate_opt = delegate_opt ctxt contract in
    match (contract, delegate_opt) with
    | Contract.Implicit account, Some pkh
      when Implicit_account_repr.(equal account (of_pkh pkh)) ->
        (* Contract is a delegate. *)
        get_delegate_own_full_balance_and_check ~__LOC__ ctxt pkh
    | _ -> Alpha_services.Contract.full_balance rpc_ctxt ctxt contract

  let storage ctxt contract =
    Alpha_services.Contract.storage rpc_ctxt ctxt contract

  let script ctxt contract =
    let open Lwt_result_syntax in
    let* {code; storage = _} =
      Alpha_services.Contract.script rpc_ctxt ctxt contract
    in
    match Data_encoding.force_decode code with
    | Some v -> return v
    | None -> invalid_arg "Cannot force lazy script"

  let script_hash ctxt contract =
    let open Lwt_result_syntax in
    let* script = script ctxt contract in
    let bytes = Data_encoding.Binary.to_bytes_exn Script.expr_encoding script in
    return @@ Script_expr_hash.hash_bytes [bytes]
end

module Delegate = struct
  type info = Delegate_services.info = {
    full_balance : Tez.t;
    current_frozen_deposits : Tez.t;
    frozen_deposits : Tez.t;
    staking_balance : Tez.t;
    frozen_deposits_limit : Tez.t option;
    delegated_contracts : Alpha_context.Contract.t list;
    delegated_balance : Tez.t;
    min_delegated_in_current_cycle : Tez.t * Level_repr.t option;
    total_delegated_stake : Tez.t;
    staking_denominator : Staking_pseudotoken.t;
    deactivated : bool;
    grace_period : Cycle.t;
    pending_denunciations : bool;
    voting_info : Alpha_context.Vote.delegate_info;
    active_consensus_key : Signature.Public_key_hash.t;
    pending_consensus_keys : (Cycle.t * Signature.Public_key_hash.t) list;
    active_companion_key : Signature.Public_key_hash.t option;
    pending_companion_keys : (Cycle.t * Signature.Public_key_hash.t) list;
  }

  type stake = {frozen : Tez.t; weighted_delegated : Tez.t}

  let grace_period ctxt pkh = Delegate_services.grace_period rpc_ctxt ctxt pkh

  let info ctxt pkh = Delegate_services.info rpc_ctxt ctxt pkh

  let full_balance ?(__LOC__ = __LOC__) ctxt pkh =
    get_delegate_own_full_balance_and_check ~__LOC__ ctxt pkh

  let current_frozen_deposits ctxt pkh =
    Delegate_services.current_frozen_deposits rpc_ctxt ctxt pkh

  let initial_frozen_deposits ctxt pkh =
    Delegate_services.frozen_deposits rpc_ctxt ctxt pkh

  let staking_balance ctxt pkh =
    Delegate_services.staking_balance rpc_ctxt ctxt pkh

  let unstaked_frozen_deposits ctxt pkh =
    Delegate_services.unstaked_frozen_deposits rpc_ctxt ctxt pkh

  let staking_denominator ctxt pkh =
    let open Lwt_result_syntax in
    let+ pseudotokens =
      Delegate_services.staking_denominator rpc_ctxt ctxt pkh
    in
    Staking_pseudotoken.Internal_for_tests.to_z pseudotokens

  let frozen_deposits_limit ctxt pkh =
    Delegate_services.frozen_deposits_limit rpc_ctxt ctxt pkh

  let deactivated ctxt pkh = Delegate_services.deactivated rpc_ctxt ctxt pkh

  let voting_info ctxt d = Alpha_services.Delegate.voting_info rpc_ctxt ctxt d

  let consensus_key ctxt pkh = Delegate_services.consensus_key rpc_ctxt ctxt pkh

  let companion_key ctxt pkh = Delegate_services.companion_key rpc_ctxt ctxt pkh

  let participation ctxt pkh = Delegate_services.participation rpc_ctxt ctxt pkh

  let dal_participation ctxt pkh =
    Delegate_services.dal_participation rpc_ctxt ctxt pkh

  let is_forbidden ctxt pkh = Delegate_services.is_forbidden rpc_ctxt ctxt pkh

  let stake_for_cycle ctxt cycle pkh =
    let open Lwt_result_wrap_syntax in
    let* alpha_ctxt = get_alpha_ctxt ctxt in
    let*@ _ctxt, stakes =
      Protocol.Alpha_context.Stake_distribution.Internal_for_tests
      .get_selected_distribution
        alpha_ctxt
        cycle
    in
    let stake_opt =
      List.assoc ~equal:Signature.Public_key_hash.( = ) pkh stakes
    in
    let Protocol.Stake_repr.{frozen; weighted_delegated} =
      Option.value ~default:Protocol.Stake_repr.zero stake_opt
    in
    let frozen = Protocol.Tez_repr.to_mutez frozen |> Tez.of_mutez_exn in
    let weighted_delegated =
      Protocol.Tez_repr.to_mutez weighted_delegated |> Tez.of_mutez_exn
    in
    return {frozen; weighted_delegated}

  let baking_power_distribution_for_current_cycle ctxt ~manager_pkh =
    let open Lwt_result_wrap_syntax in
    let* total_stake, stakes =
      Plugin.RPC.baking_power_distribution_for_current_cycle rpc_ctxt ctxt
    in
    let stakes =
      List.map (fun (ck, stake) -> (ck.Consensus_key.delegate, stake)) stakes
    in
    let stake_opt =
      List.assoc ~equal:Signature.Public_key_hash.( = ) manager_pkh stakes
    in
    return (total_stake, stake_opt)
end

module Sc_rollup = struct
  let inbox ctxt =
    Environment.RPC_context.make_call0
      Plugin.RPC.Sc_rollup.S.inbox
      rpc_ctxt
      ctxt
      ()
      ()

  let signals ctxt =
    Environment.RPC_context.make_call0
      Plugin.RPC.Sc_rollup.S.signals
      rpc_ctxt
      ctxt
      ()
      ()

  let whitelist ctxt rollup =
    Environment.RPC_context.make_call1
      Plugin.RPC.Sc_rollup.S.whitelist
      rpc_ctxt
      ctxt
      rollup
      ()
      ()

  let commitment ctxt sc_rollup hash =
    Environment.RPC_context.make_call2
      Plugin.RPC.Sc_rollup.S.commitment
      rpc_ctxt
      ctxt
      sc_rollup
      hash
      ()
      ()

  let genesis_info ctxt sc_rollup =
    Environment.RPC_context.make_call1
      Plugin.RPC.Sc_rollup.S.genesis_info
      rpc_ctxt
      ctxt
      sc_rollup
      ()
      ()

  let timeout ctxt sc_rollup staker1 staker2 =
    Environment.RPC_context.make_call3
      Plugin.RPC.Sc_rollup.S.timeout
      rpc_ctxt
      ctxt
      sc_rollup
      staker1
      staker2
      ()
      ()

  let ongoing_games_for_staker ctxt sc_rollup staker =
    Environment.RPC_context.make_call2
      Plugin.RPC.Sc_rollup.S.ongoing_refutation_games
      rpc_ctxt
      ctxt
      sc_rollup
      staker
      ()
      ()
end

module CLST = struct
  let redeemed_frozen_balance ctxt staker =
    Plugin.Contract_services.stez_redeemed_frozen_balance rpc_ctxt ctxt staker
end

type (_, _) tup =
  | T1 : ('a, 'a) tup
  | T2 : ('a, 'a * 'a) tup
  | T3 : ('a, 'a * 'a * 'a) tup
  | TList : int -> ('a, 'a list) tup

let tup_hd : type a r. (a, r) tup -> r -> a =
 fun tup elts ->
  match (tup, elts) with
  | T1, v -> v
  | T2, (v, _) -> v
  | T3, (v, _, _) -> v
  | TList _, v :: _ -> v
  | TList _, [] -> assert false

let tup_n : type a r. (a, r) tup -> int = function
  | T1 -> 1
  | T2 -> 2
  | T3 -> 3
  | TList n -> n

let tup_get : type a r. (a, r) tup -> a list -> r =
 fun tup list ->
  match (tup, list) with
  | T1, [v] -> v
  | T2, [v1; v2] -> (v1, v2)
  | T3, [v1; v2; v3] -> (v1, v2, v3)
  | TList _, l -> l
  | _ -> assert false

let init_gen tup ?rng_state ?commitments ?bootstrap_balances
    ?bootstrap_delegations ?bootstrap_consensus_keys ?consensus_committee_size
    ?consensus_threshold_size ?min_proposal_quorum ?bootstrap_contracts ?level
    ?cost_per_byte ?issuance_weights ?origination_size ?blocks_per_cycle
    ?governance_model ?cycles_per_voting_period ?sc_rollup_arith_pvm_enable
    ?sc_rollup_private_enable ?sc_rollup_riscv_pvm_enable ?dal_enable
    ?dal_incentives_enable ?zk_rollup_enable ?hard_gas_limit_per_block
    ?nonce_revelation_threshold ?dal ?adaptive_issuance ?native_contracts_enable
    ?tz7_account_enable ?tz7_consensus_key_enable ?swrr_new_baker_lottery_enable
    () =
  let open Lwt_result_syntax in
  let n = tup_n tup in
  let*? accounts = Account.generate_accounts ?rng_state n in
  let contracts =
    List.map
      (fun a ->
        Alpha_context.Contract.Implicit
          (Protocol.Implicit_account_repr.of_pkh Account.(a.pkh)))
      accounts
  in
  let bootstrap_accounts =
    Account.make_bootstrap_accounts
      ?bootstrap_balances
      ?bootstrap_delegations
      ?bootstrap_consensus_keys
      accounts
  in
  let+ blk =
    Block.genesis
      ?commitments
      ?consensus_committee_size
      ?consensus_threshold_size
      ?min_proposal_quorum
      ?bootstrap_contracts
      ?level
      ?cost_per_byte
      ?issuance_weights
      ?origination_size
      ?blocks_per_cycle
      ?governance_model
      ?cycles_per_voting_period
      ?sc_rollup_arith_pvm_enable
      ?sc_rollup_private_enable
      ?sc_rollup_riscv_pvm_enable
      ?dal_enable
      ?dal_incentives_enable
      ?zk_rollup_enable
      ?hard_gas_limit_per_block
      ?nonce_revelation_threshold
      ?dal
      ?adaptive_issuance
      ?native_contracts_enable
      ?tz7_account_enable
      ?tz7_consensus_key_enable
      ?swrr_new_baker_lottery_enable
      bootstrap_accounts
  in
  (blk, tup_get tup contracts)

let init_n n = init_gen (TList n)

let init1 = init_gen T1

let init2 = init_gen T2

let init3 = init_gen T3

let create_bootstrap_accounts ?algo n =
  let open Result_syntax in
  let* accounts = Account.generate_accounts ?algo n in
  let contracts =
    List.map
      (fun a ->
        Alpha_context.Contract.Implicit
          (Protocol.Implicit_account_repr.of_pkh Account.(a.pkh)))
      accounts
  in
  let bootstrap_accounts = Account.make_bootstrap_accounts accounts in
  return (bootstrap_accounts, contracts)

let create_bootstrap_accounts_algo_list algo_list =
  let accounts = Account.generate_accounts_with_algo_list algo_list in
  let contracts =
    List.map
      (fun a ->
        Alpha_context.Contract.Implicit
          (Protocol.Implicit_account_repr.of_pkh Account.(a.pkh)))
      accounts
  in
  let bootstrap_accounts = Account.make_bootstrap_accounts accounts in
  (bootstrap_accounts, contracts)

let init_with_constants_gen ?algo ?prepare_context tup constants =
  let open Lwt_result_syntax in
  let n = tup_n tup in
  let*? bootstrap_accounts, contracts = create_bootstrap_accounts ?algo n in
  let parameters =
    Tezos_protocol_027_PtVienna_parameters.Default_parameters
    .parameters_of_constants
      ~bootstrap_accounts
      constants
  in
  let* blk = Block.genesis_with_parameters ?prepare_context parameters in
  return (blk, tup_get tup contracts)

let init_with_constants_n ?algo ?prepare_context constants n =
  init_with_constants_gen ?algo ?prepare_context (TList n) constants

let init_with_constants_algo_list ?prepare_context constants algo_list =
  let open Lwt_result_syntax in
  let n = List.length algo_list in
  let tup = TList n in
  let bootstrap_accounts, contracts =
    create_bootstrap_accounts_algo_list algo_list
  in
  let parameters =
    Tezos_protocol_027_PtVienna_parameters.Default_parameters
    .parameters_of_constants
      ~bootstrap_accounts
      constants
  in
  let* blk = Block.genesis_with_parameters ?prepare_context parameters in
  return (blk, tup_get tup contracts)

let init_with_constants1 = init_with_constants_gen T1

let init_with_constants2 = init_with_constants_gen T2

let init_with_parameters_gen ?prepare_context tup parameters =
  let open Lwt_result_syntax in
  let n = tup_n tup in
  let*? bootstrap_accounts, contracts = create_bootstrap_accounts n in
  let parameters = Parameters.{parameters with bootstrap_accounts} in
  let* blk = Block.genesis_with_parameters ?prepare_context parameters in
  return (blk, tup_get tup contracts)

let init_with_parameters_n params n = init_with_parameters_gen (TList n) params

let init_with_parameters1 = init_with_parameters_gen T1

let init_with_parameters2 = init_with_parameters_gen T2

let raw_context_from_constants constants =
  let open Lwt_result_wrap_syntax in
  let open Tezos_protocol_027_PtVienna_parameters in
  let initial_account = Account.new_account () in
  let bootstrap_accounts =
    Account.make_bootstrap_account
      ~balance:(Tez.of_mutez_exn 100_000_000_000L)
      initial_account
  in
  let parameters =
    Default_parameters.parameters_of_constants
      ~bootstrap_accounts:[bootstrap_accounts]
      ~commitments:[]
      constants
  in
  let json = Default_parameters.json_of_parameters parameters in
  let proto_params =
    Data_encoding.Binary.to_bytes_exn Data_encoding.json json
  in
  let protocol_param_key = ["protocol_parameters"] in
  let*! context =
    Tezos_protocol_environment.Context.(
      let empty = Tezos_protocol_environment.Memory_context.empty in
      let*! ctxt = add empty ["version"] (Bytes.of_string "genesis") in
      add ctxt protocol_param_key proto_params)
  in
  let typecheck_smart_contract ctxt script_repr =
    return ((script_repr, None), ctxt)
  in
  let typecheck_smart_rollup ctxt _script_repr = Ok ctxt in
  let*@ e =
    Init_storage.prepare_first_block
      Chain_id.zero
      context
      ~level:0l
      ~timestamp:(Time.Protocol.of_seconds 1643125688L)
      ~predecessor:Block_hash.zero
      ~typecheck_smart_contract
      ~typecheck_smart_rollup
  in
  return e

let default_raw_context () =
  let open Lwt_result_wrap_syntax in
  let* constants, _, _ = Block.prepare_initial_context_params () in
  raw_context_from_constants constants
