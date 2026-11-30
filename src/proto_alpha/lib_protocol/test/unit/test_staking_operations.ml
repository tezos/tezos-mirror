(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2024 Nomadic Labs <contact@nomadic-labs.com>                *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    protocol
    Invocation:   dune exec src/proto_alpha/lib_protocol/test/unit/main.exe \
                  -- --file test_staking_operations.ml
    Subject:      test staking operations
*)

open Protocol
open Alpha_context

let register_test = Tezt_helpers.register_test_es ~__FILE__ ~file_tags:["stake"]

let constants =
  {
    Default_parameters.constants_test with
    issuance_weights =
      {
        Default_parameters.constants_test.issuance_weights with
        base_total_issued_per_minute = Tez.zero;
      };
    consensus_threshold_size = 0;
    origination_size = 0;
  }

let originate_implicit_unrevealed_account b ?(amount = Tez_helpers.of_int 10)
    source =
  let open Lwt_result_syntax in
  let a = Account.new_account () in
  (* FIXME-PA *)
  let c = Contract.Implicit (Implicit_account_repr.Forbidden.of_pkh a.pkh) in
  let* operation = Op.transaction (B b) ~fee:Tez.zero source c amount in
  let* b = Block.bake b ~operation in
  return (b, c)

let bake_set_delegate_parameters_until_activation b ~delegate =
  let open Lwt_result_syntax in
  let init_params =
    Adaptive_issuance_helpers.
      {
        limit_of_staking_over_baking = Q.one;
        edge_of_baking_over_staking = Q.one;
      }
  in
  let* set_delegate_parameters =
    Adaptive_issuance_helpers.set_delegate_parameters
      (B b)
      delegate
      ~parameters:init_params
  in
  let* b = Block.bake ~operation:set_delegate_parameters b in
  let* b =
    Block.bake_until_n_cycle_end
      (constants.delegate_parameters_activation_delay + 1)
      b
  in
  return b

let create_delegate_and_staker ~self_delegate_staker ?amount () =
  let open Lwt_result_syntax in
  let* b, delegate = Context.init_with_constants1 constants in
  let* b, staker = originate_implicit_unrevealed_account ?amount b delegate in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let* staker_account = Context.Contract.manager (B b) staker in
  let* delegate_account = Context.Contract.manager (B b) delegate in
  let pkh =
    if self_delegate_staker then staker_account.pkh else delegate_account.pkh
  in
  (* FIXME-PA *)
  let pkh = Implicit_account_repr.Forbidden.of_pkh pkh in
  let* set_delegate =
    Op.delegation ~force_reveal:true (B b) staker (Some pkh)
  in
  let* b = Block.bake ~operation:set_delegate b in
  return (b, delegate, staker)

let check_balances b ~staker ~spendable ~staked ?(unstaked_frozen = Tez.zero)
    ?(unstaked_finalizable = Tez.zero) () =
  let open Lwt_result_syntax in
  let equal_tez_option ~loc a b =
    let a = Option.value ~default:Tez.zero a in
    Assert.equal_tez ~loc a b
  in
  let* computed_spendable = Context.Contract.balance (B b) staker in
  let* () = Assert.equal_tez ~loc:__LOC__ spendable computed_spendable in
  let* computed_staked = Context.Contract.staked_balance (B b) staker in
  let* () = equal_tez_option ~loc:__LOC__ computed_staked staked in
  let* computed_unstaked_frozen =
    Context.Contract.unstaked_frozen_balance (B b) staker
  in
  let* () =
    equal_tez_option ~loc:__LOC__ computed_unstaked_frozen unstaked_frozen
  in
  let* computed_unstaked_finalizable =
    Context.Contract.unstaked_finalizable_balance (B b) staker
  in
  let* () =
    equal_tez_option
      ~loc:__LOC__
      computed_unstaked_finalizable
      unstaked_finalizable
  in
  return_unit

(* stake with inconsistent pkh (source <> destination) *)
let () =
  register_test ~title:"stake with inconsistent pkh" @@ fun () ->
  let open Lwt_result_syntax in
  let* b, delegate, staker =
    create_delegate_and_staker ~self_delegate_staker:false ()
  in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      (B b)
      staker
      delegate
      Tez_helpers.one
  in
  let*! b = Block.bake ~operation:stake b in
  Assert.proto_error ~loc:__LOC__ b (function
    | Protocol.Apply.Invalid_self_transaction_destination -> true
    | _ -> false)

(* low balance for staked amount itself *)
let stake_low_spendable_balance ~self_delegate_staker =
  let open Lwt_result_syntax in
  let amount = Tez_helpers.of_int 10_000 in
  let* b, _delegate, staker =
    create_delegate_and_staker ~self_delegate_staker ~amount ()
  in
  let* () = check_balances b ~staker ~spendable:amount ~staked:Tez.zero () in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      ~fee:Tez.zero
      (B b)
      staker
      staker
      amount
  in
  if self_delegate_staker then
    let* b = Block.bake ~operation:stake b in
    let* () = check_balances b ~staker ~spendable:Tez.zero ~staked:amount () in
    return_unit
  else
    let*! b = Block.bake ~operation:stake b in
    Assert.proto_error ~loc:__LOC__ b (function
      | Protocol.Contract_storage.Empty_implicit_delegated_contract c ->
          Implicit_account_repr.equal c (Account.pkh_of_contract_exn staker)
      | _ -> false)

let () =
  register_test ~title:"stake with low spendable balance (external staker)"
  @@ fun () -> stake_low_spendable_balance ~self_delegate_staker:false

let () =
  register_test ~title:"stake with low spendable balance (self delegate)"
  @@ fun () -> stake_low_spendable_balance ~self_delegate_staker:true

(* low balance for fees with non-zero staked balance *)
let fee_low_spendable_balance_non_zero_staked ~self_delegate_staker =
  let open Lwt_result_syntax in
  let amount = Tez_helpers.of_int 10_000 in
  let* b, _delegate, staker =
    create_delegate_and_staker ~self_delegate_staker ~amount ()
  in
  let* () = check_balances b ~staker ~spendable:amount ~staked:Tez.zero () in

  let fee = Tez_helpers.of_int 5 in
  let amount_minus_fee = Tez_helpers.(amount -! fee) in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      ~fee:Tez.zero
      (B b)
      staker
      staker
      amount_minus_fee
  in
  let* b = Block.bake ~operation:stake b in
  let* () =
    check_balances b ~staker ~spendable:fee ~staked:amount_minus_fee ()
  in

  let* unstake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
      ~fee
      (B b)
      staker
      staker
      amount_minus_fee
  in
  if self_delegate_staker then
    let* b = Block.bake ~operation:unstake b in
    let* () =
      check_balances
        b
        ~staker
        ~spendable:Tez.zero
        ~staked:Tez.zero
        ~unstaked_frozen:amount_minus_fee
        ()
    in
    return_unit
  else
    let*! b = Block.bake ~operation:unstake b in
    Assert.proto_error ~loc:__LOC__ b (function
      | Protocol.Contract_storage.Empty_implicit_delegated_contract c ->
          Implicit_account_repr.equal c (Account.pkh_of_contract_exn staker)
      | _ -> false)

let () =
  register_test
    ~title:
      "fees with low spendable balance and non-zero staked (external staker)"
  @@ fun () ->
  fee_low_spendable_balance_non_zero_staked ~self_delegate_staker:false

let () =
  register_test
    ~title:"fees with low spendable balance and non-zero staked (self delegate)"
  @@ fun () ->
  fee_low_spendable_balance_non_zero_staked ~self_delegate_staker:true

(* low balance for fees with non-zero unfinalizable unstake *)
(* non-zero unfinalizable unstake ==> unstaked_frozen <> zero *)
let fee_low_spendable_balance_non_zero_unfinalizable_unstake
    ~self_delegate_staker =
  let open Lwt_result_syntax in
  let amount = Tez_helpers.of_int 10_000 in
  let* b, _delegate, staker =
    create_delegate_and_staker ~self_delegate_staker ~amount ()
  in
  let* () = check_balances b ~staker ~spendable:amount ~staked:Tez.zero () in

  let fee = Tez_helpers.of_int 5 in
  let amount_minus_fee = Tez_helpers.(amount -! fee) in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      ~fee:Tez.zero
      (B b)
      staker
      staker
      amount_minus_fee
  in
  let* b = Block.bake ~operation:stake b in
  let* () =
    check_balances b ~staker ~spendable:fee ~staked:amount_minus_fee ()
  in

  let* unstake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
      ~fee:Tez.zero
      (B b)
      staker
      staker
      amount_minus_fee
  in
  let* b = Block.bake ~operation:unstake b in
  let* () =
    check_balances
      b
      ~staker
      ~spendable:fee
      ~staked:Tez.zero
      ~unstaked_frozen:amount_minus_fee
      ()
  in

  let* finalize =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
      ~fee
      (B b)
      staker
      staker
      Tez_helpers.zero
  in
  if self_delegate_staker then
    let* b = Block.bake ~operation:finalize b in
    let* () =
      check_balances
        b
        ~staker
        ~spendable:Tez.zero
        ~staked:Tez.zero
        ~unstaked_frozen:amount_minus_fee
        ()
    in
    return_unit
  else
    let*! b = Block.bake ~operation:finalize b in
    Assert.proto_error ~loc:__LOC__ b (function
      | Protocol.Contract_storage.Empty_implicit_delegated_contract c ->
          Implicit_account_repr.equal c (Account.pkh_of_contract_exn staker)
      | _ -> false)

let () =
  register_test
    ~title:
      "fees with low spendable balance and non-zero unfinalizable unstake \
       (external staker)"
  @@ fun () ->
  fee_low_spendable_balance_non_zero_unfinalizable_unstake
    ~self_delegate_staker:false

let () =
  register_test
    ~title:
      "fees with low spendable balance and non-zero unfinalizable unstake \
       (self delegate)"
  @@ fun () ->
  fee_low_spendable_balance_non_zero_unfinalizable_unstake
    ~self_delegate_staker:true

(* low balance for fees with non-zero finalizable unstake *)
let fee_low_spendable_balance_non_zero_finalizable_unstake ~self_delegate_staker
    =
  let open Lwt_result_syntax in
  let amount = Tez_helpers.of_int 10_000 in
  let* b, _delegate, staker =
    create_delegate_and_staker ~self_delegate_staker ~amount ()
  in
  let* () = check_balances b ~staker ~spendable:amount ~staked:Tez.zero () in

  let fee = Tez_helpers.of_int 5 in
  let amount_minus_fee = Tez_helpers.(amount -! fee) in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      ~fee:Tez.zero
      (B b)
      staker
      staker
      amount_minus_fee
  in
  let* b = Block.bake ~operation:stake b in
  let* () =
    check_balances b ~staker ~spendable:fee ~staked:amount_minus_fee ()
  in

  let* unstake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
      ~fee:Tez.zero
      (B b)
      staker
      staker
      amount_minus_fee
  in
  let* b = Block.bake ~operation:unstake b in
  let* b =
    Block.bake_until_n_cycle_end
      (constants.consensus_rights_delay + Constants.slashing_delay + 1)
      b
  in
  let* () =
    check_balances
      b
      ~staker
      ~spendable:fee
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:amount_minus_fee
      ()
  in

  let* finalize =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
      ~fee
      (B b)
      staker
      staker
      Tez_helpers.zero
  in

  if self_delegate_staker then
    let* b = Block.bake ~operation:finalize b in
    let* () =
      check_balances
        b
        ~staker
        ~spendable:amount_minus_fee
        ~staked:Tez.zero
        ~unstaked_frozen:Tez.zero
        ()
    in
    return_unit
  else
    let*! b = Block.bake ~operation:finalize b in
    Assert.proto_error ~loc:__LOC__ b (function
      | Protocol.Contract_storage.Empty_implicit_delegated_contract c ->
          Implicit_account_repr.equal c (Account.pkh_of_contract_exn staker)
      | _ -> false)

let () =
  register_test
    ~title:
      "fees with low spendable balance and non-zero finalizable unstake \
       (external staker)"
  @@ fun () ->
  fee_low_spendable_balance_non_zero_finalizable_unstake
    ~self_delegate_staker:false

let () =
  register_test
    ~title:
      "fees with low spendable balance and non-zero finalizable unstake (self \
       delegate)"
  @@ fun () ->
  fee_low_spendable_balance_non_zero_finalizable_unstake
    ~self_delegate_staker:true

(* Finn POC: creates 2 stakers whose unstake requests are finalized
   from a different account (finn). Note that we delay unstake
   requests so that they are issued in different cycles. *)
let finn_finalize_batch () =
  let open Lwt_result_syntax in
  let amount = Tez_helpers.of_int 10_000 in
  let* b, delegate = Context.init_with_constants1 constants in
  let* b, finn = originate_implicit_unrevealed_account ~amount b delegate in
  let* finn_account = Context.Contract.manager (B b) finn in
  (* We need to manually reveal finn in order to create a batch later *)
  let* reveal_finn = Op.revelation ~fee:Tez.zero (B b) finn_account.pk in
  let* b = Block.bake ~operation:reveal_finn b in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let create_staker_and_delegate amount block delegate =
    let* b, staker =
      originate_implicit_unrevealed_account ~amount block delegate
    in
    let* delegate_account = Context.Contract.manager (B b) delegate in
    let* set_delegate =
      (* FIXME-PA *)
      Op.delegation
        ~force_reveal:true
        (B b)
        staker
        (Some (Implicit_account_repr.Forbidden.of_pkh delegate_account.pkh))
    in
    let* b = Block.bake ~operation:set_delegate b in
    return (b, staker)
  in
  let* b, staker1 = create_staker_and_delegate amount b delegate in
  let* b, staker2 = create_staker_and_delegate amount b delegate in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let margin = Tez_helpers.of_int 1 in
  let staked_amount = Tez_helpers.(amount -! margin) in
  let stake_and_bake staker block staked_amount =
    let* stake_op =
      Op.transaction
        ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
        ~fee:Tez.zero
        (B block)
        staker
        staker
        staked_amount
    in
    let* b = Block.bake ~operation:stake_op block in
    let* () =
      check_balances
        b
        ~staker:staker1
        ~spendable:margin
        ~staked:staked_amount
        ()
    in
    return b
  in
  (* Stake 9_999 tez for each staker1 and staker2 with delegate. *)
  let* b = stake_and_bake staker1 b staked_amount in
  let* b = stake_and_bake staker2 b staked_amount in
  let unstake_and_bake staker unstake_amount spendable_balance block =
    let* unstake_op =
      Op.transaction
        ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
        ~fee:Tez.zero
        (B block)
        staker
        staker
        unstake_amount
    in
    let* b = Block.bake ~operation:unstake_op block in
    let* () =
      check_balances
        b
        ~staker
        ~spendable:spendable_balance
        ~staked:Tez.zero
        ~unstaked_frozen:unstake_amount
        ()
    in
    return b
  in
  let* b = unstake_and_bake staker1 staked_amount margin b in
  (* We want to delay the unstake requests so they come from
     different cycles. *)
  let* b = Block.bake_until_n_cycle_end 1 b in
  let* b = unstake_and_bake staker2 staked_amount margin b in
  let* b =
    Block.bake_until_n_cycle_end
      (constants.consensus_rights_delay + Constants.slashing_delay + 1)
      b
  in
  (* Both staker1 and staker 2 should be finalizable now. *)
  let* () =
    check_balances
      b
      ~staker:staker1
      ~spendable:margin
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:staked_amount
      ()
  in
  let* () =
    check_balances
      b
      ~staker:staker2
      ~spendable:margin
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:staked_amount
      ()
  in
  (* Now we need to manually create a batch of finalization ops signed
     by Finn. *)
  let* batch =
    let finalize_staker staker =
      Op.transaction
        ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
        ~fee:Tez.zero
        (B b)
        finn
        staker
        Tez_helpers.zero
    in
    let* finalize1 = finalize_staker staker1 in
    let* finalize2 = finalize_staker staker2 in
    Op.batch_operations
      ~recompute_counters:true
      ~source:finn
      (B b)
      [finalize1; finalize2]
  in
  let* b = Block.bake ~operation:batch b in
  (* we assert finalized work *)
  let* () =
    check_balances
      b
      ~staker:staker1
      ~spendable:amount
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  check_balances
    b
    ~staker:staker2
    ~spendable:amount
    ~staked:Tez.zero
    ~unstaked_frozen:Tez.zero
    ~unstaked_finalizable:Tez.zero
    ()

let () =
  register_test
    ~title:"Finn: Finn finalizes staker1 and staker2 in a single batch."
  @@ fun () -> finn_finalize_batch ()

(* Finn POC: Following Raphael's remark we test what happens if the
   finalize operation is submitted twice in a block. We create 3
   stakers whose unstake requests are finalized from a diffrerent
   account (finn). Note that we delay unstake requests so that they
   are issued in different cycles. *)
let finn_finalize_interferance () =
  let open Lwt_result_syntax in
  let amount = Tez_helpers.of_int 10_000 in
  let* b, delegate = Context.init_with_constants1 constants in
  let* b, finn = originate_implicit_unrevealed_account ~amount b delegate in
  let* finn_account = Context.Contract.manager (B b) finn in
  (* We need to manually reveal finn in order to create a batch later *)
  let* reveal_finn = Op.revelation ~fee:Tez.zero (B b) finn_account.pk in
  let* b = Block.bake ~operation:reveal_finn b in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let create_staker_and_delegate amount block delegate =
    let* b, staker =
      originate_implicit_unrevealed_account ~amount block delegate
    in
    let* delegate_account = Context.Contract.manager (B b) delegate in
    let* set_delegate =
      (* FIXME-PA *)
      Op.delegation
        ~force_reveal:true
        (B b)
        staker
        (Some (Implicit_account_repr.Forbidden.of_pkh delegate_account.pkh))
    in
    let* b = Block.bake ~operation:set_delegate b in
    return (b, staker)
  in
  let* b, staker1 = create_staker_and_delegate amount b delegate in
  let* b, staker2 = create_staker_and_delegate amount b delegate in
  let* b, staker3 = create_staker_and_delegate amount b delegate in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let margin = Tez_helpers.of_int 1 in
  let staked_amount = Tez_helpers.(amount -! margin) in
  let stake_and_bake staker block staked_amount =
    let* stake_op =
      Op.transaction
        ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
        ~fee:Tez.zero
        (B block)
        staker
        staker
        staked_amount
    in
    let* b = Block.bake ~operation:stake_op block in
    let* () =
      check_balances
        b
        ~staker:staker1
        ~spendable:margin
        ~staked:staked_amount
        ()
    in
    return b
  in
  (* Stake 9_999 tez for each staker1 and staker2 with delegate. *)
  let* b = stake_and_bake staker1 b staked_amount in
  let* b = stake_and_bake staker2 b staked_amount in
  let* b = stake_and_bake staker3 b staked_amount in
  let unstake_and_bake staker unstake_amount spendable_balance block =
    let* unstake_op =
      Op.transaction
        ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
        ~fee:Tez.zero
        (B block)
        staker
        staker
        unstake_amount
    in
    let* b = Block.bake ~operation:unstake_op block in
    let* () =
      check_balances
        b
        ~staker
        ~spendable:spendable_balance
        ~staked:Tez.zero
        ~unstaked_frozen:unstake_amount
        ()
    in
    return b
  in
  let* b = unstake_and_bake staker1 staked_amount margin b in
  let* b = unstake_and_bake staker2 staked_amount margin b in
  let* b = unstake_and_bake staker3 staked_amount margin b in
  let* b =
    Block.bake_until_n_cycle_end
      (constants.consensus_rights_delay + Constants.slashing_delay + 1)
      b
  in
  (* Both staker1 and staker 2 should be finalizable now. *)
  let* () =
    check_balances
      b
      ~staker:staker1
      ~spendable:margin
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:staked_amount
      ()
  in
  let* () =
    check_balances
      b
      ~staker:staker2
      ~spendable:margin
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:staked_amount
      ()
  in
  let* () =
    check_balances
      b
      ~staker:staker3
      ~spendable:margin
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:staked_amount
      ()
  in

  (* Ensure finalising for an unallocated account doesn't cause the batch to fail. *)
  (* FIXME-PA *)
  let non_allocated_contract =
    Contract.Implicit
      (Implicit_account_repr.Forbidden.of_pkh (Account.new_account ()).pkh)
  in
  let* () =
    check_balances
      b
      ~staker:non_allocated_contract
      ~spendable:Tez.zero
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  (* Now we need to manually create a batch of finalization ops signed
     by Finn. *)
  let finalize_staker source destination =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
      ~fee:Tez.zero
      (B b)
      source
      destination
      Tez_helpers.zero
  in
  let* batch =
    let* finalize1 = finalize_staker finn staker1 in
    let* finalize2 = finalize_staker finn staker2 in
    let* finalize_non_allocated = finalize_staker finn non_allocated_contract in
    let* finalize3 = finalize_staker finn staker3 in
    Op.batch_operations
      ~recompute_counters:true
      ~source:finn
      (B b)
      [finalize1; finalize2; finalize_non_allocated; finalize3]
  in
  let* finalize_self = finalize_staker staker2 staker2 in
  let* b = Block.bake ~operations:[finalize_self; batch] b in
  (* we assert finalized work *)
  let* () =
    check_balances
      b
      ~staker:staker1
      ~spendable:amount
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  let* () =
    check_balances
      b
      ~staker:staker2
      ~spendable:amount
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  let* () =
    check_balances
      b
      ~staker:staker3
      ~spendable:amount
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  check_balances
    b
    ~staker:non_allocated_contract
    ~spendable:Tez.zero
    ~staked:Tez.zero
    ~unstaked_frozen:Tez.zero
    ~unstaked_finalizable:Tez.zero
    ()

let () =
  register_test
    ~title:
      "Finn: Finn batch finalizes correctly even if one of the stakers submits \
       a finalize operation in parallel."
  @@ fun () -> finn_finalize_interferance ()

(** Prepare a staker [x] without a delegate, whose only reason to stay
    allocated once emptied is an unstake request that slashing reduced to
    zero (the slashed amount is rounded up). Its delegate [delegate] is
    slashed for double baking. Return the block, a baking policy that does
    not use the forbidden [delegate], [delegate] and [x]. *)
let init_staker_with_unstake_request_slashed_to_zero () =
  let open Lwt_result_syntax in
  (* Two delegates, so that the chain goes on once [delegate] is
     forbidden. *)
  let* b, (delegate, other) = Context.init_with_constants2 constants in
  let* b, x = originate_implicit_unrevealed_account b delegate in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let delegate_pkh = Context.Contract.pkh delegate in
  let policy = Block.By_account (Context.Contract.pkh other) in
  let* set_delegate =
    Op.delegation ~force_reveal:true (B b) x (Some delegate_pkh)
  in
  let* b = Block.bake ~operation:set_delegate b in
  let tiny = Tez.one_mutez in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      ~fee:Tez.zero
      (B b)
      x
      x
      tiny
  in
  let* b = Block.bake ~operation:stake b in
  let* unstake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
      ~fee:Tez.zero
      (B b)
      x
      x
      tiny
  in
  let* b = Block.bake ~operation:unstake b in
  let* () =
    check_balances
      b
      ~staker:x
      ~spendable:Tez_helpers.(of_int 10 -! tiny)
      ~staked:Tez.zero
      ~unstaked_frozen:tiny
      ()
  in
  (* [delegate] bakes twice at the same level and is denounced. *)
  let* blk_a =
    let* operation =
      Op.transaction ~fee:Tez.zero (B b) delegate x Tez.one_mutez
    in
    Block.bake ~policy:(By_account delegate_pkh) ~operation b
  in
  let* blk_b = Block.bake ~policy:(By_account delegate_pkh) b in
  let h1, h2 =
    let h1 = blk_a.header and h2 = blk_b.header in
    if Block_hash.(blk_a.Block.hash < blk_b.Block.hash) then (h1, h2)
    else (h2, h1)
  in
  let* b =
    Block.bake ~policy ~operation:(Op.double_baking (B blk_a) h1 h2) blk_a
  in
  (* [x] leaves its delegate, so that only the unstake request keeps it. *)
  let* undelegate = Op.delegation ~fee:Tez.zero (B b) x None in
  let* b = Block.bake ~policy ~operation:undelegate b in
  let* b =
    Block.bake_until_n_cycle_end
      ~policy
      (constants.consensus_rights_delay + Constants.slashing_delay + 2)
      b
  in
  let* () =
    check_balances
      b
      ~staker:x
      ~spendable:Tez_helpers.(of_int 10 -! tiny +! tiny)
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  return (b, policy, delegate, x)

let is_empty_implicit_contract = function
  | Environment.Ecoproto_error (Contract_storage.Empty_implicit_contract _) ->
      true
  | _ -> false

(** The staker [x] of {!init_staker_with_unstake_request_slashed_to_zero}
    signs a two-content batch whose first fee is its whole spendable balance
    and whose second fee is zero. A [finalize_unstake] call by another source
    can remove the unstake request in the same block and credit nothing. If
    validation counted on that request to keep [x] allocated after the first
    fee, the batch would be valid, but once placed after the finalization,
    the first fee would delete the account and taking the second fee would
    fail: the block could not be applied. So validation ignores the request
    and refuses the batch, whether or not the finalization comes first. A
    batch that leaves [x] a non-zero balance still applies. *)
let () =
  register_test
    ~title:
      "finalize_unstake by another source: a batch emptying the payer is \
       refused at validation"
  @@ fun () ->
  let open Lwt_result_syntax in
  let* b, policy, delegate, x =
    init_staker_with_unstake_request_slashed_to_zero ()
  in
  let* balance = Context.Contract.balance (B b) x in
  let* finalize =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
      (B b)
      delegate
      x
      Tez.zero
  in
  let batch ~first_fee =
    let* first = Op.transaction ~fee:first_fee (B b) x delegate Tez.one_mutez in
    let* second = Op.transaction ~fee:Tez.zero (B b) x delegate Tez.one_mutez in
    Op.batch_operations ~recompute_counters:true ~source:x (B b) [first; second]
  in
  let* emptying_batch = batch ~first_fee:balance in
  (* Against the predecessor context, the unstake request still exists, but
     validation does not count on it. *)
  let* i = Incremental.begin_construction ~policy b in
  let*! res = Incremental.validate_operation i emptying_batch in
  let* () = Assert.error ~loc:__LOC__ res is_empty_implicit_contract in
  (* After the finalization, the batch is refused too. *)
  let* i = Incremental.add_operation i finalize in
  let*! res = Incremental.validate_operation i emptying_batch in
  let* () = Assert.error ~loc:__LOC__ res is_empty_implicit_contract in
  (* Control: a batch whose fees leave [x] a non-zero balance applies after
     the finalization. *)
  let* batch = batch ~first_fee:Tez_helpers.(balance -! Tez.one_mutez) in
  let* i = Incremental.add_operation ~allow_manager_failure:true i batch in
  let* (_ : Block.t) = Incremental.finalize_block i in
  return_unit

(** Single-content variant: [x] empties its spendable balance, so that only
    the unstake request keeps it allocated. A zero-fee operation from [x] is
    then refused at validation, because another source can remove the
    request earlier in the same block. *)
let () =
  register_test
    ~title:
      "an operation from a payer kept only by an unstake request is refused at \
       validation"
  @@ fun () ->
  let open Lwt_result_syntax in
  let* b, policy, delegate, x =
    init_staker_with_unstake_request_slashed_to_zero ()
  in
  let* balance = Context.Contract.balance (B b) x in
  let fee = Tez.one_mutez in
  let* empty =
    Op.transaction ~fee (B b) x delegate Tez_helpers.(balance -! fee)
  in
  let* b = Block.bake ~policy ~operation:empty b in
  let* () =
    check_balances
      b
      ~staker:x
      ~spendable:Tez.zero
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:Tez.zero
      ()
  in
  let* op = Op.transaction ~fee:Tez.zero (B b) x delegate Tez.zero in
  let* i = Incremental.begin_construction ~policy b in
  let*! allocated = Contract.allocated (Incremental.alpha_ctxt i) x in
  let* () = Assert.is_true ~loc:__LOC__ allocated in
  let*! res = Incremental.validate_operation i op in
  Assert.error ~loc:__LOC__ res is_empty_implicit_contract

(** Prepare a staker [x] with no delegate whose only reason to stay allocated
    once emptied is a finalizable unstake request with a positive amount (no
    slashing). Return the block, its former [delegate] and [x]. *)
let init_staker_with_positive_finalizable_unstake () =
  let open Lwt_result_syntax in
  let* b, delegate = Context.init_with_constants1 constants in
  let* b, x = originate_implicit_unrevealed_account b delegate in
  let* b = bake_set_delegate_parameters_until_activation b ~delegate in
  let delegate_pkh = Context.Contract.pkh delegate in
  let* set_delegate =
    Op.delegation ~force_reveal:true (B b) x (Some delegate_pkh)
  in
  let* b = Block.bake ~operation:set_delegate b in
  let tiny = Tez.one_mutez in
  let* stake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.stake
      ~fee:Tez.zero
      (B b)
      x
      x
      tiny
  in
  let* b = Block.bake ~operation:stake b in
  let* unstake =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.unstake
      ~fee:Tez.zero
      (B b)
      x
      x
      tiny
  in
  let* b = Block.bake ~operation:unstake b in
  (* [x] leaves its delegate, so that only the unstake request keeps it. *)
  let* undelegate = Op.delegation ~fee:Tez.zero (B b) x None in
  let* b = Block.bake ~operation:undelegate b in
  let* b =
    Block.bake_until_n_cycle_end
      (constants.consensus_rights_delay + Constants.slashing_delay + 2)
      b
  in
  (* The unstake request is now finalizable with its full (unslashed) amount. *)
  let* () =
    check_balances
      b
      ~staker:x
      ~spendable:Tez_helpers.(of_int 10 -! tiny)
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:tiny
      ()
  in
  return (b, delegate, x)

(** [x] of {!init_staker_with_positive_finalizable_unstake} empties its
    spendable balance, so that only the finalizable unstake request keeps it
    allocated. The pessimistic validation rule does not count unstake requests,
    so [x] cannot submit its own operation, not even a zero-fee
    [finalize_unstake] on itself: it is refused with [Empty_implicit_contract].
    The funds are not stuck. A third party can finalize the request for [x],
    which credits the amount to [x]. *)
let () =
  register_test
    ~title:
      "a zero-balance payer kept by a finalizable unstake request cannot \
       self-finalize, but a third party can"
  @@ fun () ->
  let open Lwt_result_syntax in
  let* b, delegate, x = init_staker_with_positive_finalizable_unstake () in
  let tiny = Tez.one_mutez in
  let* balance = Context.Contract.balance (B b) x in
  let* empty =
    Op.transaction ~fee:tiny (B b) x delegate Tez_helpers.(balance -! tiny)
  in
  let* b = Block.bake ~operation:empty b in
  let* () =
    check_balances
      b
      ~staker:x
      ~spendable:Tez.zero
      ~staked:Tez.zero
      ~unstaked_frozen:Tez.zero
      ~unstaked_finalizable:tiny
      ()
  in
  let* i = Incremental.begin_construction b in
  (* [x] is still allocated at apply time, kept by the finalizable request. *)
  let*! allocated = Contract.allocated (Incremental.alpha_ctxt i) x in
  let* () = Assert.is_true ~loc:__LOC__ allocated in
  (* [x]'s own zero-fee finalize_unstake is refused: validation treats the
     emptied payer as unallocated. *)
  let* own_finalize =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
      ~fee:Tez.zero
      (B b)
      x
      x
      Tez.zero
  in
  let*! res = Incremental.validate_operation i own_finalize in
  let* () = Assert.error ~loc:__LOC__ res is_empty_implicit_contract in
  (* A third party finalizes the request for [x], which credits the amount. *)
  let* third_party_finalize =
    Op.transaction
      ~entrypoint:Protocol.Alpha_context.Entrypoint.finalize_unstake
      ~fee:Tez.zero
      (B b)
      delegate
      x
      Tez.zero
  in
  let* i = Incremental.add_operation i third_party_finalize in
  let* b = Incremental.finalize_block i in
  check_balances
    b
    ~staker:x
    ~spendable:tiny
    ~staked:Tez.zero
    ~unstaked_frozen:Tez.zero
    ~unstaked_finalizable:Tez.zero
    ()
