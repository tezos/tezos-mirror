(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Slashing of stateful delegates.

    The slashing of a delegate does not depend on its keyring: a delegate
    upgraded to a stateful account, whose [default] key was rotated to a
    post-quantum key, is slashed as the same delegate not upgraded. A test
    runs the same misbehaviour twice, from the same initial state, once
    with the delegate upgraded and rotated ({!prepare}[ ~stateful:true]),
    and compares the {!outcome}s ({!check_same_slashing}). *)

open Protocol
open Alpha_context

(** No issuance, so that the frozen deposits of the culprit only change
    by its unstake and its slashing, whoever bakes the blocks. *)
let constants =
  let c = Default_parameters.constants_test in
  {
    c with
    consensus_threshold_size = 0;
    issuance_weights =
      {c.issuance_weights with base_total_issued_per_minute = Tez.zero};
  }

(** [operation ctxt ~source ~sk op] is the manager operation [op] of
    [source], without fee, signed by [sk] (as the [default] key of its
    keyring, if [source] is a stateful account). The helpers of {!Op} sign
    with the key of the address of the source, which no longer authorizes
    a stateful account whose [default] key was rotated, and which a tza
    account does not have. *)
let operation ctxt ~source ~sk op =
  let open Lwt_result_syntax in
  let* counter = Context.Contract.counter ctxt (Contract.Implicit source) in
  Op.sign
    ctxt
    sk
    (Context.branch ctxt)
    (Contents_list
       (Single
          (Manager_operation
             {
               source;
               fee = Tez.zero;
               counter = Manager_counter.succ counter;
               operation = op;
               gas_limit = Gas.Arith.integral_of_int_exn 100_000;
               storage_limit = Z.of_int 1_000;
             })))

(** [call ctxt ~source ~sk ?entrypoint destination amount] is the
    transfer of [amount] from [source] to [entrypoint] (by default
    [default]) of [destination], signed by [sk] ({!operation}). *)
let call ctxt ~source ~sk ?(entrypoint = Entrypoint.default) destination amount
    =
  operation
    ctxt
    ~source
    ~sk
    (Transaction
       {amount; parameters = Script.unit_parameter; entrypoint; destination})

(** [self_call ctxt ~source ~sk ~entrypoint amount] is the call of the
    pseudo-entrypoint [entrypoint] (e.g. [stake]) of [source] by itself. *)
let self_call ctxt ~source ~sk ~entrypoint amount =
  call ctxt ~source ~sk ~entrypoint (Contract.Implicit source) amount

(** [rotate_to_mldsa blk pkh] upgrades the implicit account of [pkh]
    to a stateful account and rotates the [default] key of its keyring to
    a fresh ML-DSA-44 key, which it returns: the key of its address (the
    consensus key of a delegate) no longer authorizes its manager
    operations. *)
let rotate_to_mldsa blk pkh =
  let open Lwt_result_syntax in
  let mldsa = Account.new_account ~algo:Signature.Mldsa44 () in
  let+ blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", mldsa.pk)]
      blk
      (Contract.of_pkh pkh)
  in
  (blk, mldsa)

(** [create_tza blk ~funder amount] creates a tza account, funded by
    [funder] with [amount], whose keyring holds a fresh ML-DSA-44 key as
    [default], which it returns. *)
let create_tza blk ~funder amount =
  let open Lwt_result_syntax in
  let account = Account.new_account ~algo:Signature.Mldsa44 () in
  let keys = Authenticator_helpers.with_rescue_key [("default", account.pk)] in
  let salt = Bytes.of_string "tza" in
  let tza =
    Implicit_account_repr.hash_tza
      [
        Script_expr_hash.to_bytes Authenticator_repr.keyring_code_hash;
        Data_encoding.Binary.to_bytes_exn
          Script.expr_encoding
          (Authenticator_helpers.keyring_storage keys);
        salt;
      ]
  in
  let* operation =
    Op.transaction (B blk) funder (Contract.Implicit tza) amount
  in
  let* blk = Block.bake ~operation blk in
  let* contents =
    Authenticator_helpers.init_account_contents ~salt (B blk) ~source:tza ~keys
  in
  let* operation =
    Op.sign (B blk) account.sk (Context.branch (B blk)) contents
  in
  let+ blk = Block.bake ~operation blk in
  (blk, tza, account)

type setup = {
  blk : Block.t;  (** The first block of a cycle. *)
  culprit : Signature.Public_key_hash.t;
  culprit_sk : Signature.secret_key;
      (** The key which authorizes the manager operations of the culprit. *)
  denouncer : Signature.Public_key_hash.t;
  contracts : Contract.t list;
}

let unstaked_amount = Tez.of_mutez_exn 100_000_000_000L

(** [prepare ~stateful ()] starts a chain with three delegates, the first
    baker of the first block being the [culprit]: when [stateful], the
    culprit upgrades to a stateful account and rotates its [default] key
    ({!rotate_to_mldsa}). The culprit then unstakes {!unstaked_amount}
    (signed by its [default] key), and the chain is baked by another
    delegate, the [denouncer], until the end of the cycle. *)
let prepare ~stateful () =
  let open Lwt_result_syntax in
  let* genesis, contracts = Context.init_with_constants_n constants 3 in
  let* culprit, denouncer = Context.get_first_different_bakers (B genesis) in
  let* blk, (culprit_key : Account.t) =
    if stateful then rotate_to_mldsa genesis culprit
    else
      let+ account =
        Context.Contract.manager (B genesis) (Contract.of_pkh culprit)
      in
      (genesis, account)
  in
  let culprit_sk = culprit_key.sk in
  let* operation =
    self_call
      (B blk)
      ~source:(Implicit_account_repr.of_pkh culprit)
      ~sk:culprit_sk
      ~entrypoint:Entrypoint.unstake
      unstaked_amount
  in
  let* blk = Block.bake ~policy:(By_account denouncer) ~operation blk in
  let* blk = Block.bake_until_cycle_end ~policy:(By_account denouncer) blk in
  return {blk; culprit; culprit_sk; denouncer; contracts}

(** [bystanders setup] are the contracts other than the culprit. *)
let bystanders {contracts; culprit; _} =
  List.filter
    (fun c -> not (Contract.equal c (Contract.of_pkh culprit)))
    contracts

type outcome = {
  forbidden : bool;
  frozen_before : Tez.t;
  frozen_after : Tez.t;
  unstaked_before : Tez.t;
  unstaked_after : Tez.t;
  finalized : Tez.t;
}

(* The unstaked balance of [contract], frozen or finalizable: an unstake
   request may become finalizable before or after it is slashed. *)
let unstaked ctxt contract =
  let open Lwt_result_syntax in
  let* frozen = Context.Contract.unstaked_frozen_balance ctxt contract in
  let* finalizable =
    Context.Contract.unstaked_finalizable_balance ctxt contract
  in
  let value = Option.value ~default:Tez.zero in
  return Tez_helpers.(value frozen +! value finalizable)

(** [outcome setup blk] is the outcome of the misbehaviour of the culprit,
    denounced in [blk]: whether it is forbidden, and its frozen deposits
    and unstaked balance before and after its slashing, once the chain is
    baked by the denouncer until the slashing has been applied; then its
    unstaked balance is finalized, which credits its spendable balance with
    [finalized]. *)
let outcome {culprit; culprit_sk; denouncer; _} blk =
  let open Lwt_result_syntax in
  let contract = Contract.of_pkh culprit in
  let* forbidden = Context.Delegate.is_forbidden (B blk) culprit in
  let* frozen_before =
    Context.Delegate.current_frozen_deposits (B blk) culprit
  in
  let* unstaked_before = unstaked (B blk) contract in
  let* blk =
    Block.bake_until_n_cycle_end
      ~policy:(By_account denouncer)
      (Constants.slashing_delay + 1)
      blk
  in
  let* frozen_after =
    Context.Delegate.current_frozen_deposits (B blk) culprit
  in
  let* unstaked_after = unstaked (B blk) contract in
  (* Wait until the unstake request is finalizable, then finalize it. *)
  let* {parametric = {consensus_rights_delay; _}; _} =
    Context.get_constants (B blk)
  in
  let* blk =
    Block.bake_until_n_cycle_end
      ~policy:(By_account denouncer)
      (consensus_rights_delay + Constants.slashing_delay + 1)
      blk
  in
  let* liquid_before = Context.Contract.balance (B blk) contract in
  let* operation =
    self_call
      (B blk)
      ~source:(Implicit_account_repr.of_pkh culprit)
      ~sk:culprit_sk
      ~entrypoint:Entrypoint.finalize_unstake
      Tez.zero
  in
  let* blk = Block.bake ~policy:(By_account denouncer) ~operation blk in
  let* () =
    let* remaining = unstaked (B blk) contract in
    Assert.equal_tez ~loc:__LOC__ remaining Tez.zero
  in
  let* liquid_after = Context.Contract.balance (B blk) contract in
  let finalized = Tez_helpers.(liquid_after -! liquid_before) in
  return
    {
      forbidden;
      frozen_before;
      frozen_after;
      unstaked_before;
      unstaked_after;
      finalized;
    }

(** [check_same_slashing ~loc ~baseline ~stateful] checks that the culprit
    was forbidden and slashed, of its frozen deposits and of its unstaked
    balance, in the [baseline], that the finalization credited its slashed
    unstaked balance, and that the [stateful] culprit had the same
    outcome. *)
let check_same_slashing ~loc ~baseline ~stateful =
  let open Lwt_result_syntax in
  let* () = Assert.is_true ~loc baseline.forbidden in
  let* () =
    Assert.lt
      ~loc
      Tez.compare
      "frozen deposits slashed"
      Tez.pp
      baseline.frozen_after
      baseline.frozen_before
  in
  let* () =
    Assert.lt
      ~loc
      Tez.compare
      "unstaked balance slashed"
      Tez.pp
      baseline.unstaked_after
      baseline.unstaked_before
  in
  let* () = Assert.equal_tez ~loc baseline.finalized baseline.unstaked_after in
  let* () = Assert.equal_bool ~loc baseline.forbidden stateful.forbidden in
  let* () =
    Assert.equal_tez ~loc baseline.frozen_before stateful.frozen_before
  in
  let* () = Assert.equal_tez ~loc baseline.frozen_after stateful.frozen_after in
  let* () =
    Assert.equal_tez ~loc baseline.unstaked_before stateful.unstaked_before
  in
  let* () =
    Assert.equal_tez ~loc baseline.unstaked_after stateful.unstaked_after
  in
  Assert.equal_tez ~loc baseline.finalized stateful.finalized

(** [test misbehave] runs [misbehave setup], which makes the culprit
    misbehave and returns the block denouncing it, with and without the
    upgrade and rotation of the culprit ({!prepare}), and checks that the
    outcomes are the same ({!check_same_slashing}). *)
let test ~loc misbehave =
  let open Lwt_result_syntax in
  let run ~stateful =
    let* setup = prepare ~stateful () in
    let* blk = misbehave setup in
    outcome setup blk
  in
  let* baseline = run ~stateful:false in
  let* stateful = run ~stateful:true in
  check_same_slashing ~loc ~baseline ~stateful
