(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2021 Nomadic Labs, <contact@nomadic-labs.com>               *)
(* Copyright (c) 2022 G.B. Fefe, <gb.fefe@protonmail.com>                    *)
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

(*
  Some invariants:

  A contract is a delegate <=>
    - it is registered (i.e. in the set {!Storage.Delegates.mem}), and
    - its full staking balance is initialized.

  If a contract is a delegate then :
    - it has no stake in another account, though it may (still) have unstake
        requests from another contract.

  If a contract is not a delegate then:
    - it has no *own* frozen stake (a.k.a. frozen deposits),
    - it has no consensus key.

  Once a contract has become a delegate, it is so forever. There are no ways
  to unregister.
*)

type error += (* `Permanent *) Unregistered_delegate of Implicit_account_repr.t

let () =
  (* Unregistered delegate *)
  register_error_kind
    `Permanent
    ~id:"contract.manager.unregistered_delegate"
    ~title:"Unregistered delegate"
    ~description:"A contract cannot be delegated to an unregistered delegate"
    ~pp:(fun ppf k ->
      Format.fprintf
        ppf
        "The provided public key (with hash %a) is not registered as valid \
         delegate key."
        Implicit_account_repr.pp
        k)
    Data_encoding.(obj1 (req "hash" Implicit_account_repr.encoding))
    (function Unregistered_delegate k -> Some k | _ -> None)
    (fun k -> Unregistered_delegate k)

type error += No_previous_cycle

let registered = Storage.Delegates.mem

module Contract = struct
  let init ctxt contract delegate =
    let open Lwt_result_syntax in
    let* known_delegate =
      Contract_manager_storage.is_manager_key_revealed ctxt delegate
    in
    let*? () = error_unless known_delegate (Unregistered_delegate delegate) in
    let*! is_registered = registered ctxt delegate in
    let*? () = error_unless is_registered (Unregistered_delegate delegate) in
    let* ctxt = Contract_delegate_storage.init ctxt contract delegate in
    let* balance_and_frozen_bonds =
      Contract_storage.get_balance_and_frozen_bonds ctxt contract
    in
    Stake_storage.add_delegated_stake ctxt delegate balance_and_frozen_bonds

  type error +=
    | (* `Temporary *) Active_delegate
    | (* `Permanent *) Empty_delegate_account of Implicit_account_repr.t
    | (* `Permanent *) Tz5_cannot_be_a_delegate of Mldsa44.Public_key_hash.t
    | (* `Permanent *) Tz7_cannot_be_a_delegate of Bls48.Public_key_hash.t

  let () =
    register_error_kind
      `Temporary
      ~id:"delegate.already_active"
      ~title:"Delegate already active"
      ~description:"Useless delegate reactivation"
      ~pp:(fun ppf () ->
        Format.fprintf ppf "The delegate is still active, no need to refresh it")
      Data_encoding.empty
      (function Active_delegate -> Some () | _ -> None)
      (fun () -> Active_delegate) ;
    register_error_kind
      `Permanent
      ~id:"delegate.empty_delegate_account"
      ~title:"Empty delegate account"
      ~description:
        "Cannot register a delegate when its implicit account is empty"
      ~pp:(fun ppf delegate ->
        Format.fprintf
          ppf
          "Delegate registration is forbidden when the delegate\n\
          \           implicit account is empty (%a)"
          Implicit_account_repr.pp
          delegate)
      Data_encoding.(obj1 (req "delegate" Implicit_account_repr.encoding))
      (function Empty_delegate_account c -> Some c | _ -> None)
      (fun c -> Empty_delegate_account c) ;
    register_error_kind
      `Branch
      ~id:"delegate.tz5_cannot_be_a_delegate"
      ~title:"Tz5 cannot be a delegate"
      ~description:
        "Tz5 (ML-DSA-44) account is forbidden to be registered as a delegate."
      ~pp:(fun ppf implicit ->
        Format.fprintf
          ppf
          "The account %a cannot be registered as a delegate because it is an \
           ML-DSA-44 public key hash."
          Mldsa44.Public_key_hash.pp
          implicit)
      Data_encoding.(obj1 (req "delegate" Mldsa44.Public_key_hash.encoding))
      (function Tz5_cannot_be_a_delegate d -> Some d | _ -> None)
      (fun d -> Tz5_cannot_be_a_delegate d) ;
    register_error_kind
      `Branch
      ~id:"delegate.tz7_cannot_be_a_delegate"
      ~title:"Tz7 cannot be a delegate"
      ~description:
        "Tz7 (BLS48-581) account is forbidden to be registered as a delegate."
      ~pp:(fun ppf implicit ->
        Format.fprintf
          ppf
          "The account %a cannot be registered as a delegate because it is a \
           BLS48-581 public key hash."
          Bls48.Public_key_hash.pp
          implicit)
      Data_encoding.(obj1 (req "delegate" Bls48.Public_key_hash.encoding))
      (function Tz7_cannot_be_a_delegate d -> Some d | _ -> None)
      (fun d -> Tz7_cannot_be_a_delegate d)

  let check_not_tz5 : Implicit_account_repr.t -> unit tzresult =
    let open Result_syntax in
    fun delegate ->
      if Implicit_account_repr.is_tz5 delegate then
        (* FIXME-PA *)
        match Implicit_account_repr.Forbidden.to_pkh delegate with
        | Mldsa44 tz5 -> tzfail (Tz5_cannot_be_a_delegate tz5)
        | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Slhdsa _ | Bls48 _ ->
            return_unit
      else return_unit

  (* A tz7 key is revealed without a proof of possession, which a BLS
     consensus key needs: a tz7 account cannot be a delegate, whose key would
     be its first consensus key. *)
  let check_not_tz7 : Implicit_account_repr.t -> unit tzresult =
    let open Result_syntax in
    fun delegate ->
      if Implicit_account_repr.is_tz7 delegate then
        match Implicit_account_repr.Forbidden.to_pkh delegate with
        | Bls48 tz7 -> tzfail (Tz7_cannot_be_a_delegate tz7)
        | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ ->
            return_unit
      else return_unit

  let set_self_delegate c delegate =
    let open Lwt_result_syntax in
    let*! is_registered = registered c delegate in
    if is_registered then
      let* is_inactive = Delegate_activation_storage.is_inactive c delegate in
      let* () = fail_unless is_inactive Active_delegate in
      Stake_storage.set_active c delegate
    else
      let*? () = check_not_tz5 delegate in
      let*? () = check_not_tz7 delegate in
      let contract = Contract_repr.Implicit delegate in
      let* pk =
        Contract_manager_storage.get_manager_key
          c
          ~error:(Unregistered_delegate delegate)
          delegate
      in
      let* () =
        let*! is_allocated = Contract_storage.allocated c contract in
        fail_unless is_allocated (Empty_delegate_account delegate)
      in
      let* balance_and_frozen_bonds =
        Contract_storage.get_balance_and_frozen_bonds c contract
      in
      let* c =
        Stake_storage.remove_contract_delegated_stake
          c
          contract
          balance_and_frozen_bonds
      in
      let* c = Contract_delegate_storage.set c contract delegate in
      let* c =
        (* Initializes the full staking balance of [delegate]. *)
        Stake_storage.initialize_delegate
          c
          delegate
          ~delegated:balance_and_frozen_bonds
      in
      let*! c = Storage.Delegates.add c delegate in
      let* c = Delegate_consensus_key.init c delegate pk in
      let* c = Stake_storage.set_active c delegate in
      return c

  type error +=
    | (* `Permanent *) No_deletion of Implicit_account_repr.t
    | (* `Temporary *) Current_delegate

  let () =
    register_error_kind
      `Permanent
      ~id:"delegate.no_deletion"
      ~title:"Forbidden delegate deletion"
      ~description:"Tried to unregister a delegate"
      ~pp:(fun ppf delegate ->
        Format.fprintf
          ppf
          "Delegate deletion is forbidden (%a)"
          Implicit_account_repr.pp
          delegate)
      Data_encoding.(obj1 (req "delegate" Implicit_account_repr.encoding))
      (function No_deletion c -> Some c | _ -> None)
      (fun c -> No_deletion c) ;
    register_error_kind
      `Temporary
      ~id:"delegate.unchanged"
      ~title:"Unchanged delegated"
      ~description:"Contract already delegated to the given delegate"
      ~pp:(fun ppf () ->
        Format.fprintf
          ppf
          "The contract is already delegated to the same delegate")
      Data_encoding.empty
      (function Current_delegate -> Some () | _ -> None)
      (fun () -> Current_delegate)

  let set_delegate c contract delegate =
    let open Lwt_result_syntax in
    let* () =
      match contract with
      | Contract_repr.Originated _ -> return_unit
      | Implicit pkh ->
          let*! is_registered = registered c pkh in
          fail_when is_registered (No_deletion pkh)
    in
    let* () =
      let* current_delegate = Contract_delegate_storage.find c contract in
      match (delegate, current_delegate) with
      | None, None ->
          (* we don't fail in this case in order not to risk breaking
             existing smart contracts. *)
          return_unit
      | Some delegate, Some current_delegate
        when Implicit_account_repr.equal delegate current_delegate ->
          tzfail Current_delegate
      | _ -> return_unit
    in
    let* balance_and_frozen_bonds =
      Contract_storage.get_balance_and_frozen_bonds c contract
    in
    let* c =
      Stake_storage.remove_contract_delegated_stake
        c
        contract
        balance_and_frozen_bonds
    in
    match delegate with
    | None ->
        let* c = Contract_delegate_storage.delete c contract in
        return c
    | Some delegate ->
        let*? () = check_not_tz5 delegate in
        let*? () = check_not_tz7 delegate in
        let* () =
          let*! is_delegate_registered = registered c delegate in
          fail_when
            (not is_delegate_registered)
            (Unregistered_delegate delegate)
        in
        let* c = Contract_delegate_storage.set c contract delegate in
        let* c =
          Stake_storage.add_delegated_stake c delegate balance_and_frozen_bonds
        in
        return c

  let set c contract delegate =
    match (delegate, contract) with
    | Some delegate, Contract_repr.Implicit source
      when Implicit_account_repr.equal source delegate ->
        set_self_delegate c delegate
    | _ -> set_delegate c contract delegate
end

let fold = Storage.Delegates.fold

let list = Storage.Delegates.elements

let initial_frozen_deposits ctxt delegate =
  let open Lwt_result_syntax in
  let* ctxt, stake_opt =
    match Raw_context.find_stake_distribution_for_current_cycle ctxt with
    | Some distribution ->
        return (ctxt, Implicit_account_repr.Map.find delegate distribution)
    | None ->
        (* This branch happens when the stake distribution is not initialized in
           [ctxt], e.g. when RPCs are called or operations are simulated. *)
        let current_cycle = (Raw_context.current_level ctxt).cycle in
        let+ ctxt, stakes =
          Stake_storage.get_selected_distribution ctxt current_cycle
        in
        (ctxt, List.assoc ~equal:Implicit_account_repr.equal delegate stakes)
  in
  match stake_opt with
  | None -> return (ctxt, Tez_repr.zero)
  | Some {frozen; weighted_delegated = _} -> return (ctxt, frozen)

let initial_frozen_deposits_of_previous_cycle ctxt delegate =
  let open Lwt_result_syntax in
  let current_cycle = (Raw_context.current_level ctxt).cycle in
  match Cycle_repr.pred current_cycle with
  | None -> tzfail No_previous_cycle
  | Some previous_cycle -> (
      let+ ctxt, stakes =
        Stake_storage.get_selected_distribution ctxt previous_cycle
      in
      match List.assoc ~equal:Implicit_account_repr.equal delegate stakes with
      | None -> (ctxt, Tez_repr.zero)
      | Some {frozen; weighted_delegated = _} -> (ctxt, frozen))

let current_frozen_deposits ctxt delegate =
  let open Lwt_result_syntax in
  let* full_staking_balance =
    Stake_storage.get_full_staking_balance ctxt delegate
  in
  Lwt.return (Full_staking_balance_repr.total_frozen full_staking_balance)

let current_frozen_deposits_with_stez ctxt delegate =
  let open Lwt_result_syntax in
  let* full_staking_balance =
    Stake_storage.get_full_staking_balance ctxt delegate
  in
  Lwt.return
    (Full_staking_balance_repr.total_frozen_with_stez full_staking_balance)

let frozen_deposits_limit ctxt delegate =
  Storage.Contract.Frozen_deposits_limit.find
    ctxt
    (Contract_repr.Implicit delegate)

let set_frozen_deposits_limit ctxt delegate limit =
  Storage.Contract.Frozen_deposits_limit.add_or_remove
    ctxt
    (Contract_repr.Implicit delegate)
    limit

module For_RPC = struct
  let full_balance ctxt delegate =
    let open Lwt_result_syntax in
    let* own_frozen_deposits =
      Staking_pseudotokens_storage.For_RPC.staked_balance
        ctxt
        ~delegate
        ~contract:(Contract_repr.Implicit delegate)
    in
    let* unstaked_frozen =
      let* result =
        Unstake_requests_storage.For_RPC.prepare_finalize_unstake
          ctxt
          (Contract_repr.Implicit delegate)
      in
      match result with
      | None -> return Tez_repr.zero
      | Some {finalizable; unfinalizable} ->
          let* unfinalizable_requests =
            Unstake_requests_storage.For_RPC
            .apply_slash_to_unstaked_unfinalizable
              ctxt
              unfinalizable
          in
          let*? sum_unfinalizable =
            List.fold_left_e
              (fun acc (_cycle, tz) -> Tez_repr.(acc +? tz))
              Tez_repr.zero
              unfinalizable_requests
          in
          let*? sum =
            List.fold_left_e
              (fun acc (_, _cycle, tz) -> Tez_repr.(acc +? tz))
              sum_unfinalizable
              finalizable
          in
          return sum
    in
    let*? all_frozen = Tez_repr.(own_frozen_deposits +? unstaked_frozen) in
    let delegate_contract = Contract_repr.Implicit delegate in
    let* balance_and_frozen_bonds =
      Contract_storage.get_balance_and_frozen_bonds ctxt delegate_contract
    in
    let*? sum = Tez_repr.(all_frozen +? balance_and_frozen_bonds) in
    return sum

  let staking_balance ctxt delegate =
    let open Lwt_result_syntax in
    let*! is_registered = registered ctxt delegate in
    if is_registered then
      Stake_storage.For_RPC.get_staking_balance ctxt delegate
    else return Tez_repr.zero

  let min_delegated_in_current_cycle ctxt delegate =
    let open Lwt_result_syntax in
    let current_level = Raw_context.current_level ctxt in
    let cycle_eras = Raw_context.cycle_eras ctxt in
    let*! is_registered = registered ctxt delegate in
    if is_registered then
      let* staking_balance =
        Stake_storage.get_full_staking_balance ctxt delegate
      in
      let min_delegated, min_delegated_level =
        Full_staking_balance_repr.Internal_for_tests_and_RPCs
        .min_delegated_and_level
          ~cycle_eras
          ~current_level
          staking_balance
      in
      return (min_delegated, Some min_delegated_level)
    else return (Tez_repr.zero, None)

  let delegated_balance ctxt delegate =
    let open Lwt_result_syntax in
    let* staking_balance = staking_balance ctxt delegate in
    let* self_staking_balance = full_balance ctxt delegate in
    let*? sum = Tez_repr.(staking_balance -? self_staking_balance) in
    return sum
end
