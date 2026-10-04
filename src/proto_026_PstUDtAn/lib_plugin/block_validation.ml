(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context
module Sr = Sc_rollup
module Game = Sr.Game
module Proof = Sr.Proof
module Inbox = Sr.Inbox

(* [context] is the context at the START of the block: it is not updated as
   operations are applied. The refutation-move soundness checks that needed a
   fresh game state now live in [lib_protocol] ([Sc_rollup_game_repr.play]), so
   the plugin no longer reads the game state here and keeps no per-game state. *)
type block_validation_state = {context : context}

let init_block_validation_state validation_state : block_validation_state =
  let context = Validate.get_initial_ctxt validation_state in
  {context}

let shell_fail err : 'a Environment.Error_monad.shell_tzresult Lwt.t =
  Lwt.return_error [Environment.wrap_tzerror err]

type Environment.Error_monad.error +=
  | Invalid_double_baking_evidence of {level : Int32.t}

let () =
  let open Environment.Error_monad in
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.invalid_double_baking_evidence"
    ~title:"invalid double baking evidence"
    ~description:"Invalid double baking evidence."
    ~pp:(fun ppf level ->
      Format.fprintf ppf "Invalid double baking evidence at level %ld" level)
    Data_encoding.(obj1 (req "level" int32))
    (function
      | Invalid_double_baking_evidence {level} -> Some level | _ -> None)
    (fun level -> Invalid_double_baking_evidence {level})

let check_double_baking_evidence (bh1 : Block_header.t) (bh2 : Block_header.t) =
  let open Result_syntax in
  let unsigned_header1 =
    Data_encoding.Binary.to_bytes_opt
      Block_header.unsigned_encoding
      (bh1.shell, bh1.protocol_data.contents)
  in
  let unsigned_header2 =
    Data_encoding.Binary.to_bytes_opt
      Block_header.unsigned_encoding
      (bh2.shell, bh2.protocol_data.contents)
  in
  match (unsigned_header1, unsigned_header2) with
  | Some unsigned_header1, Some unsigned_header2 ->
      if Bytes.equal unsigned_header1 unsigned_header2 then
        Error (Invalid_double_baking_evidence {level = bh1.shell.level})
      else return_unit
  | None, _ | _, None ->
      Error (Invalid_double_baking_evidence {level = bh1.shell.level})

type Environment.Error_monad.error +=
  | Stake_amount_too_small of Tez.t
  | Delegate_cannot_stake_during_finalization_of_slashed_period

let () =
  let open Environment.Error_monad in
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.stake_amount_too_small"
    ~title:"Stake amount too small"
    ~description:"The staked amount is too small"
    ~pp:(fun ppf amount ->
      Format.fprintf
        ppf
        "Stake operation error: the amount %a is too small, the staker would \
         not receive any stake from this operation."
        Tez.pp
        amount)
    Data_encoding.(obj1 (req "amount" Tez.encoding))
    (function Stake_amount_too_small amount -> Some amount | _ -> None)
    (fun amount -> Stake_amount_too_small amount)

let () =
  let open Environment.Error_monad in
  register_error_kind
    `Permanent
    ~id:
      "block_validation_plugin.delegate_cannot_stake_during_finalization_of_slashed_period"
    ~title:"Delegate cannot stake until finalization of slashed period"
    ~description:
      "A delegate cannot stake while it has been slashed and related unstake \
       requests cannot be finalized."
    ~pp:(fun ppf _ ->
      Format.fprintf
        ppf
        "A delegate cannot stake while it has been slashed and related unstake \
         requests cannot be finalized.")
    Data_encoding.unit
    (function
      | Delegate_cannot_stake_during_finalization_of_slashed_period -> Some ()
      | _ -> None)
    (fun () -> Delegate_cannot_stake_during_finalization_of_slashed_period)

(* [stake_mints_no_pseudotoken context ~staker ~amount] returns [true] when a
   [`stake`] of [amount] by [staker] would mint no staking pseudotoken. *)
let stake_mints_no_pseudotoken context ~staker ~amount :
    bool Environment.Error_monad.tzresult Lwt.t =
  let open Environment.Error_monad in
  let open Lwt_result_syntax in
  if Tez.(amount <= zero) then return false
  else
    let* delegate_opt =
      Contract.Delegate.find context (Contract.Implicit staker)
    in
    match delegate_opt with
    | None -> return false
    | Some delegate ->
        if Signature.Public_key_hash.(staker = delegate) then return false
        else
          let* frozen_deposits_pseudotokens =
            Staking_pseudotokens.For_RPC.get_frozen_deposits_pseudotokens
              context
              ~delegate
          in
          let pseudotokens =
            Staking_pseudotoken.Internal_for_tests.to_z
              frozen_deposits_pseudotokens
          in
          if Z.(equal pseudotokens zero) then
            (* Uninitialized: rate = 1 *)
            return false
          else
            let* frozen_deposits_staked_tez =
              Staking_pseudotokens.For_RPC.get_frozen_deposits_staked_tez
                context
                ~delegate
            in
            if Tez.(frozen_deposits_staked_tez = zero) then
              (* Pseudotokens != 0, but total stake = 0
                 => fully slashed delegate, op rejected elsewhere *)
              return false
            else
              (* rate = total_pseudotokens / frozen_deposits_staked_tez.
                 Issued pseudotokens = floor (amount * rate).
                 reject iff amount * rate < 1 *)
              return
                Z.(
                  lt
                    (mul pseudotokens (of_int64 (Tez.to_mutez amount)))
                    (of_int64 (Tez.to_mutez frozen_deposits_staked_tez)))

let delegate_stake_while_slashed_in_current_finalization_delay context ~delegate
    =
  let open Environment.Error_monad in
  let open Lwt_result_syntax in
  let* is_delegate = Contract.is_delegate context delegate in
  if is_delegate then
    (* Slashing history is available only at raw context *)
    let raw_context = Alpha_context.Internal_for_tests.to_raw context in
    let delay = Constants.unstake_finalization_delay context + 1 in
    let current_cycle = Cycle_storage.current raw_context in
    let slashed_cycle_horizon =
      Cycle_repr.sub current_cycle delay
      |> Option.value ~default:Cycle_repr.root
    in
    let* slashing_history =
      Storage.Slashed_deposits.find raw_context delegate
    in
    match slashing_history with
    | None -> return_false
    | Some slashing_history ->
        (* Check if there is a cycle between `current_cycle -
         unstake_finalization_delay - 1` and `current_cycle` where the
         delegate has been slashed. If so, the stake operation is rejected.
         Note that the history is sorted in ascendent order of the cycles, so
         we need to go through the whole list before finding a potential culprit. *)
        let slashed_during_unstake_delay =
          List.exists
            (fun (cycle, _) -> Cycle_repr.(cycle >= slashed_cycle_horizon))
            slashing_history
        in
        return slashed_during_unstake_delay
  else return_false

let check_block_operation {context}
    ({protocol_data = Operation_data {contents; _}; _} : packed_operation) :
    block_validation_state Environment.Error_monad.shell_tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* () =
    List.iter_es
      (function
        | Contents
            (Double_baking_evidence {bh1 : Block_header.t; bh2 : Block_header.t})
          -> (
            match check_double_baking_evidence bh1 bh2 with
            | Ok () -> return_unit
            | Error err -> shell_fail err)
        | Contents
            (Manager_operation
               {
                 source;
                 operation =
                   Transaction
                     {amount; destination = Implicit staker; entrypoint; _};
                 _;
               })
          when Entrypoint.(entrypoint = stake)
               && Signature.Public_key_hash.(source = staker) ->
            let* mints_no_pseudotoken =
              stake_mints_no_pseudotoken context ~staker ~amount
              |> Lwt.map Environment.wrap_tzresult
            in
            if mints_no_pseudotoken then
              shell_fail (Stake_amount_too_small amount)
            else
              let* delegate_stake_from_slashed_unstake =
                delegate_stake_while_slashed_in_current_finalization_delay
                  context
                  ~delegate:staker
                |> Lwt.map Environment.wrap_tzresult
              in
              if delegate_stake_from_slashed_unstake then
                shell_fail
                  Delegate_cannot_stake_during_finalization_of_slashed_period
              else return_unit
        | _ -> return_unit)
      (Operation.to_list (Contents_list contents))
  in
  return {context}
