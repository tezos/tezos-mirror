(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2026 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context
module Sr = Sc_rollup
module Game = Sr.Game
module Proof = Sr.Proof
module Inbox = Sr.Inbox
module Payloads = Sr.Inbox_merkelized_payload_hashes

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
  | Sc_rollup_inbox_proof_missing_index_proof of {head : Payloads.Hash.t}
  | Sc_rollup_inbox_proof_relabelled_indices of {head : Payloads.Hash.t}
  | Sc_rollup_inbox_proof_unreadable_cells of {head : Payloads.Hash.t}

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
    (fun level -> Invalid_double_baking_evidence {level}) ;
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_missing_index_proof"
    ~title:"Inbox proof comes without the index proof of its level"
    ~description:
      "A refutation Proof move carries an inbox proof without the index proof \
       of the head cell of its level. The cells of the shared inbox are \
       authenticated by a hash that leaves their index out, and the protocol \
       does not record how many messages a level holds, so that index proof is \
       what establishes the position the proof claims. It has to be published \
       by a Sc_rollup_add_messages operation of the same batch."
    ~pp:(fun ppf head ->
      Format.fprintf
        ppf
        "Inbox proof comes without the index proof of the head cell %a"
        Payloads.Hash.pp
        head)
    Data_encoding.(obj1 (req "head" Payloads.Hash.encoding))
    (function
      | Sc_rollup_inbox_proof_missing_index_proof {head} -> Some head
      | _ -> None)
    (fun head -> Sc_rollup_inbox_proof_missing_index_proof {head}) ;
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_relabelled_indices"
    ~title:"Inbox proof discloses indices its skip list does not prescribe"
    ~description:
      "A refutation Proof move carries an inbox proof whose cells declare \
       indices that the shape of their skip list contradicts. Such a proof \
       presents a message at a position it does not occupy, so the operation \
       is rejected."
    ~pp:(fun ppf head ->
      Format.fprintf
        ppf
        "Inbox proof discloses relabelled payload hash indices below the head \
         cell %a"
        Payloads.Hash.pp
        head)
    Data_encoding.(obj1 (req "head" Payloads.Hash.encoding))
    (function
      | Sc_rollup_inbox_proof_relabelled_indices {head} -> Some head | _ -> None)
    (fun head -> Sc_rollup_inbox_proof_relabelled_indices {head}) ;
  register_error_kind
    `Permanent
    ~id:"block_validation_plugin.sc_rollup_inbox_proof_unreadable_cells"
    ~title:"Inbox proof discloses cells this node cannot read back"
    ~description:
      "A refutation Proof move carries an inbox proof whose cells could not be \
       read back from their own encoding, which leaves their indices \
       unchecked. The operation is rejected rather than let through \
       unverified."
    ~pp:(fun ppf head ->
      Format.fprintf
        ppf
        "Inbox proof discloses payload hash cells below the head cell %a that \
         this node cannot read back"
        Payloads.Hash.pp
        head)
    Data_encoding.(obj1 (req "head" Payloads.Hash.encoding))
    (function
      | Sc_rollup_inbox_proof_unreadable_cells {head} -> Some head | _ -> None)
    (fun head -> Sc_rollup_inbox_proof_unreadable_cells {head})

(* A payload hash cell is hashed without its index, so
   [Sc_rollup_inbox_repr.verify_proof] reads indices that nothing binds: a
   proof showing a message at a place it does not hold still verifies.

   The path is checked here against the shape a skip list must have, which
   needs the index it starts at. Nothing records how many messages a level
   holds, so that index comes from an index proof the batch publishes;
   [index_proofs] holds those, keyed by the cell each one is about.

   The level path needs no index check. [verify_inclusion_proof] follows
   authenticated back pointers only, so the path ends at a true ancestor of the
   game's snapshot; the protocol pins that cell's level, which its
   hash covers; and the protocol appends one cell per level. Those three fix
   which cell the path ends at, whatever indices it declares.

   The check reads nothing but the operation, so the mempool runs it too. *)
let check_payload_indices ~index_proofs (proof : Proof.serialized Proof.t) =
  let open Environment.Error_monad.Result_syntax in
  match proof.Proof.input_proof with
  | Some (Proof.Inbox_proof {proof = serialized; _}) -> (
      match Inbox.of_serialized_proof serialized with
      | None ->
          (* Malformed proof: leave rejection to the protocol. *)
          return_unit
      | Some inbox_proof -> (
          let _inclusion_proof, payloads_proof =
            Inbox.Internal_for_tests.expose_proof inbox_proof
          in
          match
            (payloads_proof.Inbox.Internal_for_tests.proof :> Payloads.t list)
          with
          | [] ->
              (* Empty proof: leave rejection to the protocol. *)
              return_unit
          | head :: _ as payloads_cells -> (
              let head_hash = Payloads.hash head in
              let* index_proof =
                match
                  List.assoc ~equal:Payloads.Hash.equal head_hash index_proofs
                with
                | Some index_proof -> return index_proof
                | None ->
                    tzfail
                      (Sc_rollup_inbox_proof_missing_index_proof
                         {head = head_hash})
              in
              match
                Inbox_index_proof.verify_payloads_indices
                  ~inclusion:payloads_cells
                  ~index_proof
              with
              | Inbox_index_proof.Valid -> return_unit
              | Inconsistent_indices ->
                  tzfail
                    (Sc_rollup_inbox_proof_relabelled_indices {head = head_hash})
              | Unconvertible_cells ->
                  tzfail
                    (Sc_rollup_inbox_proof_unreadable_cells {head = head_hash}))
          ))
  | _ ->
      (* Not an inbox proof (reveal / first inbox message / no input proof). *)
      return_unit

(* The index proofs a batch publishes, keyed by the cell each one is about. A
   move may come before or after the operation carrying the index proof it
   needs, as long as both sit in the same batch. *)
let index_proofs_of_batch
    ({protocol_data = Operation_data {contents; _}; _} : packed_operation) =
  List.filter_map
    (function
      | [] -> None
      | head :: _ as index_proof -> Some (Payloads.hash head, index_proof))
    (List.concat_map
       (function
         | Contents
             (Manager_operation
                {operation = Sc_rollup_add_messages {messages}; _}) ->
             Inbox_index_proof.of_messages messages
         | _ -> [])
       (Operation.to_list (Contents_list contents)))

(* Whichever refutation Proof move of [op] carries an inbox proof its own batch
   does not back, or backs with indices the skip list contradicts. The mempool
   runs this so a forged move stops at the first node that reads it, instead of
   travelling to a baker that would drop it at forging. *)
let find_relabelled_inbox_proof
    ({protocol_data = Operation_data {contents; _}; _} as op : packed_operation)
    =
  (* Only a batch with a refutation Proof move needs its index proofs. *)
  let index_proofs = lazy (index_proofs_of_batch op) in
  List.find_map
    (function
      | Contents
          (Manager_operation
             {
               operation =
                 Sc_rollup_refute
                   {refutation = Game.Move {step = Game.Proof proof; _}; _};
               _;
             }) -> (
          match
            check_payload_indices ~index_proofs:(Lazy.force index_proofs) proof
          with
          | Ok () -> None
          | Error trace -> Some trace)
      | _ -> None)
    (Operation.to_list (Contents_list contents))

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
    ({protocol_data = Operation_data {contents; _}; _} as packed_op :
      packed_operation) :
    block_validation_state Environment.Error_monad.shell_tzresult Lwt.t =
  let open Lwt_result_syntax in
  let* () =
    match find_relabelled_inbox_proof packed_op with
    | Some trace -> Lwt.return_error (Environment.wrap_tztrace trace)
    | None -> return_unit
  in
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
