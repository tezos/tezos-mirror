(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Protocol (aggregate)
    Invocation: dune exec src/proto_027_PsVienna/lib_protocol/test/integration/consensus/main.exe \
                  -- --file test_aggregate.ml
*)

open Protocol

(* [bls_delegates scheme n] are [n] delegates with BLS consensus keys of
   [scheme]: tz4 delegates, or delegates whose consensus keys are tz7 keys
   (a tz7 key cannot be the key of an account). They come with the
   consensus key of each, [None] for a tz4 delegate. *)
let bls_delegates (scheme : Context.bls_scheme) n =
  let open Result_syntax in
  List.init ~when_negative_length:[] n (fun _ ->
      match scheme with
      | Tz4 -> (Account.new_account ~algo:Signature.Bls (), None)
      | Tz7 ->
          let consensus_key = Account.new_account ~algo:Signature.Bls48 () in
          (Account.new_account ~algo:Signature.Ed25519 (), Some consensus_key.pk))
  |> function
  | Ok l -> return l
  | Error _ as e -> e

let genesis_with_bls_delegates ?policy ?dal_enable schemes =
  let open Lwt_result_syntax in
  let*? random_accounts = Account.generate_accounts 3 in
  let*? bls_delegates =
    let open Result_syntax in
    let* l = List.map_e (fun scheme -> bls_delegates scheme 5) schemes in
    return (List.concat l)
  in
  let bootstrap_accounts =
    Account.make_bootstrap_accounts
      ~bootstrap_consensus_keys:
        (List.map (fun _ -> None) random_accounts @ List.map snd bls_delegates)
      (random_accounts @ List.map fst bls_delegates)
  in
  let* genesis =
    Block.genesis ?dal_enable ~consensus_threshold_size:0 bootstrap_accounts
  in
  let* b = Block.bake ?policy genesis in
  return (genesis, b)

(* Init genesis with 8 accounts including at least 5 with BLS consensus
   keys of [scheme]. *)
let init_genesis_with_some_bls_accounts ?(scheme = Context.Tz4) ?policy
    ?dal_enable () =
  genesis_with_bls_delegates ?policy ?dal_enable [scheme]

(* The zero signature of [scheme]. *)
let bls_zero : Context.bls_scheme -> Signature.t = function
  | Tz4 -> Bls Signature.Bls.zero
  | Tz7 -> Bls48 Signature.Bls48.zero

let find_preattestations_aggregate_result receipt =
  let result_opt =
    List.find_map
      (function
        | Tezos_protocol_027_PsVienna__Protocol.Apply_results.Operation_metadata
            {
              contents =
                Single_result (Preattestations_aggregate_result _ as result);
            } ->
            Some result
        | _ -> None)
      receipt
  in
  match result_opt with
  | Some res -> res
  | None -> Test.fail "No preattestations aggregate result found"

let find_attestations_aggregate_result receipt =
  let result_opt =
    List.find_map
      (function
        | Tezos_protocol_027_PsVienna__Protocol.Apply_results.Operation_metadata
            {
              contents =
                Single_result (Attestations_aggregate_result _ as result);
            } ->
            Some result
        | _ -> None)
      receipt
  in
  match result_opt with
  | Some res -> res
  | None -> Test.fail "No attestations aggregate result found"

type 'kind aggregate =
  | Preattestation : Alpha_context.Kind.preattestations_aggregate aggregate
  | Attestation : Alpha_context.Kind.attestations_aggregate aggregate

(* Finds the result of the aggregate of the given kind (preattestation
   or attestation) in [op_receipts] (kind) and checks that it has the
   following properties:
   - [balance_update] is empty;
   - [voting_power] equals the sum of slots owned by [attesters];
   - the public key hashes in [result] committee match those of [attesters]. *)
let check_aggregate_result (type kind) (kind : kind aggregate) ~attesters
    ((_block, (_, op_receipts)) : Block.block_with_metadata) =
  let open Lwt_result_syntax in
  let (result
        : kind
          Tezos_protocol_027_PsVienna__Protocol.Apply_results.contents_result) =
    match kind with
    | Preattestation -> find_preattestations_aggregate_result op_receipts
    | Attestation -> find_attestations_aggregate_result op_receipts
  in
  match (kind, result) with
  | ( Preattestation,
      Preattestations_aggregate_result
        {
          balance_updates;
          committee = resulting_committee;
          total_consensus_power;
        } )
  | ( Attestation,
      Attestations_aggregate_result
        {
          balance_updates;
          committee = resulting_committee;
          total_consensus_power;
        } ) ->
      (* Check balance updates *)
      let* () =
        match balance_updates with
        | [] -> return_unit
        | _ -> Test.fail "Unexpected non-empty balance updates list"
      in
      (* Check total voting power *)
      let* () =
        let voting_power =
          List.fold_left
            (fun acc (delegate : RPC.Validators.delegate) ->
              Int64.add delegate.attesting_power acc)
            0L
            attesters
        in
        let total_consensus_power =
          Alpha_context.Attesting_power.Internal_for_tests.get_from_result
            total_consensus_power
        in
        if Int64.equal voting_power total_consensus_power then return_unit
        else
          Test.fail
            "Wrong voting power : expected %Ld, found %Ld"
            voting_power
            total_consensus_power
      in
      (* Check committee *)
      let expected_committee =
        List.map
          (fun {
                 Context.delegate;
                 consensus_key = consensus_pkh;
                 attesting_power;
                 _;
               }
             ->
            ( {Alpha_context.Consensus_key.delegate; consensus_pkh},
              attesting_power ))
          attesters
      in
      let resulting_committee =
        List.map
          (fun (a, b) ->
            ( a,
              Alpha_context.Attesting_power.Internal_for_tests.get_from_result b
            ))
          resulting_committee
      in
      if
        List.equal
          (fun ( {Alpha_context.Consensus_key.delegate = d1; consensus_pkh = c1},
                 power1 )
               ({delegate = d2; consensus_pkh = c2}, power2)
             ->
            Signature.Public_key_hash.(d1 = d2)
            && Signature.Public_key_hash.equal c1 c2
            && Int64.equal power1 power2)
          resulting_committee
          expected_committee
      then return_unit
      else
        let pp =
          Format.pp_print_list (fun fmt (consensus_key, power) ->
              Format.fprintf
                fmt
                "%a with power %Ld"
                Alpha_context.Consensus_key.pp
                consensus_key
                power)
        in
        Test.fail
          "@[<v 0>Wrong committee@,\
           @[<v 2>expected:@,\
           %a@]@,\
           @[<v 2>found:@,\
           %a@]@]"
          pp
          expected_committee
          pp
          resulting_committee

(** Tests the validation and application of a preattestations_aggregate.

    [attesting_slots] defaults to the respective canonical slots of
    [attesters].

    When [error] is [None], performs
    {!check_preattestations_aggregate_result} on the operation's
    metadata, otherwise checks that the error identified by [error] is
    returned.

    Unlike {!check_attestations_aggregate_validation_and_application},
    only tests in application mode because making a context that
    accepts preattestations is slightly more complicated. *)
let check_preattestations_aggregate_validation_and_application ?scheme ~loc
    ~attesters ?attesting_slots ~preattested_block
    ~preattested_block_predecessor ?error () =
  let open Lwt_result_syntax in
  let committee =
    match attesting_slots with
    | Some v -> v
    | None -> List.map Op.attesting_slot_of_attester attesters
  in
  let* operation =
    Op.preattestations_aggregate ?scheme ~committee preattested_block
  in
  let*! res =
    Block.bake_with_metadata
      ~policy:(By_round 1)
      ~payload_round:Alpha_context.Round.zero
      ~locked_round:Alpha_context.Round.zero
      ~operation
      preattested_block_predecessor
  in
  match error with
  | None ->
      let*? block_with_metadata = res in
      check_aggregate_result Preattestation ~attesters block_with_metadata
  | Some error -> Assert.proto_error ~loc res error

(** Tests the validation and application of an attestations_aggregate.

    [attesting_slots] defaults to the respective canonical slots of
    [attesters].

    In mempool mode, always expects
    {!Error_helpers.aggregate_in_mempool}.

    In block modes: when [error] is [None], performs
    {!check_attestations_aggregate_result} on the operation's
    metadata, otherwise checks that the error identified by [error] is
    returned. *)
let check_attestations_aggregate_validation_and_application ?scheme ~loc
    ~attesters ?attesting_slots ~attested_block ?error () =
  let open Lwt_result_syntax in
  (* It would be nice to test with various DAL contents, but this
       would require setting up delegates with companion keys. *)
  let committee =
    match attesting_slots with
    | Some v -> v
    | None -> List.map Op.attesting_slot_of_attester attesters
  in
  let* operation =
    Op.attestations_aggregate ?scheme ~committee attested_block
  in
  let check_after_block_mode =
    match error with
    | None -> Some (check_aggregate_result Attestation ~attesters)
    | Some _ -> None
  in
  Op.check_validation_and_application_all_modes_different_outcomes
    ~loc
    ?check_after_application:check_after_block_mode
    ?check_after_construction:check_after_block_mode
    ?application_error:error
    ?construction_error:error
    ~mempool_error:Error_helpers.aggregate_in_mempool
    ~predecessor:attested_block
    operation

let test_aggregate_basic ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, b1 = init_genesis_with_some_bls_accounts ~scheme () in
  let* b2 = Block.bake b1 in
  let* attesters = Context.get_attesters_with_bls_key ~scheme (B b2) in
  let* () =
    check_preattestations_aggregate_validation_and_application
      ~scheme
      ~loc:__LOC__
      ~attesters
      ~preattested_block:b2
      ~preattested_block_predecessor:b1
      ()
  in
  check_attestations_aggregate_validation_and_application
    ~scheme
    ~loc:__LOC__
    ~attesters
    ~attested_block:b2
    ()

let test_attestations_aggregate_with_a_single_delegate ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attester =
    Context.get_attester_with_bls_key ~scheme (B attested_block)
  in
  check_attestations_aggregate_validation_and_application
    ~scheme
    ~loc:__LOC__
    ~attesters:[attester]
    ~attested_block
    ()

let test_preattestations_aggregate_with_a_single_delegate ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, preattested_block_predecessor =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* preattested_block = Block.bake preattested_block_predecessor in
  let* attester =
    Context.get_attester_with_bls_key ~scheme (B preattested_block)
  in
  check_preattestations_aggregate_validation_and_application
    ~scheme
    ~loc:__LOC__
    ~attesters:[attester]
    ~preattested_block
    ~preattested_block_predecessor
    ()

let test_attestations_aggregate_with_multiple_delegates ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attesters =
    Context.get_attesters_with_bls_key ~scheme (B attested_block)
  in
  check_attestations_aggregate_validation_and_application
    ~scheme
    ~loc:__LOC__
    ~attesters
    ~attested_block
    ()

let test_preattestations_aggregate_with_multiple_delegates ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, preattested_block_predecessor =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* preattested_block = Block.bake preattested_block_predecessor in
  let* attesters =
    Context.get_attesters_with_bls_key ~scheme (B preattested_block)
  in
  check_preattestations_aggregate_validation_and_application
    ~scheme
    ~loc:__LOC__
    ~attesters
    ~preattested_block
    ~preattested_block_predecessor
    ()

(* Preattestations/atttestations aggregate where one of the slots is
   not the first slot of its delegate (but still belongs to the
   delegate). *)
let test_non_canonical_slot ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block_predecessor =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attested_block = Block.bake attested_block_predecessor in
  let* attesters =
    Context.get_attesters_with_bls_key ~scheme (B attested_block)
  in
  let attester, other_attester =
    match attesters with
    | x1 :: x2 :: _ -> (x1, x2)
    | _ -> Test.fail ~__LOC__ "Expected at least two attesters with BLS key"
  in
  let* non_canonical_attesting_slot =
    Op.non_canonical_attesting_slot_of_attester attester
  in
  let other_attesters_canonical_slot =
    Op.attesting_slot_of_attester other_attester
  in
  let attesters_and_slots_to_test =
    [
      (* Problematic slot alone *)
      ([attester], [non_canonical_attesting_slot]);
      (* Problematic slot first then normal slot *)
      ( [attester; other_attester],
        [non_canonical_attesting_slot; other_attesters_canonical_slot] );
      (* Problematic slot last *)
      ( [other_attester; attester],
        [other_attesters_canonical_slot; non_canonical_attesting_slot] );
    ]
  in
  List.iter_es
    (fun (attesters, attesting_slots) ->
      let* () =
        check_preattestations_aggregate_validation_and_application
          ~scheme
          ~loc:__LOC__
          ~attesters
          ~attesting_slots
          ~preattested_block:attested_block
          ~preattested_block_predecessor:attested_block_predecessor
          ~error:Error_helpers.wrong_slot_used_for_preattestation
          ()
      in
      check_attestations_aggregate_validation_and_application
        ~scheme
        ~loc:__LOC__
        ~attesters
        ~attesting_slots
        ~attested_block
        ~error:Error_helpers.wrong_slot_used_for_attestation
        ())
    attesters_and_slots_to_test

(* Preattestations/atttestations aggregate where a delegate uses a
   slot that does not belong to it. *)
let test_not_owned_slot ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block_predecessor =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attested_block = Block.bake attested_block_predecessor in
  let* attesters =
    Context.get_attesters_with_bls_key ~scheme (B attested_block)
  in
  let attester, other_attester, third_attester =
    match attesters with
    | x1 :: x2 :: x3 :: _ -> (x1, x2, x3)
    | _ -> Test.fail ~__LOC__ "Expected at least three attesters with BLS key"
  in
  let wrong_attesting_slot =
    {
      Op.consensus_pkh = attester.consensus_key;
      slot = third_attester.attestation_slot;
    }
  in
  let other_attesters_canonical_slot =
    Op.attesting_slot_of_attester other_attester
  in
  let attesters_and_slots_to_test =
    [
      (* Problematic slot alone *)
      ([attester], [wrong_attesting_slot]);
      (* Problematic slot first then normal slot *)
      ( [attester; other_attester],
        [wrong_attesting_slot; other_attesters_canonical_slot] );
      (* Problematic slot last *)
      ( [other_attester; attester],
        [other_attesters_canonical_slot; wrong_attesting_slot] );
    ]
  in
  List.iter_es
    (fun (attesters, attesting_slots) ->
      let* () =
        check_preattestations_aggregate_validation_and_application
          ~scheme
          ~loc:__LOC__
          ~attesters
          ~attesting_slots
          ~preattested_block:attested_block
          ~preattested_block_predecessor:attested_block_predecessor
          ~error:Error_helpers.invalid_signature
          ()
      in
      check_attestations_aggregate_validation_and_application
        ~scheme
        ~loc:__LOC__
        ~attesters
        ~attesting_slots
        ~attested_block
        ~error:Error_helpers.invalid_signature
        ())
    attesters_and_slots_to_test

(* Preattestations/atttestations aggregate with a duplicate slot. *)
let test_duplicate_slot ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block_predecessor =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attested_block = Block.bake attested_block_predecessor in
  let* attesters =
    Context.get_attesters_with_bls_key ~scheme (B attested_block)
  in
  let attester, other_attester =
    match attesters with
    | x1 :: x2 :: _ -> (x1, x2)
    | _ -> Test.fail ~__LOC__ "Expected at least two attesters with BLS key"
  in
  let attesters_to_test =
    [
      (* Only duplicate slot *)
      [attester; attester];
      (* Duplicate slot first then normal slot *)
      [attester; attester; other_attester];
      (* Duplicate slot last *)
      [other_attester; attester; attester];
      (* Duplicate slot before and after normal slot *)
      [attester; other_attester; attester];
    ]
  in
  List.iter_es
    (fun attesters ->
      let* () =
        check_preattestations_aggregate_validation_and_application
          ~scheme
          ~loc:__LOC__
          ~attesters
          ~preattested_block:attested_block
          ~preattested_block_predecessor:attested_block_predecessor
          ~error:Error_helpers.conflicting_consensus_operation
          ()
      in
      check_attestations_aggregate_validation_and_application
        ~scheme
        ~loc:__LOC__
        ~attesters
        ~attested_block
        ~error:Error_helpers.conflicting_consensus_operation
        ())
    attesters_to_test

let test_attestations_aggregate_invalid_signature ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* op = Op.attestations_aggregate ~scheme block in
  let op_with_signature_zero =
    Op.set_op_signature op (Some (Signature_alone (bls_zero scheme)))
  in
  Op.check_validation_and_application_all_modes_different_outcomes
    ~loc:__LOC__
    ~application_error:Error_helpers.invalid_signature
    ~construction_error:Error_helpers.invalid_signature
    ~mempool_error:Error_helpers.aggregate_in_mempool
    ~predecessor:block
    op_with_signature_zero

let test_preattestations_aggregate_invalid_signature ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* block' = Block.bake block in
  let* op = Op.preattestations_aggregate ~scheme block' in
  let op_with_signature_zero =
    Op.set_op_signature op (Some (Signature_alone (bls_zero scheme)))
  in
  let*! res =
    let round_zero = Alpha_context.Round.zero in
    Block.bake
      ~policy:(By_round 1)
      ~payload_round:round_zero
      ~locked_round:round_zero
      ~operation:op_with_signature_zero
      block
  in
  Assert.proto_error ~loc:__LOC__ res Error_helpers.invalid_signature

(* An aggregate whose signature is missing, or is not a BLS one, has no
   scheme: it is refused, in every mode, rather than taken as a tz4 one. *)
let test_aggregate_without_bls_signature ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* block' = Block.bake block in
  let ed25519 = Account.new_account ~algo:Ed25519 () in
  let signatures =
    [
      None;
      Some
        (Alpha_context.Signature_alone
           (Signature.Unknown (Bytes.make 64 '\000')));
      Some
        (Alpha_context.Signature_alone
           (Signature.sign ed25519.sk (Bytes.of_string "aggregate")));
    ]
  in
  let check op =
    List.iter_es
      (fun signature ->
        Op.check_validation_and_application_all_modes_different_outcomes
          ~loc:__LOC__
          ~application_error:Error_helpers.non_bls_signature_in_aggregate
          ~construction_error:Error_helpers.non_bls_signature_in_aggregate
          ~mempool_error:Error_helpers.non_bls_signature_in_aggregate
          ~predecessor:block
          (Op.set_op_signature op signature))
      signatures
  in
  let* attestations = Op.attestations_aggregate ~scheme block in
  let* () = check attestations in
  let* preattestations = Op.preattestations_aggregate ~scheme block' in
  List.iter_es
    (fun signature ->
      let*! res =
        let round_zero = Alpha_context.Round.zero in
        Block.bake
          ~policy:(By_round 1)
          ~payload_round:round_zero
          ~locked_round:round_zero
          ~operation:(Op.set_op_signature preattestations signature)
          block
      in
      Assert.proto_error
        ~loc:__LOC__
        res
        Error_helpers.non_bls_signature_in_aggregate)
    signatures

let test_preattestations_aggregate_non_bls_delegate ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* block' = Block.bake block in
  (* Find an attester with a non-BLS consensus key. *)
  let* attesting_slot =
    Op.get_attesting_slot_with_non_bls_key ~attested_block:block'
  in
  (* Craft a preattestation for this attester to retrieve a triplet
     {level, round, block_payload_hash}. The aggregate gets a BLS signature
     of [scheme]: a non-BLS one is refused before the keys are checked. *)
  let* {shell; protocol_data = {contents; signature = _}} =
    Op.raw_preattestation ~attesting_slot block'
  in
  let signature = Some (Alpha_context.Signature_alone (bls_zero scheme)) in
  match contents with
  | Single (Preattestation consensus_content) ->
      let {level; round; block_payload_hash; _} :
          Alpha_context.consensus_content =
        consensus_content
      in
      (* Craft an aggregate including the attester slot and signature *)
      let consensus_content : Alpha_context.consensus_aggregate_content =
        {level; round; block_payload_hash}
      in
      let contents : _ Alpha_context.contents_list =
        Single
          (Preattestations_aggregate
             {consensus_content; committee = [attesting_slot.slot]})
      in
      let operation : operation =
        {shell; protocol_data = Operation_data {contents; signature}}
      in
      (* Bake a block containing this aggregate and expect an error *)
      let*! res =
        let round_zero = Alpha_context.Round.zero in
        Block.bake
          ~policy:(By_round 1)
          ~payload_round:round_zero
          ~locked_round:round_zero
          ~operation
          block
      in
      Assert.proto_error ~loc:__LOC__ res Error_helpers.non_bls_key_in_aggregate

let test_attestations_aggregate_non_bls_delegate ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  (* Find an attester with a non-BLS consensus key. *)
  let* attesting_slot =
    Op.get_attesting_slot_with_non_bls_key ~attested_block:block
  in
  (* Craft an attestation for this attester to retrieve a triplet
     {level, round, block_payload_hash}. The aggregate gets a BLS signature
     of [scheme]: a non-BLS one is refused before the keys are checked. *)
  let* {shell; protocol_data = {contents; signature = _}} =
    Op.raw_attestation ~attesting_slot block
  in
  let signature = Some (Alpha_context.Signature_alone (bls_zero scheme)) in
  let (Single
         (Attestation
            {consensus_content = {level; round; block_payload_hash; _}; _})) =
    contents
  in
  (* Craft an aggregate including the attester slot and signature and
     various dal_contents *)
  let consensus_content : Alpha_context.consensus_aggregate_content =
    {level; round; block_payload_hash}
  in
  let check_non_bls_aggregate_refused dal_content =
    let contents : _ Alpha_context.contents_list =
      Single
        (Attestations_aggregate
           {consensus_content; committee = [(attesting_slot.slot, dal_content)]})
    in
    let operation : operation =
      {shell; protocol_data = Operation_data {contents; signature}}
    in
    Op.check_validation_and_application_all_modes_different_outcomes
      ~loc:__LOC__
      ~application_error:Error_helpers.non_bls_key_in_aggregate
      ~construction_error:Error_helpers.non_bls_key_in_aggregate
      ~mempool_error:Error_helpers.aggregate_in_mempool
      ~predecessor:block
      operation
  in
  List.iter_es check_non_bls_aggregate_refused Dal_helpers.various_dal_contents

let test_attestations_aggregate_dal_without_companion_key ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attesting_slot =
    Op.get_attesting_slot_with_bls_key ~scheme ~attested_block ()
  in
  List.iter_es
    (fun dal_content ->
      let* op =
        Op.attestations_aggregate
          ~committee_with_dal:[(attesting_slot, dal_content)]
          attested_block
      in
      Op.check_validation_and_application_all_modes_different_outcomes
        ~loc:__LOC__
        ~application_error:Error_helpers.missing_companion_key_for_bls_dal
        ~construction_error:Error_helpers.missing_companion_key_for_bls_dal
        ~mempool_error:Error_helpers.aggregate_in_mempool
        ~predecessor:attested_block
        op)
    (List.filter Option.is_some Dal_helpers.various_dal_contents)

let test_multiple_aggregates_per_block_forbidden ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  (* Retrieve delegates with BLS keys that have at least one slot *)
  let* committee = Op.default_committee ~scheme ~attested_block:block () in
  (* Craft one attestations_aggregate per attester *)
  let* aggregates =
    List.map_es
      (fun attesting_slot ->
        Op.attestations_aggregate
          ~committee_with_dal:[(attesting_slot, None)]
          block)
      committee
  in
  (* Bake a block containing the multiple aggregates and expect an error *)
  let*! res = Block.bake ~operations:aggregates block in
  let* () =
    Assert.proto_error
      ~loc:__LOC__
      res
      (Error_helpers.conflicting_consensus_operation
         ~kind:Validate_errors.Consensus.Attestations_aggregate)
  in
  (* Craft one preattestations_aggregate per attester *)
  let* block' = Block.bake block in
  let* committee = Op.default_committee ~scheme ~attested_block:block' () in
  let* aggregates =
    List.map_es
      (fun attesting_slot ->
        Op.preattestations_aggregate ~scheme ~committee:[attesting_slot] block')
      committee
  in
  (* Bake a block containing the multiple aggregates and expect an error *)
  let round_zero = Alpha_context.Round.zero in
  let*! res =
    Block.bake
      ~policy:(By_round 1)
      ~payload_round:round_zero
      ~locked_round:round_zero
      ~operations:aggregates
      block
  in
  Assert.proto_error
    ~loc:__LOC__
    res
    (Error_helpers.conflicting_consensus_operation
       ~kind:Validate_errors.Consensus.Preattestations_aggregate)

let test_eligible_preattestation_must_be_aggregated ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* block' = Block.bake block in
  let* attesting_slot =
    Op.get_attesting_slot_with_bls_key ~scheme ~attested_block:block' ()
  in
  let* operation = Op.preattestation ~attesting_slot block' in
  (* Operation is valid in the Mempool *)
  let* inc = Incremental.begin_construction ~mempool_mode:true block in
  let* inc = Incremental.add_operation inc operation in
  let* _ = Incremental.finalize_block inc in
  (* Operation is invalid in a block *)
  let*! res =
    let round_zero = Alpha_context.Round.zero in
    Block.bake
      ~policy:(By_round 1)
      ~payload_round:round_zero
      ~locked_round:round_zero
      ~operation
      block
  in
  Assert.proto_error
    ~loc:__LOC__
    res
    (Error_helpers.unaggregated_eligible_attestation
       ~kind:Validate_errors.Consensus.Preattestation)

let test_eligible_attestation_must_be_aggregated ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* attesting_slot =
    Op.get_attesting_slot_with_bls_key ~scheme ~attested_block:block ()
  in
  let* operation = Op.attestation ~attesting_slot block in
  (* Operation is valid in the Mempool *)
  let* inc = Incremental.begin_construction ~mempool_mode:true block in
  let* inc = Incremental.add_operation inc operation in
  let* _ = Incremental.finalize_block inc in
  (* Operation is invalid in a block *)
  let*! res = Block.bake ~operation block in
  Assert.proto_error
    ~loc:__LOC__
    res
    (Error_helpers.unaggregated_eligible_attestation
       ~kind:Validate_errors.Consensus.Attestation)
(* TODO: https://gitlab.com/tezos/tezos/-/issues/7827
   Also test this behaviour for attestations with DAL contents. *)

let test_empty_committee ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  (* Crafting an attestations_aggregate with an empty committee *)
  let* consensus_content =
    let* attestation = Op.raw_attestation block in
    match attestation.protocol_data with
    | {contents = Single (Attestation {consensus_content; _}); _} ->
        let Alpha_context.{level; round; block_payload_hash; slot = _} =
          consensus_content
        in
        return Alpha_context.{level; round; block_payload_hash}
  in
  let contents =
    Alpha_context.Attestations_aggregate {consensus_content; committee = []}
  in
  let signature = Some (Alpha_context.Signature_alone (bls_zero scheme)) in
  let operation = Op.pack_operation (B block) signature (Single contents) in
  (* Baking with the attestations_aggregate and expecting an error *)
  let*! res = Block.bake ~operation block in
  let* () =
    Assert.proto_error
      ~loc:__LOC__
      res
      Error_helpers.empty_aggregation_committee
  in
  (* Crafting a preattestations_aggregate with an empty committee *)
  let* consensus_content =
    let* block = Block.bake block in
    let* preattestation = Op.raw_preattestation block in
    match preattestation.protocol_data with
    | {contents = Single (Preattestation consensus_content); _} ->
        let Alpha_context.{level; round; block_payload_hash; slot = _} =
          consensus_content
        in
        return Alpha_context.{level; round; block_payload_hash}
  in
  let contents =
    Alpha_context.Preattestations_aggregate {consensus_content; committee = []}
  in
  let operation = Op.pack_operation (B block) signature (Single contents) in
  (* Baking with the preattestations_aggregate and expecting an error *)
  let round_zero = Alpha_context.Round.zero in
  let*! res =
    Block.bake
      ~policy:(By_round 1)
      ~payload_round:round_zero
      ~locked_round:round_zero
      ~operation
      block
  in
  let* () =
    Assert.proto_error
      ~loc:__LOC__
      res
      Error_helpers.empty_aggregation_committee
  in
  return_unit

let test_metadata_committee_is_correctly_ordered ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  (* Craft an attestations_aggregate including at least 3 delegates *)
  let* attestations, attestation_committee =
    let* committee = Op.default_committee ~scheme ~attested_block:block () in
    assert (List.length committee > 2) ;
    let* aggregate = Op.attestations_aggregate ~scheme ~committee block in
    return (aggregate, committee)
  in
  (* Craft a preattestations_aggregate including at least 3 delegates *)
  let* preattestations, preattestation_committee =
    let* block' = Block.bake block in
    let* committee = Op.default_committee ~scheme ~attested_block:block' () in
    assert (List.length committee > 2) ;
    let* aggregate = Op.preattestations_aggregate ~scheme ~committee block' in
    return (aggregate, committee)
  in
  (* Bake a block including both aggregates *)
  let* _, (_, receipt) =
    let round_zero = Alpha_context.Round.zero in
    Block.bake_with_metadata
      ~policy:(By_round 1)
      ~payload_round:round_zero
      ~locked_round:round_zero
      ~operations:[attestations; preattestations]
      block
  in
  (* [check_committees] checks that the operation committee and the operation
     result committee coincide *)
  let check_committees ~loc committee result_committee =
    let result_committee =
      List.map
        (fun ((key : Alpha_context.Consensus_key.t), _) -> key.consensus_pkh)
        result_committee
    in
    let* () =
      Assert.assert_equal_list
        ~loc
        Signature.Public_key_hash.equal
        "committee"
        Signature.Public_key_hash.pp
        committee
        result_committee
    in
    return_unit
  in
  (* Check that the attestations_aggregate committees coincide *)
  let* () =
    let attestations_aggregate_result =
      find_attestations_aggregate_result receipt
    in
    match (attestations.protocol_data, attestations_aggregate_result) with
    | ( Operation_data
          {contents = Single (Attestations_aggregate {committee; _}); _},
        Attestations_aggregate_result {committee = result_committee; _} ) ->
        let committee =
          List.map
            (fun (slot, _) ->
              let owner =
                WithExceptions.Option.get ~loc:__LOC__
                @@ List.find_opt
                     (fun attesting_slot ->
                       Alpha_context.Slot.equal attesting_slot.Op.slot slot)
                     attestation_committee
              in
              owner.consensus_pkh)
            committee
        in
        check_committees ~loc:__LOC__ committee result_committee
    | _ -> assert false
  in
  (* Check that the preattestations_aggregate committees coincide *)
  let* () =
    let preattestations_aggregate_result =
      find_preattestations_aggregate_result receipt
    in
    match (preattestations.protocol_data, preattestations_aggregate_result) with
    | ( Operation_data
          {contents = Single (Preattestations_aggregate {committee; _}); _},
        Preattestations_aggregate_result {committee = result_committee; _} ) ->
        let committee =
          List.map
            (fun slot ->
              let owner =
                WithExceptions.Option.get ~loc:__LOC__
                @@ List.find_opt
                     (fun attesting_slot ->
                       Alpha_context.Slot.equal attesting_slot.Op.slot slot)
                     preattestation_committee
              in
              owner.consensus_pkh)
            committee
        in
        check_committees ~loc:__LOC__ committee result_committee
    | _ -> assert false
  in
  return_unit

let test_preattestation_signature_for_attestation ~attested_block
    ~attesting_slot =
  let open Lwt_result_syntax in
  let* op_preattestation = Op.preattestation ~attesting_slot attested_block in
  let* op_attestation = Op.attestation ~attesting_slot attested_block in
  let op_attestation_with_preattestation_signature =
    Op.copy_op_signature ~src:op_preattestation ~dst:op_attestation
  in
  let* () =
    Op.check_validation_and_application
      ~loc:__LOC__
      ~predecessor:attested_block
      ~error:Error_helpers.invalid_signature
      Mempool
      op_attestation_with_preattestation_signature
  in
  let op_preattestation_with_attestation_signature =
    Op.copy_op_signature ~dst:op_preattestation ~src:op_attestation
  in
  let* () =
    Op.check_validation_and_application
      ~loc:__LOC__
      ~predecessor:attested_block
      ~error:Error_helpers.invalid_signature
      Mempool
      op_preattestation_with_attestation_signature
  in
  return_unit

let test_preattestation_signature_for_attestation_non_bls () =
  let open Lwt_result_syntax in
  let* genesis, _contracts = Context.init_n 5 () in
  let* attested_block = Block.bake genesis in
  let* attesting_slot =
    Op.get_attesting_slot_with_non_bls_key ~attested_block
  in
  test_preattestation_signature_for_attestation ~attesting_slot ~attested_block

let test_preattestation_signature_for_attestation_bls ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attesting_slot =
    Op.get_attesting_slot_with_bls_key ~scheme ~attested_block ()
  in
  test_preattestation_signature_for_attestation ~attesting_slot ~attested_block

let test_signature_bls_attestation_with_different_slot ~scheme () =
  let open Lwt_result_wrap_syntax in
  let* _genesis, block = init_genesis_with_some_bls_accounts ~scheme () in
  let* attester = Context.get_attester_with_bls_key ~scheme (B block) in
  let consensus_pkh = attester.consensus_key in
  let* csts = Context.get_constants (B block) in
  let committee_size = csts.parametric.consensus_committee_size in
  let* slot1, slot2 =
    match attester.rounds with
    | round1 :: round2 :: _ ->
        let*?@ slot1 = Alpha_context.Round.to_slot ~committee_size round1 in
        let*?@ slot2 = Alpha_context.Round.to_slot ~committee_size round2 in
        return (slot1, slot2)
    | _ -> Test.fail ~__LOC__ "Delegate must have at least two slots"
  in
  let* op_attestation1 =
    Op.attestation ~attesting_slot:{slot = slot1; consensus_pkh} block
  in
  let* op_attestation2 =
    Op.attestation ~attesting_slot:{slot = slot2; consensus_pkh} block
  in
  Assert.equal
    ~loc:__LOC__
    (Option.equal Alpha_context.Op_signature.equal)
    "Signatures must be equal"
    (Format.pp_print_option Alpha_context.Op_signature.pp)
    (Op.get_op_signature op_attestation1)
    (Op.get_op_signature op_attestation2)

let test_signature_bls_attestation_with_different_level ~scheme () =
  let open Lwt_result_syntax in
  let* _genesis, attested_block =
    init_genesis_with_some_bls_accounts ~scheme ()
  in
  let* attesting_slot =
    Op.get_attesting_slot_with_bls_key ~scheme ~attested_block ()
  in
  let*? level1 = Context.get_level (B attested_block) in
  let level2 = Alpha_context.Raw_level.add level1 1 in
  let* op_attestation1 =
    Op.attestation ~level:level1 ~attesting_slot attested_block
  in
  let* op_attestation2 =
    Op.attestation ~level:level2 ~attesting_slot attested_block
  in
  Assert.not_equal
    ~loc:__LOC__
    (Option.equal Alpha_context.Op_signature.equal)
    "Signatures must be not equal"
    (Format.pp_print_option Alpha_context.Op_signature.pp)
    (Op.get_op_signature op_attestation1)
    (Op.get_op_signature op_attestation2)

(* Blocks with one aggregate per BLS scheme. *)

(* Genesis with 3 random delegates, 5 tz4 delegates and 5 delegates with
   tz7 consensus keys. *)
let init_genesis_with_tz4_and_tz7_accounts () =
  genesis_with_bls_delegates [Tz4; Tz7]

let committees_of_receipt receipt =
  List.filter_map
    (function
      | Tezos_protocol_027_PsVienna__Protocol.Apply_results.Operation_metadata
          {
            contents =
              Single_result
                ( Attestations_aggregate_result {committee; _}
                | Preattestations_aggregate_result {committee; _} );
          } ->
          Some
            (List.map
               (fun ((key : Alpha_context.Consensus_key.t), _) ->
                 key.consensus_pkh)
               committee)
      | _ -> None)
    receipt

let check_committees ~loc ~expected receipt =
  let sort = List.sort Signature.Public_key_hash.compare in
  let found = committees_of_receipt receipt in
  Assert.assert_equal_list
    ~loc
    (fun l1 l2 ->
      List.equal Signature.Public_key_hash.equal (sort l1) (sort l2))
    "committees"
    (Format.pp_print_list Signature.Public_key_hash.pp)
    expected
    found

let consensus_pkhs attesters =
  List.map (fun {Context.consensus_key; _} -> consensus_key) attesters

(* A block with a tz4 attestations aggregate and a tz7 attestations
   aggregate is valid, and both aggregates are applied. Same for
   preattestations aggregates. *)
let test_tz4_and_tz7_aggregates_in_one_block () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_tz4_and_tz7_accounts () in
  let* tz4_attesters =
    Context.get_attesters_with_bls_key ~scheme:Tz4 (B block)
  in
  let* tz7_attesters =
    Context.get_attesters_with_bls_key ~scheme:Tz7 (B block)
  in
  let* () =
    if List.is_empty tz4_attesters || List.is_empty tz7_attesters then
      failwith "Expected attesters with tz4 and tz7 consensus keys"
    else return_unit
  in
  let* tz4_aggregate = Op.attestations_aggregate ~scheme:Tz4 block in
  let* tz7_aggregate = Op.attestations_aggregate ~scheme:Tz7 block in
  let* _, (_, receipt) =
    Block.bake_with_metadata ~operations:[tz4_aggregate; tz7_aggregate] block
  in
  let* () =
    check_committees
      ~loc:__LOC__
      ~expected:[consensus_pkhs tz4_attesters; consensus_pkhs tz7_attesters]
      receipt
  in
  (* Preattestations aggregates *)
  let* block' = Block.bake block in
  let* tz4_preattesters =
    Context.get_attesters_with_bls_key ~scheme:Tz4 (B block')
  in
  let* tz7_preattesters =
    Context.get_attesters_with_bls_key ~scheme:Tz7 (B block')
  in
  let* tz4_aggregate = Op.preattestations_aggregate ~scheme:Tz4 block' in
  let* tz7_aggregate = Op.preattestations_aggregate ~scheme:Tz7 block' in
  let round_zero = Alpha_context.Round.zero in
  let* _, (_, receipt) =
    Block.bake_with_metadata
      ~policy:(By_round 1)
      ~payload_round:round_zero
      ~locked_round:round_zero
      ~operations:[tz4_aggregate; tz7_aggregate]
      block
  in
  check_committees
    ~loc:__LOC__
    ~expected:[consensus_pkhs tz4_preattesters; consensus_pkhs tz7_preattesters]
    receipt

(* With both tz4 and tz7 delegates, a block still carries at most one
   aggregate of each kind per scheme. *)
let test_two_aggregates_of_a_scheme_with_both_schemes () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_tz4_and_tz7_accounts () in
  List.iter_es
    (fun scheme ->
      let* committee = Op.default_committee ~scheme ~attested_block:block () in
      let* aggregates =
        List.map_es
          (fun attesting_slot ->
            Op.attestations_aggregate ~committee:[attesting_slot] block)
          committee
      in
      let* other_scheme_aggregate =
        Op.attestations_aggregate
          ~scheme:(match scheme with Context.Tz4 -> Tz7 | Tz7 -> Tz4)
          block
      in
      let*! res =
        Block.bake ~operations:(other_scheme_aggregate :: aggregates) block
      in
      Assert.proto_error
        ~loc:__LOC__
        res
        (Error_helpers.conflicting_consensus_operation
           ~kind:Validate_errors.Consensus.Attestations_aggregate))
    [Tz4; Tz7]

(* An aggregate is of the scheme of its signature: a committee member
   whose consensus key is of the other scheme is refused. *)
let test_key_of_other_scheme_in_aggregate () =
  let open Lwt_result_syntax in
  let* _genesis, block = init_genesis_with_tz4_and_tz7_accounts () in
  let* block' = Block.bake block in
  List.iter_es
    (fun (scheme, other_scheme) ->
      (* Attestations aggregate *)
      let* intruder =
        Op.get_attesting_slot_with_bls_key
          ~scheme:other_scheme
          ~attested_block:block
          ()
      in
      let* ({shell; protocol_data = {contents; signature}} :
             Alpha_context.Kind.attestations_aggregate Alpha_context.operation)
          =
        Op.raw_attestations_aggregate ~scheme block
      in
      let (Single (Attestations_aggregate {consensus_content; committee})) =
        contents
      in
      let contents : _ Alpha_context.contents_list =
        Single
          (Attestations_aggregate
             {
               consensus_content;
               committee = committee @ [(intruder.slot, None)];
             })
      in
      let operation : operation =
        {shell; protocol_data = Operation_data {contents; signature}}
      in
      let* () =
        Op.check_validation_and_application_all_modes_different_outcomes
          ~loc:__LOC__
          ~application_error:Error_helpers.non_bls_key_in_aggregate
          ~construction_error:Error_helpers.non_bls_key_in_aggregate
          ~mempool_error:Error_helpers.aggregate_in_mempool
          ~predecessor:block
          operation
      in
      (* Preattestations aggregate *)
      let* intruder =
        Op.get_attesting_slot_with_bls_key
          ~scheme:other_scheme
          ~attested_block:block'
          ()
      in
      let* ({shell; protocol_data = {contents; signature}} :
             Alpha_context.Kind.preattestations_aggregate
             Alpha_context.operation) =
        Op.raw_preattestations_aggregate ~scheme block'
      in
      let (Single (Preattestations_aggregate {consensus_content; committee})) =
        contents
      in
      let contents : _ Alpha_context.contents_list =
        Single
          (Preattestations_aggregate
             {consensus_content; committee = committee @ [intruder.slot]})
      in
      let operation : operation =
        {shell; protocol_data = Operation_data {contents; signature}}
      in
      let*! res =
        let round_zero = Alpha_context.Round.zero in
        Block.bake
          ~policy:(By_round 1)
          ~payload_round:round_zero
          ~locked_round:round_zero
          ~operation
          block
      in
      Assert.proto_error ~loc:__LOC__ res Error_helpers.non_bls_key_in_aggregate)
    [(Context.Tz4, Context.Tz7); (Tz7, Tz4)]

let tests_for_scheme scheme =
  let suffix = match scheme with Context.Tz4 -> "" | Tz7 -> " (tz7)" in
  [
    Tztest.tztest
      ("test_aggregate_basic" ^ suffix)
      `Quick
      (test_aggregate_basic ~scheme);
    Tztest.tztest
      ("test_preattestations_aggregate_with_a_single_delegate" ^ suffix)
      `Quick
      (test_preattestations_aggregate_with_a_single_delegate ~scheme);
    Tztest.tztest
      ("test_attestations_aggregate_with_a_single_delegate" ^ suffix)
      `Quick
      (test_attestations_aggregate_with_a_single_delegate ~scheme);
    Tztest.tztest
      ("test_preattestations_aggregate_with_multiple_delegates" ^ suffix)
      `Quick
      (test_preattestations_aggregate_with_multiple_delegates ~scheme);
    Tztest.tztest
      ("test_attestations_aggregate_with_multiple_delegates" ^ suffix)
      `Quick
      (test_attestations_aggregate_with_multiple_delegates ~scheme);
    Tztest.tztest
      ("KO non canonical slot" ^ suffix)
      `Quick
      (test_non_canonical_slot ~scheme);
    Tztest.tztest
      ("KO not owned slot" ^ suffix)
      `Quick
      (test_not_owned_slot ~scheme);
    Tztest.tztest
      ("KO duplicate slot" ^ suffix)
      `Quick
      (test_duplicate_slot ~scheme);
    Tztest.tztest
      ("test_preattestations_aggregate_invalid_signature" ^ suffix)
      `Quick
      (test_preattestations_aggregate_invalid_signature ~scheme);
    Tztest.tztest
      ("test_attestations_aggregate_invalid_signature" ^ suffix)
      `Quick
      (test_attestations_aggregate_invalid_signature ~scheme);
    Tztest.tztest
      ("test_preattestations_aggregate_non_bls_delegate" ^ suffix)
      `Quick
      (test_preattestations_aggregate_non_bls_delegate ~scheme);
    Tztest.tztest
      ("test_attestations_aggregate_non_bls_delegate" ^ suffix)
      `Quick
      (test_attestations_aggregate_non_bls_delegate ~scheme);
    Tztest.tztest
      ("KO DAL without companion key" ^ suffix)
      `Quick
      (test_attestations_aggregate_dal_without_companion_key ~scheme);
    Tztest.tztest
      ("test_multiple_aggregates_per_block_forbidden" ^ suffix)
      `Quick
      (test_multiple_aggregates_per_block_forbidden ~scheme);
    Tztest.tztest
      ("test_eligible_preattestation_must_be_aggregated" ^ suffix)
      `Quick
      (test_eligible_preattestation_must_be_aggregated ~scheme);
    Tztest.tztest
      ("test_eligible_attestation_must_be_aggregated" ^ suffix)
      `Quick
      (test_eligible_attestation_must_be_aggregated ~scheme);
    Tztest.tztest
      ("KO aggregate without a BLS signature" ^ suffix)
      `Quick
      (test_aggregate_without_bls_signature ~scheme);
    Tztest.tztest
      ("test_empty_committee" ^ suffix)
      `Quick
      (test_empty_committee ~scheme);
    Tztest.tztest
      ("test_metadata_committee_is_correctly_ordered" ^ suffix)
      `Quick
      (test_metadata_committee_is_correctly_ordered ~scheme);
    Tztest.tztest
      ("Use preattestation signature for attestation (BLS)" ^ suffix)
      `Quick
      (test_preattestation_signature_for_attestation_bls ~scheme);
    Tztest.tztest
      ("Signatures for bls attestations with different slots are equal" ^ suffix)
      `Quick
      (test_signature_bls_attestation_with_different_slot ~scheme);
    Tztest.tztest
      ("Signatures for bls attestations with different levels are different"
     ^ suffix)
      `Quick
      (test_signature_bls_attestation_with_different_level ~scheme);
  ]

let tests =
  tests_for_scheme Tz4 @ tests_for_scheme Tz7
  @ [
      Tztest.tztest
        "Use preattestation signature for attestation (non BLS)"
        `Quick
        test_preattestation_signature_for_attestation_non_bls;
      Tztest.tztest
        "tz4 and tz7 aggregates in one block"
        `Quick
        test_tz4_and_tz7_aggregates_in_one_block;
      Tztest.tztest
        "KO two aggregates of a scheme, with both schemes"
        `Quick
        test_two_aggregates_of_a_scheme_with_both_schemes;
      Tztest.tztest
        "KO key of the other scheme in an aggregate"
        `Quick
        test_key_of_other_scheme_in_aggregate;
    ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("aggregate", tests)]
  |> Lwt_main.run
