(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Stateful accounts — named keys are owner-equivalent
    Invocation:   dune exec src/proto_027_PtVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_authenticator_subkey_takeover.ml
    Subject:      Every key of a keyring can authorize any manager
                  operation of the account, including the self-calls to
                  [%set_keys], [%add_key] and [%remove_key]: whoever holds
                  a key of the keyring can replace the whole keyring.

                  A bare signature ([Signature_alone]) is checked against
                  the key named ["default"], a named-key signature
                  ([For_auth (n, _)]) against the key named [n].

                  Scenario. Bob keeps [bob_sk] and gives [bob_pk] to
                  Alice, who adds it to her keyring as ["evil"] (for
                  co-signing, say). Bob signs, under [For_auth ("evil",
                  _)], a self-call to [%set_keys] with
                  [[("default", bob_pk)]]: the signature is valid
                  against Alice's keyring before the batch, the call
                  applies, and the keyring is now [[("default",
                  bob_pk)]]. From then on, Bob signs Alice's operations
                  with bare signatures.

                  The tests pin this behaviour, so that a change of the
                  permission model (e.g. admin and spending keys) is a
                  deliberate one, and the rules which bound it: a
                  keyring has a default key and distinct names,
                  operations are bound to the authenticator they were
                  signed against, and voting signatures are always
                  checked.
*)

open Protocol
open Alpha_context

(** Sign the unsigned contents-list with [attacker_sk], as the key named
    "evil" of the keyring of the source. *)
let sign_as_subkey ~ctxt ~branch ~attacker_sk contents =
  Op.sign ~key_name:"evil" ctxt attacker_sk branch contents

(* The entry of the rescue key in an argument of [%set_keys] of
   [contract], with its proof: [%set_keys] keeps it. *)
let rescue_entry contract =
  let rescue = Authenticator_helpers.rescue_account () in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  Format.asprintf
    {|Pair "rescue_key" "%s" "%s"|}
    (Signature.Public_key.to_b58check rescue.pk)
    (Signature.to_b58check (Authenticator_helpers.keyring_proof ~source rescue))

let test_subkey_takeover_via_set_keys_then_legacy_signing () =
  let open Lwt_result_wrap_syntax in
  let* blk, src_contract = Context.init1 ~consensus_threshold_size:0 () in
  let src_pkh =
    match src_contract with
    | Contract.Implicit pkh -> pkh
    | _ -> Stdlib.failwith "expected implicit bootstrap account"
  in
  (* Alice upgrades her account to a stateful account: its keyring lives
     at its address, and admin entrypoints target [src_contract]
     directly. *)
  let* blk = Authenticator_helpers.upgrade blk src_contract in
  let* alpha_ctxt = Context.get_alpha_ctxt (B blk) in
  let*@ installed =
    Internal_for_authenticator_contract.is_installed alpha_ctxt src_pkh
  in
  let () =
    if not installed then
      Stdlib.failwith "expected the upgraded account to have an authenticator"
  in
  (* Step 1 — Bob has generated his keypair locally; only [bob_pk] was
     shared with Alice. Alice (the source) calls [%add_key] to
     register [("evil", bob_pk)] in her authenticator. This is the
     legitimate setup that grants Bob the ability to sign manager
     ops from Alice's source under [For_auth ("evil", _)]. *)
  (* The default key keeps the scheme of the address. *)
  let* alice = Context.Contract.manager (B blk) src_contract in
  let algo : Signature.algo =
    match alice.pk with
    | Ed25519 _ -> Ed25519
    | Secp256k1 _ -> Secp256k1
    | P256 _ -> P256
    | Bls _ -> Bls
    | Mldsa44 _ -> Mldsa44
    | Slhdsa _ -> Slhdsa
    | Bls48 _ -> Bls48
  in
  let attacker = Account.new_account ~algo () in
  let attacker_pk_b58 = Signature.Public_key.to_b58check attacker.pk in
  let* attacker_proof =
    Authenticator_helpers.proof_of_key
      ~source:(Implicit_account_repr.of_pkh (Context.Contract.pkh src_contract))
      attacker.pk
  in
  let add_param =
    Expr.from_string
      (Format.asprintf
         {|Pair "%s" "%s" %s|}
         "evil"
         attacker_pk_b58
         attacker_proof)
    |> Script.lazy_expr
  in
  let* op_add =
    Op.transaction
      ~entrypoint:(Entrypoint.of_string_strict_exn "add_key")
      ~parameters:add_param
      (B blk)
      src_contract
      src_contract
      Tez.zero
  in
  let* blk = Block.bake ~operation:op_add blk in
  (* Step 2 — Bob, holding [bob_sk], builds a manager op from Alice's
     source whose content calls [%set_keys] with [[("default",
     bob_pk)]]. He signs the op with [bob_sk] and wraps it as
     [For_auth ("evil", _)]: the signature is checked against the
     "evil" key of Alice's keyring, [bob_pk]. *)
  let* counter_now = Context.Contract.counter (B blk) src_contract in
  let new_keys_param =
    Expr.from_string
      (Format.asprintf
         {|{ Pair "%s" "%s" %s ; %s }|}
         "default"
         attacker_pk_b58
         attacker_proof
         (rescue_entry src_contract))
    |> Script.lazy_expr
  in
  let* set_keys_contents =
    Op.manager_operation
      ~counter:counter_now
      ~source:src_contract
      (B blk)
      (Transaction
         {
           amount = Tez.zero;
           parameters = new_keys_param;
           destination = src_contract;
           entrypoint = Entrypoint.of_string_strict_exn "set_keys";
         })
  in
  let* set_keys_op =
    sign_as_subkey
      ~ctxt:(B blk)
      ~branch:(Context.branch (B blk))
      ~attacker_sk:attacker.sk
      set_keys_contents
  in
  let* blk_after_rotate = Block.bake ~operation:set_keys_op blk in
  (* Step 3 — verify Alice's authenticator now contains *only* a single
     ("default", bob_pk) entry: "evil" is gone (set_keys replaces the
     whole list), Alice's original pk is gone, and Bob's pk is now the
     "default" key. *)
  let* keyring =
    Authenticator_helpers.read_keyring (B blk_after_rotate) src_contract
  in
  let* alice =
    let* alice = Context.Contract.manager (B blk) src_contract in
    return alice.pk
  in
  let pp_keyring fmt =
    Format.pp_print_list
      ~pp_sep:(fun fmt () -> Format.pp_print_string fmt "; ")
      (fun fmt (name, pk) ->
        Format.fprintf fmt "%s: %a" name Signature.Public_key.pp pk)
      fmt
  in
  let mem_pk pk =
    List.exists (fun (_n, p) -> Signature.Public_key.equal p pk) keyring
  in
  let mem_name name =
    List.exists (fun (n, _p) -> String.equal n name) keyring
  in
  if not (mem_pk attacker.pk) then
    Stdlib.failwith
      (Format.asprintf
         "expected attacker pk %s in rotated keyring:@.%a"
         attacker_pk_b58
         pp_keyring
         keyring) ;
  if mem_pk alice then
    Stdlib.failwith
      (Format.asprintf
         "expected Alice's original pk %s to be gone but it is still in the \
          keyring:@.%a"
         (Signature.Public_key.to_b58check alice)
         pp_keyring
         keyring) ;
  if not (mem_name "default") then
    Stdlib.failwith
      (Format.asprintf
         "expected the rotated keyring to contain a \"default\" entry:@.%a"
         pp_keyring
         keyring) ;
  if mem_name "evil" then
    Stdlib.failwith
      (Format.asprintf
         "expected the \"evil\" entry to be gone after %%set_keys but it is \
          still in the keyring:@.%a"
         pp_keyring
         keyring) ;
  (* Step 4 — Bob now signs a manager op from Alice's source with a bare
     signature ([Signature_alone], as built by [Op.sign]). It is
     checked against the "default" key, which is Bob's pk: the op
     applies. Bare signatures are not tied to the manager key of the
     account before its upgrade. *)
  let* counter_now =
    Context.Contract.counter (B blk_after_rotate) src_contract
  in
  let* legacy_contents =
    Op.manager_operation
      ~counter:counter_now
      ~source:src_contract
      (B blk_after_rotate)
      (Transaction
         {
           amount = Tez.one_mutez;
           parameters = Script.unit_parameter;
           destination = src_contract;
           (* self-transfer *)
           entrypoint = Entrypoint.default;
         })
  in
  let* legacy_op =
    Op.sign
      (B blk_after_rotate)
      attacker.sk
      (Context.branch (B blk_after_rotate))
      legacy_contents
  in
  let* (_blk_final : Block.t) =
    Block.bake ~operation:legacy_op blk_after_rotate
  in
  return_unit

(* The self-delegation of a stateful account reads its keyring (its manager
   key is the default key of the keyring): that read is charged to the
   operation, which consumes more gas than the self-delegation of an account
   which is not stateful. *)
let test_self_delegation_charges_keyring_read () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let fund_and_reveal blk =
    let account = Account.new_account ~algo:Signature.Ed25519 () in
    let pkh = account.pkh in
    let* op =
      Op.transaction
        (B blk)
        bootstrap
        (Contract.of_pkh pkh)
        (Tez.of_mutez_exn 100_000_000L)
    in
    let* blk = Block.bake ~operation:op blk in
    let* op = Op.revelation (B blk) account.pk in
    let+ blk = Block.bake ~operation:op blk in
    (blk, pkh)
  in
  let* blk, plain = fund_and_reveal blk in
  let* blk, stateful = fund_and_reveal blk in
  let* blk = Authenticator_helpers.upgrade blk (Contract.of_pkh stateful) in
  let* inc = Incremental.begin_construction blk in
  let ctxt =
    Raw_context.set_gas_limit
      (Internal_for_tests.to_raw (Incremental.alpha_ctxt inc))
      Gas_limit_repr.Arith.(fp (integral_of_int_exn 1_000_000))
  in
  (* The gas consumed by the registration of [pkh] as a delegate, by the
     storage function itself (not the authorization of an operation). *)
  let registration_gas pkh =
    let*@ ctxt' =
      Delegate_storage.Contract.set ctxt (Contract_repr.of_pkh pkh) (Some pkh)
    in
    return
      (Gas_limit_repr.Arith.sub
         (Raw_context.remaining_operation_gas ctxt)
         (Raw_context.remaining_operation_gas ctxt'))
  in
  let* plain_gas = registration_gas plain in
  let* stateful_gas = registration_gas stateful in
  (* A storage read costs about 200 gas units. *)
  Assert.equal_bool
    ~loc:__LOC__
    Gas_limit_repr.Arith.(
      stateful_gas >= add plain_gas (fp (integral_of_int_exn 100)))
    true

let test_signature_gas_covers_suffix () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let long_name = String.make 31 'k' in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", account.pk); (long_name, account.pk)]
      blk
      contract
  in
  let transfer_gas blk key_name =
    let* op = Op.transaction (B blk) contract receiver Tez.one_mutez in
    let (Operation_data protocol_data) = op.protocol_data in
    let* op =
      Op.sign
        ~key_name
        (B blk)
        account.sk
        op.shell.branch
        (Contents_list protocol_data.contents)
    in
    let+ blk, (_, receipts) = Block.bake_with_metadata ~operation:op blk in
    ( blk,
      List.fold_left
        (fun acc -> function
          | Apply_results.Operation_metadata
              {
                contents =
                  Single_result
                    (Manager_operation_result
                       {
                         operation_result =
                           Applied
                             (Transaction_result
                                (Transaction_to_contract_result
                                   {consumed_gas; _}));
                         _;
                       });
              } ->
              Gas.Arith.add acc consumed_gas
          | _ -> acc)
        Gas.Arith.zero
        receipts )
  in
  let* blk, short_gas = transfer_gas blk "default" in
  let* _blk, long_gas = transfer_gas blk long_name in
  Assert.equal_bool ~loc:__LOC__ Gas.Arith.(long_gas > short_gas) true

(* A keyring update (by its admin entrypoints) recomputes the
   authenticator hash: the serialization and hashing of the new storage are
   charged, on top of the storage write, and so are the reads of its paid
   and used space, and the writes of the hash and of the spaces which
   change: both when the keyring grows, only the hash for a keyring of the
   same size (e.g. the rotation of a key). *)
let check_keyring_update_charges ~same_size =
  let open Lwt_result_wrap_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* inc = Incremental.begin_construction blk in
  let ctxt =
    Raw_context.set_gas_limit
      (Internal_for_tests.to_raw (Incremental.alpha_ctxt inc))
      Gas_limit_repr.Arith.(fp (integral_of_int_exn 1_000_000))
  in
  let source =
    match contract with
    | Contract.Implicit pkh -> pkh
    | Originated _ -> Stdlib.failwith "expected an implicit account"
  in
  (* A fresh lazy expression for each call: its serialization is memoized. *)
  (* A key of the same scheme (hence of the same size) as the key of the
     account, which is drawn at random. *)
  let rotated =
    Account.new_account
      ~algo:
        (match account.pk with
        | Ed25519 _ -> Ed25519
        | Secp256k1 _ -> Secp256k1
        | P256 _ -> P256
        | Bls _ -> Bls
        | Mldsa44 _ -> Mldsa44
        | Slhdsa _ -> Slhdsa
        | Bls48 _ -> Bls48)
      ()
  in
  let storage () =
    Script_repr.lazy_expr
      (Authenticator_helpers.keyring_storage
         (Authenticator_helpers.with_rescue_key
            (if same_size then [("default", rotated.pk)]
             else [("default", account.pk); ("other", account.pk)])))
  in
  let remaining = Raw_context.remaining_operation_gas ctxt in
  let*@ write_only, _ =
    Storage.Authenticator.Storage.update ctxt source (storage ())
  in
  let*@ update, new_used, _ =
    Authenticator_origination.update_storage ctxt source (storage ())
  in
  let consumed ctxt' =
    Gas_limit_repr.Arith.sub
      remaining
      (Raw_context.remaining_operation_gas ctxt')
  in
  let*?@ bytes = Script_repr.force_bytes (storage ()) in
  let hash_cost =
    Gas_limit_repr.atomic_step_cost
      (Michelson_v1_gas_costs_generated.cost_N_IBlake2b
         (Script_expr_hash.size + Bytes.length bytes))
  in
  let space_read_cost find =
    let*@ space = find ctxt source in
    let read_bytes =
      match space with
      | None -> 0
      | Some space -> Data_encoding.Binary.length Data_encoding.z space
    in
    return
      (Storage_costs.read_access
         ~path_length:(2 + Implicit_account_repr.Index.path_length + 1)
         ~read_bytes)
  in
  let* used_read =
    space_read_cost Storage.Authenticator.Used_storage_space.find
  in
  let* paid_read =
    space_read_cost Storage.Authenticator.Paid_storage_space.find
  in
  let*@ old_used = Storage.Authenticator.Used_storage_space.find ctxt source in
  let old_used = Option.value old_used ~default:Z.zero in
  let space_write space =
    Storage_costs.write_access
      ~written_bytes:(Data_encoding.Binary.length Data_encoding.z space)
  in
  let writes =
    let hash_write =
      Storage_costs.write_access ~written_bytes:Authenticator_repr.Hash.size
    in
    if Z.equal new_used old_used then hash_write
    else
      (* The used and paid space grow alike (from the same value). *)
      Saturation_repr.add
        hash_write
        (Saturation_repr.add (space_write new_used) (space_write new_used))
  in
  let* () =
    Assert.equal_bool ~loc:__LOC__ (Z.equal new_used old_used) same_size
  in
  let hash_cost =
    Saturation_repr.add
      hash_cost
      (Saturation_repr.add writes (Saturation_repr.add used_read paid_read))
  in
  (* [update] consumed exactly [hash_cost] and the reads of the space more
     than [write_only]: the storage is serialized (and charged) once, by its
     write. *)
  let extra =
    Gas_limit_repr.Arith.sub (consumed update) (consumed write_only)
  in
  Assert.equal_bool
    ~loc:__LOC__
    (match Gas_limit_repr.raw_consume extra hash_cost with
    | Some rest -> Gas_limit_repr.Arith.(rest <= zero)
    | None -> false)
    true

let test_keyring_update_charges_hash () =
  let open Lwt_result_wrap_syntax in
  let* () = check_keyring_update_charges ~same_size:false in
  check_keyring_update_charges ~same_size:true

(* The manager key of a stateful account is read from its keyring, charged
   as by the authorization of its operations: the read of the keyring, and
   the decoding of each of its keys (as [public_key_optimized]). *)
let test_manager_key_read_charges_keys () =
  let open Lwt_result_wrap_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* account = Context.Contract.manager (B blk) contract in
  let other () = (Account.new_account ~algo:Signature.Ed25519 ()).pk in
  let keys =
    Authenticator_helpers.with_rescue_key
      [("default", account.pk); ("a", other ()); ("b", other ())]
  in
  let* blk = Authenticator_helpers.upgrade ~keys blk contract in
  let* inc = Incremental.begin_construction blk in
  let ctxt =
    Raw_context.set_gas_limit
      (Internal_for_tests.to_raw (Incremental.alpha_ctxt inc))
      Gas_limit_repr.Arith.(fp (integral_of_int_exn 1_000_000))
  in
  let source =
    match contract with
    | Contract.Implicit pkh -> pkh
    | Originated _ -> Stdlib.failwith "expected an implicit account"
  in
  let remaining = Raw_context.remaining_operation_gas ctxt in
  let consumed ctxt' =
    Gas_limit_repr.Arith.sub
      remaining
      (Raw_context.remaining_operation_gas ctxt')
  in
  let*@ read_only, _ = Storage.Authenticator.Storage.find ctxt source in
  let*@ with_keys, _ =
    Contract_manager_storage.get_manager_key_carbonated ctxt source
  in
  let expected =
    Gas.(
      Saturation_repr.safe_int (List.length keys)
      *@ Michelson_v1_gas.Cost_of.Typechecking.public_key_optimized_max)
  in
  Assert.equal_bool
    ~loc:__LOC__
    (match
       Gas_limit_repr.raw_consume
         (Gas_limit_repr.Arith.sub (consumed with_keys) (consumed read_only))
         expected
     with
    | Some rest -> Gas_limit_repr.Arith.(rest <= zero)
    | None -> false)
    true

(* The authorization of a batch of an account which is not stateful costs
   exactly what it cost before stateful accounts (the check of the
   signature by its manager key), so as not to break wallets: the lookup
   of its authentication state (the hash of its authenticator) is a fixed
   work per batch, covered by the base cost of manager operations. The same cost is
   charged at validation and at application ([sig_check_cost]). *)
let test_plain_batch_costs_as_before () =
  let open Lwt_result_wrap_syntax in
  let check () =
    let* blk, (contract, receiver) =
      Context.init2 ~consensus_threshold_size:0 ()
    in
    let* account = Context.Contract.manager (B blk) contract in
    let* op = Op.transaction (B blk) contract receiver Tez.one_mutez in
    let* inc = Incremental.begin_construction blk in
    let ctxt = Incremental.alpha_ctxt inc in
    let (Operation_data protocol_data) = op.protocol_data in
    match protocol_data.contents with
    | Single (Manager_operation {source; _} as contents) ->
        let op : _ Operation.t =
          {
            shell = op.shell;
            protocol_data =
              {contents = Single contents; signature = protocol_data.signature};
          }
        in
        let*@ cost = Authenticator_helpers.sig_check_cost ctxt source op in
        (* The computation of the cost before stateful accounts. *)
        let expected =
          Operation_costs.check_signature_cost
            (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key account.pk)
            op
        in
        Assert.equal_int
          ~loc:__LOC__
          (Saturation_repr.to_int cost)
          (Saturation_repr.to_int expected)
    | _ -> failwith "expected a single manager operation"
  in
  check ()

(* The authorization of a stateful account charges the read of the hash of
   its authenticator (checked against the signature), besides the read and
   the decoding of its keyring and the signature check. *)
let test_authorization_charges_hash_read () =
  let open Lwt_result_wrap_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let keys =
    Authenticator_helpers.with_rescue_key
      [("default", account.pk); ("other", other.pk)]
  in
  let* blk = Authenticator_helpers.upgrade ~keys blk contract in
  let* op = Op.transaction (B blk) contract receiver Tez.one_mutez in
  let* inc = Incremental.begin_construction blk in
  let ctxt = Incremental.alpha_ctxt inc in
  let (Operation_data protocol_data) = op.protocol_data in
  match protocol_data.contents with
  | Single (Manager_operation {source; _} as contents) -> (
      let op : _ Operation.t =
        {
          shell = op.shell;
          protocol_data =
            {contents = Single contents; signature = protocol_data.signature};
        }
      in
      let*@ authenticator =
        Validate.manager_authenticator ctxt source (Single contents)
      in
      match authenticator with
      | Manager_key _ -> failwith "expected the authenticator of a keyring"
      | Keyring _ ->
          let*?@ {key; cost} =
            Authenticator_contract.authorization source authenticator op
          in
          let limited =
            Gas.set_limit
              ctxt
              (Gas.Arith.fp (Constants.hard_gas_limit_per_operation ctxt))
          in
          let*@ after_read, _ = Contract.read_keyring limited source in
          let*@ hash =
            Internal_for_authenticator_contract.find_hash ctxt source
          in
          let extra_signed_bytes =
            match op.protocol_data.signature with
            | Some (For_auth {key_name; _}) ->
                Operation.for_auth_signed_suffix_length ~key_name
            | Some (Signature_alone _) | None -> 0
          in
          let expected =
            Gas.(
              Internal_for_authenticator_contract.hash_read_cost hash
              +@ cost_of_gas (consumed ~since:limited ~until:after_read)
              +@ Saturation_repr.safe_int (List.length keys)
                 *@ Michelson_v1_gas.Cost_of.Typechecking
                    .public_key_optimized_max
              +@ Operation_costs.check_signature_cost
                   ~extra_signed_bytes
                   (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key key)
                   op)
          in
          Assert.equal_int
            ~loc:__LOC__
            (Saturation_repr.to_int cost)
            (Saturation_repr.to_int expected))
  | _ -> failwith "expected a single manager operation"

let expect_duplicate_key_name = function
  | Environment.Ecoproto_error
      (Contract_manager_storage.Duplicate_key_name {key_name = "default"})
    :: _ ->
      Lwt_result_syntax.return_unit
  | errs -> failwith "unexpected errors: %a" Error_monad.pp_print_trace errs

(* A keyring cannot hold two keys of the same name: names identify keys
   in signatures, and adding a ["default"] key must rotate the key which
   actually authorizes operations. *)
let proof_for contract account =
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  Signature.to_b58check (Authenticator_helpers.keyring_proof ~source account)

let test_duplicate_key_names () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let other_b58 = Signature.Public_key.to_b58check other.pk in
  let call entrypoint parameters =
    Op.transaction
      ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
      ~parameters:(Expr.from_string parameters |> Script.lazy_expr)
      (B blk)
      contract
      contract
      Tez.zero
  in
  let* add =
    call
      "add_key"
      (Format.sprintf
         {|Pair "default" "%s" "%s"|}
         other_b58
         (proof_for contract other))
  in
  let* set =
    call
      "set_keys"
      (Format.sprintf
         {|{ Pair "default" "%s" "%s" ; Pair "default" "%s" "%s" }|}
         other_b58
         (proof_for contract other)
         other_b58
         (proof_for contract other))
  in
  List.iter_es
    (fun op ->
      let* inc = Incremental.begin_construction blk in
      let* (_ : Incremental.t) =
        Incremental.add_operation
          ~expect_apply_failure:expect_duplicate_key_name
          inc
          op
      in
      return_unit)
    [add; set]

let is_reject reason = function
  | Environment.Ecoproto_error (Script_interpreter_errors.Reject (_, expr, _))
    -> (
      match Environment.Micheline.root expr with
      | String (_, s) -> String.equal s ("authenticator: " ^ reason)
      | _ -> false)
  | _ -> false

(* The zero contract hash, the placeholder [self] of a keyring. *)
let zero_kt1 = Contract_hash.to_b58check Contract_hash.zero

(* Removing a key absent from the keyring fails (a typo in the name of a
   key being revoked must not silently succeed), with an error of the
   keyring which reports no contract: the keyring runs at the implicit
   address of its account, it has no KT1 ([self] is the placeholder
   [Contract_hash.zero]). *)
let test_remove_unknown_key () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* op =
    Op.transaction
      ~entrypoint:(Entrypoint.of_string_strict_exn "remove_key")
      ~parameters:(Expr.from_string {|"defualt"|} |> Script.lazy_expr)
      (B blk)
      contract
      contract
      Tez.zero
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(fun errs ->
        let printed = Format.asprintf "%a" Error_monad.pp_print_trace errs in
        if
          List.exists (is_reject "unknown_key_name") errs
          && (not
                (List.exists
                   (function
                     | Environment.Ecoproto_error
                         (Script_interpreter_errors.Runtime_contract_error _)
                     | Environment.Ecoproto_error
                         (Script_interpreter_errors.Bad_contract_parameter _) ->
                         true
                     | _ -> false)
                   errs))
          && not (Tezt_core.Base.( =~ ) printed (rex zero_kt1))
        then return_unit
        else failwith "unexpected errors: %s" printed)
      inc
      op
  in
  (* The keyring is unchanged: its default key and its rescue key. *)
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  Assert.equal_int ~loc:__LOC__ (List.length keyring) 2

(* The [%authenticate_manager] view fails with an error of the
   authenticator ([FAILWITH "authenticator: ..."]) on an envelope naming a
   key with a character which is not printable, as on the other malformed
   envelopes. *)
let test_view_rejects_non_printable_key_name () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* inc = Incremental.begin_construction blk in
  let envelope =
    let named_signature =
      Environment.Micheline.strip_locations
        (Environment.Micheline.Prim
           ( 0,
             Michelson_v1_primitives.D_Pair,
             [String (0, "a\001"); Bytes (0, Bytes.make 64 '\000')],
             [] ))
    in
    Bytes.cat
      (Bytes.of_string "\002\005")
      (Data_encoding.Binary.to_bytes_exn Script.expr_encoding named_signature)
  in
  let hex b =
    let (`Hex h) = Hex.of_bytes b in
    "0x" ^ h
  in
  let*! res =
    Contract_helpers.run_script
      (Incremental.alpha_ctxt inc)
      {|{ parameter (pair address (pair bytes bytes)) ;
          storage unit ;
          code { CAR ; UNPAIR ; SWAP ; VIEW "authenticate_manager" unit ;
                 ASSERT_SOME ; NIL operation ; PAIR } }|}
      ~storage:"Unit"
      ~parameter:
        (Format.asprintf
           {|Pair "%a" (Pair 0x00 %s)|}
           Contract.pp
           contract
           (hex envelope))
      ()
  in
  match res with
  | Ok _ -> failwith "the view accepted a non-printable key name"
  | Error errs ->
      if List.exists (is_reject "invalid_key_name") errs then return_unit
      else failwith "unexpected errors: %a" Error_monad.pp_print_trace errs

let expect_hash_mismatch = function
  | Environment.Ecoproto_error
      (Authenticator_contract.Authenticator_hash_mismatch _)
    :: _ ->
      Lwt_result_syntax.return_unit
  | errs -> failwith "unexpected errors: %a" Error_monad.pp_print_trace errs

let add_key blk contract pk =
  let open Lwt_result_syntax in
  let* proof =
    Authenticator_helpers.proof_of_key
      ~source:(Implicit_account_repr.of_pkh (Context.Contract.pkh contract))
      pk
  in
  Op.transaction
    ~entrypoint:(Entrypoint.of_string_strict_exn "add_key")
    ~parameters:
      (Expr.from_string
         (Format.asprintf
            {|Pair "other" "%s" %s|}
            (Signature.Public_key.to_b58check pk)
            proof)
      |> Script.lazy_expr)
    (B blk)
    contract
    contract
    Tez.zero

(* The shell skips the signature check of operations it validated before,
   possibly on another branch where the keyring of the source differs. An
   operation is therefore bound to the authenticator it was signed against
   by its hash, which is checked even when the signature check is
   skipped. *)
let test_authenticator_hash () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let pkh = Context.Contract.pkh contract in
  let* account = Context.Contract.manager (B blk) contract in
  (* An implicit account which is not stateful: no hash, plain
     signatures. *)
  let* hash =
    Context.Contract.authenticator_hash
      (B blk)
      (Implicit_account_repr.of_pkh pkh)
  in
  let* () = Assert.is_none ~loc:__LOC__ ~pp:Authenticator_repr.Hash.pp hash in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* h1 =
    Context.Contract.authenticator_hash
      (B blk)
      (Implicit_account_repr.of_pkh pkh)
  in
  let* () =
    match h1 with
    | Some _ -> return_unit
    | None -> failwith "expected an authenticator hash after add_key"
  in
  let* counter = Context.Contract.counter (B blk) contract in
  let transfer_contents counter =
    Op.manager_operation
      ~counter
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  let* contents = transfer_contents counter in
  let* inc = Incremental.begin_construction blk in
  (* An operation signed against the current keyring is valid. *)
  let* signed = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* (_ : Incremental.t) = Incremental.validate_operation inc signed in
  (* After another change of the keyring, an operation signed against the
     previous keyring is rejected, even when its signature check is
     skipped. *)
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let* op = add_key blk contract other.pk in
  let* blk2 = Block.bake ~operation:op blk in
  let* contents = transfer_contents (Manager_counter.succ counter) in
  let* stale = Op.sign (B blk) account.sk (Context.branch (B blk2)) contents in
  let* inc = Incremental.begin_construction blk2 in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:expect_hash_mismatch
      inc
      stale
  in
  return_unit

(* [plain_signed blk sk contents] is [contents] with a plain signature (no
   authenticator hash) by [sk], as built by wallets which do not know
   stateful accounts. *)
let plain_signed blk sk (Contents_list contents as packed) : packed_operation =
  let branch = Context.branch (B blk) in
  let bytes =
    Data_encoding.Binary.to_bytes_exn
      Operation.unsigned_encoding
      ({branch}, packed)
  in
  {
    shell = {branch};
    protocol_data =
      Operation_data
        {
          contents;
          signature =
            Some
              (Signature_alone
                 (Signature.sign
                    ~watermark:Signature.Generic_operation
                    sk
                    bytes));
        };
  }

(* An implicit account upgraded in place keeps the plain signatures of its
   address key while that key is its default key: wallets which do not know
   stateful accounts keep working. Its address key never changes, so such a
   signature is valid against any authenticator of the account whose default
   key it is. Once the default key is rotated, plain signatures are refused,
   even when their check is skipped (an operation validated before the
   rotation, on another branch). *)
let test_plain_signature_of_address_key () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let transfer blk =
    let* counter = Context.Contract.counter (B blk) contract in
    Op.manager_operation
      ~counter
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  (* The default key is the address key: a plain signature is valid,
     checked or not, and the operation is included. *)
  let* contents = transfer blk in
  let plain = plain_signed blk account.sk contents in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation ~check_signature:false inc plain
  in
  let* (_ : Incremental.t) = Incremental.validate_operation inc plain in
  let* blk = Block.bake ~operation:plain blk in
  (* A plain signature by another key is still refused. *)
  let* contents = transfer blk in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error Operation.Invalid_signature :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      (plain_signed blk other.sk contents)
  in
  (* The default key is rotated away from the address key. *)
  let* rotate =
    Op.transaction
      ~entrypoint:(Entrypoint.of_string_strict_exn "set_keys")
      ~parameters:
        (Expr.from_string
           (Format.asprintf
              {|{ Pair "default" "%s" "%s" ; %s }|}
              (Signature.Public_key.to_b58check other.pk)
              (proof_for contract other)
              (rescue_entry contract))
        |> Script.lazy_expr)
      (B blk)
      contract
      contract
      Tez.zero
  in
  let* blk = Block.bake ~operation:rotate blk in
  let* contents = transfer blk in
  let* inc = Incremental.begin_construction blk in
  (* A plain signature by the address key, valid before the rotation, is
     refused even when its check is skipped. *)
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:expect_hash_mismatch
      inc
      (plain_signed blk account.sk contents)
  in
  (* And so is a plain signature by the new default key, which is not the
     key of the address: its operations carry the hash. *)
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:expect_hash_mismatch
      inc
      (plain_signed blk other.sk contents)
  in
  let* op = Op.sign (B blk) other.sk (Context.branch (B blk)) contents in
  let* (_ : Incremental.t) = Incremental.validate_operation inc op in
  return_unit

(* The default key of a keyring is the manager key of the account: a
   keyring change which drops it is rejected. *)
let test_default_key_required () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let* op =
    Op.transaction
      ~entrypoint:(Entrypoint.of_string_strict_exn "set_keys")
      ~parameters:
        (Expr.from_string
           (Format.asprintf
              {|{ Pair "other" "%s" "%s" }|}
              (Signature.Public_key.to_b58check other.pk)
              (proof_for contract other))
        |> Script.lazy_expr)
      (B blk)
      contract
      contract
      Tez.zero
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(function
        | Environment.Ecoproto_error
            Contract_manager_storage.Missing_default_key
          :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      op
  in
  return_unit

let expect_error name f = function
  | Environment.Ecoproto_error err :: _ when f err ->
      Lwt_result_syntax.return_unit
  | errs -> failwith "expected %s, got: %a" name Error_monad.pp_print_trace errs

let expect_invalid_signature =
  expect_error "Invalid_signature" (function
    | Operation.Invalid_signature -> true
    | _ -> false)

(* Voting operations follow the rule of manager operations: a named-key
   signature carries the hash of the keyring of the delegate, which is
   checked on every validation (even when the signature check is skipped,
   as for an operation the node validated before, possibly on another
   branch), and may be by any key of the keyring. *)
let test_voting_named_key_signature () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let other = Account.new_account ~algo:Signature.Mldsa44 () in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", account.pk); ("other", other.pk)]
      blk
      contract
  in
  let* inc = Incremental.begin_construction blk in
  (* By any key of the keyring. *)
  let* op =
    Op.proposals
      ~sk:other.sk
      ~key_name:"other"
      (B blk)
      contract
      [Protocol_hash.zero]
  in
  let* (_ : Incremental.t) = Incremental.validate_operation inc op in
  (* A signature by another key under the name is refused, a permanent
     error: the hash fixes the key the name refers to. *)
  let wrong = Account.new_account ~algo:Signature.Ed25519 () in
  let* op =
    Op.proposals
      ~sk:wrong.sk
      ~key_name:"other"
      (B blk)
      contract
      [Protocol_hash.zero]
  in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:expect_invalid_signature
      inc
      op
  in
  (* A stale hash fails even when the signature check is skipped. *)
  let* blk' =
    Authenticator_helpers.set_keys ~keys:[("default", account.pk)] blk contract
  in
  let* inc' = Incremental.begin_construction blk' in
  let* stale =
    Op.proposals
      ~sk:other.sk
      ~key_name:"other"
      (B blk)
      contract
      [Protocol_hash.zero]
  in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:expect_hash_mismatch
      inc'
      stale
  in
  return_unit

(* A plain vote of an upgraded delegate is valid while its [default] key is
   the key of its address (Ledger bakers who upgrade keep voting), and
   refused once it is rotated, even when the signature check is skipped. *)
let test_voting_plain_signature_of_upgraded_delegate () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* op = Op.proposals (B blk) contract [Protocol_hash.zero] in
  let (Operation_data protocol_data) = op.protocol_data in
  let plain =
    plain_signed blk account.sk (Contents_list protocol_data.contents)
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.validate_operation inc plain in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let* blk =
    Authenticator_helpers.set_keys ~keys:[("default", other.pk)] blk contract
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:expect_hash_mismatch
      inc
      plain
  in
  (* Nor by the new default key, plainly: it is not the key of the
     address. *)
  let plain' =
    plain_signed blk other.sk (Contents_list protocol_data.contents)
  in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:expect_hash_mismatch
      inc
      plain'
  in
  return_unit

(* The signature of a delegate which is not stateful is checked against its
   manager key, the key of its address, the same on every branch: a vote
   whose signature does not verify is a permanent error; an unsigned vote
   too, when its signature is checked (simulations skip the check, as
   before stateful accounts). A named-key signature (with a hash) of such a
   delegate is refused as a hash mismatch, even when the signature check is
   skipped. *)
let test_voting_signature_of_plain_delegate () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* op = Op.proposals (B blk) contract [Protocol_hash.zero] in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let (Operation_data protocol_data) = op.protocol_data in
  let forged =
    plain_signed blk other.sk (Contents_list protocol_data.contents)
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:expect_invalid_signature
      inc
      forged
  in
  let unsigned = Op.set_op_signature op None in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_error "Missing_signature" (function
          | Operation.Missing_signature -> true
          | _ -> false))
      inc
      unsigned
  in
  let* (_ : Incremental.t) =
    Incremental.validate_operation ~check_signature:false inc unsigned
  in
  let named =
    Op.set_op_signature
      op
      (Some
         (For_auth
            {
              authenticator_hash = Bytes.make Authenticator_repr.Hash.size '\000';
              key_name = "default";
              signature = Signature.zero;
            }))
  in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:expect_hash_mismatch
      inc
      named
  in
  return_unit

(* Tools which estimate operations before they are signed simulate votes
   unsigned (run_operation): the vote of a delegate which is not stateful,
   and that of an upgraded delegate whose [default] key is the key of its
   address, simulate as before stateful accounts. *)
let test_unsigned_vote_simulation () =
  let open Lwt_result_syntax in
  let* blk, (plain, upgraded) = Context.init2 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk upgraded in
  List.iter_es
    (fun delegate ->
      let* op = Op.proposals (B blk) delegate [Protocol_hash.zero] in
      let op = Op.set_op_signature op None in
      let* (_ : _ * _) =
        Plugin.RPC.Scripts.run_operation
          ~op
          ~chain_id:Chain_id.zero
          Block.rpc_ctxt
          blk
      in
      return_unit)
    [plain; upgraded]

(* An unsigned operation (manager or vote) is not exempted from the
   authentication rules: on a stateful account, it fails permanently
   ([Missing_signature]), even when the signature check is skipped. (Simulations carry a dummy
   signature of the form of the real one instead.) *)
let test_unsigned_operation_of_stateful_account () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let receiver = Account.new_account () in
  let* op =
    Op.transaction
      (B blk)
      contract
      (Contract.Implicit (Implicit_account_repr.of_pkh receiver.pkh))
      Tez.one
  in
  let unsigned = Op.set_op_signature op None in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:
        (expect_error "Missing_signature" (function
          | Operation.Missing_signature -> true
          | _ -> false))
      inc
      unsigned
  in
  (* A vote too: only simulations (run_operation) of an account whose
     [default] key is the key of its address get a dummy signature. *)
  let* vote = Op.proposals (B blk) contract [Protocol_hash.zero] in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:
        (expect_error "Missing_signature" (function
          | Operation.Missing_signature -> true
          | _ -> false))
      inc
      (Op.set_op_signature vote None)
  in
  return_unit

(* A simulation is charged the gas of the key which will sign: the dummy
   named-key signature (with the hash of the keyring) names it. An unsigned
   operation is not authorized, rather than charged as signed by some key
   of the keyring. *)
let test_simulation_charged_named_key () =
  let open Lwt_result_syntax in
  (* An Ed25519 address key, cheaper to check than the P256 key [pq] (an
     ML-DSA-44 key is cheaper to check than an Ed25519 one). *)
  let* blk, contract =
    Context.init_with_constants_gen
      ~algo:Ed25519
      Context.T1
      {Context.default_test_constants with consensus_threshold_size = 0}
  in
  let* account = Context.Contract.manager (B blk) contract in
  let pq = Account.new_account ~algo:Signature.P256 () in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", account.pk); ("pq", pq.pk)]
      blk
      contract
  in
  let receiver = Account.new_account () in
  let* op =
    Op.transaction
      (B blk)
      contract
      (Contract.Implicit (Implicit_account_repr.of_pkh receiver.pkh))
      Tez.one
  in
  let* hash =
    Context.Contract.authenticator_hash
      (B blk)
      (Implicit_account_repr.of_pkh (Context.Contract.pkh contract))
  in
  let* hash =
    match hash with
    | Some hash -> return hash
    | None -> failwith "the upgraded account has no authenticator hash"
  in
  let dummy key_name =
    Op.set_op_signature
      op
      (Some
         (For_auth
            {authenticator_hash = hash; key_name; signature = Signature.zero}))
  in
  let* ctxt = Context.get_alpha_ctxt (B blk) in
  let source = Context.Contract.pkh contract in
  let cost (op : packed_operation) =
    let (Operation_data protocol_data) = op.protocol_data in
    match protocol_data.contents with
    | Single (Manager_operation _) as contents ->
        let op : _ Kind.manager operation =
          {shell = op.shell; protocol_data = {protocol_data with contents}}
        in
        Lwt.map
          Environment.wrap_tzresult
          (Authenticator_helpers.sig_check_cost
             ctxt
             (Implicit_account_repr.of_pkh source)
             op)
    | _ -> failwith "not a manager operation"
  in
  let* pq_cost = cost (dummy "pq") in
  let* default_cost = cost (dummy "default") in
  let* () =
    if Saturation_repr.compare pq_cost default_cost > 0 then return_unit
    else failwith "the dummy signature of [pq] should cost more"
  in
  (* Unsigned: not authorized at all, as validation refuses it, rather than
     charged the gas of some key. *)
  let*! unsigned_cost = cost (Op.set_op_signature op None) in
  match unsigned_cost with
  | Error (Environment.Ecoproto_error Operation.Missing_signature :: _) ->
      return_unit
  | Error errs ->
      failwith "unexpected errors: %a" Error_monad.pp_print_trace errs
  | Ok _ -> failwith "an unsigned operation should not be authorized"

(* The name of the key is signed: a signature by a key held under two names
   cannot be relabelled with the other name, which would change the hash
   of the operation. *)
let test_key_name_is_signed () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", account.pk); ("other", account.pk)]
      blk
      contract
  in
  let* op = Op.transaction (B blk) contract receiver Tez.one_mutez in
  let (Operation_data protocol_data) = op.protocol_data in
  let* signed =
    Op.sign
      ~key_name:"other"
      (B blk)
      account.sk
      op.shell.branch
      (Contents_list protocol_data.contents)
  in
  let relabelled =
    let (Operation_data protocol_data) = signed.protocol_data in
    match protocol_data.signature with
    | Some (For_auth {authenticator_hash; signature; key_name = _}) ->
        Op.set_op_signature
          signed
          (Some (For_auth {authenticator_hash; key_name = "default"; signature}))
    | _ -> Stdlib.failwith "expected a named-key signature"
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.validate_operation inc signed in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error Operation.Invalid_signature :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      relabelled
  in
  return_unit

(* A signed operation has a single binary representation: the case byte
   of a named-key signature is [0x00], the presence byte of its signature
   prefix [0x00] or [0xff], and no other value (which a plain [opt] would
   read as [0xff], changing the hash of the operation without invalidating
   it). *)
let test_for_auth_encoding_is_canonical () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk =
    Authenticator_helpers.upgrade ~keys:[("default", account.pk)] blk contract
  in
  let* op = Op.transaction (B blk) contract receiver Tez.one_mutez in
  let (Operation_data protocol_data) = op.protocol_data in
  let* signed =
    Op.sign
      ~key_name:"default"
      (B blk)
      account.sk
      op.shell.branch
      (Contents_list protocol_data.contents)
  in
  let bytes = Data_encoding.Binary.to_bytes_exn Operation.encoding signed in
  let* () =
    match Data_encoding.Binary.of_bytes_opt Operation.encoding bytes with
    | Some decoded
      when Bytes.equal
             bytes
             (Data_encoding.Binary.to_bytes_exn Operation.encoding decoded) ->
        return_unit
    | _ -> failwith "a named-key signature does not round-trip"
  in
  (* The prefix of the named-key signature follows the contents (as in the
     unsigned encoding): its tag [0xfe], its case byte [0x00], the
     authenticator hash, the key name (one length byte), and the
     presence byte [0x00] of the signature prefix (none for an Ed25519
     signature). *)
  let tag =
    Data_encoding.Binary.length
      Operation.unsigned_encoding
      (op.shell, Contents_list protocol_data.contents)
  in
  let case = tag + 1 in
  let prefix_presence =
    case + 1 + Authenticator_repr.Hash.size + 1 + String.length "default"
  in
  let byte i = Char.code (Bytes.get bytes i) in
  let* () =
    if byte tag = 0xfe && byte case = 0x00 && byte prefix_presence = 0x00 then
      return_unit
    else failwith "unexpected layout of the named-key signature"
  in
  List.iter_es
    (fun (offset, byte) ->
      let tampered = Bytes.copy bytes in
      Bytes.set tampered offset (Char.chr byte) ;
      match Data_encoding.Binary.of_bytes_opt Operation.encoding tampered with
      | None -> return_unit
      | Some _ -> failwith "a byte 0x%02x was accepted at offset %d" byte offset)
    (List.map (fun byte -> (case, byte)) [0x01; 0x02; 0x7f; 0xfe; 0xff]
    @ List.map (fun byte -> (prefix_presence, byte)) [0x01; 0x02; 0x7f; 0xfe])

(* With a signature with a prefix (BLS), whose presence byte is [0xff]: the
   other values of that byte, which [Data_encoding.opt] would read as
   present, are rejected. *)
let test_for_auth_prefix_is_canonical () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let bls = Account.new_account ~algo:Signature.Bls () in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", account.pk); ("bls", bls.pk)]
      blk
      contract
  in
  let* op = Op.transaction (B blk) contract receiver Tez.one_mutez in
  let (Operation_data protocol_data) = op.protocol_data in
  let* signed =
    Op.sign
      ~key_name:"bls"
      (B blk)
      bls.sk
      op.shell.branch
      (Contents_list protocol_data.contents)
  in
  let bytes = Data_encoding.Binary.to_bytes_exn Operation.encoding signed in
  let tag =
    Data_encoding.Binary.length
      Operation.unsigned_encoding
      (op.shell, Contents_list protocol_data.contents)
  in
  let prefix_presence =
    tag + 1 + 1 + Authenticator_repr.Hash.size + 1 + String.length "bls"
  in
  let* () =
    if Char.code (Bytes.get bytes prefix_presence) = 0xff then return_unit
    else failwith "unexpected layout of the named-key signature"
  in
  List.iter_es
    (fun byte ->
      let tampered = Bytes.copy bytes in
      Bytes.set tampered prefix_presence (Char.chr byte) ;
      match Data_encoding.Binary.of_bytes_opt Operation.encoding tampered with
      | None -> return_unit
      | Some _ ->
          failwith "a signature prefix presence byte 0x%02x was accepted" byte)
    [0x01; 0x02; 0x7f; 0xfe]

(* A delegate may vote with a post-quantum default key. *)
let test_voting_with_pq_default_key () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let mldsa = Account.new_account ~algo:Signature.Mldsa44 () in
  let* blk =
    Authenticator_helpers.upgrade ~keys:[("default", mldsa.pk)] blk contract
  in
  let* op = Op.proposals (B blk) contract [Protocol_hash.zero] in
  let (Operation_data protocol_data) = op.protocol_data in
  let* op =
    Op.sign
      (B blk)
      mldsa.sk
      op.shell.branch
      (Contents_list protocol_data.contents)
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.validate_operation inc op in
  return_unit

(* The consumed gas of the transfer of one mutez from [source] to
   [receiver], signed by [sign]. *)
let transfer_gas blk ~source ~receiver sign =
  let open Lwt_result_syntax in
  let* contents =
    Op.manager_operation
      ~source
      (B blk)
      (Transaction
         {
           amount = Tez.one_mutez;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  let* op = sign contents in
  let+ blk, (_, receipts) = Block.bake_with_metadata ~operation:op blk in
  ( blk,
    List.fold_left
      (fun acc -> function
        | Apply_results.Operation_metadata
            {
              contents =
                Single_result
                  (Manager_operation_result
                     {
                       operation_result =
                         Applied
                           (Transaction_result
                              (Transaction_to_contract_result {consumed_gas; _}));
                       _;
                     });
            } ->
            Gas.Arith.add acc consumed_gas
        | _ -> acc)
      Gas.Arith.zero
      receipts )

(* The legacy path: an upgraded account whose keyring is the key of its
   address alone, with a plain signature (as made by wallets which do not
   know stateful accounts), pays exactly what the same transfer costs from
   an account which is not stateful. A named-key signature, or a keyring
   with another key, pays the read of the keyring. *)
let test_legacy_path_costs_as_plain () =
  let open Lwt_result_syntax in
  let* blk, (funder, receiver) = Context.init2 ~consensus_threshold_size:0 () in
  (* Two fresh revealed Ed25519 accounts, one of which upgrades. *)
  let fresh blk =
    let account = Account.new_account ~algo:Signature.Ed25519 () in
    let contract =
      Contract.Implicit (Implicit_account_repr.of_pkh account.pkh)
    in
    let* op =
      Op.transaction (B blk) funder contract (Tez_helpers.of_int 1_000)
    in
    let* blk = Block.bake ~operation:op blk in
    let* op = Op.revelation (B blk) account.pk in
    let+ blk = Block.bake ~operation:op blk in
    (blk, account, contract)
  in
  let* blk, upgraded_account, upgraded = fresh blk in
  let* blk, plain_account, plain = fresh blk in
  let* blk = Authenticator_helpers.upgrade blk upgraded in
  let* blk, plain_gas =
    transfer_gas blk ~source:plain ~receiver (fun contents ->
        Op.sign (B blk) plain_account.sk (Context.branch (B blk)) contents)
  in
  let* blk, legacy_gas =
    transfer_gas blk ~source:upgraded ~receiver (fun contents ->
        return (plain_signed blk upgraded_account.sk contents))
  in
  let* () =
    Assert.equal
      ~loc:__LOC__
      Gas.Arith.equal
      "legacy path"
      Gas.Arith.pp
      legacy_gas
      plain_gas
  in
  let* blk, named_gas =
    transfer_gas blk ~source:upgraded ~receiver (fun contents ->
        Op.sign
          ~key_name:"default"
          (B blk)
          upgraded_account.sk
          (Context.branch (B blk))
          contents)
  in
  let* () =
    Assert.equal_bool ~loc:__LOC__ Gas.Arith.(named_gas > plain_gas) true
  in
  (* With another key in the keyring, a plain signature pays the read of
     the keyring. *)
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let* op = add_key blk upgraded other.pk in
  let* blk = Block.bake ~operation:op blk in
  let* _blk, two_keys_gas =
    transfer_gas blk ~source:upgraded ~receiver (fun contents ->
        return (plain_signed blk upgraded_account.sk contents))
  in
  Assert.equal_bool ~loc:__LOC__ Gas.Arith.(two_keys_gas > plain_gas) true

(* A wallet which does not know stateful accounts (e.g. the client of
   protocol 026) estimates the limits of an operation by simulating it
   unsigned, then signs it plainly with the key of the address of the
   account. On an upgraded account whose [default] key is that key, the
   simulation succeeds (the plain signature the operation will carry is
   valid), and the operation, with the gas limit it estimated, is included.
   Once the [default] key is rotated, the simulation fails, as the plain
   signature would. *)
let test_legacy_wallet_unsigned_simulation () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let transfer ?gas_limit blk =
    Op.manager_operation
      ?gas_limit
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  let simulate blk (Contents_list contents) =
    let op =
      Operation.pack
        {
          shell = {branch = Context.branch (B blk)};
          protocol_data = {contents; signature = None};
        }
    in
    Plugin.RPC.Scripts.run_operation
      ~op
      ~chain_id:Chain_id.zero
      Block.rpc_ctxt
      blk
  in
  let* contents = transfer blk in
  let* _, metadata = simulate blk contents in
  let* consumed_gas =
    match metadata with
    | Operation_metadata
        {
          contents =
            Single_result
              (Manager_operation_result
                 {
                   operation_result =
                     Applied
                       (Transaction_result
                          (Transaction_to_contract_result {consumed_gas; _}));
                   _;
                 });
        } ->
        return consumed_gas
    | _ -> failwith "the unsigned simulation was not applied"
  in
  let gas_limit = Op.Custom_gas (Gas.Arith.ceil consumed_gas) in
  let* contents = transfer ~gas_limit blk in
  let* blk = Block.bake ~operation:(plain_signed blk account.sk contents) blk in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let* blk =
    Authenticator_helpers.set_keys ~keys:[("default", other.pk)] blk contract
  in
  let* contents = transfer blk in
  let*! result = simulate blk contents in
  match result with
  | Error errs -> expect_hash_mismatch errs
  | Ok _ -> failwith "the unsigned simulation of a rotated account succeeded"

(* The charged path: a named-key signature of a stateful account (here
   with two keys) is charged the read of the hash of its authenticator, the
   read of its keyring, the decoding of its keys, and the check of the
   signature over the operation and its signed suffix. The same cost is
   charged at application: the difference between the gas consumed by a
   named-key and a legacy (plain) transfer is the difference of their
   costs. *)
let test_named_key_charged_path () =
  let open Lwt_result_wrap_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let keys =
    Authenticator_helpers.with_rescue_key
      [("default", account.pk); ("other", other.pk)]
  in
  let* blk = Authenticator_helpers.upgrade ~keys blk contract in
  let source =
    match contract with
    | Contract.Implicit pkh -> pkh
    | Originated _ -> Stdlib.failwith "expected an implicit account"
  in
  let sign_named contents =
    Op.sign
      ~key_name:"default"
      (B blk)
      account.sk
      (Context.branch (B blk))
      contents
  in
  let* contents =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one_mutez;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  let* named = sign_named contents in
  let* inc = Incremental.begin_construction blk in
  let ctxt = Incremental.alpha_ctxt inc in
  let cost_of (op : packed_operation) =
    let (Operation_data protocol_data) = op.protocol_data in
    match protocol_data.contents with
    | Single (Manager_operation _ as contents) ->
        let op : _ Operation.t =
          {
            shell = op.shell;
            protocol_data =
              {contents = Single contents; signature = protocol_data.signature};
          }
        in
        let*@ cost = Authenticator_helpers.sig_check_cost ctxt source op in
        let extra_signed_bytes =
          match protocol_data.signature with
          | Some (For_auth {key_name; _}) ->
              Operation.for_auth_signed_suffix_length ~key_name
          | Some (Signature_alone _) | None -> 0
        in
        return
          ( cost,
            Operation_costs.check_signature_cost
              ~extra_signed_bytes
              (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key
                 account.pk)
              op )
    | _ -> failwith "expected a single manager operation"
  in
  let* cost, signature_cost = cost_of named in
  let*@ hash = Internal_for_authenticator_contract.find_hash ctxt source in
  let limited =
    Gas.set_limit ctxt (Gas.Arith.fp (Gas.Arith.integral_of_int_exn 1_000_000))
  in
  let*@ after_read, _ = Contract.read_keyring limited source in
  let expected =
    Gas.(
      Internal_for_authenticator_contract.hash_read_cost hash
      +@ cost_of_gas (consumed ~since:limited ~until:after_read)
      +@ Saturation_repr.safe_int (List.length keys)
         *@ Michelson_v1_gas.Cost_of.Typechecking.public_key_optimized_max
      +@ signature_cost)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (Saturation_repr.to_int cost)
      (Saturation_repr.to_int expected)
  in
  (* At application: the gas consumed by the named-key transfer, beyond
     that of the same transfer with a plain signature, is the difference of
     their costs. *)
  let plain = plain_signed blk account.sk contents in
  let* plain_cost, _ = cost_of plain in
  let* _, named_gas =
    transfer_gas blk ~source:contract ~receiver (fun _ -> return named)
  in
  let* _, plain_gas =
    transfer_gas blk ~source:contract ~receiver (fun _ -> return plain)
  in
  Assert.equal_int
    ~loc:__LOC__
    (Saturation_repr.to_int
       (Gas.cost_of_gas (Gas.Arith.sub named_gas plain_gas)))
    (Saturation_repr.to_int (Saturation_repr.sub cost plain_cost))

(* A plain signature of a stateful account with several keys is charged
   the access to its keyring, unlike on a branch where the account is not
   stateful, or where its keyring is the key of its address alone: an
   operation whose gas limit only lacks this access is refused with a
   [Branch] error (valid on such a branch), not a permanent one. *)
let test_keyring_access_gas_is_branch () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let other = Account.new_account ~algo:Signature.Ed25519 () in
  let keys =
    Authenticator_helpers.with_rescue_key
      [("default", account.pk); ("other", other.pk)]
  in
  let* blk = Authenticator_helpers.upgrade ~keys blk contract in
  let transfer ?fee gas =
    let* contents =
      Op.manager_operation
        ?fee
        ~gas_limit:(Op.Custom_gas (Gas.Arith.integral_of_int_exn gas))
        ~source:contract
        (B blk)
        (Transaction
           {
             amount = Tez.one_mutez;
             parameters = Script.unit_parameter;
             destination = receiver;
             entrypoint = Entrypoint.default;
           })
    in
    return (plain_signed blk account.sk contents)
  in
  (* The gas checked at the validation of the transfer from an account
     which is not stateful: a manager operation, and the signature check
     (the gas limits used have the same binary length). *)
  let plain_gas_of (probe : packed_operation) =
    let (Operation_data protocol_data) = probe.protocol_data in
    match protocol_data.contents with
    | Single (Manager_operation _ as contents) ->
        let op : _ Operation.t =
          {
            shell = probe.shell;
            protocol_data =
              {contents = Single contents; signature = protocol_data.signature};
          }
        in
        let milligas =
          Saturation_repr.to_int
            Gas.(
              Michelson_v1_gas.Cost_of.manager_operation
              +@ Operation_costs.check_signature_cost
                   (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key
                      account.pk)
                   op)
        in
        (milligas + 999) / 1000
    | _ -> Stdlib.failwith "expected a single manager operation"
  in
  let* probe = transfer 10_000 in
  let plain_gas = plain_gas_of probe in
  (* A margin for the deserialization of the parameters, far below the
     cost of the access to the keyring. *)
  let margin = 10 in
  let* op = transfer (plain_gas + margin) in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error
            (Validate_errors.Manager.Insufficient_gas_for_keyring_access _)
          :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      op
  in
  (* When the operation also fails without the access to the keyring, for
     another state-dependent reason (its fee here), that error is reported
     (not the permanent lack of gas): on a branch with enough funds and
     without the keyring, the operation is valid. *)
  let* balance = Context.Contract.balance (B blk) contract in
  let* fee = Tez.(balance +? one) |> Environment.wrap_tzresult |> Lwt.return in
  let* probe = transfer ~fee 10_000 in
  let* op = transfer ~fee (plain_gas_of probe + margin) in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error (Contract_storage.Balance_too_low _) :: _
          ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      op
  in
  (* With one gas unit less, it lacks gas on any branch. *)
  let* op = transfer (plain_gas - 1) in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error
            Validate_errors.Manager.Insufficient_gas_for_manager
          :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      op
  in
  return_unit

(* Whether [contract] is allocated in the context of [blk]. *)
let allocated blk contract =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let*! allocated = Contract.allocated (Incremental.alpha_ctxt inc) contract in
  return allocated

(* A stateful account whose balance reaches zero stays allocated, as a
   delegate does: it keeps its keyring and its counter, and counts as
   revealed. Credited again, its operations are authorized by its
   keyring. *)
let test_emptied_stateful_account_stays_allocated () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let alice = Account.new_account ~algo:Signature.Ed25519 () in
  let alice_pkh = Implicit_account_repr.of_pkh alice.pkh in
  let alice_contract = Contract.Implicit alice_pkh in
  let* op =
    Op.transaction
      (B blk)
      bootstrap
      alice_contract
      (Tez.of_mutez_exn 100_000_000L)
  in
  let* blk = Block.bake ~operation:op blk in
  let* op = Op.revelation ~fee:Tez.zero (B blk) alice.pk in
  let* blk = Block.bake ~operation:op blk in
  let* blk = Authenticator_helpers.upgrade blk alice_contract in
  let* hash = Context.Contract.authenticator_hash (B blk) alice_pkh in
  (* Empty the account: it stays allocated. *)
  let* balance = Context.Contract.balance (B blk) alice_contract in
  let* op =
    Op.transaction ~fee:Tez.zero (B blk) alice_contract bootstrap balance
  in
  let* counter = Context.Contract.counter (B blk) alice_contract in
  let* blk = Block.bake ~operation:op blk in
  let* () = Assert.balance_is ~loc:__LOC__ (B blk) alice_contract Tez.zero in
  let* is_allocated = allocated blk alice_contract in
  let* () = Assert.equal_bool ~loc:__LOC__ is_allocated true in
  let* counter' = Context.Contract.counter (B blk) alice_contract in
  let* () =
    Assert.equal
      ~loc:__LOC__
      Manager_counter.( = )
      "the counter is kept"
      Manager_counter.pp
      counter'
      (Manager_counter.succ counter)
  in
  let* hash' = Context.Contract.authenticator_hash (B blk) alice_pkh in
  let* () =
    Assert.equal
      ~loc:__LOC__
      (Option.equal Authenticator_repr.Hash.equal)
      "the keyring is kept"
      (Format.pp_print_option Authenticator_repr.Hash.pp)
      hash
      hash'
  in
  let* revealed =
    Context.Contract.is_manager_key_revealed (B blk) alice_contract
  in
  let* () = Assert.equal_bool ~loc:__LOC__ revealed true in
  (* With a zero balance, it can still submit a zero-fee operation, as a
     self-delegate can. *)
  let* op = Op.delegation ~fee:Tez.zero (B blk) alice_contract None in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.validate_operation inc op in
  (* Credited again, its operations are authorized by its keyring. *)
  let* op =
    Op.transaction
      (B blk)
      bootstrap
      alice_contract
      (Tez.of_mutez_exn 10_000_000L)
  in
  let* blk = Block.bake ~operation:op blk in
  let* op =
    Op.transaction (B blk) alice_contract bootstrap (Tez.of_mutez_exn 1_000L)
  in
  let* (_ : Block.t) = Block.bake ~operation:op blk in
  return_unit

(* A self-call to a keyring entrypoint whose fee empties its source
   applies to the account, which stays allocated. *)
let test_keyring_call_whose_fee_empties_its_source () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let alice = Account.new_account ~algo:Signature.Ed25519 () in
  let alice_pkh = Implicit_account_repr.of_pkh alice.pkh in
  let alice_contract = Contract.Implicit alice_pkh in
  let* op =
    Op.transaction
      (B blk)
      bootstrap
      alice_contract
      (Tez.of_mutez_exn 100_000_000L)
  in
  let* blk = Block.bake ~operation:op blk in
  let* op = Op.revelation ~fee:Tez.zero (B blk) alice.pk in
  let* blk = Block.bake ~operation:op blk in
  let* blk = Authenticator_helpers.upgrade blk alice_contract in
  (* A key of the same scheme as the key of the account: the keyring
     keeps its size, so the call burns no storage. *)
  let bob = Account.new_account ~algo:Signature.Ed25519 () in
  let* keys_before =
    Authenticator_helpers.read_keyring (B blk) alice_contract
  in
  let* fee = Context.Contract.balance (B blk) alice_contract in
  let* blk =
    Authenticator_helpers.set_keys
      ~fee
      ~keys:[("default", bob.pk)]
      blk
      alice_contract
  in
  let* () = Assert.balance_is ~loc:__LOC__ (B blk) alice_contract Tez.zero in
  let* is_allocated = allocated blk alice_contract in
  let* () = Assert.equal_bool ~loc:__LOC__ is_allocated true in
  let* keys = Authenticator_helpers.read_keyring (B blk) alice_contract in
  Assert.equal
    ~loc:__LOC__
    (List.equal (fun (n, k) (n', k') ->
         String.equal n n' && Signature.Public_key.equal k k'))
    "the keyring is set"
    (Format.pp_print_list (fun ppf (n, k) ->
         Format.fprintf ppf "%s: %a" n Signature.Public_key.pp k))
    keys
    (* The rescue key is kept: only the default key changes. *)
    (List.map
       (fun (name, key) ->
         if String.equal name "default" then (name, bob.pk) else (name, key))
       keys_before)

(* A named-key signature signs the chain: made for another chain, it is
   refused. *)
let test_named_key_signature_is_bound_to_the_chain () =
  let open Lwt_result_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* contents =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one;
           parameters = Script.unit_parameter;
           destination = receiver;
           entrypoint = Entrypoint.default;
         })
  in
  let sign chain_id =
    Op.sign
      ~chain_id
      ~key_name:"default"
      (B blk)
      account.sk
      (Context.branch (B blk))
      contents
  in
  let other_chain = Chain_id.of_b58check_exn "NetXdQprcVkpaWU" in
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (Chain_id.equal other_chain Chain_id.zero)
      false
  in
  let* inc = Incremental.begin_construction blk in
  let* op = sign other_chain in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error Operation.Invalid_signature :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      op
  in
  let* op = sign Chain_id.zero in
  let* (_ : Incremental.t) = Incremental.validate_operation inc op in
  return_unit

(* Only the account itself calls the entrypoints which change its keyring:
   the call of another account, stateful or not, fails, and the keyring is
   unchanged. *)
let test_admin_entrypoints_require_a_self_call () =
  let open Lwt_result_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  let replacement = Account.new_account ~algo:Signature.Ed25519 () in
  let calls =
    [
      ( "set_keys",
        Authenticator_helpers.keyring_storage [("default", replacement.pk)] );
      ( "add_key",
        Expr.from_string
          (Format.asprintf
             {|Pair "new" "%s"|}
             (Signature.Public_key.to_b58check replacement.pk)) );
      ("remove_key", Expr.from_string {|"default"|});
    ]
  in
  let check blk =
    List.iter_es
      (fun (entrypoint, parameters) ->
        let* op =
          Op.transaction
            ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
            ~parameters:(Script.lazy_expr parameters)
            (B blk)
            other
            contract
            Tez.zero
        in
        let* inc = Incremental.begin_construction blk in
        let* inc =
          Incremental.add_operation
            ~expect_apply_failure:(function
              | Environment.Ecoproto_error (Authenticator.Admin_not_self_call _)
                :: _ ->
                  return_unit
              | errs ->
                  failwith
                    "%s: unexpected errors: %a"
                    entrypoint
                    Error_monad.pp_print_trace
                    errs)
            inc
            op
        in
        let* keyring' = Authenticator_helpers.read_keyring (I inc) contract in
        Assert.equal_bool
          ~loc:__LOC__
          (List.equal
             (fun (n1, k1) (n2, k2) ->
               String.equal n1 n2 && Signature.Public_key.equal k1 k2)
             keyring
             keyring')
          true)
      calls
  in
  let* () = check blk in
  let* blk = Authenticator_helpers.upgrade blk other in
  check blk

let tests =
  [
    Tztest.tztest
      "a named-key signature is bound to the chain"
      `Quick
      test_named_key_signature_is_bound_to_the_chain;
    Tztest.tztest
      "the keyring entrypoints require a self call"
      `Quick
      test_admin_entrypoints_require_a_self_call;
    Tztest.tztest
      "an emptied stateful account stays allocated"
      `Quick
      test_emptied_stateful_account_stays_allocated;
    Tztest.tztest
      "a keyring call whose fee empties its source keeps it allocated"
      `Quick
      test_keyring_call_whose_fee_empties_its_source;
    Tztest.tztest
      "a lack of gas for the keyring of a plain signature is a Branch error"
      `Quick
      test_keyring_access_gas_is_branch;
    Tztest.tztest
      "non-default-key takeover: %set_keys rotates default to attacker, then \
       Signature_alone validates"
      `Quick
      test_subkey_takeover_via_set_keys_then_legacy_signing;
    Tztest.tztest
      "plain signatures of the address key until the default key is rotated"
      `Quick
      test_plain_signature_of_address_key;
    Tztest.tztest
      "operations are bound to the authenticator they were signed against"
      `Quick
      test_authenticator_hash;
    Tztest.tztest "a keyring has a default key" `Quick test_default_key_required;
    Tztest.tztest
      "voting operations accept named-key signatures by any keyring key"
      `Quick
      test_voting_named_key_signature;
    Tztest.tztest
      "plain votes of upgraded delegates while default is the address key"
      `Quick
      test_voting_plain_signature_of_upgraded_delegate;
    Tztest.tztest
      "voting signatures of delegates which are not stateful"
      `Quick
      test_voting_signature_of_plain_delegate;
    Tztest.tztest
      "an unsigned vote simulates"
      `Quick
      test_unsigned_vote_simulation;
    Tztest.tztest
      "an unsigned operation of a stateful account is refused"
      `Quick
      test_unsigned_operation_of_stateful_account;
    Tztest.tztest
      "a simulation is charged the gas of the key it names"
      `Quick
      test_simulation_charged_named_key;
    Tztest.tztest
      "keyring key names are distinct"
      `Quick
      test_duplicate_key_names;
    Tztest.tztest "the name of the key is signed" `Quick test_key_name_is_signed;
    Tztest.tztest
      "the read of the manager key is charged its keys"
      `Quick
      test_manager_key_read_charges_keys;
    Tztest.tztest
      "a named-key signature prefix has a single encoding"
      `Quick
      test_for_auth_prefix_is_canonical;
    Tztest.tztest
      "a plain batch costs as before stateful accounts"
      `Quick
      test_plain_batch_costs_as_before;
    Tztest.tztest
      "the legacy path costs as a plain account"
      `Quick
      test_legacy_path_costs_as_plain;
    Tztest.tztest
      "an unsigned simulation of a legacy wallet"
      `Quick
      test_legacy_wallet_unsigned_simulation;
    Tztest.tztest
      "a named-key signature is charged its keyring and hash"
      `Quick
      test_named_key_charged_path;
    Tztest.tztest
      "removing an unknown key fails, reporting no contract"
      `Quick
      test_remove_unknown_key;
    Tztest.tztest
      "the view rejects a non-printable key name"
      `Quick
      test_view_rejects_non_printable_key_name;
    Tztest.tztest
      "a keyring update is charged its hash"
      `Quick
      test_keyring_update_charges_hash;
    Tztest.tztest
      "the signature gas covers the signed suffix"
      `Quick
      test_signature_gas_covers_suffix;
    Tztest.tztest
      "a self-delegation is charged the read of the keyring"
      `Quick
      test_self_delegation_charges_keyring_read;
    Tztest.tztest
      "the authorization of a stateful account charges the read of its hash"
      `Quick
      test_authorization_charges_hash_read;
    Tztest.tztest
      "a named-key signature has a single encoding"
      `Quick
      test_for_auth_encoding_is_canonical;
    Tztest.tztest
      "a delegate votes with a post-quantum default key"
      `Quick
      test_voting_with_pq_default_key;
  ]

let () =
  Alcotest_lwt.run
    ~__FILE__
    Protocol.name
    [("stateful accounts: keyring keys", tests)]
  |> Lwt_main.run
