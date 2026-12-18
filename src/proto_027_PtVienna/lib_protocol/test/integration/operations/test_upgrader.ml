(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Protocol (upgrader)
    Invocation: dune exec src/proto_027_PtVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_upgrader.ml
    Subject:    The upgrader, the native contract which an implicit account
                calls to upgrade to a stateful account: installation of the
                keyring and of the rescue key, storage burn, gas, the
                SENDER = SOURCE rule, its failures, the batch rules
                (last in its batch),
                [Init_account] reserved to tza accounts, and its RPCs (also
                through the services [Contract_services.S] exports).
*)

open Protocol
open Alpha_context

let pkh_of = function
  | Contract.Implicit pkh -> pkh
  | Originated _ -> Stdlib.failwith "expected an implicit account"

let expect_error ~loc predicate errs =
  let open Lwt_result_syntax in
  if List.exists predicate errs then return_unit
  else failwith "%s: unexpected errors:@,%a" loc Error_monad.pp_print_trace errs

(* [op] is valid, but fails at application with an error satisfying
   [predicate]. *)
let expect_apply_error ~loc predicate blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(expect_error ~loc predicate)
      inc
      op
  in
  return_unit

let expect_validate_error ~loc predicate blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(expect_error ~loc predicate)
      inc
      op
  in
  return_unit

let is_stateful blk contract =
  let open Lwt_result_wrap_syntax in
  let* ctxt = Context.get_alpha_ctxt (B blk) in
  let*@ installed =
    Internal_for_authenticator_contract.is_installed ctxt (pkh_of contract)
  in
  return installed

(* The result of the single transaction of [receipts]. *)
let transaction_result receipts =
  List.find_map
    (function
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
                               {paid_storage_size_diff; consumed_gas; _}));
                     _;
                   });
          } ->
          Some (paid_storage_size_diff, consumed_gas)
      | _ -> None)
    receipts
  |> WithExceptions.Option.get ~loc:__LOC__

(* Calling the upgrader installs the keyring, with the rescue key; the
   account burns its storage, as the [Init_account] of a tza account does,
   and pays the gas of the checks. Then, it signs with its keyring. *)
let test_upgrade () =
  let open Lwt_result_wrap_syntax in
  let* blk, (contract, receiver) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let source = pkh_of contract in
  let* key = Context.Contract.manager (B blk) contract in
  let rescue_key = Authenticator_helpers.rescue_account () in
  let* balance_before = Context.Contract.balance (B blk) contract in
  let fee = Tez.of_mutez_exn 1_000_000L in
  let* op =
    Authenticator_helpers.upgrade_operation ~fee ~rescue_key (B blk) contract
  in
  (* Baked by [receiver]: the balance of [contract] only changes by the
     operation. *)
  let* blk, (_, receipts) =
    Block.bake_with_metadata
      ~policy:(By_account (Context.Contract.pkh receiver))
      ~operation:op
      blk
  in
  let* () =
    let* stateful = is_stateful blk contract in
    Assert.equal_bool ~loc:__LOC__ stateful true
  in
  (* The keyring holds exactly the revealed key of the account and the
     rescue key. *)
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (List.equal
         (fun (n1, k1) (n2, k2) ->
           String.equal n1 n2 && Signature.Public_key.equal k1 k2)
         keyring
         [("default", key.pk); ("rescue_key", rescue_key.pk)])
      true
  in
  let* ctxt = Context.get_alpha_ctxt (B blk) in
  let rescue_pk = rescue_key.pk in
  (* The storage of the keyring, burned from the account: the size
     [Init_account] burns. *)
  let paid_storage_size_diff, consumed_gas = transaction_result receipts in
  let raw = Internal_for_tests.to_raw ctxt in
  let*@ keyring_size =
    Storage.Authenticator.Used_storage_space.find raw source
  in
  let keyring_size = WithExceptions.Option.get ~loc:__LOC__ keyring_size in
  let expected_size = keyring_size in
  let* () =
    Assert.equal
      ~loc:__LOC__
      Z.equal
      "paid storage"
      Z.pp_print
      paid_storage_size_diff
      expected_size
  in
  let cost_per_byte = Constants.cost_per_byte ctxt in
  let*?@ burn = Tez.(cost_per_byte *? Z.to_int64 expected_size) in
  let*?@ spent = Tez.(fee +? burn) in
  let*?@ expected_balance = Tez.(balance_before -? spent) in
  let* () = Assert.balance_is ~loc:__LOC__ (B blk) contract expected_balance in
  (* The gas of the proof of the rescue key and of the acknowledgment. *)
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (Result.is_ok
         (Gas.consume_from
            consumed_gas
            Gas.(
              Operation_costs.check_keyring_proof_cost
                ~source
                ~public_key:rescue_pk
              +@ Michelson_v1_gas.Cost_of.Interpreter.check_signature
                   key.pk
                   (Upgrader.acknowledgment_bytes
                      ~chain_id:Chain_id.zero
                      source
                      rescue_pk))))
      true
  in
  (* The account signs with its keyring. *)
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
  let* op = Op.sign (B blk) key.sk (Context.branch (B blk)) contents in
  let* (_ : Block.t) = Block.bake ~operation:op blk in
  return_unit

(* A contract which calls the upgrader with its own parameter: the
   upgrader sees it as its sender. *)
let intermediate_script =
  {|
parameter (pair address (pair key (pair signature signature)));
storage unit;
code { CAR; UNPAIR;
       CONTRACT %upgrade (pair key (pair signature signature));
       IF_NONE { PUSH string "no upgrader"; FAILWITH } {};
       PUSH mutez 0; DIG 2; TRANSFER_TOKENS;
       NIL operation; SWAP; CONS; UNIT; SWAP; PAIR }
|}

(* An account calling a contract (which may be malicious) is never
   upgraded by it: the upgrader requires SENDER = SOURCE. *)
let test_sender_is_source () =
  let open Lwt_result_wrap_syntax in
  let* blk, (contract, baker) = Context.init2 ~consensus_threshold_size:0 () in
  let* intermediate, _script, blk =
    Contract_helpers.originate_contract_from_string
      ~script:intermediate_script
      ~storage:"Unit"
      ~source_contract:contract
      ~baker:(Context.Contract.pkh baker)
      blk
  in
  let* upgrader = Authenticator_helpers.upgrader_hash (B blk) in
  let* account = Context.Contract.manager (B blk) contract in
  (* Even with the acknowledgment of the account. *)
  let parameter =
    Authenticator_helpers.upgrade_parameter
      ~sk:account.sk
      (Authenticator_helpers.rescue_account ())
      (pkh_of contract)
  in
  let parameter =
    let open Environment.Micheline in
    strip_locations
      (Prim
         ( 0,
           Michelson_v1_primitives.D_Pair,
           [
             Bytes
               ( 0,
                 Data_encoding.Binary.to_bytes_exn
                   Contract.encoding
                   (Contract.Originated upgrader) );
             root parameter;
           ],
           [] ))
  in
  let* op =
    Op.transaction
      ~parameters:(Script.lazy_expr parameter)
      (B blk)
      contract
      intermediate
      Tez.zero
  in
  let* () =
    expect_apply_error
      ~loc:__LOC__
      (function
        | Environment.Ecoproto_error (Upgrader.Not_direct_call _) -> true
        | _ -> false)
      blk
      op
  in
  let* stateful = is_stateful blk contract in
  Assert.equal_bool ~loc:__LOC__ stateful false

let is_upgrader_error predicate = function
  | Environment.Ecoproto_error e -> predicate e
  | _ -> false

(* The failures of the upgrader, at application. *)
let test_failures () =
  let open Lwt_result_wrap_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  (* [op] fails at application, and its effects are rolled back: in the
     context after its application, [contract] is not stateful and has no
     rescue key. *)
  let reject ?(blk = blk) ~loc predicate op =
    let* inc = Incremental.begin_construction blk in
    let* inc =
      Incremental.add_operation
        ~expect_apply_failure:(expect_error ~loc (is_upgrader_error predicate))
        inc
        op
    in
    let ctxt = Incremental.alpha_ctxt inc in
    let*@ stateful =
      Internal_for_authenticator_contract.is_installed ctxt (pkh_of contract)
    in
    let* () = Assert.equal_bool ~loc stateful false in
    let*@ rescue = Rescue_key.find ctxt (pkh_of contract) in
    Assert.equal_bool ~loc (Option.is_none rescue) true
  in
  (* Tez sent to the upgrader. *)
  let* op =
    Authenticator_helpers.upgrade_operation
      ~amount:Tez.one_mutez
      (B blk)
      contract
  in
  let* () =
    reject
      ~loc:__LOC__
      (function Upgrader.Non_zero_amount _ -> true | _ -> false)
      op
  in
  (* Invalid acknowledgments: by another key, for another account, for another
     chain, for another rescue key. *)
  let* account = Context.Contract.manager (B blk) contract in
  let* other_account = Context.Contract.manager (B blk) other in
  let rescue_key = Authenticator_helpers.rescue_account () in
  let invalid_acknowledgment ~loc acknowledgment =
    let* op =
      Authenticator_helpers.upgrade_operation
        ~rescue_key
        ~acknowledgment
        (B blk)
        contract
    in
    reject
      ~loc
      (function
        | Upgrader.Invalid_acknowledgment_signature _ -> true | _ -> false)
      op
  in
  let* () =
    invalid_acknowledgment
      ~loc:__LOC__
      (Authenticator_helpers.acknowledgment
         other_account.sk
         rescue_key.pk
         (pkh_of contract))
  in
  let* () =
    invalid_acknowledgment
      ~loc:__LOC__
      (Authenticator_helpers.acknowledgment
         account.sk
         rescue_key.pk
         (pkh_of other))
  in
  let* () =
    invalid_acknowledgment
      ~loc:__LOC__
      (Authenticator_helpers.acknowledgment
         ~chain_id:(Chain_id.hash_string ["another chain"])
         account.sk
         rescue_key.pk
         (pkh_of contract))
  in
  let* () =
    invalid_acknowledgment
      ~loc:__LOC__
      (Authenticator_helpers.acknowledgment
         account.sk
         (Authenticator_helpers.rescue_account ~seed:(Bytes.make 32 'd') ()).pk
         (pkh_of contract))
  in
  (* The valid acknowledgment of the same call passes. *)
  let* op =
    Authenticator_helpers.upgrade_operation ~rescue_key (B blk) contract
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.add_operation inc op in
  (* A proof of possession for another account. *)
  let* op =
    Authenticator_helpers.upgrade_operation
      ~rescue_key
      ~rescue_proof:
        (Authenticator_helpers.keyring_proof ~source:(pkh_of other) rescue_key)
      (B blk)
      contract
  in
  let* () =
    reject
      ~loc:__LOC__
      (function
        | Script_interpreter_errors.Reject (_, expr, _) -> (
            match Environment.Micheline.root expr with
            | String (_, s) ->
                String.equal s "authenticator: invalid_keyring_proof"
            | _ -> false)
        | _ -> false)
      op
  in
  (* A rescue key which is not an SLH-DSA key. *)
  let* op =
    Authenticator_helpers.upgrade_operation
      ~rescue_key:(Account.new_account ~algo:Signature.Ed25519 ())
      (B blk)
      contract
  in
  let* () =
    reject
      ~loc:__LOC__
      (function
        | Contract_manager_storage.Invalid_rescue_key_scheme -> true
        | _ -> false)
      op
  in
  (* Two accounts can share a rescue key. *)
  let* blk = Authenticator_helpers.upgrade ~rescue_key blk other in
  let* op =
    Authenticator_helpers.upgrade_operation ~rescue_key (B blk) contract
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.add_operation inc op in
  (* An account stateful already. *)
  let* op = Authenticator_helpers.upgrade_operation (B blk) other in
  let* () =
    expect_apply_error
      ~loc:__LOC__
      (is_upgrader_error (function
        | Upgrader.Already_stateful _ -> true
        | _ -> false))
      blk
      op
  in
  return_unit

(* A tza account, stateful from its creation, cannot call the upgrader. *)
let test_tza_source () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let keys = Authenticator_helpers.with_rescue_key [("default", account.pk)] in
  let storage = Authenticator_helpers.keyring_storage keys in
  let salt = Bytes.of_string "upgrader-tza" in
  let tza =
    Implicit_account_repr.hash_tza
      [
        Script_expr_hash.to_bytes Authenticator_repr.keyring_code_hash;
        Data_encoding.Binary.to_bytes_exn Script.expr_encoding storage;
        salt;
      ]
  in
  let* op =
    Op.transaction
      (B blk)
      bootstrap
      (Contract.Implicit tza)
      (Tez.of_mutez_exn 50_000_000L)
  in
  let* blk = Block.bake ~operation:op blk in
  let* contents =
    Authenticator_helpers.init_account_contents
      ~initial_storage:storage
      ~salt
      (B blk)
      ~source:tza
      ~keys
  in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* blk = Block.bake ~operation:op blk in
  let* upgrader = Authenticator_helpers.upgrader_hash (B blk) in
  let* counter = Context.Contract.counter (B blk) (Contract.Implicit tza) in
  let call =
    Contents_list
      (Single
         (Manager_operation
            {
              source = tza;
              fee = Tez.of_mutez_exn 1_000_000L;
              counter = Manager_counter.succ counter;
              operation =
                Transaction
                  {
                    amount = Tez.zero;
                    parameters =
                      Script.lazy_expr
                        (Authenticator_helpers.upgrade_parameter
                           ~sk:account.sk
                           (Authenticator_helpers.rescue_account ())
                           tza);
                    entrypoint = Entrypoint.of_string_strict_exn "upgrade";
                    destination = Contract.Originated upgrader;
                  };
              gas_limit = Gas.Arith.integral_of_int_exn 100_000;
              storage_limit = Z.of_int 10_000;
            }))
  in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) call in
  expect_apply_error
    ~loc:__LOC__
    (is_upgrader_error (function Upgrader.Tza_source _ -> true | _ -> false))
    blk
    op

let is_not_last = function
  | Environment.Ecoproto_error
      (Validate_errors.Manager.Upgrader_call_not_last _) ->
      true
  | _ -> false

(* The call to the upgrader is the last operation of its batch. *)
let test_last_in_batch () =
  let open Lwt_result_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let* upgrade = Authenticator_helpers.upgrade_operation (B blk) contract in
  let* transfer = Op.transaction (B blk) contract other Tez.one_mutez in
  let* op =
    Op.batch_operations
      ~recompute_counters:true
      ~source:contract
      (B blk)
      [upgrade; transfer]
  in
  let* () = expect_validate_error ~loc:__LOC__ is_not_last blk op in
  (* Last, it is valid. *)
  let* op =
    Op.batch_operations
      ~recompute_counters:true
      ~source:contract
      (B blk)
      [transfer; upgrade]
  in
  let* blk = Block.bake ~operation:op blk in
  let* stateful = is_stateful blk contract in
  Assert.equal_bool ~loc:__LOC__ stateful true

(* A reveal and an upgrade in one batch: if the upgrade fails at
   application, the reveal is backtracked, the fees are taken and the
   counters are used, and the account can retry. *)
let test_failed_upgrade_receipt () =
  let open Lwt_result_syntax in
  let* blk, (_contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let fresh = Account.new_account () in
  let fresh_contract = Contract.of_pkh fresh.pkh in
  let* op =
    Op.transaction (B blk) other fresh_contract (Tez_helpers.of_int 100)
  in
  let* blk = Block.bake ~operation:op blk in
  let* balance = Context.Contract.balance (B blk) fresh_contract in
  let* counter = Context.Contract.counter (B blk) fresh_contract in
  let fee = Tez.one_mutez in
  let rescue_key = Authenticator_helpers.rescue_account () in
  let* op =
    Authenticator_helpers.upgrade_operation
      ~force_reveal:true
      ~fee
      ~rescue_key
      (B blk)
      fresh_contract
  in
  let (Operation_data {contents; _}) = op.protocol_data in
  let* signer = Context.Contract.manager (B blk) other in
  let* wrong_signature =
    Op.sign (B blk) signer.sk op.shell.branch (Contents_list contents)
  in
  let* () =
    expect_validate_error
      ~loc:__LOC__
      (is_upgrader_error (function
        | Operation.Invalid_signature -> true
        | _ -> false))
      blk
      wrong_signature
  in
  let* op =
    Authenticator_helpers.upgrade_operation
      ~force_reveal:true
      ~fee
      ~rescue_key
      ~acknowledgment:
        (Authenticator_helpers.acknowledgment
           fresh.sk
           rescue_key.pk
           (pkh_of other))
      (B blk)
      fresh_contract
  in
  let* inc = Incremental.begin_construction blk in
  let* inc, receipt =
    Incremental.add_operation_with_metadata
      ~expect_apply_failure:
        (expect_error
           ~loc:__LOC__
           (is_upgrader_error (function
             | Upgrader.Invalid_acknowledgment_signature _ -> true
             | _ -> false)))
      inc
      op
  in
  let* () =
    match receipt with
    | Apply_results.Operation_metadata
        {
          contents =
            Cons_result
              ( Manager_operation_result
                  {operation_result = Backtracked (_, None); _},
                Single_result
                  (Manager_operation_result {operation_result = Failed _; _}) );
        } ->
        return_unit
    | _ -> failwith "Expected the reveal to backtrack and the upgrade to fail"
  in
  let* () =
    Assert.balance_was_debited ~loc:__LOC__ (I inc) fresh_contract balance fee
  in
  let* after = Context.Contract.counter (I inc) fresh_contract in
  let* () =
    Assert.is_true
      ~loc:__LOC__
      Manager_counter.(equal after (succ (succ counter)))
  in
  let* revealed =
    Context.Contract.is_manager_key_revealed (I inc) fresh_contract
  in
  let* () = Assert.equal_bool ~loc:__LOC__ revealed false in
  let* blk = Incremental.finalize_block inc in
  let* installed = is_stateful blk fresh_contract in
  let* () = Assert.equal_bool ~loc:__LOC__ installed false in
  (* The same account can retry with a valid acknowledgment and fresh
     counters. *)
  let* op =
    Authenticator_helpers.upgrade_operation
      ~force_reveal:true
      ~rescue_key
      (B blk)
      fresh_contract
  in
  let* blk = Block.bake ~operation:op blk in
  let* stateful = is_stateful blk fresh_contract in
  Assert.equal_bool ~loc:__LOC__ stateful true

let test_init_account_requires_tza () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* account = Context.Contract.manager (B blk) contract in
  let* contents =
    Authenticator_helpers.init_account_contents
      (B blk)
      ~source:(pkh_of contract)
      ~keys:[("default", account.pk)]
  in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  expect_validate_error
    ~loc:__LOC__
    (function
      | Environment.Ecoproto_error
          (Validate_errors.Manager.Init_account_requires_tza _) ->
          true
      | _ -> false)
    blk
    op

(* The RPCs expose the address of the upgrader, its [%upgrade] entrypoint
   and its type. *)
let test_rpcs () =
  let open Lwt_result_syntax in
  let* blk, _contract = Context.init1 ~consensus_threshold_size:0 () in
  let* upgrader = Authenticator_helpers.upgrader_hash (B blk) in
  let* rpc_upgrader =
    Plugin.Contract_services.upgrader_contract_hash Block.rpc_ctxt blk
  in
  let* () =
    Assert.equal
      ~loc:__LOC__
      Contract_hash.equal
      "upgrader address"
      Contract_hash.pp
      rpc_upgrader
      upgrader
  in
  (* The script RPC shows the annotated parameter type. *)
  let* script = Plugin.Contract_services.script Block.rpc_ctxt blk upgrader in
  let code =
    WithExceptions.Option.get
      ~loc:__LOC__
      (Data_encoding.force_decode script.code)
  in
  let json =
    Data_encoding.Json.(to_string (construct Script.expr_encoding code))
  in
  let* () =
    List.iter_es
      (fun annot ->
        Assert.equal_bool
          ~loc:__LOC__
          (let n = String.length annot in
           let rec mem i =
             i + n <= String.length json
             && (String.equal (String.sub json i n) annot || mem (i + 1))
           in
           mem 0)
          true)
      ["%upgrade"; "%rescue_key"; "%rescue_proof"; "%acknowledgment"]
  in
  let* _unreachable, entrypoints =
    Plugin.Contract_services.list_entrypoints
      Block.rpc_ctxt
      blk
      upgrader
      ~normalize_types:false
  in
  (* The type of the root, named [%upgrade]. *)
  let expected =
    let open Environment.Micheline in
    match
      root
        (Expr.from_string
           "pair (key %rescue_key) (pair (signature %rescue_proof) (signature \
            %acknowledgment))")
    with
    | Prim (loc, prim, args, annots) ->
        strip_locations (Prim (loc, prim, args, "%upgrade" :: annots))
    | _ -> assert false
  in
  let strip e = Environment.Micheline.(strip_locations (root e)) in
  match entrypoints with
  | [("upgrade", ty)] ->
      let json e =
        Data_encoding.Json.(to_string (construct Script.expr_encoding e))
      in
      Assert.equal
        ~loc:__LOC__
        String.equal
        "type of %upgrade"
        Format.pp_print_string
        (json (strip ty))
        (json (strip expected))
  | _ ->
      failwith
        "unexpected entrypoints: %a"
        (Format.pp_print_list Format.pp_print_string)
        (List.map fst entrypoints)

(* The services of the upgrader and of stateful accounts which
   [Contract_services.S] exports (and other nodes, such as the Tezos X node,
   import): the address of the upgrader, the rescue key of an account, and
   the hash of its authenticator, called through the exported services. *)
let test_exported_services () =
  let open Lwt_result_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let* key = Context.Contract.manager (B blk) contract in
  let rescue_key = Authenticator_helpers.rescue_account () in
  let rescue_key_of blk contract =
    Environment.RPC_context.make_call1
      Plugin.Contract_services.S.rescue_key
      Block.rpc_ctxt
      blk
      contract
      ()
      ()
  in
  let rescue_opt =
    Assert.equal
      (Option.equal Signature.Public_key.equal)
      "rescue key"
      (Format.pp_print_option Signature.Public_key.pp)
  in
  let authenticator_hash blk contract =
    Environment.RPC_context.make_call1
      Plugin.Contract_services.S.authenticator_hash
      Block.rpc_ctxt
      blk
      contract
      ()
      ()
  in
  let hash_opt =
    Assert.equal
      (Option.equal Authenticator_repr.Hash.equal)
      "authenticator hash"
      (Format.pp_print_option Authenticator_repr.Hash.pp)
  in
  (* Before the upgrade: no authenticator, no rescue key. *)
  let* hash = authenticator_hash blk contract in
  let* () = hash_opt ~loc:__LOC__ hash None in
  let* rescue = rescue_key_of blk contract in
  let* () = rescue_opt ~loc:__LOC__ rescue None in
  let* upgrader =
    Environment.RPC_context.make_call0
      Plugin.Contract_services.S.upgrader_contract_hash
      Block.rpc_ctxt
      blk
      ()
      ()
  in
  let* () =
    Assert.equal
      ~loc:__LOC__
      Contract_hash.equal
      "upgrader address"
      Contract_hash.pp
      upgrader
      Contract.upgrader_contract_hash
  in
  let* blk = Authenticator_helpers.upgrade ~rescue_key blk contract in
  (* After: the hash of the keyring of the account, which holds its
     revealed key and its rescue key. *)
  let* hash = authenticator_hash blk contract in
  let expected =
    Authenticator_repr.Hash.of_keyring
      ~storage:
        (Upgrader.keyring_storage_expr
           [
             (Authenticator_repr.default_key_name, key.pk);
             (Authenticator_repr.rescue_key_name, rescue_key.pk);
           ])
  in
  let* () = hash_opt ~loc:__LOC__ hash (Some expected) in
  let* rescue = rescue_key_of blk contract in
  let* () = rescue_opt ~loc:__LOC__ rescue (Some rescue_key.pk) in
  let* hash = authenticator_hash blk other in
  let* () = hash_opt ~loc:__LOC__ hash None in
  let* rescue = rescue_key_of blk other in
  rescue_opt ~loc:__LOC__ rescue None

(* The fixed address of the upgrader decodes, and re-encodes to the same
   string. *)
let test_address () =
  let open Lwt_result_syntax in
  let address = "KT1UpgradeToStatefuLAccountNow2YZN5k" in
  let* () =
    Assert.equal
      ~loc:__LOC__
      String.equal
      "upgrader address"
      Format.pp_print_string
      (Contract_hash.to_b58check Contract.upgrader_contract_hash)
      address
  in
  match Contract_hash.of_b58check_opt address with
  | Some hash ->
      Assert.equal
        ~loc:__LOC__
        String.equal
        "round trip"
        Format.pp_print_string
        (Contract_hash.to_b58check hash)
        address
  | None -> failwith "%s does not decode" address

(* An account whose key is not revealed cannot call the upgrader alone,
   but can reveal its key and call it in the same batch: the upgrader
   installs the revealed key. *)
let test_unrevealed () =
  let open Lwt_result_syntax in
  let* blk, funder = Context.init1 ~consensus_threshold_size:0 () in
  let fresh = Account.new_account () in
  let fresh_contract = Contract.of_pkh fresh.pkh in
  let* op =
    Op.transaction (B blk) funder fresh_contract (Tez_helpers.of_int 100)
  in
  let* blk = Block.bake ~operation:op blk in
  let* op = Authenticator_helpers.upgrade_operation (B blk) fresh_contract in
  let* inc = Incremental.begin_construction blk in
  let*! res = Incremental.validate_operation inc op in
  let* () =
    match res with
    | Ok _ -> failwith "an unrevealed account upgraded"
    | Error _ -> return_unit
  in
  let* op =
    Authenticator_helpers.upgrade_operation
      ~force_reveal:true
      (B blk)
      fresh_contract
  in
  let* blk = Block.bake ~operation:op blk in
  let* keyring = Authenticator_helpers.read_keyring (B blk) fresh_contract in
  Assert.equal_bool
    ~loc:__LOC__
    (match keyring with
    | [("default", pk); ("rescue_key", rescue)] ->
        Signature.Public_key.equal pk fresh.pk
        && Signature.Public_key.equal
             rescue
             (Authenticator_helpers.rescue_key ())
    | _ -> false)
    true

(* [contents] signed with a plain signature by [sk]. *)
let sign_plain blk sk (Contents_list contents) =
  let branch = Context.branch (B blk) in
  let bytes =
    Data_encoding.Binary.to_bytes_exn
      Operation.unsigned_encoding
      ({branch}, Contents_list contents)
  in
  let signature =
    Signature.sign ~watermark:Signature.Generic_operation sk bytes
  in
  Operation.pack
    {
      shell = {branch};
      protocol_data = {contents; signature = Some (Signature_alone signature)};
    }

let is_named_key_required = function
  | Environment.Ecoproto_error
      (Validate_errors.Manager.Keyring_change_requires_named_key_signature _) ->
      true
  | _ -> false

(* A stateful account changes its keys (its keyring, with its rescue key,
   or, for a delegate, its consensus or companion key) only with a named-key
   signature: a plain signature, as made by wallets which do not know
   stateful accounts (and which a phishing dapp could have sign such a
   call), is rejected at validation, even when the signature is not
   checked. Plain-signed transfers are still valid. (A consensus key set
   by an attacker would sign the consensus operations of the delegate, and
   could have it slashed, whatever the later rotations of its keyring.) *)
let test_keyring_change_requires_named_key () =
  let open Lwt_result_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* account = Context.Contract.manager (B blk) contract in
  let attacker = Account.new_account () in
  let self_call entrypoint parameter =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.zero;
           parameters = Script.lazy_expr (Expr.from_string parameter);
           destination = contract;
           entrypoint = Entrypoint.of_string_strict_exn entrypoint;
         })
  in
  let attacker_b58 = Signature.Public_key.to_b58check attacker.pk in
  let* proof =
    Authenticator_helpers.proof_of_key
      ~source:(Implicit_account_repr.of_pkh (Context.Contract.pkh contract))
      attacker.pk
  in
  let* set_keys =
    self_call
      "set_keys"
      (Format.sprintf "{Pair \"default\" \"%s\" %s}" attacker_b58 proof)
  in
  let* add_key =
    self_call
      "add_key"
      (Format.sprintf "Pair \"a\" \"%s\" %s" attacker_b58 proof)
  in
  let* remove_key = self_call "remove_key" "\"default\"" in
  let* update_consensus_key =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Update_consensus_key
         {
           public_key = attacker.pk;
           proof =
             Some
               (Op.consensus_key_proof
                  ~delegate:(pkh_of contract)
                  attacker.sk
                  attacker.pk);
           kind = Consensus;
         })
  in
  let* update_companion_key =
    let companion = Account.new_account ~algo:Signature.Bls () in
    let proof =
      Some
        (Op.consensus_key_proof
           ~delegate:(pkh_of contract)
           companion.sk
           companion.pk)
    in
    Op.manager_operation
      ~source:contract
      (B blk)
      (Update_consensus_key {public_key = companion.pk; proof; kind = Companion})
  in
  let* () =
    List.iter_es
      (fun contents ->
        let op = sign_plain blk account.sk contents in
        let* () =
          expect_validate_error ~loc:__LOC__ is_named_key_required blk op
        in
        let* inc = Incremental.begin_construction blk in
        let* (_ : Incremental.t) =
          Incremental.validate_operation
            ~check_signature:false
            ~expect_failure:(expect_error ~loc:__LOC__ is_named_key_required)
            inc
            op
        in
        (* With a named-key signature, the same operation is valid. *)
        let* op =
          Op.sign
            ~key_name:"default"
            (B blk)
            account.sk
            (Context.branch (B blk))
            contents
        in
        let* inc = Incremental.begin_construction blk in
        let* (_ : Incremental.t) = Incremental.validate_operation inc op in
        return_unit)
      [
        set_keys; add_key; remove_key; update_consensus_key; update_companion_key;
      ]
  in
  (* A plain-signed transfer is valid. *)
  let* transfer =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one_mutez;
           parameters = Script.unit_parameter;
           destination = other;
           entrypoint = Entrypoint.default;
         })
  in
  let* (_ : Block.t) =
    Block.bake ~operation:(sign_plain blk account.sk transfer) blk
  in
  return_unit

(* A standalone [Init_account] of an implicit account is told that it
   requires a tza source, before any other rule (its missing rescue key). *)
let test_standalone_init_account () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* account = Context.Contract.manager (B blk) contract in
  let* init_account =
    Authenticator_helpers.init_account_operation
      ~source:(Implicit_account_repr.of_pkh account.pkh)
      (Authenticator_helpers.keyring_storage [("default", account.pk)])
      ~salt:Bytes.empty
  in
  let* op = Op.manager_operation ~source:contract (B blk) init_account in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) op in
  expect_validate_error
    ~loc:__LOC__
    (function
      | Environment.Ecoproto_error
          (Validate_errors.Manager.Init_account_requires_tza _) ->
          true
      | _ -> false)
    blk
    op

(* No bootstrap contract can take the address of the upgrader: the
   activation fails. *)
let test_address_collision () =
  let open Lwt_result_syntax in
  let*! res =
    Context.init1
      ~bootstrap_contracts:
        [
          Parameters.
            {
              delegate = None;
              amount = Tez.zero;
              script = Op.dummy_script;
              hash = Some Contract.upgrader_contract_hash;
            };
        ]
      ()
  in
  match res with
  | Ok _ -> failwith "a bootstrap contract took the address of the upgrader"
  | Error _ -> return_unit

let tests =
  [
    Tztest.tztest
      "standalone Init_account of an implicit account"
      `Quick
      test_standalone_init_account;
    Tztest.tztest
      "the address of the upgrader is reserved"
      `Quick
      test_address_collision;
    Tztest.tztest "unrevealed account" `Quick test_unrevealed;
    Tztest.tztest
      "keyring changes require a named-key signature"
      `Quick
      test_keyring_change_requires_named_key;
    Tztest.tztest "the address of the upgrader" `Quick test_address;
    Tztest.tztest
      "the upgrader installs the keyring, with the rescue key"
      `Quick
      test_upgrade;
    Tztest.tztest
      "the upgrader requires SENDER = SOURCE"
      `Quick
      test_sender_is_source;
    Tztest.tztest "failures of the upgrader" `Quick test_failures;
    Tztest.tztest
      "a failed upgrade backtracks its reveal"
      `Quick
      test_failed_upgrade_receipt;
    Tztest.tztest "a tza account cannot be upgraded" `Quick test_tza_source;
    Tztest.tztest
      "the call to the upgrader is last in its batch"
      `Quick
      test_last_in_batch;
    Tztest.tztest
      "Init_account requires a tza source"
      `Quick
      test_init_account_requires_tza;
    Tztest.tztest "RPCs of the upgrader" `Quick test_rpcs;
    Tztest.tztest
      "the exported services of stateful accounts"
      `Quick
      test_exported_services;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("upgrader", tests)] |> Lwt_main.run
