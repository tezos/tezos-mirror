(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Protocol (tza account triage)
    Invocation:   dune exec src/proto_027_PtVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_tza_triage.ml
    Subject:      tza accounts: pre-funding a fresh tza address, the
                  [Init_account] commit flow (validation checks,
                  installation of the keyring at apply, operations
                  authorized by the keyring), and the operations which
                  tza accounts cannot emit. *)

open Protocol

(* The nonces of the test helpers: [Alpha_context] shadows [Nonce]. *)
module Registered_nonces = Nonce
open Alpha_context

let tza_account =
  Implicit_account_repr.hash_tza
    [Bytes.of_string "test-template"; Bytes.of_string "test-salt"]

(* Pre-funding: a plain transfer to a never-seen tza address must
   allocate the account (balance + counter, no [Manager] slot) and
   succeed. *)
let test_prefund_tza_address () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let tza_contract = Contract.Implicit tza_account in
  let amount = Tez.of_mutez_exn 5_000_000L in
  let* op = Op.transaction (B blk) bootstrap tza_contract amount in
  let* blk = Block.bake ~operation:op blk in
  Assert.balance_is ~loc:__LOC__ (B blk) tza_contract amount

(* A manager operation sourced at a tza account is rejected at
   validation with [Tza_account_not_initialized] when no
   [Init_account] is in the batch, even if the account holds a
   balance. *)
let test_tza_source_rejected () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let tza_contract = Contract.Implicit tza_account in
  (* Pre-fund so the rejection cannot be a trivial empty-account one. *)
  let* op =
    Op.transaction (B blk) bootstrap tza_contract (Tez.of_mutez_exn 5_000_000L)
  in
  let* blk = Block.bake ~operation:op blk in
  let* counter = Context.Contract.counter (B blk) tza_contract in
  let contents =
    Single
      (Manager_operation
         {
           source = tza_account;
           fee = Tez.one_mutez;
           counter = Manager_counter.succ counter;
           operation =
             Transaction
               {
                 amount = Tez.one_mutez;
                 parameters = Script.unit_parameter;
                 entrypoint = Entrypoint.default;
                 destination = bootstrap;
               };
           gas_limit = Gas.Arith.integral_of_int_exn 30_000;
           storage_limit = Z.zero;
         })
  in
  let op =
    Op.pack_operation (B blk) (Some (Signature_alone Signature.zero)) contents
  in
  let* i = Incremental.begin_construction blk in
  let*! res = Incremental.add_operation i op in
  Assert.proto_error ~loc:__LOC__ res (function
    | Authenticator_contract.Tza_account_not_initialized source ->
        Implicit_account_repr.equal source tza_account
    | _ -> false)

(* --- Init_account flow ------------------------------------------ *)

let authenticator_code_hash = Authenticator_repr.keyring_code_hash

(* Optimized-form keyring storage: { Pair "<name>" 0x<pk-bytes> }, with
   the rescue key which every keyring holds. *)
let initial_storage_expr ?(readable = false) keys =
  let keys = Authenticator_helpers.with_rescue_key keys in
  let open Environment.Micheline in
  let loc = 0 in
  let entries =
    List.map
      (fun (name, (pk : Signature.public_key)) ->
        let pk_value =
          if readable then String (loc, Signature.Public_key.to_b58check pk)
          else
            Bytes
              ( loc,
                Data_encoding.Binary.to_bytes_exn
                  Signature.Public_key.encoding
                  pk )
        in
        Prim
          ( loc,
            Michelson_v1_primitives.D_Pair,
            [String (loc, name); pk_value],
            [] ))
      keys
  in
  strip_locations (Seq (loc, entries))

let tza_of ~storage_expr ~salt =
  let storage_bytes =
    Data_encoding.Binary.to_bytes_exn Script.expr_encoding storage_expr
  in
  Implicit_account_repr.hash_tza
    [Script_expr_hash.to_bytes authenticator_code_hash; storage_bytes; salt]

(* An [Init_account] committing [storage_expr]. *)
let init_account_contents ~blk ~source ~storage_expr ~salt =
  Authenticator_helpers.init_account_contents
    ~initial_storage:storage_expr
    ~salt
    (B blk)
    ~source
    ~keys:[]

let prefund blk bootstrap dest =
  let open Lwt_result_wrap_syntax in
  let* op =
    Op.transaction
      (B blk)
      bootstrap
      (Contract.Implicit dest)
      (Tez.of_mutez_exn 50_000_000L)
  in
  Block.bake ~operation:op blk

(* Happy path: pre-fund the counterfactual address, commit it with an
   [Init_account] signed by the keyring's "default" key, then operate
   the account through its keyring. *)
let test_init_account_flow () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "flow-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* blk = Block.bake ~operation:op blk in
  (* The install burned the authenticator's storage from the account's
     own balance, on top of the fee. *)
  let* balance_after =
    Context.Contract.balance (B blk) (Contract.Implicit tza)
  in
  let*?@ prefund_minus_fee =
    Tez.(of_mutez_exn 50_000_000L -? of_mutez_exn 1_000_000L)
  in
  let* () =
    Assert.lt
      ~loc:__LOC__
      Tez.compare
      "expected the install burn to debit the account beyond the fee"
      Tez.pp
      balance_after
      prefund_minus_fee
  in
  (* The authenticator is installed at the tza address. *)
  let* alpha_ctxt = Context.get_alpha_ctxt (B blk) in
  let*@ installed =
    Internal_for_authenticator_contract.is_installed alpha_ctxt tza
  in
  let* () =
    if installed then return_unit
    else failwith "expected the tza account to be initialized after apply"
  in
  (* Its manager key is the [default] key of its keyring. *)
  let*@ manager_key = Contract.get_manager_key alpha_ctxt tza in
  let* () =
    if Signature.Public_key.equal manager_key account.pk then return_unit
    else failwith "expected the manager key of a tza account to be its key"
  in
  (* The account now operates through its keyring: a plain transfer
     signed by the same key is accepted. Built by hand: the [Op] helpers
     resolve signers through the pkh-bound account table. *)
  let* counter = Context.Contract.counter (B blk) (Contract.Implicit tza) in
  let transfer =
    Single
      (Manager_operation
         {
           source = tza;
           fee = Tez.of_mutez_exn 1_000_000L;
           counter = Manager_counter.succ counter;
           operation =
             Transaction
               {
                 amount = Tez.of_mutez_exn 1_000_000L;
                 parameters = Script.unit_parameter;
                 entrypoint = Entrypoint.default;
                 destination = bootstrap;
               };
           gas_limit = Gas.Arith.integral_of_int_exn 100_000;
           storage_limit = Z.zero;
         })
  in
  let* op =
    Op.sign (B blk) account.sk (Context.branch (B blk)) (Contents_list transfer)
  in
  let* blk = Block.bake ~operation:op blk in
  (* Admin self-call: %add_key, through the protocol's
     sender == destination gate, to the keyring. *)
  let extra = Account.new_account () in
  let* counter = Context.Contract.counter (B blk) (Contract.Implicit tza) in
  let* proof = Authenticator_helpers.proof_of_possession ~source:tza extra.pk in
  let parameters =
    Script.lazy_expr
      (Authenticator_helpers.keyring_entry_parameter ("extra", extra.pk, proof))
  in
  let add_key =
    Single
      (Manager_operation
         {
           source = tza;
           fee = Tez.of_mutez_exn 1_000_000L;
           counter = Manager_counter.succ counter;
           operation =
             Transaction
               {
                 amount = Tez.zero;
                 parameters;
                 entrypoint = Entrypoint.of_string_strict_exn "add_key";
                 destination = Contract.Implicit tza;
               };
           gas_limit = Gas.Arith.integral_of_int_exn 100_000;
           storage_limit = Z.of_int 1_000;
         })
  in
  let* op =
    Op.sign (B blk) account.sk (Context.branch (B blk)) (Contents_list add_key)
  in
  let* (_blk : Block.t) = Block.bake ~operation:op blk in
  return_unit

(* The source must equal the address derived from the payload. *)
let test_init_account_address_mismatch () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "mismatch-salt" in
  let wrong_tza = tza_of ~storage_expr ~salt:(Bytes.of_string "another-salt") in
  let* blk = prefund blk bootstrap wrong_tza in
  let* contents =
    init_account_contents ~blk ~source:wrong_tza ~storage_expr ~salt
  in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* i = Incremental.begin_construction blk in
  let*! res = Incremental.add_operation i op in
  Assert.proto_error ~loc:__LOC__ res (function
    | Validate_errors.Manager.Init_account_address_mismatch _ -> true
    | _ -> false)

(* An [Init_account] only creates tza accounts: an implicit account
   upgrades by calling the upgrader. *)
let test_init_account_with_pkh_source () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let src =
    match bootstrap with
    | Contract.Implicit src -> src
    | _ -> Stdlib.failwith "expected implicit bootstrap"
  in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "pkh-source-salt" in
  let* contents = init_account_contents ~blk ~source:src ~storage_expr ~salt in
  let* bootstrap_account =
    Account.find (Account.pkh_of_contract_exn bootstrap)
  in
  let* op =
    Op.sign (B blk) bootstrap_account.sk (Context.branch (B blk)) contents
  in
  let* i = Incremental.begin_construction blk in
  let*! res = Incremental.add_operation i op in
  Assert.proto_error ~loc:__LOC__ res (function
    | Validate_errors.Manager.Init_account_requires_tza _ -> true
    | _ -> false)

(* Readable-form storage is rejected even when the address was derived
   from those very bytes: the protocol only accepts the Optimized form,
   whose bytes the address commits to. *)
let test_init_account_readable_storage_rejected () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr =
    initial_storage_expr ~readable:true [("default", account.pk)]
  in
  let salt = Bytes.of_string "readable-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* i = Incremental.begin_construction blk in
  let*! res = Incremental.add_operation i op in
  Assert.proto_error ~loc:__LOC__ res (function
    | Authenticator.Invalid_initial_storage _ -> true
    | _ -> false)

(* The install's storage burn is bounded by the operation's
   storage_limit: a zero limit cannot pay for the authenticator
   bytes. *)
let test_init_account_storage_limit () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "limit-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents =
    Authenticator_helpers.init_account_contents
      ~initial_storage:storage_expr
      ~salt
      ~storage_limit:Z.zero
      (B blk)
      ~source:tza
      ~keys:[]
  in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* i = Incremental.begin_construction blk in
  let*! res = Incremental.add_operation i op in
  Assert.proto_error ~loc:__LOC__ res (function
    | Fees_storage.Operation_quota_exceeded -> true
    | _ -> false)

(* An account is committed at most once. *)
let test_init_account_already_initialized () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "twice-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* blk = Block.bake ~operation:op blk in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* i = Incremental.begin_construction blk in
  let*! res = Incremental.add_operation i op in
  Assert.proto_error ~loc:__LOC__ res (function
    | Validate_errors.Manager.Init_account_already_initialized _ -> true
    | _ -> false)

(* The batch of a new tza account is authenticated as any batch of a
   stateful account, by the keyring its [Init_account] commits instead of
   the stored one: its signature carries the hash of that keyring. The hash
   is compared even when the signature check is skipped. *)
let test_init_account_carries_keyring_hash () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "hash-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let committed = Authenticator_repr.Hash.of_keyring ~storage:storage_expr in
  let* () =
    let (Operation_data {signature; _}) = op.protocol_data in
    match signature with
    | Some (For_auth {authenticator_hash = hash; key_name; _})
      when Authenticator_repr.Hash.equal hash committed
           && String.equal key_name Authenticator_repr.default_key_name ->
        return_unit
    | _ -> failwith "expected a named-key signature with the committed hash"
  in
  let check signature ~expect =
    let* inc = Incremental.begin_construction blk in
    let* (_ : Incremental.t) =
      Incremental.validate_operation
        ~check_signature:false
        ~expect_failure:(function
          | Environment.Ecoproto_error err :: _ when expect err -> return_unit
          | errs ->
              failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
        inc
        (Op.set_op_signature op (Some signature))
    in
    return_unit
  in
  let check_mismatch =
    check ~expect:(function
      | Authenticator_contract.Authenticator_hash_mismatch
          {expected = Some expected; _} ->
          Authenticator_repr.Hash.equal expected committed
      | _ -> false)
  in
  (* A plain signature, even by its [default] key: a tza account has no
     address key. *)
  let* () = check_mismatch (Signature_alone Signature.zero) in
  (* The hash of another keyring. *)
  let* () =
    let other =
      Authenticator_repr.Hash.of_keyring
        ~storage:(initial_storage_expr [("other", account.pk)])
    in
    check_mismatch
      (For_auth
         {
           authenticator_hash = other;
           key_name = Authenticator_repr.default_key_name;
           signature = Signature.zero;
         })
  in
  let* blk = Block.bake ~operation:op blk in
  let* stored = Context.Contract.authenticator_hash (B blk) tza in
  match stored with
  | Some stored when Authenticator_repr.Hash.equal stored committed ->
      return_unit
  | _ -> failwith "the stored hash is not the hash carried by the Init_account"

(* The authorization of the batch of a new tza account charges the
   computation of the hash of the keyring its [Init_account] commits, as
   the authorization of a stateful account charges the read of its stored
   keyring, besides the signature check. *)
let test_init_account_authorization_charges_hash () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "gas-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* ctxt = Context.get_alpha_ctxt (B blk) in
  let (Operation_data protocol_data) = op.protocol_data in
  match protocol_data.contents with
  | Single (Manager_operation _) as contents ->
      let op : _ Kind.manager operation =
        {shell = op.shell; protocol_data = {protocol_data with contents}}
      in
      let*@ cost = Authenticator_helpers.sig_check_cost ctxt tza op in
      let extra_signed_bytes =
        match op.protocol_data.signature with
        | Some (For_auth {key_name; _}) ->
            Operation.for_auth_signed_suffix_length ~key_name
        | Some (Signature_alone _) | None -> 0
      in
      let storage_bytes =
        Data_encoding.Binary.to_bytes_exn Script.expr_encoding storage_expr
      in
      let expected =
        Gas.(
          Michelson_v1_gas.Cost_of.Interpreter.blake2b storage_bytes
          +@ Operation_costs.check_signature_cost
               ~extra_signed_bytes
               (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key
                  account.pk)
               op)
      in
      Assert.equal_int
        ~loc:__LOC__
        (Saturation_repr.to_int cost)
        (Saturation_repr.to_int expected)
  | _ -> failwith "expected a manager operation"

(* --- Roles of tza accounts (Signature_policy) --------------------- *)

let same_role r role =
  String.equal
    (Signature_policy.account_role_name r)
    (Signature_policy.account_role_name role)

(* [forbidden_tza ~role errs] holds iff [errs] refuses a tza account in
   [role]. *)
let forbidden_tza ~role errs =
  List.exists
    (function
      | Environment.Ecoproto_error
          (Signature_policy.Forbidden_tza_account {role = r; _}) ->
          same_role r role
      | _ -> false)
    errs

(* Expects the validation of an operation to fail with exactly
   [Forbidden_tza_account] for [role]. *)
let expect_forbidden_tza ~role errs =
  let open Lwt_result_syntax in
  match errs with
  | [
   Environment.Ecoproto_error
     (Signature_policy.Forbidden_tza_account {role = r; _});
  ]
    when same_role r role ->
      return_unit
  | errs -> failwith "unexpected errors: %a" Error_monad.pp_print_trace errs

let validation_fails ~loc ~role blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(fun errs ->
        Lwt.map
          (Result.map_error (fun trace ->
               TzTrace.cons (error_of_fmt "at %s" loc) trace))
          (expect_forbidden_tza ~role errs))
      inc
      op
  in
  return_unit

(* Expects the application of an operation to fail, with
   [Forbidden_tza_account] for [role] in its trace. *)
let application_fails ~role blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(fun errs ->
        if forbidden_tza ~role errs then return_unit
        else failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      op
  in
  return_unit

(* An initialized tza account, whose keyring holds the key [account]
   under the name "default". *)
let init_tza blk bootstrap ~salt =
  let open Lwt_result_wrap_syntax in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string salt in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* blk = Block.bake ~operation:op blk in
  return (blk, tza, account)

(* The manager operation [operation] of the tza account [tza], signed by
   the key [account] of its keyring. *)
let tza_operation blk ~tza ~(account : Account.t)
    (Manager operation : packed_manager_operation) =
  let open Lwt_result_wrap_syntax in
  let* counter = Context.Contract.counter (B blk) (Contract.Implicit tza) in
  Op.sign
    (B blk)
    account.sk
    (Context.branch (B blk))
    (Contents_list
       (Single
          (Manager_operation
             {
               source = tza;
               fee = Tez.of_mutez_exn 1_000_000L;
               counter = Manager_counter.succ counter;
               operation;
               gas_limit = Gas.Arith.integral_of_int_exn 100_000;
               storage_limit = Z.of_int 1_000;
             })))

(* Smart rollup stakers, DAL publishers and zk rollup accounts are public
   key hashes: an initialized tza account originates no smart rollup,
   publishes no commitment, plays no refutation game, and emits no DAL or
   zk rollup operation. *)
let test_tza_rollup_source_rejected () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* blk, rollup = Test_sc_rollup.sc_originate blk bootstrap in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"rollup-salt" in
  let bootstrap_pkh = Context.Contract.pkh bootstrap in
  let* commitment = Test_sc_rollup.dummy_commitment (B blk) rollup in
  let refutation =
    Sc_rollup.Game.Start
      {
        player_commitment_hash = Sc_rollup.Commitment.Hash.zero;
        opponent_commitment_hash = Sc_rollup.Commitment.Hash.zero;
      }
  in
  let rollup_ops : (string * packed_manager_operation) list =
    [
      ( "originate",
        Manager
          (Sc_rollup_originate
             {
               kind = Sc_rollup.Kind.Example_arith;
               boot_sector = "";
               parameters_ty = Script.lazy_expr (Expr.from_string "unit");
               whitelist = None;
             }) );
      ("publish", Manager (Sc_rollup_publish {rollup; commitment}));
      ( "refute",
        Manager
          (Sc_rollup_refute {rollup; opponent = bootstrap_pkh; refutation}) );
    ]
  in
  let* () =
    List.iter_es
      (fun (name, operation) ->
        let* op = tza_operation blk ~tza ~account operation in
        validation_fails
          ~loc:(__LOC__ ^ name)
          ~role:Signature_policy.Smart_rollup_account
          blk
          op)
      rollup_ops
  in
  let* op =
    tza_operation
      blk
      ~tza
      ~account
      (Manager
         (Dal_publish_commitment
            {
              slot_index = Dal.Slot_index.zero;
              commitment = Dal.Slot.Commitment.zero;
              commitment_proof = Dal.Slot.Commitment_proof.zero;
            }))
  in
  let* () =
    validation_fails ~loc:__LOC__ ~role:Signature_policy.Dal_publisher blk op
  in
  let* op =
    tza_operation
      blk
      ~tza
      ~account
      (Manager
         (Zk_rollup_publish
            {
              zk_rollup =
                Zk_rollup.Address.of_b58check_exn
                  "epx18RJJqrYuJQqhB636BWvukU3XBNQGbtm8C";
              ops = [];
            }))
  in
  validation_fails ~loc:__LOC__ ~role:Signature_policy.Zk_rollup_account blk op

(* Applies the manager operation [operation] of the tza account [tza] in
   a block on top of [blk]: fails unless the operation is applied. *)
let apply_tza_operation blk ~tza ~account operation =
  let open Lwt_result_syntax in
  let* op = tza_operation blk ~tza ~account operation in
  let* inc = Incremental.begin_construction blk in
  let* inc = Incremental.add_operation inc op in
  Incremental.finalize_block inc

(* The inbox of the block built on top of [blk] in which [add_messages]
   alone adds messages. *)
let inbox_with blk add_messages =
  let open Lwt_result_wrap_syntax in
  let* inc = Incremental.begin_construction blk in
  let*@ ctxt = add_messages (Incremental.alpha_ctxt inc) in
  let* blk = Incremental.finalize_block (Incremental.set_alpha_ctxt inc ctxt) in
  Context.Sc_rollup.inbox (B blk)

let assert_inbox ~loc ~before ~expected blk =
  let open Lwt_result_syntax in
  let* inbox = Context.Sc_rollup.inbox (B blk) in
  let* () =
    Assert.not_equal_with_encoding ~loc Sc_rollup.Inbox.encoding before inbox
  in
  Assert.equal_with_encoding ~loc Sc_rollup.Inbox.encoding inbox expected

(* A call by [tza] of the entrypoint [entrypoint] of the contract of
   {!Test_sc_rollup_transfer}, which sends a message to [rollup]. *)
let message_to_rollup ~contract ~rollup ~entrypoint =
  Manager
    (Transaction
       {
         amount = Tez.zero;
         parameters =
           Script.lazy_expr
             (Expr.from_string
                (Format.sprintf "%S" (Sc_rollup.Address.to_b58check rollup)));
         entrypoint = Entrypoint.of_string_strict_exn entrypoint;
         destination = Contract.Originated contract;
       })

(* External messages name no account: a tza account adds messages to the
   inbox, the same messages as any other account. *)
let test_tza_add_messages () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"add-messages-salt" in
  let messages = ["hello"; "tza"] in
  let* before = Context.Sc_rollup.inbox (B blk) in
  let* expected =
    inbox_with blk (fun ctxt ->
        Sc_rollup.Inbox.add_external_messages ctxt messages)
  in
  let* blk =
    apply_tza_operation
      blk
      ~tza
      ~account
      (Manager (Sc_rollup_add_messages {messages}))
  in
  assert_inbox ~loc:__LOC__ ~before ~expected blk

(* A tza account calls a contract which sends a message to a smart
   rollup: the message is added to the inbox, and its source is the tza
   account. *)
let test_tza_message_to_rollup () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* contract, _script, blk =
    Test_sc_rollup_transfer.contract_originate blk bootstrap
  in
  let* blk, rollup =
    Test_sc_rollup.sc_originate blk bootstrap ~parameters_ty:"int"
  in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"message-salt" in
  let* before = Context.Sc_rollup.inbox (B blk) in
  let* expected =
    inbox_with blk (fun ctxt ->
        Sc_rollup.Inbox.add_deposit
          ctxt
          ~destination:rollup
          ~payload:(Expr.from_string "42")
          ~sender:contract
          ~source:tza)
  in
  (* The same message sent by the bootstrap account is another message:
     the source is part of it. *)
  let* from_bootstrap =
    inbox_with blk (fun ctxt ->
        Sc_rollup.Inbox.add_deposit
          ctxt
          ~destination:rollup
          ~payload:(Expr.from_string "42")
          ~sender:contract
          ~source:
            (Implicit_account_repr.of_pkh (Context.Contract.pkh bootstrap)))
  in
  let* () =
    Assert.not_equal_with_encoding
      ~loc:__LOC__
      Sc_rollup.Inbox.encoding
      expected
      from_bootstrap
  in
  let* blk =
    apply_tza_operation
      blk
      ~tza
      ~account
      (message_to_rollup ~contract ~rollup ~entrypoint:"transfer_int")
  in
  assert_inbox ~loc:__LOC__ ~before ~expected blk

(* The shape of a deposit to a rollup: a tza account calls a contract
   which sends tickets to a smart rollup. The inbox holds the deposit of
   the tickets, whose source is the tza account, and the rollup owns the
   tickets. *)
let test_tza_ticket_deposit_to_rollup () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* contract, _script, blk =
    Test_sc_rollup_transfer.contract_originate blk bootstrap
  in
  let* blk, rollup =
    Test_sc_rollup.sc_originate blk bootstrap ~parameters_ty:"ticket string"
  in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"deposit-salt" in
  let* before = Context.Sc_rollup.inbox (B blk) in
  (* The inbox changes in every block, deposit or not: the expected inbox
     is the one of a block built on the same predecessor, in which the
     deposit alone is added. Its payload is the ticket sent by the
     contract, as the interpreter unparses it: the ticketer, the contents
     and the amount. *)
  let payload =
    let open Tezos_micheline.Micheline in
    let ticketer =
      Data_encoding.Binary.to_bytes_exn
        Contract.encoding
        (Contract.Originated contract)
    in
    strip_locations
      (Prim
         ( (),
           Script.D_Pair,
           [
             Bytes ((), ticketer);
             Prim
               ( (),
                 Script.D_Pair,
                 [String ((), "G"); Int ((), Z.of_int 137)],
                 [] );
           ],
           [] ))
  in
  let* expected =
    inbox_with blk (fun ctxt ->
        Sc_rollup.Inbox.add_deposit
          ctxt
          ~destination:rollup
          ~payload
          ~sender:contract
          ~source:tza)
  in
  let* blk =
    apply_tza_operation
      blk
      ~tza
      ~account
      (message_to_rollup ~contract ~rollup ~entrypoint:"transfer_ticket")
  in
  let* () = assert_inbox ~loc:__LOC__ ~before ~expected blk in
  let* ticket_token =
    Ticket_helpers.string_ticket_token (Contract_hash.to_b58check contract) "G"
  in
  let* inc = Incremental.begin_construction blk in
  let ctxt = Incremental.alpha_ctxt inc in
  let*@ key_for_rollup, ctxt =
    Ticket_balance_key.of_ex_token
      ctxt
      ~owner:(Destination.Sc_rollup rollup)
      ticket_token
  in
  let*@ key_for_tza, ctxt =
    Ticket_balance_key.of_ex_token
      ctxt
      ~owner:(Destination.Contract (Implicit tza))
      ticket_token
  in
  let* () =
    Ticket_helpers.assert_balance ctxt ~loc:__LOC__ key_for_rollup (Some 137)
  in
  Ticket_helpers.assert_balance ctxt ~loc:__LOC__ key_for_tza None

(* The bytes of an inbox message whose source is a tza account, as a
   kernel reads them: the source takes 21 bytes, as a public key hash
   does, but its tag is 255, which is the tag of no public key hash. *)
let test_tza_source_of_inbox_message () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* contract, _script, blk =
    Test_sc_rollup_transfer.contract_originate blk bootstrap
  in
  let* blk, rollup =
    Test_sc_rollup.sc_originate blk bootstrap ~parameters_ty:"int"
  in
  let* _blk, tza, _account = init_tza blk bootstrap ~salt:"bytes-salt" in
  let message source =
    Sc_rollup.Inbox_message.(
      Internal
        (Transfer
           {
             payload = Expr.from_string "42";
             sender = contract;
             source;
             destination = rollup;
           }))
  in
  let serialize source =
    let*?@ serialized = Sc_rollup.Inbox_message.serialize (message source) in
    return (Sc_rollup.Inbox_message.unsafe_to_string serialized)
  in
  let* of_tza = serialize tza in
  let* of_pkh =
    serialize (Implicit_account_repr.of_pkh (Context.Contract.pkh bootstrap))
  in
  (* The source is followed by the destination only. *)
  let source_of bytes =
    let source_size = 21 in
    String.sub
      bytes
      (String.length bytes - Sc_rollup.Address.size - source_size)
      source_size
  in
  let* () =
    Assert.equal_int ~loc:__LOC__ (String.length of_tza) (String.length of_pkh)
  in
  let* () =
    Assert.equal_string
      ~loc:__LOC__
      (source_of of_tza)
      (Data_encoding.Binary.to_string_exn Implicit_account_repr.encoding tza)
  in
  let* () = Assert.equal_char ~loc:__LOC__ (source_of of_tza).[0] '\255' in
  (* The tag of a public key hash is that of its scheme, never 255. *)
  let* () =
    Assert.equal_string
      ~loc:__LOC__
      (source_of of_pkh)
      (Data_encoding.Binary.to_string_exn
         Signature.Public_key_hash.encoding
         (Context.Contract.pkh bootstrap))
  in
  let* () =
    Assert.is_true ~loc:__LOC__ (not (Char.equal (source_of of_pkh).[0] '\255'))
  in
  let*?@ deserialized =
    Sc_rollup.Inbox_message.(deserialize (unsafe_of_string of_tza))
  in
  Assert.equal_with_encoding
    ~loc:__LOC__
    Sc_rollup.Inbox_message.encoding
    deserialized
    (message tza)

(* Cementing a commitment and recovering the bond of a staker name no
   source: a tza account does both for a commitment that another account
   published. *)
let test_tza_cement_and_recover_bond () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* blk, rollup = Test_sc_rollup.sc_originate blk bootstrap in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"cement-salt" in
  let staker = Context.Contract.pkh bootstrap in
  let* commitment = Test_sc_rollup.dummy_commitment (B blk) rollup in
  let* blk =
    Test_sc_rollup.publish_commitment bootstrap rollup blk commitment
  in
  let* constants = Context.get_constants (B blk) in
  let* blk =
    Block.bake_n constants.parametric.sc_rollup.challenge_window_in_blocks blk
  in
  let* blk =
    apply_tza_operation blk ~tza ~account (Manager (Sc_rollup_cement {rollup}))
  in
  let* inc = Incremental.begin_construction blk in
  let*@ last_cemented, _level, _ctxt =
    Sc_rollup.Commitment.last_cemented_commitment_hash_with_level
      (Incremental.alpha_ctxt inc)
      rollup
  in
  let* () =
    Assert.equal_with_encoding
      ~loc:__LOC__
      Sc_rollup.Commitment.Hash.encoding
      last_cemented
      (Test_sc_rollup.hash_commitment commitment)
  in
  let* frozen_before = Context.Contract.frozen_bonds (B blk) bootstrap in
  let* blk =
    apply_tza_operation
      blk
      ~tza
      ~account
      (Manager (Sc_rollup_recover_bond {sc_rollup = rollup; staker}))
  in
  let* frozen_after = Context.Contract.frozen_bonds (B blk) bootstrap in
  let* () =
    Assert.equal_tez
      ~loc:__LOC__
      frozen_before
      constants.parametric.sc_rollup.stake_amount
  in
  Assert.equal_tez ~loc:__LOC__ frozen_after Tez.zero

(* The timeout of a refutation game and the execution of an outbox
   message name no source either: the validation accepts them from a tza
   account. (They need a game and an output proof to be applied.) *)
let test_tza_timeout_and_execute_outbox_message_validated () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Test_sc_rollup.context_init Context.T1 in
  let* blk, rollup = Test_sc_rollup.sc_originate blk bootstrap in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"timeout-salt" in
  List.iter_es
    (fun operation ->
      let* op = tza_operation blk ~tza ~account operation in
      let* inc = Incremental.begin_construction blk in
      let* (_ : Incremental.t) = Incremental.validate_operation inc op in
      return_unit)
    [
      Manager
        (Sc_rollup_timeout
           {
             rollup;
             stakers =
               Sc_rollup.Game.Index.make
                 (Context.Contract.pkh bootstrap)
                 (Account.new_account ()).pkh;
           });
      Manager
        (Sc_rollup_execute_outbox_message
           {
             rollup;
             cemented_commitment = Sc_rollup.Commitment.Hash.zero;
             output_proof = "";
           });
    ]

(* CLST tokens are held by implicit accounts which may hold them: a tza
   account cannot deposit tez into CLST. *)
let test_tza_clst_deposit_rejected () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let* blk, tza, account = init_tza blk bootstrap ~salt:"clst-salt" in
  let* alpha_ctxt = Context.get_alpha_ctxt (B blk) in
  let*@ clst_hash = Contract.get_clst_contract_hash alpha_ctxt in
  let* op =
    tza_operation
      blk
      ~tza
      ~account
      (Manager
         (Transaction
            {
              amount = Tez.one;
              parameters = Script.unit_parameter;
              entrypoint = Entrypoint.of_string_strict_exn "deposit";
              destination = Contract.Originated clst_hash;
            }))
  in
  application_fails ~role:Signature_policy.Clst_holder blk op

(* The keyring of the [Init_account] of a new tza account is decoded only
   if the operation can pay for its decoding: with too little gas, the
   operation is rejected for its gas before its keyring is looked at (here,
   an invalid keyring). *)
let test_tza_init_account_gas_checked_before_decoding () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let* constants = Context.get_constants (B blk) in
  let hard_gas_limit_per_operation =
    Gas.Arith.integral_to_z constants.parametric.hard_gas_limit_per_operation
    |> Z.to_int
  in
  let check ~salt ~storage_expr ~gas_limit ~expect =
    let tza = tza_of ~storage_expr ~salt in
    let* blk = prefund blk bootstrap tza in
    let* counter = Context.Contract.counter (B blk) (Contract.Implicit tza) in
    let manager_operation counter operation =
      Manager_operation
        {
          source = tza;
          fee = Tez.of_mutez_exn 1_000_000L;
          counter;
          operation;
          gas_limit = Gas.Arith.integral_of_int_exn gas_limit;
          storage_limit = Z.zero;
        }
    in
    let counter = Manager_counter.succ counter in
    let init_account =
      Single
        (manager_operation
           counter
           (Init_account
              {
                authenticator_code_hash;
                initial_keyring =
                  Script.lazy_expr
                    (Authenticator_helpers.initial_keyring_of_storage
                       storage_expr
                       [Signature.zero]);
                salt;
              }))
    in
    let* op =
      Op.sign
        (B blk)
        account.sk
        (Context.branch (B blk))
        (Contents_list init_account)
    in
    let* inc = Incremental.begin_construction blk in
    let* (_ : Incremental.t) =
      Incremental.validate_operation
        ~expect_failure:(fun errs ->
          (* The expected (permanent) error, before any error of the
             invalid keyring. *)
          if
            List.exists
              (function
                | Environment.Ecoproto_error err -> expect err | _ -> false)
              errs
          then return_unit
          else failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
        inc
        op
    in
    return_unit
  in
  (* Not enough gas to decode a large (invalid) storage. *)
  let* () =
    check
      ~salt:(Bytes.of_string "a")
      ~storage_expr:
        (Environment.Micheline.strip_locations
           (Environment.Micheline.String (0, String.make 10_000 'x')))
      ~gas_limit:1
      ~expect:(function
        | Validate_errors.Manager.Gas_quota_exceeded_init_deserialize -> true
        | _ -> false)
  in
  (* Enough gas to decode a keyring, not to check its keys: its (invalid)
     key is not decoded. *)
  let invalid_keyring =
    let open Environment.Micheline in
    strip_locations
      (Seq
         ( 0,
           [
             Prim
               ( 0,
                 Michelson_v1_primitives.D_Pair,
                 [String (0, "default"); Bytes (0, Bytes.make 33 '\255')],
                 [] );
           ] ))
  in
  let* () =
    check
      ~salt:(Bytes.of_string "b")
      ~storage_expr:invalid_keyring
      ~gas_limit:20
      ~expect:(function
      | Validate_errors.Manager.Insufficient_gas_for_manager -> true
      | _ -> false)
  in
  (* A gas limit above the limit of an operation. *)
  check
    ~salt:(Bytes.of_string "c")
    ~storage_expr:invalid_keyring
    ~gas_limit:(hard_gas_limit_per_operation + 1)
    ~expect:(function
    | Gas.Gas_limit_too_high -> true
    | _ -> false)

let test_for_auth_on_anonymous_operation_rejected () =
  let open Lwt_result_syntax in
  let* b, _contracts = Context.init_n ~consensus_threshold_size:0 5 () in
  let* csts = Context.get_constants (B b) in
  let blocks_per_commitment =
    Int32.to_int csts.parametric.blocks_per_commitment
  in
  let* pkh, _, _, _ = Block.get_next_baker b in
  let policy = Block.Excluding [pkh] in
  let* b = Block.bake_n ~policy (blocks_per_commitment - 2) b in
  let* b = Block.bake ~policy:(Block.By_account pkh) b in
  let*? level_commitment = Context.get_level (B b) in
  let* committed_hash = Context.get_seed_nonce_hash (B b) in
  let* b = Block.bake_until_cycle_end ~policy b in
  let revelation =
    Op.seed_nonce_revelation
      (B b)
      level_commitment
      (WithExceptions.Option.to_exn ~none:Not_found
      @@ Registered_nonces.get committed_hash)
  in
  let with_for_auth =
    Op.set_op_signature
      revelation
      (Some
         (For_auth
            {
              authenticator_hash = Bytes.make Authenticator_repr.Hash.size '\000';
              key_name = Authenticator_repr.default_key_name;
              signature = Signature.zero;
            }))
  in
  let* inc = Incremental.begin_construction b in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error Operation.Invalid_signature :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      with_for_auth
  in
  let* (_ : Incremental.t) = Incremental.validate_operation inc revelation in
  (* It cannot be decoded, in binary nor in JSON: no node receives it. *)
  let json = Data_encoding.Json.construct Operation.encoding with_for_auth in
  let* () =
    match Data_encoding.Json.destruct Operation.encoding json with
    | exception _ -> return_unit
    | _ -> failwith "a named-key signature on a revelation was decoded (JSON)"
  in
  let bytes =
    Data_encoding.Binary.to_bytes_exn Operation.encoding with_for_auth
  in
  let* () =
    match Data_encoding.Binary.of_bytes_opt Operation.encoding bytes with
    | None -> return_unit
    | Some _ -> failwith "a named-key signature on a revelation was decoded"
  in
  (* The mempool rejects it as well (it is checked before the contents). *)
  let ctxt = Incremental.alpha_ctxt inc in
  let predecessor_level =
    Level.from_raw ctxt (Raw_level.of_int32_exn b.header.shell.level)
  in
  let predecessor_round =
    match Fitness.from_raw b.header.shell.fitness with
    | Ok fitness -> Fitness.round fitness
    | Error _ -> Stdlib.failwith "invalid fitness"
  in
  let vs, mempool =
    Mempool_validation.init
      ctxt
      Chain_id.zero
      ~predecessor_level
      ~predecessor_round
      ~predecessor_hash:b.header.shell.predecessor
  in
  let*! res =
    Mempool_validation.add_operation
      vs
      mempool
      (Operation.hash_packed with_for_auth, with_for_auth)
  in
  match res with
  | Error (Mempool_validation.Validation_error trace)
    when List.exists
           (function
             | Environment.Ecoproto_error Operation.Invalid_signature -> true
             | _ -> false)
           (Environment.wrap_tztrace trace) ->
      return_unit
  | Error _ -> failwith "the mempool rejected the operation for another reason"
  | Ok _ ->
      failwith "the mempool accepted a named-key signature on a revelation"

(* A tza account has no address key: its operations always carry the hash
   of its authenticator, a plain signature (even by its default key) is
   refused. *)
let test_tza_plain_signature_rejected () =
  let open Lwt_result_wrap_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let storage_expr = initial_storage_expr [("default", account.pk)] in
  let salt = Bytes.of_string "plain-salt" in
  let tza = tza_of ~storage_expr ~salt in
  let* blk = prefund blk bootstrap tza in
  let* contents = init_account_contents ~blk ~source:tza ~storage_expr ~salt in
  let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
  let* blk = Block.bake ~operation:op blk in
  let* counter = Context.Contract.counter (B blk) (Contract.Implicit tza) in
  let transfer =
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
                    amount = Tez.of_mutez_exn 1_000_000L;
                    parameters = Script.unit_parameter;
                    entrypoint = Entrypoint.default;
                    destination = bootstrap;
                  };
              gas_limit = Gas.Arith.integral_of_int_exn 100_000;
              storage_limit = Z.zero;
            }))
  in
  let branch = Context.branch (B blk) in
  let plain : packed_operation =
    let (Contents_list contents) = transfer in
    let bytes =
      Data_encoding.Binary.to_bytes_exn
        Operation.unsigned_encoding
        ({branch}, transfer)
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
                      account.sk
                      bytes));
          };
    }
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(function
        | Environment.Ecoproto_error
            (Authenticator_contract.Authenticator_hash_mismatch _)
          :: _ ->
            return_unit
        | errs ->
            failwith "unexpected errors: %a" Error_monad.pp_print_trace errs)
      inc
      plain
  in
  return_unit

(* [expect_permanent ~id f] expects the first error of a validation to
   satisfy [f], and the error [id] to be registered as [Permanent]. *)
let expect_permanent ~id f errs =
  let open Lwt_result_syntax in
  match errs with
  | Environment.Ecoproto_error err :: _ when f err ->
      if
        List.exists
          (fun (info : Environment.Error_monad.error_info) ->
            String.ends_with ~suffix:("." ^ id) info.id
            && info.category = `Permanent)
          (Environment.Error_monad.get_registered_errors ())
      then return_unit
      else failwith "%s is not Permanent" id
  | errs -> failwith "unexpected errors: %a" Error_monad.pp_print_trace errs

(* A named-key signature carrying the hash of the keyring of its source,
   but naming a key absent from that keyring, is invalid on every branch:
   the hash fixes the keyring. *)
let test_unknown_key_name_under_matched_hash () =
  let open Lwt_result_wrap_syntax in
  let* blk, (source, destination) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* blk = Authenticator_helpers.upgrade blk source in
  let* op = Op.transaction (B blk) source destination Tez.one in
  let (Operation_data {signature; _}) = op.protocol_data in
  let hash =
    match signature with
    | Some (For_auth {authenticator_hash = hash; _}) -> hash
    | _ -> Stdlib.failwith "expected a named-key signature with its hash"
  in
  let op =
    Op.set_op_signature
      op
      (Some
         (For_auth
            {
              authenticator_hash = hash;
              key_name = "absent";
              signature = Signature.zero;
            }))
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~check_signature:false
      ~expect_failure:
        (expect_permanent
           ~id:"authenticator_contract.unknown_key_name"
           (function
          | Authenticator_contract.Unknown_key_name _ -> true
          | _ -> false))
      inc
      op
  in
  return_unit

let tests =
  [
    Tztest.tztest
      "an unknown key name under a matched hash is Permanent"
      `Quick
      test_unknown_key_name_under_matched_hash;
    Tztest.tztest
      "a plain signature of a tza account is rejected"
      `Quick
      test_tza_plain_signature_rejected;
    Tztest.tztest
      "a named-key signature on an anonymous operation is rejected"
      `Quick
      test_for_auth_on_anonymous_operation_rejected;
    Tztest.tztest
      "the gas of a tza Init_account is checked before decoding its keyring"
      `Quick
      test_tza_init_account_gas_checked_before_decoding;
    Tztest.tztest
      "tza pre-funding: transfer to a fresh tza address succeeds"
      `Quick
      test_prefund_tza_address;
    Tztest.tztest
      "tza source: uncommitted account rejected with \
       Tza_account_not_initialized"
      `Quick
      test_tza_source_rejected;
    Tztest.tztest
      "Init_account: full commit flow + post-install operation"
      `Quick
      test_init_account_flow;
    Tztest.tztest
      "Init_account: address mismatch rejected"
      `Quick
      test_init_account_address_mismatch;
    Tztest.tztest
      "Init_account: implicit (non-tza) source rejected"
      `Quick
      test_init_account_with_pkh_source;
    Tztest.tztest
      "Init_account: Readable-form storage rejected"
      `Quick
      test_init_account_readable_storage_rejected;
    Tztest.tztest
      "Init_account: double init rejected"
      `Quick
      test_init_account_already_initialized;
    Tztest.tztest
      "Init_account: storage burn bounded by storage_limit"
      `Quick
      test_init_account_storage_limit;
    Tztest.tztest
      "Init_account: the batch carries the hash of the committed keyring"
      `Quick
      test_init_account_carries_keyring_hash;
    Tztest.tztest
      "Init_account: the authorization charges the hash of the keyring"
      `Quick
      test_init_account_authorization_charges_hash;
    Tztest.tztest
      "tza rollup operations rejected"
      `Quick
      test_tza_rollup_source_rejected;
    Tztest.tztest
      "tza external messages are added to the inbox"
      `Quick
      test_tza_add_messages;
    Tztest.tztest
      "tza message to a rollup through a contract"
      `Quick
      test_tza_message_to_rollup;
    Tztest.tztest
      "tza ticket deposit to a rollup through a contract"
      `Quick
      test_tza_ticket_deposit_to_rollup;
    Tztest.tztest
      "the source of an inbox message may be a tza account"
      `Quick
      test_tza_source_of_inbox_message;
    Tztest.tztest
      "tza cements a commitment and recovers the bond of its staker"
      `Quick
      test_tza_cement_and_recover_bond;
    Tztest.tztest
      "tza timeout and outbox message execution pass validation"
      `Quick
      test_tza_timeout_and_execute_outbox_message_validated;
    Tztest.tztest
      "tza CLST deposit rejected"
      `Quick
      test_tza_clst_deposit_rejected;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("tza account triage", tests)]
  |> Lwt_main.run
