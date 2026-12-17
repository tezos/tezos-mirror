(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Protocol (rescue keys)
    Invocation: dune exec src/proto_027_PsVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_rescue_key.ml
    Subject:    The SLH-DSA rescue key of keyrings: installed by the
                upgrader and by [Init_account], required in every keyring,
                replaced with [%set_keys] only, never signing.
*)

open Protocol
open Alpha_context

let rescue_key_name = Authenticator_repr.rescue_key_name

let account_of = function
  | Contract.Implicit account -> account
  | Originated _ -> assert false

let expect_apply_error ~loc predicate errs =
  let open Lwt_result_syntax in
  if List.exists predicate errs then return_unit
  else failwith "%s: unexpected errors:@,%a" loc Error_monad.pp_print_trace errs

let is_missing_rescue_key = function
  | Environment.Ecoproto_error Contract_manager_storage.Missing_rescue_key ->
      true
  | _ -> false

let is_invalid_rescue_key_scheme = function
  | Environment.Ecoproto_error
      Contract_manager_storage.Invalid_rescue_key_scheme ->
      true
  | _ -> false

let is_rescue_key_cannot_sign = function
  | Environment.Ecoproto_error Authenticator_contract.Rescue_key_cannot_sign ->
      true
  | _ -> false

let is_reject reason = function
  | Environment.Ecoproto_error (Script_interpreter_errors.Reject (_, expr, _))
    -> (
      match Environment.Micheline.root expr with
      | String (_, s) -> String.equal s ("authenticator: " ^ reason)
      | _ -> false)
  | _ -> false

let upgrade = Authenticator_helpers.upgrade

let expect_validate_error ~loc predicate blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(expect_apply_error ~loc predicate)
      inc
      op
  in
  return_unit

let expect_apply_failure ~loc predicate blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(expect_apply_error ~loc predicate)
      inc
      op
  in
  return_unit

let rescue_key_of blk contract =
  let open Lwt_result_wrap_syntax in
  let* inc = Incremental.begin_construction blk in
  let*@ key =
    Rescue_key.find (Incremental.alpha_ctxt inc) (account_of contract)
  in
  return key

let check_rescue_key ~loc blk contract ~pk =
  let open Lwt_result_syntax in
  let* key = rescue_key_of blk contract in
  match key with
  | Some key when Signature.Public_key.equal key pk -> return_unit
  | Some _ -> failwith "%s: unexpected rescue key" loc
  | None -> failwith "%s: no rescue key" loc

let self_call blk contract entrypoint parameter =
  Op.transaction
    ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
    ~parameters:(Script.lazy_expr parameter)
    (B blk)
    contract
    contract
    Tez.zero

let set_keys_op blk contract keys =
  let open Lwt_result_syntax in
  let* entries =
    Authenticator_helpers.proven_keys ~source:(account_of contract) keys
  in
  self_call
    blk
    contract
    "set_keys"
    (Authenticator_helpers.keyring_parameter entries)

(* The upgrader installs the SLH-DSA rescue key next to the key of the
   account, and the getter of rescue keys reads it from the keyring. *)
let test_upgrade_installs_rescue_key () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* key = rescue_key_of blk contract in
  let* () = Assert.is_none ~loc:__LOC__ ~pp:Signature.Public_key.pp key in
  let rescue =
    Authenticator_helpers.rescue_account ~seed:(Bytes.make 32 'e') ()
  in
  let* blk = upgrade ~rescue_key:rescue blk contract in
  let* account = Context.Contract.manager (B blk) contract in
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (List.equal
         (fun (n, k) (n', k') ->
           String.equal n n' && Signature.Public_key.equal k k')
         keyring
         [("default", account.pk); (rescue_key_name, rescue.pk)])
      true
  in
  check_rescue_key ~loc:__LOC__ blk contract ~pk:rescue.pk

(* The upgrader refuses a rescue key which is not an SLH-DSA key, and a
   rescue key without a valid proof of possession for the account. *)
let test_upgrade_checks_rescue_key () =
  let open Lwt_result_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let not_slhdsa = Account.new_account ~algo:Signature.Ed25519 () in
  let* op =
    Authenticator_helpers.upgrade_operation
      ~rescue_key:not_slhdsa
      (B blk)
      contract
  in
  let* () =
    expect_apply_failure ~loc:__LOC__ is_invalid_rescue_key_scheme blk op
  in
  let rescue = Authenticator_helpers.rescue_account () in
  (* A proof for another account. *)
  let proof =
    Authenticator_helpers.keyring_proof ~source:(account_of other) rescue
  in
  let* op =
    Authenticator_helpers.upgrade_operation
      ~rescue_key:rescue
      ~rescue_proof:proof
      (B blk)
      contract
  in
  expect_apply_failure ~loc:__LOC__ (is_reject "invalid_keyring_proof") blk op

(* Every keyring holds an SLH-DSA key named [rescue_key]: [%set_keys] and
   [%remove_key] cannot drop it, nor replace it by another kind of key;
   [%set_keys] can replace it by another SLH-DSA key, with its proof. *)
let test_keyring_calls_keep_rescue_key () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = upgrade blk contract in
  let* account = Context.Contract.manager (B blk) contract in
  let* op = set_keys_op blk contract [("default", account.pk)] in
  let* () = expect_apply_failure ~loc:__LOC__ is_missing_rescue_key blk op in
  let not_slhdsa = Account.new_account ~algo:Signature.Ed25519 () in
  let* op =
    set_keys_op
      blk
      contract
      [("default", account.pk); (rescue_key_name, not_slhdsa.pk)]
  in
  let* () =
    expect_apply_failure ~loc:__LOC__ is_invalid_rescue_key_scheme blk op
  in
  let* op =
    self_call
      blk
      contract
      "remove_key"
      (Environment.Micheline.strip_locations (String (0, rescue_key_name)))
  in
  let* () = expect_apply_failure ~loc:__LOC__ is_missing_rescue_key blk op in
  let rescue =
    Authenticator_helpers.rescue_account ~seed:(Bytes.make 32 'n') ()
  in
  let* op =
    set_keys_op
      blk
      contract
      [("default", account.pk); (rescue_key_name, rescue.pk)]
  in
  let* blk = Block.bake ~operation:op blk in
  check_rescue_key ~loc:__LOC__ blk contract ~pk:rescue.pk

(* [Init_account] commits a keyring which holds an SLH-DSA rescue key. *)
let test_init_account_requires_rescue_key () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let account = Account.new_account () in
  let salt = Bytes.of_string "rescue" in
  let tza_of keys =
    Implicit_account_repr.hash_tza
      [
        Script_expr_hash.to_bytes Authenticator_repr.keyring_code_hash;
        Data_encoding.Binary.to_bytes_exn
          Script.expr_encoding
          (Authenticator_helpers.keyring_storage keys);
        salt;
      ]
  in
  let init blk keys =
    let tza = tza_of keys in
    let* op =
      Op.transaction
        (B blk)
        bootstrap
        (Contract.Implicit tza)
        (Tez_helpers.of_int 100)
    in
    let* blk = Block.bake ~operation:op blk in
    let* contents =
      Authenticator_helpers.init_account_contents
        ~salt
        (B blk)
        ~source:tza
        ~keys
    in
    let* op = Op.sign (B blk) account.sk (Context.branch (B blk)) contents in
    return (blk, tza, op)
  in
  let* blk', _, op = init blk [("default", account.pk)] in
  let* () = expect_validate_error ~loc:__LOC__ is_missing_rescue_key blk' op in
  let not_slhdsa = Account.new_account ~algo:Signature.Ed25519 () in
  let* blk', _, op =
    init blk [("default", account.pk); (rescue_key_name, not_slhdsa.pk)]
  in
  let* () =
    expect_validate_error ~loc:__LOC__ is_invalid_rescue_key_scheme blk' op
  in
  let keys = Authenticator_helpers.with_rescue_key [("default", account.pk)] in
  let* blk, tza, op = init blk keys in
  let* blk = Block.bake ~operation:op blk in
  check_rescue_key
    ~loc:__LOC__
    blk
    (Contract.Implicit tza)
    ~pk:(Authenticator_helpers.rescue_key ())

(* The rescue key never authorizes an operation: neither a manager
   operation nor a vote. *)
let test_rescue_key_cannot_sign () =
  let open Lwt_result_syntax in
  let* blk, (contract, other) = Context.init2 ~consensus_threshold_size:0 () in
  let rescue = Authenticator_helpers.rescue_account () in
  let* blk = upgrade ~rescue_key:rescue blk contract in
  let* contents =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.one;
           parameters = Script.unit_parameter;
           destination = other;
           entrypoint = Entrypoint.default;
         })
  in
  let* op =
    Op.sign
      ~key_name:rescue_key_name
      (B blk)
      rescue.sk
      (Context.branch (B blk))
      contents
  in
  let* () =
    expect_validate_error ~loc:__LOC__ is_rescue_key_cannot_sign blk op
  in
  (* Votes take the signing key from the keyring on their own path. *)
  let proposals ?sk ~key_name () =
    Op.proposals ?sk ~key_name (B blk) contract [Protocol_hash.zero]
  in
  let* op = proposals ~sk:rescue.sk ~key_name:rescue_key_name () in
  let* () =
    expect_validate_error ~loc:__LOC__ is_rescue_key_cannot_sign blk op
  in
  (* The same proposals, signed by [default], is valid. *)
  let* op = proposals ~key_name:"default" () in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) = Incremental.validate_operation inc op in
  return_unit

(* The [%authenticate_manager] view, which any contract may call, refuses
   an envelope naming [rescue_key], even with a valid signature by the
   rescue key. The same envelope naming [default], with a signature by the
   default key, is accepted. *)
let test_view_refuses_rescue_key () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let rescue = Authenticator_helpers.rescue_account () in
  let* blk = upgrade ~rescue_key:rescue blk contract in
  let* account = Context.Contract.manager (B blk) contract in
  let signed_bytes = Bytes.of_string "\000" in
  let envelope ~name sk =
    let signature = Signature.sign sk signed_bytes in
    let named_signature =
      Environment.Micheline.strip_locations
        (Environment.Micheline.Prim
           ( 0,
             Michelson_v1_primitives.D_Pair,
             [String (0, name); String (0, Signature.to_b58check signature)],
             [] ))
    in
    let (`Hex h) =
      Hex.of_bytes
        (Bytes.cat
           (Bytes.of_string "\002\005")
           (Data_encoding.Binary.to_bytes_exn
              Script.expr_encoding
              named_signature))
    in
    "0x" ^ h
  in
  let* inc = Incremental.begin_construction blk in
  let run envelope =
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
           envelope)
      ()
  in
  let*! res = run (envelope ~name:rescue_key_name rescue.sk) in
  let* () =
    match res with
    | Ok _ -> failwith "the view accepted a signature by the rescue key"
    | Error errs ->
        if List.exists (is_reject "rescue_key_cannot_sign") errs then
          return_unit
        else failwith "unexpected errors: %a" Error_monad.pp_print_trace errs
  in
  let* _ = run (envelope ~name:"default" account.sk) in
  return_unit

let tests =
  [
    Tztest.tztest
      "the upgrader installs the rescue key"
      `Quick
      test_upgrade_installs_rescue_key;
    Tztest.tztest
      "the upgrader checks the rescue key"
      `Quick
      test_upgrade_checks_rescue_key;
    Tztest.tztest
      "keyring calls keep an SLH-DSA rescue key"
      `Quick
      test_keyring_calls_keep_rescue_key;
    Tztest.tztest
      "Init_account requires an SLH-DSA rescue key"
      `Quick
      test_init_account_requires_rescue_key;
    Tztest.tztest
      "the rescue key cannot sign"
      `Quick
      test_rescue_key_cannot_sign;
    Tztest.tztest
      "the authenticate_manager view refuses the rescue key"
      `Quick
      test_view_refuses_rescue_key;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("rescue keys", tests)]
  |> Lwt_main.run
