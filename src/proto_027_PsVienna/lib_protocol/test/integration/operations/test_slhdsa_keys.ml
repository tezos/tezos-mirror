(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Protocol (SLH-DSA keys)
    Invocation: dune exec src/proto_027_PsVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_slhdsa_keys.ml
    Subject:    SLH-DSA keys (FIPS 205) may be used in Michelson
                ([CHECK_SIGNATURE]) but not as implicit accounts (tz6),
                consensus or companion keys (Signature_policy); the gas of
                their verification covers its worst case.
*)

open Protocol
open Alpha_context

let slhdsa_account () = Account.new_account ~algo:Slhdsa ()

let expect_forbidden ~scheme ~role = function
  | [
      Environment.Ecoproto_error
        (Signature_policy.Forbidden_signature_scheme {scheme = s; role = r});
    ]
    when Signature_policy.equal_scheme s scheme && r = role ->
      Lwt_result_syntax.return_unit
  | err ->
      failwith
        "Error trace:@,%a does not match Forbidden_signature_scheme"
        Error_monad.pp_print_trace
        err

(* A transfer to an SLH-DSA implicit account (tz6) is rejected. *)
let test_transfer_to_tz6 () =
  let open Lwt_result_syntax in
  let* blk, source = Context.init1 ~consensus_threshold_size:0 () in
  let account = slhdsa_account () in
  let destination =
    Contract.Implicit (Implicit_account_repr.of_pkh account.pkh)
  in
  let* operation =
    Op.transaction (B blk) source destination (Tez_helpers.of_int 10)
  in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_forbidden
           ~scheme:Signature_policy.Slhdsa
           ~role:Signature_policy.Implicit_account)
      inc
      operation
  in
  return_unit

(* The consensus key: refused. *)
let test_consensus_key () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let account = slhdsa_account () in
  let* operation = Op.update_consensus_key (B blk) contract account.pk in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_forbidden
           ~scheme:Signature_policy.Slhdsa
           ~role:Signature_policy.Consensus_key)
      inc
      operation
  in
  return_unit

(* SLH-DSA keys are refused in every role. *)
let test_policy () =
  List.iter_es
    (fun role ->
      Assert.equal_bool
        ~loc:__LOC__
        (Signature_policy.allowed Slhdsa role)
        false)
    Signature_policy.[Implicit_account; Delegate; Consensus_key; Companion_key]

let check_signature_script =
  {|{ parameter (pair key (pair signature bytes)) ;
      storage unit ;
      code { CAR ; UNPAIR ; DIP { UNPAIR } ; CHECK_SIGNATURE ; ASSERT ;
             UNIT ; NIL operation ; PAIR } }|}

let run_check_signature ctxt ~pk ~signature ~msg =
  let parameter =
    Format.asprintf
      "Pair %S (Pair %S 0x%s)"
      (Signature.Public_key.to_b58check pk)
      (Signature.to_b58check signature)
      Hex.(show (of_bytes msg))
  in
  Contract_helpers.run_script
    ctxt
    check_signature_script
    ~storage:"Unit"
    ~parameter
    ()

(* CHECK_SIGNATURE accepts SLH-DSA keys and signatures (readable forms:
   multipart Base58Check signatures), and rejects a signature of another
   message or under another key. *)
let test_check_signature () =
  let open Lwt_result_wrap_syntax in
  let* blk, _ = Context.init1 ~consensus_threshold_size:0 () in
  let* inc = Incremental.begin_construction blk in
  let ctxt = Incremental.alpha_ctxt inc in
  let account = slhdsa_account () and other = slhdsa_account () in
  let msg = Bytes.of_string "post-quantum Tezos" in
  let signature = Signature.sign account.sk msg in
  let* (_ : _ * _) = run_check_signature ctxt ~pk:account.pk ~signature ~msg in
  let*! wrong_message =
    run_check_signature
      ctxt
      ~pk:account.pk
      ~signature
      ~msg:(Bytes.of_string "post-quantum Tezoz")
  in
  let*! wrong_key = run_check_signature ctxt ~pk:other.pk ~signature ~msg in
  match (wrong_message, wrong_key) with
  | Error _, Error _ -> return_unit
  | _ -> failwith "CHECK_SIGNATURE accepted an invalid SLH-DSA signature"

(* The gas of CHECK_SIGNATURE: the measured intercept, an average case of
   SLH-DSA-SHA2-128s, scaled by 15/8 to cover its worst-case number of hash
   calls (FIPS 205, Table 2), plus the message term of the other schemes. *)
let test_check_signature_gas () =
  let open Lwt_result_syntax in
  let open Michelson_v1_gas.Cost_of.Interpreter in
  let cost algo size =
    Saturation_repr.to_int (check_signature_on_algo algo size)
  in
  let measured =
    Saturation_repr.to_int
      (Michelson_v1_gas_costs.cost_N_ICheck_signature_slhdsa 0)
  in
  let* () =
    Assert.equal_int ~loc:__LOC__ (cost Slhdsa 0) (measured + (measured * 7 / 8))
  in
  (* Same message term as Ed25519. *)
  Assert.equal_int
    ~loc:__LOC__
    (cost Slhdsa 1000 - cost Slhdsa 0)
    (cost Ed25519 1000 - cost Ed25519 0)

(* SLH-DSA signatures are charged the typechecking costs of their scheme:
   more than ML-DSA-44 signatures in binary form, and more than Ed25519
   signatures in readable form. *)
let test_signature_typechecking_cost () =
  let open Lwt_result_syntax in
  let open Michelson_v1_gas.Cost_of.Typechecking in
  let small = slhdsa_account () in
  let mldsa44 = Account.new_account ~algo:Mldsa44 () in
  let ed25519 = Account.new_account ~algo:Ed25519 () in
  let msg = Bytes.of_string "m" in
  let small_signature = Signature.sign small.sk msg
  and mldsa44_signature = Signature.sign mldsa44.sk msg
  and ed25519_signature = Signature.sign ed25519.sk msg in
  let readable s = signature_readable (Signature.to_b58check s) in
  let optimized s =
    signature_optimized (Data_encoding.Binary.to_bytes_exn Signature.encoding s)
  in
  let to_int (c : Gas.cost) = Saturation_repr.to_int c in
  let gt a b = Compare.Int.(to_int a > to_int b) in
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (gt (readable small_signature) (readable ed25519_signature))
      true
  in
  Assert.equal_bool
    ~loc:__LOC__
    (gt (optimized small_signature) (optimized mldsa44_signature))
    true

(* An operation of a stateful account signed by an SLH-DSA keyring key is
   valid. *)
let test_slhdsa_signed_operation () =
  let open Lwt_result_syntax in
  let* blk, (contract, recipient) =
    Context.init2 ~consensus_threshold_size:0 ()
  in
  let* account = Context.Contract.manager (B blk) contract in
  let pq = slhdsa_account () in
  let* blk =
    Authenticator_helpers.upgrade
      ~keys:[("default", account.pk); ("pq", pq.pk)]
      blk
      contract
  in
  let* contents =
    Op.manager_operation
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez_helpers.one;
           parameters = Script.unit_parameter;
           destination = recipient;
           entrypoint = Entrypoint.default;
         })
  in
  let* op =
    Op.sign ~key_name:"pq" (B blk) pq.sk (Context.branch (B blk)) contents
  in
  let* (_ : Block.t) = Block.bake ~operation:op blk in
  return_unit

let tests =
  [
    Tztest.tztest "transfer to tz6 is rejected" `Quick test_transfer_to_tz6;
    Tztest.tztest "SLH-DSA consensus key is rejected" `Quick test_consensus_key;
    Tztest.tztest "policy refuses SLH-DSA keys" `Quick test_policy;
    Tztest.tztest "CHECK_SIGNATURE with SLH-DSA" `Quick test_check_signature;
    Tztest.tztest
      "CHECK_SIGNATURE gas (worst case)"
      `Quick
      test_check_signature_gas;
    Tztest.tztest
      "SLH-DSA signature typechecking cost"
      `Quick
      test_signature_typechecking_cost;
    Tztest.tztest
      "an operation signed by an SLH-DSA key"
      `Quick
      test_slhdsa_signed_operation;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("SLH-DSA keys", tests)]
  |> Lwt_main.run
