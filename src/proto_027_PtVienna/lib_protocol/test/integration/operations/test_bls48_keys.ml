(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Protocol (BLS48-581 keys, tz7)
    Invocation: dune exec src/proto_027_PtVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_bls48_keys.ml
    Subject:    BLS48-581 keys (tz7) are behind two feature flags:
                [tz7_account_enable], unset by default, and
                [tz7_consensus_key_enable], set by default. Without
                [tz7_account_enable], tz7 accounts and the BLS48-581 keys, key
                hashes and signatures of Michelson are refused; with it,
                [CHECK_SIGNATURE] checks them, and their decodings and checks
                are charged their measured cost. A tz7 key can be a consensus
                key, set by [Update_consensus_key] with a proof of possession or
                by the bootstrap parameters, only with
                [tz7_consensus_key_enable]; a tz7 account cannot be a delegate.
                tz7 public keys are decoded lazily from binary: their point is
                checked where they are revealed or typechecked. A tz7 key enters
                a keyring, and a tz7 account can be upgraded to a stateful
                account.
*)

open Protocol
open Alpha_context

let bls48_account () = Account.new_account ~algo:Bls48 ()

let expect_error ~loc predicate = function
  | Environment.Ecoproto_error err :: _ when predicate err ->
      Lwt_result_syntax.return_unit
  | err ->
      failwith
        "%s: unexpected error trace:@,%a"
        loc
        Error_monad.pp_print_trace
        err

(* Expects [trace] to contain an error which satisfies [predicate]. *)
let expect_error_in_trace ~loc predicate trace =
  if
    List.exists
      (function Environment.Ecoproto_error err -> predicate err | _ -> false)
      trace
  then Lwt_result_syntax.return_unit
  else
    failwith
      "%s: unexpected error trace:@,%a"
      loc
      Error_monad.pp_print_trace
      trace

let tz7_contract (account : Account.t) =
  Contract.Implicit (Implicit_account_repr.Forbidden.of_pkh account.pkh)

(* 73 bytes which are not the encoding of a point of G1, as a tz7 key: the
   binary encoding decodes it, without checking its point. *)
let invalid_tz7_public_key =
  let bytes = Bytes.cat (Bytes.make 1 '\007') (Bytes.make 73 '\255') in
  Data_encoding.Binary.of_bytes_exn Signature.Public_key.encoding bytes

(* In the default constants of every network, [tz7_account_enable] is
   unset and [tz7_consensus_key_enable] is set. *)
let test_flags_by_default () =
  let open Lwt_result_syntax in
  let open Tezos_protocol_027_PtVienna_parameters.Default_parameters in
  List.iter_es
    (fun (name, (c : Constants.Parametric.t)) ->
      let* () =
        Assert.equal_bool ~loc:(__LOC__ ^ " " ^ name) c.tz7_account_enable false
      in
      Assert.equal_bool
        ~loc:(__LOC__ ^ " " ^ name)
        c.tz7_consensus_key_enable
        true)
    [
      ("mainnet", constants_mainnet);
      ("sandbox", constants_sandbox);
      ("test", constants_test);
    ]

(* A transfer to a tz7 implicit account is rejected unless
   [tz7_account_enable] is set. *)
let test_transfer_to_tz7 () =
  let open Lwt_result_syntax in
  let transfer ?tz7_account_enable () =
    let* blk, source =
      Context.init1 ~consensus_threshold_size:0 ?tz7_account_enable ()
    in
    let account = bls48_account () in
    let destination =
      Contract.Implicit (Implicit_account_repr.Forbidden.of_pkh account.pkh)
    in
    let* operation =
      Op.transaction (B blk) source destination (Tez_helpers.of_int 10)
    in
    let* inc = Incremental.begin_construction blk in
    return (inc, operation)
  in
  let* inc, operation = transfer () in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_error ~loc:__LOC__ (function
          | Validate_errors.Manager.Tz7_account_disabled -> true
          | _ -> false))
      inc
      operation
  in
  let* inc, operation = transfer ~tz7_account_enable:true () in
  let* (_ : Incremental.t) = Incremental.validate_operation inc operation in
  return_unit

(* Without [tz7_consensus_key_enable], a tz7 consensus key is
   rejected. *)
let test_consensus_key () =
  let open Lwt_result_syntax in
  let* blk, contract =
    Context.init1 ~consensus_threshold_size:0 ~tz7_consensus_key_enable:false ()
  in
  let account = bls48_account () in
  let* operation = Op.update_consensus_key (B blk) contract account.pk in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_error ~loc:__LOC__ (function
          | Signature_policy.Forbidden_signature_scheme
              {scheme = Bls48; role = Consensus_key} ->
              true
          | _ -> false))
      inc
      operation
  in
  return_unit

(* Delegating to a tz7 account is rejected: it cannot be a delegate. *)
let test_delegate_to_tz7 () =
  let open Lwt_result_syntax in
  let* blk, source =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let account = bls48_account () in
  let* operation = Op.delegation (B blk) source (Some account.pkh) in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_error ~loc:__LOC__ (function
          | Delegate_storage.Contract.Tz7_cannot_be_a_delegate _ -> true
          | _ -> false))
      inc
      operation
  in
  return_unit

(* A bootstrap account gets a tz7 consensus key from the parameters only
   with [tz7_consensus_key_enable], as through [Update_consensus_key]. *)
let test_bootstrap_consensus_key () =
  let open Lwt_result_syntax in
  List.iter_es
    (fun enable ->
      let account = bls48_account () in
      let*! res =
        Context.init2
          ~consensus_threshold_size:0
          ~tz7_consensus_key_enable:enable
          ~bootstrap_consensus_keys:[Some account.pk; None]
          ()
      in
      match res with
      | Ok (blk, (baker, _)) ->
          if not enable then
            failwith
              "%s: a tz7 bootstrap consensus key was accepted without the flag"
              __LOC__
          else
            let* {active_consensus_key; _} =
              Context.Delegate.info (B blk) (Context.Contract.pkh baker)
            in
            Assert.equal_bool
              ~loc:__LOC__
              (Signature.Public_key_hash.equal active_consensus_key account.pkh)
              true
      | Error trace ->
          if enable then
            failwith
              "%s: a tz7 bootstrap consensus key was refused with the flag:@,%a"
              __LOC__
              Error_monad.pp_print_trace
              trace
          else
            expect_error_in_trace
              ~loc:__LOC__
              (function
                | Signature_policy.Forbidden_signature_scheme
                    {scheme = Bls48; role = Consensus_key} ->
                    true
                | _ -> false)
              trace)
    [false; true]

(* Without [tz7_account_enable], a tz7 account can neither be the source of
   a manager operation nor receive a ticket; with it, both validate. *)
let test_operation_gates () =
  let open Lwt_result_syntax in
  let check ~tz7_account_enable make =
    let* blk, source =
      Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable ()
    in
    let account = bls48_account () in
    (* When tz7 accounts are enabled, fund and reveal the tz7 account (a
       tz7 signature costs about 110,000 gas, above the default limit). *)
    let* blk =
      if tz7_account_enable then
        let* operation =
          Op.transaction
            (B blk)
            source
            (tz7_contract account)
            (Tez_helpers.of_int 10)
        in
        let* blk = Block.bake ~operation blk in
        let* operation = Op.revelation ~gas_limit:Max (B blk) account.pk in
        Block.bake ~operation blk
      else return blk
    in
    let* operation = make blk ~source ~account in
    let* inc = Incremental.begin_construction blk in
    let expect_failure =
      if tz7_account_enable then None
      else
        Some
          (expect_error ~loc:__LOC__ (function
            | Validate_errors.Manager.Tz7_account_disabled -> true
            | _ -> false))
    in
    let* (_ : Incremental.t) =
      Incremental.validate_operation ?expect_failure inc operation
    in
    return_unit
  in
  (* From a tz7 source. When tz7 accounts are disabled, the source is empty
     and unrevealed, but it is the first thing checked. *)
  let from_tz7 blk ~source ~account =
    let* revealed =
      Context.Contract.is_manager_key_revealed (B blk) (tz7_contract account)
    in
    let counter =
      if revealed then None
      else Some (Manager_counter.Internal_for_tests.of_int 0)
    in
    Op.transaction
      ?counter
      ~gas_limit:Max
      (B blk)
      (tz7_contract account)
      source
      Tez.one
  in
  let ticket_to_tz7 blk ~source ~account =
    Op.transfer_ticket
      (B blk)
      ~source
      ~contents:(Script.lazy_expr (Expr.from_string "1"))
      ~ty:(Script.lazy_expr (Expr.from_string "nat"))
      ~ticketer:source
      ~amount:
        (WithExceptions.Option.get ~loc:__LOC__ @@ Ticket_amount.of_zint Z.one)
      ~destination:(tz7_contract account)
      ~entrypoint:Entrypoint.default
  in
  List.iter_es
    (fun tz7_account_enable ->
      let* () = check ~tz7_account_enable from_tz7 in
      check ~tz7_account_enable ticket_to_tz7)
    [false; true]

(* The point of a revealed tz7 key is checked when the reveal is validated:
   the binary encoding of the operation does not check it. *)
let test_reveal_invalid_point () =
  let open Lwt_result_syntax in
  let* blk, source =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let public_key = invalid_tz7_public_key in
  let pkh =
    Implicit_account_repr.Forbidden.of_pkh
    @@ Signature.Public_key.hash public_key
  in
  let contract = Contract.Implicit pkh in
  let* operation =
    Op.transaction (B blk) source contract (Tez_helpers.of_int 10)
  in
  let* blk = Block.bake ~operation blk in
  let* counter = Context.Contract.counter (B blk) contract in
  let reveal =
    Manager_operation
      {
        source = pkh;
        fee = Tez.zero;
        counter = Manager_counter.succ counter;
        operation = Reveal (Legacy_reveal {public_key; proof = None});
        (* The gas of the signature check of a tz7 source, about 110,000,
           is reserved before the contents are checked. *)
        gas_limit = Gas.Arith.integral_of_int_exn 1_040_000;
        storage_limit = Z.zero;
      }
  in
  (* Contents are validated before the signature, which cannot be made. *)
  let operation = Op.pack_operation (B blk) None (Single reveal) in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:
        (expect_error ~loc:__LOC__ (function
          | Validate_errors.Manager.Invalid_tz7_public_key _ -> true
          | _ -> false))
      inc
      operation
  in
  return_unit

(* [parameter ty]: a script which only typechecks its parameter. *)
let typecheck_parameter ctxt ~ty ~parameter =
  Contract_helpers.run_script
    ctxt
    (Format.sprintf
       "{ parameter %s ; storage unit ; code { CDR ; NIL operation ; PAIR } }"
       ty)
    ~storage:"Unit"
    ~parameter
    ()

let check_signature_script =
  {|{ parameter (pair key (pair signature bytes)) ;
      storage unit ;
      code { CAR ; UNPAIR ; DIP { UNPAIR } ; CHECK_SIGNATURE ; ASSERT ;
             UNIT ; NIL operation ; PAIR } }|}

let hex b = Hex.(show (of_bytes b))

(* Succeeds if CHECK_SIGNATURE returns false. *)
let check_signature_fails_script =
  {|{ parameter (pair key (pair signature bytes)) ;
      storage unit ;
      code { CAR ; UNPAIR ; DIP { UNPAIR } ; CHECK_SIGNATURE ; NOT ; ASSERT ;
             UNIT ; NIL operation ; PAIR } }|}

(* [readable]: Base58Check strings; otherwise binary forms. *)
let run_check_signature ?(script = check_signature_script) ~readable ctxt ~pk
    ~signature ~msg =
  let parameter =
    if readable then
      Format.asprintf
        "Pair %S (Pair %S 0x%s)"
        (Signature.Public_key.to_b58check pk)
        (Signature.to_b58check signature)
        (hex msg)
    else
      Format.asprintf
        "Pair 0x%s (Pair 0x%s 0x%s)"
        (hex
           (Data_encoding.Binary.to_bytes_exn Signature.Public_key.encoding pk))
        (hex (Data_encoding.Binary.to_bytes_exn Signature.encoding signature))
        (hex msg)
  in
  Contract_helpers.run_script ctxt script ~storage:"Unit" ~parameter ()

(* Without [tz7_account_enable], tz7 keys and signatures are refused when
   they are typechecked, in both forms. *)
let test_check_signature_disabled () =
  let open Lwt_result_syntax in
  let* blk, _ = Context.init1 ~consensus_threshold_size:0 () in
  let* inc = Incremental.begin_construction blk in
  let ctxt = Incremental.alpha_ctxt inc in
  let account = bls48_account () in
  let msg = Bytes.of_string "tz7" in
  let signature = Signature.sign account.sk msg in
  List.iter_es
    (fun readable ->
      let*! res =
        run_check_signature ~readable ctxt ~pk:account.pk ~signature ~msg
      in
      match res with
      | Ok _ ->
          failwith "%s: tz7 values typechecked (readable: %b)" __LOC__ readable
      | Error trace ->
          if
            List.exists
              (function
                | Environment.Ecoproto_error
                    (Script_tc_errors.Tz7_account_disabled _) ->
                    true
                | _ -> false)
              trace
          then return_unit
          else
            failwith
              "%s: unexpected error trace:@,%a"
              __LOC__
              Error_monad.pp_print_trace
              trace)
    [true; false]

(* CHECK_SIGNATURE accepts tz7 keys and signatures, in both forms, and
   rejects a signature of another message or under another key. *)
let test_check_signature () =
  let open Lwt_result_wrap_syntax in
  let* blk, _ =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let* inc = Incremental.begin_construction blk in
  (* A tz7 check costs about 110,000 gas: the hard limit of an
     operation. *)
  let ctxt =
    Gas.set_limit
      (Incremental.alpha_ctxt inc)
      (Gas.Arith.integral_of_int_exn 1_040_000)
  in
  let account = bls48_account () and other = bls48_account () in
  let msg = Bytes.of_string "tz7" in
  let signature = Signature.sign account.sk msg in
  List.iter_es
    (fun readable ->
      let* (_ : _ * _) =
        run_check_signature ~readable ctxt ~pk:account.pk ~signature ~msg
      in
      let*! wrong_message =
        run_check_signature
          ~readable
          ctxt
          ~pk:account.pk
          ~signature
          ~msg:(Bytes.of_string "tz9")
      in
      let*! wrong_key =
        run_check_signature ~readable ctxt ~pk:other.pk ~signature ~msg
      in
      match (wrong_message, wrong_key) with
      | Error _, Error _ -> return_unit
      | _ -> failwith "CHECK_SIGNATURE accepted an invalid tz7 signature")
    [true; false]

(* tz7 signatures are decoded lazily: 584 bytes which are not a point of G2
   make a [signature] value, in both forms, on which CHECK_SIGNATURE returns
   false (as on any other invalid signature), instead of failing to
   typecheck. *)
let test_check_signature_invalid_point () =
  let open Lwt_result_syntax in
  let* blk, _ =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let* inc = Incremental.begin_construction blk in
  let ctxt =
    Gas.set_limit
      (Incremental.alpha_ctxt inc)
      (Gas.Arith.integral_of_int_exn 1_040_000)
  in
  let account = bls48_account () in
  let msg = Bytes.of_string "tz7" in
  let valid = Signature.to_bytes (Signature.sign account.sk msg) in
  let tampered = Bytes.copy valid in
  let last = Bytes.length tampered - 1 in
  Bytes.set
    tampered
    last
    (Char.chr (Char.code (Bytes.get tampered last) lxor 1)) ;
  List.iter_es
    (fun bytes ->
      match Signature.of_bytes_opt bytes with
      | Some (Bls48 _ as signature) ->
          List.iter_es
            (fun readable ->
              let* (_ : _ * _) =
                run_check_signature
                  ~script:check_signature_fails_script
                  ~readable
                  ctxt
                  ~pk:account.pk
                  ~signature
                  ~msg
              in
              return_unit)
            [true; false]
      | _ -> failwith "584 bytes must decode as a tz7 signature")
    [tampered; Bytes.make 584 '\000'; Bytes.make 584 '\255']

let to_int (c : Gas.cost) = Saturation_repr.to_int c

(* CHECK_SIGNATURE on tz7 is charged its own benchmark model, which covers a
   message whose hash to G2 is not cached: on the reference machine, such a
   check takes 48 times a BLS12-381 one. *)
let test_check_signature_gas () =
  let open Lwt_result_syntax in
  let open Michelson_v1_gas.Cost_of.Interpreter in
  let* () =
    List.iter_es
      (fun size ->
        Assert.equal_int
          ~loc:__LOC__
          (to_int (check_signature_on_algo Bls48 size))
          (to_int
             (Gas.atomic_step_cost
                (Michelson_v1_gas_costs.cost_N_ICheck_signature_bls48 size))))
      [0; 78; 1000; 100_000]
  in
  (* The ratio holds for the fixed part of a check (pairings, hash to G2);
     per byte of message, a tz7 check costs about twice a tz4 one. *)
  List.iter_es
    (fun size ->
      Assert.equal_bool
        ~loc:__LOC__
        (to_int (check_signature_on_algo Bls48 size)
        > 48 * to_int (check_signature_on_algo Bls size))
        true)
    [0; 78; 1000]

(* tz7 keys and signatures are recognised before decoding and charged their
   own decoding cost, in both forms; the keys and signatures of the other
   schemes keep theirs. *)
let test_typechecking_costs () =
  let open Lwt_result_syntax in
  let open Michelson_v1_gas.Cost_of.Typechecking in
  let tz7 = bls48_account () in
  let tz4 = Account.new_account ~algo:Bls () in
  let msg = Bytes.of_string "m" in
  let tz7_signature = Signature.sign tz7.sk msg
  and tz4_signature = Signature.sign tz4.sk msg in
  let key_bytes pk =
    Data_encoding.Binary.to_bytes_exn Signature.Public_key.encoding pk
  in
  let signature_bytes s =
    Data_encoding.Binary.to_bytes_exn Signature.encoding s
  in
  let gas_of milligas =
    Saturation_repr.to_int (Gas.atomic_step_cost milligas)
  in
  let readable_key_cost pk =
    to_int
    @@ WithExceptions.Option.get ~loc:__LOC__
    @@ public_key_readable (Signature.Public_key.to_b58check pk)
  in
  let open Michelson_v1_gas_costs in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (public_key_optimized (key_bytes tz7.pk)))
      (gas_of
         (Saturation_repr.add
            cost_DECODING_PUBLIC_KEY_bls48
            cost_CHECK_PUBLIC_KEY_bls48))
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (readable_key_cost tz7.pk)
      (gas_of cost_B58CHECK_DECODING_PUBLIC_KEY_bls48)
  in
  (* The check of its point makes a tz7 key cost about 9 times a tz4 one. *)
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (to_int (public_key_optimized (key_bytes tz7.pk))
      > 8 * to_int (public_key_optimized (key_bytes tz4.pk)))
      true
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (public_key_optimized (key_bytes tz4.pk)))
      (gas_of cost_DECODING_PUBLIC_KEY_bls)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (readable_key_cost tz4.pk)
      (gas_of cost_B58CHECK_DECODING_PUBLIC_KEY_bls)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (signature_optimized (signature_bytes tz7_signature)))
      (gas_of cost_DECODING_SIGNATURE_bls48)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (signature_readable (Signature.to_b58check tz7_signature)))
      (gas_of cost_B58CHECK_DECODING_SIGNATURE_bls48)
  in
  Assert.equal_bool
    ~loc:__LOC__
    (to_int (signature_optimized (signature_bytes tz4_signature))
    < gas_of cost_DECODING_SIGNATURE_bls48)
    true

(* The unparsing of tz7 keys and signatures is charged its own encoding
   cost, in both forms; the other schemes keep theirs. *)
let test_unparsing_costs () =
  let open Lwt_result_syntax in
  let open Michelson_v1_gas.Cost_of.Unparsing in
  let open Michelson_v1_gas_costs in
  let tz7 = bls48_account () and tz4 = Account.new_account ~algo:Bls () in
  let msg = Bytes.of_string "m" in
  let tz7_signature = Signature.sign tz7.sk msg
  and tz4_signature = Signature.sign tz4.sk msg in
  let gas_of milligas = to_int (Gas.atomic_step_cost milligas) in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (public_key_optimized tz7.pk))
      (gas_of cost_ENCODING_PUBLIC_KEY_bls48)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (public_key_readable tz7.pk))
      (gas_of cost_B58CHECK_ENCODING_PUBLIC_KEY_bls48)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (public_key_optimized tz4.pk))
      (gas_of cost_ENCODING_PUBLIC_KEY_bls)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (public_key_readable tz4.pk))
      (gas_of cost_B58CHECK_ENCODING_PUBLIC_KEY_bls)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (signature_optimized tz7_signature))
      (gas_of cost_ENCODING_SIGNATURE_bls48)
  in
  let* () =
    Assert.equal_int
      ~loc:__LOC__
      (to_int (signature_readable tz7_signature))
      (gas_of cost_B58CHECK_ENCODING_SIGNATURE_bls48)
  in
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (to_int (signature_readable tz4_signature)
      < gas_of cost_B58CHECK_ENCODING_SIGNATURE_bls48)
      true
  in
  (* The unparser charges these costs: unparsing a tz7 value consumes at
     least its own encoding cost. *)
  let* blk, _ =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let* inc = Incremental.begin_construction blk in
  let ctxt =
    Gas.set_limit
      (Incremental.alpha_ctxt inc)
      (Gas.Arith.integral_of_int_exn 1_040_000)
  in
  let charges ~loc mode ty v expected =
    let open Lwt_result_wrap_syntax in
    let*@ _, ctxt' = Script_ir_translator.unparse_data ctxt mode ty v in
    Assert.equal_bool
      ~loc
      Gas.Arith.(
        Gas.consumed ~since:ctxt ~until:ctxt'
        >= Gas.fp_of_milligas_int (to_int expected))
      true
  in
  let open Script_typed_ir in
  let* () =
    charges ~loc:__LOC__ Optimized key_t tz7.pk (public_key_optimized tz7.pk)
  in
  let* () =
    charges ~loc:__LOC__ Readable key_t tz7.pk (public_key_readable tz7.pk)
  in
  let* () =
    charges
      ~loc:__LOC__
      Optimized
      signature_t
      (Script_signature.make tz7_signature)
      (signature_optimized tz7_signature)
  in
  charges
    ~loc:__LOC__
    Readable
    signature_t
    (Script_signature.make tz7_signature)
    (signature_readable tz7_signature)

(* Without [tz7_account_enable], each Michelson type refuses its tz7 values
   on its own, in both forms: [key], [signature], [key_hash] and [address].
   With it, they typecheck. *)
let test_michelson_gates () =
  let open Lwt_result_syntax in
  let account = bls48_account () in
  let signature = Signature.sign account.sk (Bytes.of_string "tz7") in
  let contract = tz7_contract account in
  let bin encoding v =
    "0x" ^ hex (Data_encoding.Binary.to_bytes_exn encoding v)
  in
  let cases =
    [
      ( "key",
        [
          Format.sprintf "%S" (Signature.Public_key.to_b58check account.pk);
          bin Signature.Public_key.encoding account.pk;
        ] );
      ( "signature",
        [
          Format.sprintf "%S" (Signature.to_b58check signature);
          bin Signature.encoding signature;
        ] );
      ( "key_hash",
        [
          Format.sprintf "%S" (Signature.Public_key_hash.to_b58check account.pkh);
          bin Signature.Public_key_hash.encoding account.pkh;
        ] );
      ( "address",
        [
          Format.sprintf "%S" (Contract.to_b58check contract);
          bin
            Data_encoding.(tup2 Destination.encoding Entrypoint.value_encoding)
            (Destination.Contract contract, Entrypoint.default);
        ] );
    ]
  in
  let ctxt ?tz7_account_enable () =
    let* blk, _ =
      Context.init1 ~consensus_threshold_size:0 ?tz7_account_enable ()
    in
    let+ inc = Incremental.begin_construction blk in
    Gas.set_limit
      (Incremental.alpha_ctxt inc)
      (Gas.Arith.integral_of_int_exn 1_040_000)
  in
  let* disabled = ctxt () in
  let* enabled = ctxt ~tz7_account_enable:true () in
  List.iter_es
    (fun (ty, parameters) ->
      List.iter_es
        (fun parameter ->
          let*! res = typecheck_parameter disabled ~ty ~parameter in
          let* () =
            match res with
            | Ok _ -> failwith "%s: %s %s typechecked" __LOC__ ty parameter
            | Error trace ->
                expect_error_in_trace
                  ~loc:(Format.sprintf "%s %s %s" __LOC__ ty parameter)
                  (function
                    | Script_tc_errors.Tz7_account_disabled _ -> true
                    | _ -> false)
                  trace
          in
          let*! res = typecheck_parameter enabled ~ty ~parameter in
          match res with
          | Ok _ -> return_unit
          | Error trace ->
              failwith
                "%s: %s %s did not typecheck:@,%a"
                __LOC__
                ty
                parameter
                Error_monad.pp_print_trace
                trace)
        parameters)
    cases

(* The point of a tz7 key given in bytes is checked when it is typechecked:
   73 bytes which are not a point of G1 are no key. *)
let test_michelson_key_invalid_point () =
  let open Lwt_result_syntax in
  let* blk, _ =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let* inc = Incremental.begin_construction blk in
  let ctxt = Incremental.alpha_ctxt inc in
  let parameter =
    "0x"
    ^ hex
        (Data_encoding.Binary.to_bytes_exn
           Signature.Public_key.encoding
           invalid_tz7_public_key)
  in
  let*! res = typecheck_parameter ctxt ~ty:"key" ~parameter in
  match res with
  | Ok _ -> failwith "%s: an invalid tz7 key typechecked" __LOC__
  | Error trace ->
      expect_error_in_trace
        ~loc:__LOC__
        (function
          | Script_tc_errors.Invalid_syntactic_constant _ -> true | _ -> false)
        trace

(* {2 tz7 keys and stateful accounts} *)

(* [funded ?tz7_account_enable account]: a block where [account] is funded,
   and revealed. *)
let funded ?(tz7_account_enable = true) (account : Account.t) =
  let open Lwt_result_syntax in
  let* blk, bootstrap =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable ()
  in
  (* [Context.init1] forgets the accounts created before it. *)
  Account.add_account account ;
  let contract = tz7_contract account in
  let* operation =
    Op.transaction (B blk) bootstrap contract (Tez_helpers.of_int 100_000)
  in
  let* blk = Block.bake ~operation blk in
  let* operation = Op.revelation ~gas_limit:Max (B blk) account.pk in
  let+ blk = Block.bake ~operation blk in
  (blk, bootstrap, contract)

let check_keyring ~loc blk contract expected =
  let open Lwt_result_syntax in
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  Assert.equal_bool
    ~loc
    (List.equal
       (fun (n1, k1) (n2, k2) ->
         String.equal n1 n2 && Signature.Public_key.equal k1 k2)
       keyring
       expected)
    true

(* A tz7 account upgrades to a stateful account, whose keyring holds its
   key; the key then signs for the account. *)
let test_upgrade_tz7_account () =
  let open Lwt_result_syntax in
  let account = bls48_account () in
  let* blk, _, contract = funded account in
  let* operation =
    Authenticator_helpers.upgrade_operation ~gas_limit:Max (B blk) contract
  in
  let* blk = Block.bake ~operation blk in
  let* () =
    check_keyring
      ~loc:__LOC__
      blk
      contract
      (Authenticator_helpers.with_rescue_key [("default", account.pk)])
  in
  let receiver = Contract.of_pkh (Account.new_account ()).pkh in
  let* operation =
    Op.transaction ~gas_limit:Max (B blk) contract receiver Tez.one
  in
  let* blk = Block.bake ~operation blk in
  Assert.balance_is ~loc:__LOC__ (B blk) receiver Tez.one

let keyring_call ~entrypoint blk contract parameter =
  Op.transaction
    ~gas_limit:Max
    ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
    ~parameters:(Script.lazy_expr parameter)
    (B blk)
    contract
    contract
    Tez.zero

(* [%add_key] and [%set_keys] accept a tz7 key with its proof. Without
   [tz7_account_enable], their parameter does not typecheck. *)
let test_tz7_key_in_keyring () =
  let open Lwt_result_syntax in
  let default = Account.new_account ~algo:Ed25519 () in
  let tz7 = bls48_account () in
  let source = Implicit_account_repr.of_pkh default.pkh in
  let entry name (account : Account.t) =
    (name, account.pk, Authenticator_helpers.keyring_proof ~source account)
  in
  let add_key blk contract =
    keyring_call
      ~entrypoint:"add_key"
      blk
      contract
      (Authenticator_helpers.keyring_entry_parameter (entry "tz7" tz7))
  in
  let set_keys blk contract =
    keyring_call
      ~entrypoint:"set_keys"
      blk
      contract
      (Authenticator_helpers.keyring_parameter
         [
           entry "default" default;
           entry "tz7" tz7;
           entry
             Authenticator_repr.rescue_key_name
             (Authenticator_helpers.rescue_account ());
         ])
  in
  let upgraded ~tz7_account_enable =
    let* blk, _, contract = funded ~tz7_account_enable default in
    let+ blk = Authenticator_helpers.upgrade blk contract in
    (blk, contract)
  in
  let* blk, contract = upgraded ~tz7_account_enable:true in
  let* () =
    List.iter_es
      (fun (call, keyring) ->
        let* operation = call blk contract in
        let* blk = Block.bake ~operation blk in
        check_keyring
          ~loc:__LOC__
          blk
          contract
          (Authenticator_helpers.with_rescue_key keyring))
      [
        (add_key, [("tz7", tz7.pk); ("default", default.pk)]);
        (set_keys, [("default", default.pk); ("tz7", tz7.pk)]);
      ]
  in
  let* blk, contract = upgraded ~tz7_account_enable:false in
  List.iter_es
    (fun call ->
      let* operation = call blk contract in
      let* inc = Incremental.begin_construction blk in
      let* (_ : Incremental.t) =
        Incremental.add_operation
          ~expect_apply_failure:
            (expect_error_in_trace ~loc:__LOC__ (function
              | Script_tc_errors.Tz7_account_disabled _ -> true
              | _ -> false))
          inc
          operation
      in
      return_unit)
    [add_key; set_keys]

(* An [Init_account] commits a tz7 key with a proof of possession. *)
let test_init_account_with_tz7_key () =
  let open Lwt_result_syntax in
  let* blk, bootstrap =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let tz7 = bls48_account () in
  let default = Account.new_account ~algo:Ed25519 () in
  let keys =
    Authenticator_helpers.with_rescue_key
      [("default", default.pk); ("tz7", tz7.pk)]
  in
  let initial_storage = Authenticator_helpers.keyring_storage keys in
  let source =
    Implicit_account_repr.hash_tza
      [
        Script_expr_hash.to_bytes Authenticator_repr.keyring_code_hash;
        Data_encoding.Binary.to_bytes_exn Script.expr_encoding initial_storage;
        Bytes.empty;
      ]
  in
  let contract = Contract.Implicit source in
  let* operation =
    Op.transaction (B blk) bootstrap contract (Tez_helpers.of_int 100)
  in
  let* blk = Block.bake ~operation blk in
  let* contents =
    Authenticator_helpers.init_account_contents (B blk) ~source ~keys
  in
  let* operation =
    Op.sign (B blk) default.sk (Context.branch (B blk)) contents
  in
  let* blk = Block.bake ~operation blk in
  check_keyring ~loc:__LOC__ blk contract keys

let tests =
  [
    Tztest.tztest
      "a tz7 account upgrades to a stateful account"
      `Quick
      test_upgrade_tz7_account;
    Tztest.tztest
      "a tz7 key enters a keyring with a proof"
      `Quick
      test_tz7_key_in_keyring;
    Tztest.tztest
      "Init_account with a tz7 key"
      `Quick
      test_init_account_with_tz7_key;
    Tztest.tztest "tz7 flags by default" `Quick test_flags_by_default;
    Tztest.tztest
      "transfer to tz7 needs tz7_account_enable"
      `Quick
      test_transfer_to_tz7;
    Tztest.tztest "tz7 consensus key is rejected" `Quick test_consensus_key;
    Tztest.tztest "delegating to tz7 is rejected" `Quick test_delegate_to_tz7;
    Tztest.tztest
      "tz7 bootstrap consensus key needs tz7_consensus_key_enable"
      `Quick
      test_bootstrap_consensus_key;
    Tztest.tztest
      "tz7 source and ticket destination need tz7_account_enable"
      `Quick
      test_operation_gates;
    Tztest.tztest
      "revealing a tz7 key which is no point"
      `Quick
      test_reveal_invalid_point;
    Tztest.tztest
      "each Michelson type needs tz7_account_enable"
      `Quick
      test_michelson_gates;
    Tztest.tztest
      "Michelson tz7 key which is no point"
      `Quick
      test_michelson_key_invalid_point;
    Tztest.tztest
      "CHECK_SIGNATURE with tz7 needs tz7_account_enable"
      `Quick
      test_check_signature_disabled;
    Tztest.tztest "CHECK_SIGNATURE with tz7" `Quick test_check_signature;
    Tztest.tztest
      "CHECK_SIGNATURE on bytes which are no point"
      `Quick
      test_check_signature_invalid_point;
    Tztest.tztest "CHECK_SIGNATURE gas" `Quick test_check_signature_gas;
    Tztest.tztest "typechecking costs" `Quick test_typechecking_costs;
    Tztest.tztest "unparsing costs" `Quick test_unparsing_costs;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("BLS48-581 keys", tests)]
  |> Lwt_main.run
