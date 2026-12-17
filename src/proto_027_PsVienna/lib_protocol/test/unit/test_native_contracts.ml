(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Protocol (interpretation)
    Invocation:   dune exec src/proto_027_PsVienna/lib_protocol/test/unit/main.exe \
                  -- --file test_native_contracts.ml
    Subject:      Native contracts typechecking and interpretation
*)

open Protocol
open Alpha_context

let test_context () =
  let open Lwt_result_syntax in
  let* b, _cs = Context.init3 () in
  let* v = Incremental.begin_construction b in
  return (Incremental.alpha_ctxt v)

let pp_expr fmt x =
  Data_encoding.Json.pp
    fmt
    (Data_encoding.Json.construct Script.expr_encoding x)

let pp_node fmt x =
  let expr, locations = Micheline.extract_locations x in
  let pp_locations =
    Format.pp_print_list
      ~pp_sep:(fun fmt () -> Format.pp_print_string fmt "; ")
      (fun fmt (n1, n2) -> Format.fprintf fmt "(%d, %d)" n1 n2)
  in
  Format.fprintf fmt "%a@,Locations: %a" pp_expr expr pp_locations locations

(** Folds [pair a1 (pair ... (pair an-1 an))] into [pair a1 ... an]
    except when the pair on the right has an annotation, which would
    be lost.

    This mirrors the behavior of
    {!Script_ir_unparser}.unparse_ty_and_entrypoints_uncarbonated *)
let rec fold_pairs =
  let open Micheline in
  let open Michelson_v1_primitives in
  function
  | Prim (loc, T_pair, [tl; tr], annot) -> (
      let tl = fold_pairs tl in
      let tr = fold_pairs tr in
      match tr with
      | Prim (_, T_pair, ts, []) -> Prim (loc, T_pair, tl :: ts, annot)
      | _ -> Prim (loc, T_pair, [tl; tr], annot))
  | Prim (loc, name, args, annot) ->
      Prim (loc, name, List.map fold_pairs args, annot)
  | Seq (loc, ts) -> Seq (loc, List.map fold_pairs ts)
  | x -> x

let test_unparse_ty loc ctxt expected ty =
  let open Result_syntax in
  let* actual, ctxt =
    Script_ir_unparser.unparse_ty
      ctxt
      ~loc:Environment.Micheline.dummy_location
      ty
  in
  if actual = fold_pairs expected then Ok ctxt
  else
    Alcotest.failf
      "@[<v 2>Unexpected unparsing at %s:@,\
       @[<v 2>Expected:@,\
       %a@]@,\
       @[<v 2>Actual:@,\
       %a@]],"
      loc
      pp_node
      expected
      pp_node
      actual

let test_unparse_parameter_ty ctxt expected ty entrypoints =
  let open Result_syntax in
  let* actual, ctxt =
    Script_ir_unparser.unparse_parameter_ty
      ctxt
      ~loc:Environment.Micheline.dummy_location
      ty
      ~entrypoints
  in
  let actual = Script.strip_annotations actual in
  let expected = Script.strip_annotations (fold_pairs expected) in
  if actual = expected then Ok ctxt
  else
    Alcotest.failf
      "@[<v 2>Unexpected unparsing at %s:@,\
       @[<v 2>Expected:@,\
       %a@]@,\
       @[<v 2>Actual:@,\
       %a@]],"
      __LOC__
      pp_node
      expected
      pp_node
      actual

let location = function
  | Environment.Micheline.Prim (loc, _, _, _)
  | Int (loc, _)
  | String (loc, _)
  | Bytes (loc, _)
  | Seq (loc, _) ->
      loc

let test_parse_parameter_ty (type exp expc) ctxt node
    (expected : (exp, expc) Script_typed_ir.ty) =
  let open Result_wrap_syntax in
  let@ result =
    let* Ex_parameter_ty_and_entrypoints {arg_type; entrypoints = _}, ctxt =
      Script_ir_translator.parse_parameter_ty_and_entrypoints
        ctxt
        ~legacy:true
        node
    in
    let* eq, ctxt =
      Gas_monad.run ctxt
      @@ Script_ir_translator.ty_eq
           ~error_details:(Informative (location node))
           arg_type
           expected
    in
    let+ Eq = eq in
    ctxt
  in
  result

let test_parse_ty (type exp expc) ctxt node
    (expected : (exp, expc) Script_typed_ir.ty) =
  let open Result_wrap_syntax in
  let legacy = false in
  let allow_lazy_storage = true in
  let allow_operation = true in
  let allow_contract = true in
  let allow_ticket = true in
  let@ result =
    let* Script_typed_ir.Ex_ty actual, ctxt =
      Script_ir_translator.parse_ty
        ctxt
        ~legacy
        ~allow_lazy_storage
        ~allow_operation
        ~allow_contract
        ~allow_ticket
        node
    in
    let* eq, ctxt =
      Gas_monad.run ctxt
      @@ Script_ir_translator.ty_eq
           ~error_details:(Informative (location node))
           actual
           expected
    in
    let+ Eq = eq in
    ctxt
  in
  result

(* This test actually checks that the combinators for building types are valid,
   but we don't want to test combinator per combinator, as types are not built
   dynamically but only once. As long as the final type is correct, let's
   consider the type correct. *)
let test_native_contract_types kind () =
  let open Lwt_result_wrap_syntax in
  let* ctxt = test_context () in
  let*?@ (Ex
            ( {
                untyped = untyped_parameter_type;
                typed = Script_typed_ir.Ty_ex_c parameter_type;
              },
              parameter_entrypoints,
              {
                untyped = untyped_storage_type;
                typed = Script_typed_ir.Ty_ex_c storage_type;
              } )) =
    Script_native_types.Internal_for_tests.types_of_kind kind
  in
  let*?@ ctxt =
    test_unparse_parameter_ty
      ctxt
      untyped_parameter_type
      parameter_type
      parameter_entrypoints
  in
  let*? ctxt =
    test_parse_parameter_ty ctxt untyped_parameter_type parameter_type
  in
  let*?@ ctxt =
    test_unparse_ty "storage" ctxt untyped_storage_type storage_type
  in
  let*? _ctxt = test_parse_ty ctxt untyped_storage_type storage_type in
  return_unit

let get_native_contract ctxt contract_hash kind =
  let open Lwt_result_wrap_syntax in
  let*@ _ctxt, contract =
    Contract.get_script ctxt (Contract.Originated contract_hash)
  in
  match contract with
  | Some (Native kind_with_storage) when kind_with_storage.kind = kind ->
      return (kind_with_storage, ctxt)
  | Some (Native _) -> Test.fail "Native contract has the wrong kind"
  | None -> Test.fail "Native contract not found"
  | Some (Script _) -> Test.fail "Contract should be of native kind"

let check_parse_contract ctxt kind_with_storage expected_kind =
  let open Lwt_result_wrap_syntax in
  let allow_forged_tickets_in_storage = true in
  let allow_forged_lazy_storage_id_in_storage = true in
  let*@ Ex_script (Script script), _ =
    Script_ir_translator.parse_script
      ctxt
      ~elab_conf:(Script_ir_translator_config.make ~legacy:true ())
      ~allow_forged_tickets_in_storage
      ~allow_forged_lazy_storage_id_in_storage
      (Native kind_with_storage)
  in
  match script.implementation with
  | Native {kind}
    when Script_native_types.Internal_for_tests.eq_native_kind
           kind
           expected_kind ->
      return_unit
  | Native _ -> Test.fail "Unexpected parsed kind"
  | Lambda _ -> Test.fail "Native contract kind parsed as contract with code"

let test_parse_contract ?contract_hash kind expected_kind () =
  let open Lwt_result_wrap_syntax in
  let* ctxt = test_context () in
  let*@ contract_hash =
    match contract_hash with
    | Some contract_hash -> Lwt_result_syntax.return contract_hash
    | None -> Contract.get_clst_contract_hash ctxt
  in
  let* kind_with_storage, _ = get_native_contract ctxt contract_hash kind in
  check_parse_contract ctxt kind_with_storage expected_kind

let execute_native_contract ctxt contract_hash kind parameter =
  let open Lwt_result_wrap_syntax in
  let* kind_with_storage, ctxt = get_native_contract ctxt contract_hash kind in
  let*@ res, ctxt =
    Script_interpreter.execute
      ctxt
      Readable
      Contract_helpers.default_step_constants
      ~script:(Script.Native kind_with_storage)
      ~cached_script:None
      ~entrypoint:Entrypoint.default
      ~parameter
      ~internal:false
  in
  return (res, ctxt)

let test_call_native_contract kind parameter expected_storage () =
  let open Lwt_result_wrap_syntax in
  let* ctxt = test_context () in
  let*@ contract_hash = Contract.get_clst_contract_hash ctxt in
  let* res, _ctxt = execute_native_contract ctxt contract_hash kind parameter in
  if res.storage <> expected_storage then Test.fail "Unexpected storage" ;
  return_unit

let unit_param =
  Environment.Micheline.(Prim (dummy_location, Script.D_Unit, [], []))

let strip_location = Environment.Micheline.strip_locations

let register_test ~title ?additional_tags ?slow test =
  let unwrap f () =
    let* res = f () in
    match res with
    | Ok () -> return ()
    | Error e ->
        Stdlib.failwith
          (Format.asprintf "Test failed with %a" Error_monad.pp_print_trace e)
  in
  Tezt_helpers.register_test
    ~__FILE__
    ~file_tags:["native_contracts"]
    ~title
    ?additional_tags
    ?slow
    (unwrap test)

(* The kinds of native contracts round-trip through their binary and JSON
   encodings: in JSON, the upgrader is distinct from the other kinds. *)
let test_kind_encoding () =
  let open Lwt_result_syntax in
  List.iter
    (fun kind ->
      let binary =
        Data_encoding.Binary.to_bytes_exn Script_native_repr.encoding kind
      in
      let kind' =
        Data_encoding.Binary.of_bytes_exn Script_native_repr.encoding binary
      in
      if not (Script_native_repr.equal kind kind') then
        Test.fail "binary round trip of a native kind" ;
      let json =
        Data_encoding.Json.construct Script_native_repr.encoding kind
      in
      let kind' =
        Data_encoding.Json.destruct Script_native_repr.encoding json
      in
      if not (Script_native_repr.equal kind kind') then
        Test.fail "JSON round trip of a native kind")
    [Script_native_repr.CLST; Keyring; Upgrader] ;
  return_unit

(* The names of the kinds of native contracts round-trip, and an unknown
   name is refused (it was read as sTEZ). *)
let test_kind_names () =
  let open Lwt_result_syntax in
  List.iter
    (fun (name, kind) ->
      let open Script_native_repr in
      if not (String.equal (to_string kind) name) then
        Test.fail "Expected native kind name %S, got %S" name (to_string kind) ;
      match of_string name with
      | Ok parsed when equal parsed kind -> ()
      | _ ->
          Test.fail "Expected %S to parse as the corresponding native kind" name)
    Script_native_repr.
      [("sTEZ", CLST); ("keyring", Keyring); ("upgrader", Upgrader)] ;
  List.iter
    (fun name ->
      match Script_native_repr.of_string name with
      | Error _ -> ()
      | Ok _ -> Test.fail "unknown native kind %S accepted" name)
    [""; "unknown"; "stez"; "Keyring"] ;
  return_unit

(* A keyring storage is read entry by entry: an entry whose key does not
   decode fails the read, rather than being left out (which would show an
   incomplete keyring). *)
let test_keyring_keys_fail_on_undecodable_key () =
  let open Lwt_result_syntax in
  let entry key =
    Micheline.Prim
      ( 0,
        Michelson_v1_primitives.D_Pair,
        [Micheline.String (0, "default"); key],
        [] )
  in
  let keyring keys =
    Micheline.strip_locations (Micheline.Seq (0, List.map entry keys))
  in
  let _pkh, pk, _sk = Signature.generate_key () in
  let readable = Micheline.String (0, Signature.Public_key.to_b58check pk) in
  let* () =
    match Contract_manager_storage.keyring_keys (keyring [readable]) with
    | Ok [("default", _)] -> return_unit
    | _ -> failwith "a keyring of a valid key should read"
  in
  let undecodable = Micheline.Bytes (0, Bytes.of_string "not a key") in
  let* () =
    match
      Contract_manager_storage.keyring_keys (keyring [readable; undecodable])
    with
    | Error _ -> return_unit
    | Ok _ -> failwith "an undecodable key should fail the read"
  in
  match
    Contract_manager_storage.keyring_keys
      (Micheline.strip_locations (Micheline.String (0, "not a keyring")))
  with
  | Error _ -> return_unit
  | Ok _ -> failwith "a storage which is not a sequence should fail the read"

let () =
  register_test
    ~title:"keyring storage with an undecodable key fails to read"
    test_keyring_keys_fail_on_undecodable_key ;
  register_test
    ~title:"check native contract types"
    (test_native_contract_types Script.CLST) ;
  register_test
    ~title:"check native contract types of the upgrader"
    (test_native_contract_types Script.Upgrader) ;
  register_test
    ~title:"Check parsing the upgrader"
    (test_parse_contract
       ~contract_hash:Contract.upgrader_contract_hash
       Script.Upgrader
       Script_native_types.Upgrader_kind) ;
  register_test ~title:"native kind encodings" test_kind_encoding ;
  register_test ~title:"native kind names" test_kind_names ;
  register_test
    ~title:"Check parsing native contract"
    (test_parse_contract Script.CLST Script_native_types.CLST_kind)
