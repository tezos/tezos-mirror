(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Protocol (key roles)
    Invocation:   dune exec src/proto_027_PsVienna/lib_protocol/test/unit/main.exe \
                  -- --file test_key_role_types.ml
    Subject:      Fields and storage keyed by a key role (delegates, voters,
                  rollup stakers, ...) are typed [Signature.Public_key_hash.t]
                  while accounts are [Implicit_account_repr.t]. For key
                  hashes, both types must agree on the wire and in storage:
                  the binary, JSON and b58check encodings, and the
                  storage path are the same, so that retyping a field from
                  one to the other changes neither operations nor the
                  context. A tza account, which is not a key hash, cannot
                  be named in these fields: operations naming one do not
                  decode.
*)

open Protocol

let algos =
  Signature.[("tz1", Ed25519); ("tz2", Secp256k1); ("tz3", P256); ("tz4", Bls)]

let key_hashes () =
  List.map
    (fun (name, algo) ->
      let seed = Bytes.make 32 '\042' in
      let pkh, _, _ = Signature.generate_key ~algo ~seed () in
      (name, pkh))
    algos

let fail_unless ~loc name b =
  if not b then Test.fail ~__LOC__:loc "%s: mismatch" name

(* The encodings of a key hash and of the corresponding account agree. *)
let test_encodings () =
  let open Lwt_result_syntax in
  List.iter
    (fun (name, pkh) ->
      let account = Implicit_account_repr.of_pkh pkh in
      let b1 =
        Data_encoding.Binary.to_bytes_exn Signature.Public_key_hash.encoding pkh
      in
      let b2 =
        Data_encoding.Binary.to_bytes_exn Implicit_account_repr.encoding account
      in
      fail_unless ~loc:__LOC__ (name ^ " binary") (Bytes.equal b1 b2) ;
      let j1 =
        Data_encoding.Json.construct Signature.Public_key_hash.encoding pkh
      in
      let j2 =
        Data_encoding.Json.construct Implicit_account_repr.encoding account
      in
      fail_unless ~loc:__LOC__ (name ^ " json") (j1 = j2) ;
      fail_unless
        ~loc:__LOC__
        (name ^ " b58check")
        (String.equal
           (Signature.Public_key_hash.to_b58check pkh)
           (Implicit_account_repr.to_b58check account)) ;
      fail_unless
        ~loc:__LOC__
        (name ^ " round trip")
        (Option.equal
           Signature.Public_key_hash.equal
           (Implicit_account_repr.to_pkh_opt account)
           (Some pkh)))
    (key_hashes ()) ;
  return_unit

(* A delegation operation is serialized as before the retyping: the
   delegate field, last in the operation, is the tagged key hash. *)
let test_delegation_bytes () =
  let open Lwt_result_syntax in
  List.iter
    (fun (name, pkh) ->
      let contents =
        Operation_repr.Manager_operation
          {
            source = Implicit_account_repr.of_pkh pkh;
            fee = Tez_repr.zero;
            counter = Manager_counter_repr.Internal_for_tests.of_int 1;
            operation = Delegation (Some pkh);
            gas_limit = Gas_limit_repr.Arith.zero;
            storage_limit = Z.zero;
          }
      in
      let bytes =
        Data_encoding.Binary.to_bytes_exn
          Operation_repr.contents_encoding
          (Contents contents)
      in
      let pkh_bytes =
        Data_encoding.Binary.to_bytes_exn Signature.Public_key_hash.encoding pkh
      in
      (* The delegate is the last field: an option tag then the key hash. *)
      let n = Bytes.length bytes and k = Bytes.length pkh_bytes in
      fail_unless
        ~loc:__LOC__
        (name ^ " delegation tail")
        (Bytes.equal (Bytes.sub bytes (n - k) k) pkh_bytes
        && Bytes.get bytes (n - k - 1) = '\255'))
    (key_hashes ()) ;
  return_unit

(* Tables keyed by delegates use the same storage path as tables keyed by
   accounts: one segment naming the scheme, one hex segment. *)
let test_storage_paths () =
  let open Lwt_result_wrap_syntax in
  let* b, _ = Context.init1 () in
  let* incr = Incremental.begin_construction b in
  let ctxt =
    Alpha_context.Internal_for_tests.to_raw (Incremental.alpha_ctxt incr)
  in
  List.iter_es
    (fun (name, pkh) ->
      let*! ctxt = Storage.Delegates.add ctxt pkh in
      let account_path =
        Implicit_account_repr.Index.to_path
          (Implicit_account_repr.of_pkh pkh)
          []
      in
      let scheme, hex =
        match account_path with
        | [scheme; hex] -> (scheme, hex)
        | _ -> Test.fail ~__LOC__ "%s: unexpected account path" name
      in
      let (`Hex expected_hex) =
        Hex.of_bytes
          ( Data_encoding.Binary.to_bytes_exn
              Signature.Public_key_hash.encoding
              pkh
          |> fun b -> Bytes.sub b 1 (Bytes.length b - 1) )
      in
      fail_unless ~loc:__LOC__ (name ^ " hex segment") (hex = expected_hex) ;
      let*! present = Raw_context.mem ctxt ["delegates"; scheme; hex] in
      fail_unless ~loc:__LOC__ (name ^ " delegates path") present ;
      return_unit)
    (key_hashes ())

(* Unstake requests store their delegate as the previous protocol did,
   as an implicit contract: tag byte 0, then the key hash. *)
let test_unstake_request_bytes () =
  let open Lwt_result_wrap_syntax in
  let* b, _ = Context.init1 () in
  let* incr = Incremental.begin_construction b in
  let ctxt =
    Alpha_context.Internal_for_tests.to_raw (Incremental.alpha_ctxt incr)
  in
  List.iter_es
    (fun (name, pkh) ->
      let contract = Contract_repr.of_pkh pkh in
      let*! ctxt =
        Storage.Contract.Unstake_requests.add
          ctxt
          contract
          {delegate = pkh; requests = []}
      in
      let*! stored =
        Raw_context.find
          ctxt
          ("contracts" :: "index"
          :: Contract_repr.Index.to_path contract ["unstake_requests"])
      in
      let pkh_bytes =
        Data_encoding.Binary.to_bytes_exn Signature.Public_key_hash.encoding pkh
      in
      let expected = Bytes.cat (Bytes.make 1 '\000') pkh_bytes in
      let k = Bytes.length expected in
      fail_unless
        ~loc:__LOC__
        (name ^ " unstake request delegate")
        (match stored with
        | Some stored ->
            Bytes.length stored >= k
            && Bytes.equal (Bytes.sub stored 0 k) expected
        | None -> false) ;
      return_unit)
    (key_hashes ())

(* The bytes of a tza account hash, as encoded where an account is
   expected. *)
let tza_bytes =
  Data_encoding.Binary.to_bytes_exn
    Environment.Account_hash.encoding
    (Environment.Account_hash.hash_tza [Bytes.of_string "key roles"])

(* [refuses_tza name contents key] checks that the operation [contents],
   whose key-role field holds [key], does not decode once the bytes of
   [key] are replaced by those of a tza account hash: a tza account cannot
   be named where a public key hash is required. *)
let refuses_tza name contents key =
  let bytes =
    Data_encoding.Binary.to_bytes_exn Operation_repr.contents_encoding contents
  in
  let key_bytes =
    Data_encoding.Binary.to_bytes_exn Signature.Public_key_hash.encoding key
  in
  let n = Bytes.length key_bytes in
  if Bytes.length tza_bytes <> n then
    Test.fail ~__LOC__ "%s: a tza account hash has another length" name ;
  let rec find i =
    if i + n > Bytes.length bytes then
      Test.fail ~__LOC__ "%s: key not found in the operation" name
    else if Bytes.equal (Bytes.sub bytes i n) key_bytes then i
    else find (i + 1)
  in
  let offset = find 0 in
  let tampered = Bytes.copy bytes in
  Bytes.blit tza_bytes 0 tampered offset n ;
  fail_unless
    ~loc:__LOC__
    (name ^ " decodes the key")
    (Option.is_some
       (Data_encoding.Binary.of_bytes_opt
          Operation_repr.contents_encoding
          bytes)) ;
  fail_unless
    ~loc:__LOC__
    (name ^ " refuses a tza account")
    (Option.is_none
       (Data_encoding.Binary.of_bytes_opt
          Operation_repr.contents_encoding
          tampered))

let test_tza_refused_at_decoding () =
  let open Lwt_result_syntax in
  let key, _, _ =
    Signature.generate_key ~algo:Ed25519 ~seed:(Bytes.make 32 '\001') ()
  in
  let source, _, _ =
    Signature.generate_key ~algo:Ed25519 ~seed:(Bytes.make 32 '\002') ()
  in
  let manager operation =
    Operation_repr.Contents
      (Manager_operation
         {
           source = Implicit_account_repr.of_pkh source;
           fee = Tez_repr.zero;
           counter = Manager_counter_repr.Internal_for_tests.of_int 1;
           operation;
           gas_limit = Gas_limit_repr.Arith.zero;
           storage_limit = Z.zero;
         })
  in
  let rollup = Sc_rollup_repr.Address.zero in
  refuses_tza "delegation" (manager (Delegation (Some key))) key ;
  refuses_tza
    "origination"
    (manager
       (Origination
          {
            delegate = Some key;
            script =
              {
                code =
                  Script_repr.lazy_expr
                    (Micheline.strip_locations
                       (Prim (0, Michelson_v1_primitives.K_code, [], [])));
                storage = Script_repr.unit_parameter;
              };
            credit = Tez_repr.zero;
          }))
    key ;
  refuses_tza
    "proposals"
    (Contents (Proposals {source = key; period = 0l; proposals = []}))
    key ;
  refuses_tza
    "ballot"
    (Contents
       (Ballot
          {
            source = key;
            period = 0l;
            proposal = Protocol_hash.zero;
            ballot = Vote_repr.Yay;
          }))
    key ;
  refuses_tza
    "recover bond"
    (manager (Sc_rollup_recover_bond {sc_rollup = rollup; staker = key}))
    key ;
  refuses_tza
    "timeout"
    (manager
       (Sc_rollup_timeout
          {rollup; stakers = Sc_rollup_game_repr.Index.make key source}))
    key ;
  refuses_tza
    "refute"
    (manager
       (Sc_rollup_refute
          {
            rollup;
            opponent = key;
            refutation =
              Start
                {
                  player_commitment_hash = Sc_rollup_commitment_repr.Hash.zero;
                  opponent_commitment_hash = Sc_rollup_commitment_repr.Hash.zero;
                };
          }))
    key ;
  return_unit

let tests =
  [
    Tztest.tztest "key role encodings agree" `Quick test_encodings;
    Tztest.tztest "delegation bytes unchanged" `Quick test_delegation_bytes;
    Tztest.tztest "delegate storage paths" `Quick test_storage_paths;
    Tztest.tztest
      "unstake request bytes unchanged"
      `Quick
      test_unstake_request_bytes;
    Tztest.tztest
      "tza accounts are refused at decoding"
      `Quick
      test_tza_refused_at_decoding;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("key role types", tests)]
  |> Lwt_main.run
