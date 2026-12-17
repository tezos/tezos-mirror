(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2021 Nomadic Labs <contact@nomadic-labs.com>                *)
(*                                                                           *)
(* Permission is hereby granted, free of charge, to any person obtaining a   *)
(* copy of this software and associated documentation files (the "Software"),*)
(* to deal in the Software without restriction, including without limitation *)
(* the rights to use, copy, modify, merge, publish, distribute, sublicense,  *)
(* and/or sell copies of the Software, and to permit persons to whom the     *)
(* Software is furnished to do so, subject to the following conditions:      *)
(*                                                                           *)
(* The above copyright notice and this permission notice shall be included   *)
(* in all copies or substantial portions of the Software.                    *)
(*                                                                           *)
(* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR*)
(* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,  *)
(* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL   *)
(* THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER*)
(* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING   *)
(* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER       *)
(* DEALINGS IN THE SOFTWARE.                                                 *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Client
   Invocation:   dune exec src/proto_027_PsVienna/lib_client/test/main.exe \
                  -- --file test_client_proto_context.ml
   Subject:      Tests roundtrips of batch_transfer_operation_encoding
*)

open Protocol
open Alpha_context
open Qcheck2_helpers

let binary_roundtrip ?pp encoding t =
  let b = Data_encoding.Binary.to_bytes_exn encoding t in
  let actual = Data_encoding.Binary.of_bytes_exn encoding b in
  qcheck_eq' ?pp ~expected:t ~actual ()

let gen_batch_transfer_operation_encoding =
  let open QCheck2.Gen in
  let gen_z = sized @@ fun n -> map Z.of_bits (string_size (return n)) in
  let gen_gas_arith_integral =
    map Gas.Arith.integral_of_int_exn (int_range 0 (Int.div Int.max_int 1000))
  in
  let* destination = string in
  let* fee = opt string in
  let* gas_limit = opt gen_gas_arith_integral in
  let* storage_limit = opt gen_z in
  let* amount = string in
  let* arg = opt string in
  let* entrypoint = opt (string_size (1 -- 31)) in
  let entrypoint = Option.map Entrypoint.of_string_strict_exn entrypoint in
  return
    Client_proto_context.
      {destination; fee; gas_limit; storage_limit; amount; arg; entrypoint}

let tests =
  [
    QCheck2.Test.make
      ~name:"test_batch_transfer_operation_encoding_roundtrip"
      gen_batch_transfer_operation_encoding
      (binary_roundtrip Client_proto_context.batch_transfer_operation_encoding);
  ]

(* The operations of a stateful account carry the hash of its keyring read
   from the chain; those of a tza account initialized by their batch, the
   hash of the keyring which its [Init_account] commits; those of another
   account, including an implicit account upgraded by its batch, no
   hash. *)
let test_batch_authenticator_hash () =
  let pkh =
    let pkh, _, _ = Signature.generate_key () in
    Implicit_account_repr.of_pkh pkh
  in
  let tza = Implicit_account_repr.hash_tza [Bytes.of_string "tza"] in
  let stored = Bytes.make Authenticator_repr.Hash.size '\001' in
  (* The [Init_account] carries the keys with their proofs; the hash is the
     one of the stored keyring, which has no proofs. The proofs are not
     checked by the client. *)
  let keys =
    let _, pk, _ = Signature.generate_key () in
    let _, rescue_pk, _ = Signature.generate_key ~algo:Slhdsa () in
    [("default", pk); (Authenticator_repr.rescue_key_name, rescue_pk)]
  in
  let committed =
    Authenticator_repr.Hash.of_keyring
      ~storage:(Tza_account.initial_storage_expr ~keys)
  in
  let init_account_storage =
    Some
      (Script.lazy_expr
         (Tza_account.initial_keyring_expr
            ~keys:(List.map (fun (name, pk) -> (name, pk, Signature.zero)) keys)))
  in
  List.iter
    (fun (name, source, stored, init_account_storage, expected) ->
      match
        Injection.batch_authenticator_hash ~source ~stored ~init_account_storage
      with
      | Ok hash -> Alcotest.(check (option bytes)) name expected hash
      | Error _ -> Alcotest.fail name)
    [
      ("implicit account", pkh, None, None, None);
      ("upgrade of an implicit account", pkh, None, None, None);
      ("stateful account", pkh, Some stored, None, Some stored);
      ("initialized tza account", tza, Some stored, None, Some stored);
      ( "creation of a tza account",
        tza,
        None,
        init_account_storage,
        Some committed );
      ("uncommitted tza account", tza, None, None, None);
      ( "Init_account of an initialized tza account",
        tza,
        Some stored,
        init_account_storage,
        Some stored );
      ( "Init_account of an implicit account",
        pkh,
        None,
        init_account_storage,
        None );
    ]

(* [--key-name] only applies to a batch which carries an authenticator
   hash: of a stateful account, or of the tza account it initializes. *)
let test_check_key_name () =
  let pkh =
    let pkh, _, _ = Signature.generate_key () in
    Implicit_account_repr.of_pkh pkh
  in
  let hash = Some (Bytes.make Authenticator_repr.Hash.size '\000') in
  let check ~key_name ~authenticator_hash =
    Result.is_ok
      (Injection.check_key_name ~source:pkh ~key_name ~authenticator_hash)
  in
  List.iter
    (fun (name, key_name, authenticator_hash, ok) ->
      Alcotest.(check bool) name ok (check ~key_name ~authenticator_hash))
    [
      ("no key name, no hash", None, None, true);
      ("no key name, hash", None, hash, true);
      ("key name, hash", Some "k", hash, true);
      ("key name, no hash", Some "k", None, false);
    ]

(* A simulation carries a dummy signature of the form of the one injected
   (as [preapply] wraps it), so that, for a given scheme, it has the size
   with which fees and limits are estimated ([op_signature_size], checked
   here for Ed25519, the scheme of the dummy). *)
let test_simulation_signature () =
  let pkh =
    let pkh, _, _ = Signature.generate_key () in
    Implicit_account_repr.of_pkh pkh
  in
  let hash = Some (Bytes.make Authenticator_repr.Hash.size '\000') in
  let _, _, sk = Signature.generate_key ~algo:Ed25519 () in
  let signature = Signature.sign sk (Bytes.of_string "m") in
  (* The bytes of a signature in an operation. *)
  let encoded_size =
    let public_key =
      let _, pk, _ = Signature.generate_key () in
      pk
    in
    let contents =
      Single
        (Manager_operation
           {
             source = pkh;
             fee = Tez.zero;
             counter = Manager_counter.Internal_for_tests.of_int 1;
             operation = Reveal (Legacy_reveal {public_key; proof = None});
             gas_limit = Gas.Arith.zero;
             storage_limit = Z.zero;
           })
    in
    let shell = {Tezos_base.Operation.branch = Block_hash.zero} in
    fun op_signature ->
      Data_encoding.Binary.length
        Operation.encoding
        {
          shell;
          protocol_data =
            Operation_data {contents; signature = Some op_signature};
        }
      - Data_encoding.Binary.length
          Operation.unsigned_encoding
          (shell, Contents_list contents)
  in
  let with_signature = function
    | Signature_alone _ -> Signature_alone signature
    | For_auth f -> For_auth {f with signature}
  in
  List.iter
    (fun (name, key_name, authenticator_hash) ->
      let simulated =
        Injection.simulation_signature_of ~authenticator_hash ?key_name ()
      in
      (* As [inject_manager_operation]: [preapply] wraps the signature
         with the hash read and the key name given. *)
      let injected =
        Injection.wrap_signature ?authenticator_hash ?key_name signature
      in
      match simulated with
      | None ->
          Alcotest.(check bool)
            (name ^ ": plain, not simulated with a signature")
            true
            (match injected with Signature_alone _ -> true | _ -> false)
      | Some simulated ->
          Alcotest.(check bool)
            (name ^ ": simulated as injected")
            true
            (Op_signature.equal (with_signature simulated) injected) ;
          Alcotest.(check int)
            (name ^ ": sized as injected")
            (encoded_size injected)
            (Injection.op_signature_size
               ?authenticator_hash
               ?for_auth_key_name:key_name
               Ed25519))
    [
      ("no hash", None, None);
      ("hash, default key", None, hash);
      ("hash, named key", Some "k", hash);
    ]

(* Daemons sign the operations of a stateful account with the key of its
   keyring named [key_name] (default: [default]), whatever the key of its
   address: after a rotation, the new default key. *)
let test_signing_key_of_keyring () =
  let pk () =
    let _, pk, _ = Signature.generate_key () in
    pk
  in
  let address_key = pk () and rotated = pk () and other = pk () in
  let source =
    Implicit_account_repr.of_pkh (Signature.Public_key.hash address_key)
  in
  let keys = [("default", rotated); ("other", other)] in
  let signer ?key_name () =
    Injection.signing_key_of_keyring ?key_name source keys
  in
  let is pk = function
    | Ok pk' -> Signature.Public_key.equal pk pk'
    | Error _ -> false
  in
  Alcotest.(check bool) "default key" true (is rotated (signer ())) ;
  Alcotest.(check bool)
    "named key"
    true
    (is other (signer ~key_name:"other" ())) ;
  Alcotest.(check bool)
    "unknown key"
    true
    (Result.is_error (signer ~key_name:"missing" ()))

(* The size of the signature of an operation, as estimated by daemons and
   fee estimations, is that of its encoding, for every scheme, plain or by a
   named key; and an operation fits
   exactly up to the maximal length of an operation. *)
let test_op_signature_size () =
  let contents =
    let pkh, public_key, _ = Signature.generate_key () in
    let source = Implicit_account_repr.of_pkh pkh in
    Contents_list
      (Single
         (Manager_operation
            {
              source;
              fee = Tez.zero;
              counter = Manager_counter.Internal_for_tests.of_int 1;
              operation = Reveal (Legacy_reveal {public_key; proof = None});
              gas_limit = Gas.Arith.zero;
              storage_limit = Z.zero;
            }))
  in
  let shell = {Tezos_base.Operation.branch = Block_hash.zero} in
  let unsigned_length =
    Data_encoding.Binary.length Operation.unsigned_encoding (shell, contents)
  in
  let (Contents_list contents) = contents in
  List.iter
    (fun algo ->
      let _, _, sk = Signature.generate_key ~algo () in
      let signature = Signature.sign sk (Bytes.of_string "m") in
      List.iter
        (fun (case, op_signature, expected) ->
          let length =
            Data_encoding.Binary.length
              Operation.encoding
              {
                shell;
                protocol_data =
                  Operation_data {contents; signature = Some op_signature};
              }
          in
          Alcotest.(check int)
            (Format.asprintf
               "%s (%s)"
               case
               (match algo with
               | Ed25519 -> "Ed25519"
               | Secp256k1 -> "Secp256k1"
               | P256 -> "P256"
               | Bls -> "BLS"
               | Mldsa44 -> "ML-DSA-44"
               | Slhdsa -> "SLH-DSA"
               | Bls48 -> "BLS48-581"))
            (length - unsigned_length)
            expected)
        [
          ("plain", Signature_alone signature, Injection.op_signature_size algo);
          ( "named key",
            For_auth
              {
                authenticator_hash =
                  Bytes.make Authenticator_repr.Hash.size '\000';
                key_name = "default";
                signature;
              },
            Injection.op_signature_size
              ~authenticator_hash:
                (Bytes.make Authenticator_repr.Hash.size '\000')
              algo );
        ])
    Signature.[Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48] ;
  let max = Constants.max_operation_data_length in
  Alcotest.(check bool)
    "fits at the limit"
    true
    (Injection.signed_operation_fits
       ~unsigned_length:(max - 5000)
       ~signature_size:5000) ;
  Alcotest.(check bool)
    "does not fit beyond"
    false
    (Injection.signed_operation_fits
       ~unsigned_length:(max - 5000)
       ~signature_size:5001)

(* The room daemons reserve for the signatures of their operations is that
   of their signing key, and at most that of the largest signatures which
   fit in an operation: those of SLH-DSA. *)
let test_signature_reserve () =
  let hash = Bytes.make Authenticator_repr.Hash.size '\000' in
  let longest = String.make Authenticator_repr.max_key_name_bytes ' ' in
  let named algo =
    Injection.op_signature_size
      ~authenticator_hash:hash
      ~for_auth_key_name:longest
      algo
  in
  let max = Constants.max_operation_data_length in
  Alcotest.(check int)
    "largest signature: SLH-DSA"
    (named Slhdsa)
    Injection.max_op_signature_size ;
  Alcotest.(check bool)
    "fits in an operation"
    true
    (Injection.max_op_signature_size < max) ;
  List.iter
    (fun algo ->
      Alcotest.(check bool)
        "not larger than the largest"
        true
        (named algo <= Injection.max_op_signature_size))
    Signature.algos ;
  Alcotest.(check int)
    "unknown key: the largest"
    Injection.max_op_signature_size
    (Injection.signature_reserve None) ;
  Alcotest.(check int)
    "stateful, ML-DSA-44"
    (Injection.op_signature_size ~authenticator_hash:hash Mldsa44)
    (Injection.signature_reserve ~authenticator_hash:hash (Some Mldsa44)) ;
  Alcotest.(check int)
    "stateful, Ed25519"
    (Injection.op_signature_size ~authenticator_hash:hash Ed25519)
    (Injection.signature_reserve ~authenticator_hash:hash (Some Ed25519)) ;
  Alcotest.(check int)
    "plain, ML-DSA-44"
    (Injection.op_signature_size Mldsa44)
    (Injection.signature_reserve (Some Mldsa44)) ;
  Alcotest.(check int)
    "plain, SLH-DSA"
    (Injection.op_signature_size Slhdsa)
    (Injection.signature_reserve (Some Slhdsa))

(* The signed size of the operations of daemons is checked with the
   signature of their signing key: for a stateful account, of the key of
   its keyring, not the largest one. *)
let test_check_signed_operation_size () =
  let hash = Bytes.make Authenticator_repr.Hash.size '\000' in
  let max = Constants.max_operation_data_length in
  let check name ~unsigned_length ?key_name algo expected =
    Alcotest.(check bool)
      name
      expected
      (Result.is_ok
         (Injection.check_signed_operation_size
            ~unsigned_length
            ~authenticator_hash:hash
            ?key_name
            algo))
  in
  let size = Injection.op_signature_size ~authenticator_hash:hash Slhdsa in
  check "SLH-DSA at the limit" ~unsigned_length:(max - size) Slhdsa true ;
  check
    "SLH-DSA beyond the limit"
    ~unsigned_length:(max - size + 1)
    Slhdsa
    false ;
  (* A key name 5 bytes longer than [default]. *)
  check
    "a longer key name"
    ~unsigned_length:(max - size - 4)
    ~key_name:(String.make 12 'k')
    Slhdsa
    false ;
  check
    "Ed25519: a large operation fits"
    ~unsigned_length:(max - 1000)
    Ed25519
    true ;
  check
    "SLH-DSA: the same operation does not fit"
    ~unsigned_length:(max - 1000)
    Slhdsa
    false

(* The scheme of the key of an address, from its hash. *)
let test_address_key_algo () =
  let run p =
    match Lwt_main.run p with
    | Ok algo -> algo
    | Error trace -> Alcotest.failf "%a" pp_print_trace trace
  in
  let algo =
    Alcotest.testable (fun ppf _ -> Format.pp_print_string ppf "<algo>") ( = )
  in
  let unused name () = Alcotest.failf "%s should not be read" name in
  let pkh, _, _ = Signature.generate_key ~algo:Slhdsa () in
  Alcotest.(check (option algo))
    "tz6: from its hash"
    (Some Signature.Slhdsa)
    (run
       (Injection.address_key_algo
          ~wallet_key:(unused "the key in the wallet")
          ~revealed_key:(unused "the revealed key")
          pkh)) ;
  let pkh, _, _ = Signature.generate_key ~algo:Ed25519 () in
  Alcotest.(check (option algo))
    "tz1: from its hash"
    (Some Signature.Ed25519)
    (run
       (Injection.address_key_algo
          ~wallet_key:(unused "the key in the wallet")
          ~revealed_key:(unused "the revealed key")
          pkh))

(* An account which is not stateful signs with the key of its address,
   not with a key read when it was stateful (before a reorganization): the
   key given by the caller is checked. *)
let test_check_address_key () =
  let pkh, pk, _ = Signature.generate_key () in
  let _, other_pk, _ = Signature.generate_key () in
  let source = Implicit_account_repr.of_pkh pkh in
  let tza = Implicit_account_repr.hash_tza [Bytes.of_string "tza"] in
  let ok ~source pk = Result.is_ok (Injection.check_address_key ~source pk) in
  Alcotest.(check bool) "the key of the address" true (ok ~source pk) ;
  Alcotest.(check bool) "another key" false (ok ~source other_pk) ;
  Alcotest.(check bool)
    "a tza account has no address key"
    false
    (ok ~source:tza pk)

(* The gas of transfers and of staking pseudo-operations on implicit
   accounts is exactly predictable: their gas limit is the simulated gas,
   with no safety guard (as before stateful accounts). The entrypoints of
   the keyring of a stateful account, and calls to originated contracts,
   keep the safety guard. *)
let test_default_safety_guard () =
  let pkh, _, _ = Signature.generate_key () in
  let implicit = Contract.Implicit (Implicit_account_repr.of_pkh pkh) in
  let originated = Contract.Originated Contract_hash.zero in
  let guard destination entrypoint =
    Injection.default_safety_guard_of_operation
      (Transaction
         {
           amount = Tez.zero;
           parameters = Script.unit_parameter;
           entrypoint =
             (if String.equal entrypoint "default" then Entrypoint.default
              else Entrypoint.of_string_strict_exn entrypoint);
           destination;
         })
  in
  List.iter
    (fun (destination, entrypoint, expected) ->
      Alcotest.(check int)
        (Format.asprintf "%a%%%s" Contract.pp destination entrypoint)
        expected
        (Gas.Arith.integral_to_z (guard destination entrypoint) |> Z.to_int))
    [
      (implicit, "default", 0);
      (implicit, "stake", 0);
      (implicit, "unstake", 0);
      (implicit, "finalize_unstake", 0);
      (implicit, "set_delegate_parameters", 0);
      (implicit, "set_keys", 100);
      (implicit, "add_key", 100);
      (implicit, "remove_key", 100);
      (originated, "default", 100);
    ] ;
  Alcotest.(check int)
    "delegation"
    0
    (Gas.Arith.integral_to_z
       (Injection.default_safety_guard_of_operation (Delegation None))
    |> Z.to_int)

(* A wallet whose files are given as JSON strings, by name. *)
class files_wallet (files : (string * string) list) :
  Tezos_client_base.Client_context.wallet =
  object
    method load_passwords = None

    method read_file _path = failwith "files_wallet:read_file"

    method get_base_dir = ""

    method with_lock : type a. (unit -> a Lwt.t) -> a Lwt.t = fun f -> f ()

    method load : type a.
        string -> default:a -> a Data_encoding.encoding -> a tzresult Lwt.t =
      fun name ~default encoding ->
        let open Lwt_result_syntax in
        match List.assoc ~equal:String.equal name files with
        | None -> return default
        | Some json ->
            return
              (Data_encoding.Json.destruct
                 encoding
                 (Ezjsonm.from_string json :> Data_encoding.json))

    method write : type a.
        string -> a -> a Data_encoding.encoding -> unit tzresult Lwt.t =
      fun _ _ _ -> failwith "files_wallet:write"

    method write_durable : type a.
        string -> a -> a Data_encoding.encoding -> unit tzresult Lwt.t =
      fun _ _ _ -> failwith "files_wallet:write_durable"

    method last_modification_time : string -> float option tzresult Lwt.t =
      fun _ -> Lwt_result_syntax.return_none
  end

(* A wallet entry found by the hash of a key must hold this key: an alias
   re-pointed to another address keeps its former keys, which must neither
   sign for the new address nor stand for its key. *)
let test_stale_wallet_entry () =
  let run p = Lwt_main.run p in
  let pkh_a, pk_a, sk_a = Signature.generate_key () in
  let pkh_b, pk_b, _ = Signature.generate_key () in
  let wallet ~pkh =
    new files_wallet
      [
        ( "public key hash",
          Format.asprintf
            {|[{"name": "k", "value": "%a"}]|}
            Signature.Public_key_hash.pp
            pkh );
        ( "public_key",
          Format.asprintf
            {|[{"name": "k", "value": {"locator": "unencrypted:%a", "key": "%a"}}]|}
            Signature.Public_key.pp
            pk_a
            Signature.Public_key.pp
            pk_a );
        ( "secret_key",
          Format.asprintf
            {|[{"name": "k", "value": "unencrypted:%a"}]|}
            Signature.Secret_key.pp
            sk_a );
      ]
  in
  let consistent = wallet ~pkh:pkh_a and stale = wallet ~pkh:pkh_b in
  let ok r = Result.is_ok (run r) in
  Alcotest.(check bool)
    "public key of a consistent entry"
    true
    (ok (Injection.wallet_public_key consistent pkh_a)) ;
  Alcotest.(check bool)
    "secret key of a consistent entry"
    true
    (ok (Injection.wallet_secret_key consistent pk_a)) ;
  Alcotest.(check bool)
    "public key of a stale entry"
    false
    (ok (Injection.wallet_public_key stale pkh_b)) ;
  Alcotest.(check bool)
    "secret key of a stale entry"
    false
    (ok (Injection.wallet_secret_key stale pk_b))

let () =
  Alcotest.run
    ~__FILE__
    Protocol.name
    [
      ("Encodings", qcheck_wrap tests);
      ( "Stateful accounts",
        [
          Alcotest.test_case
            "batch_authenticator_hash"
            `Quick
            test_batch_authenticator_hash;
          Alcotest.test_case "check_key_name" `Quick test_check_key_name;
          Alcotest.test_case
            "simulation signature"
            `Quick
            test_simulation_signature;
          Alcotest.test_case "check_address_key" `Quick test_check_address_key;
          Alcotest.test_case
            "stale wallet entries"
            `Quick
            test_stale_wallet_entry;
          Alcotest.test_case
            "signing_key_of_keyring"
            `Quick
            test_signing_key_of_keyring;
          Alcotest.test_case
            "default safety guard"
            `Quick
            test_default_safety_guard;
          Alcotest.test_case "op_signature_size" `Quick test_op_signature_size;
          Alcotest.test_case "signature_reserve" `Quick test_signature_reserve;
          Alcotest.test_case "address_key_algo" `Quick test_address_key_algo;
          Alcotest.test_case
            "check_signed_operation_size"
            `Quick
            test_check_signed_operation_size;
        ] );
    ]
