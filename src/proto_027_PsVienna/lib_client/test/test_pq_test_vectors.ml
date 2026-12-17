(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Client, Protocol (stateful accounts, rescue keys)
    Invocation:   dune exec src/proto_027_PsVienna/lib_client/test/main.exe \
                  -- --file test_pq_test_vectors.ml
    Subject:      The test vectors of stateful and tza accounts and of rescue
                  keys, for wallets and SDKs ([pq_test_vectors.json]):
                  regenerates them from the code of the client and of the
                  protocol, and checks that they match the file.

                  To regenerate the file (after a deliberate change of a
                  format), run from the root of the repository:
                  dune exec src/proto_alpha/lib_client/test/main.exe \
                  -- --file test_pq_test_vectors.ml -a regenerate=true
*)

open Protocol
open Alpha_context

let file_name = "pq_test_vectors.json"

let path = project_root // Filename.dirname __FILE__ // file_name

let hex bytes = Hex.show (Hex.of_bytes bytes)

let bytes_of_hex h = Hex.to_bytes_exn (`Hex h)

let string s : Data_encoding.json = `String s

let to_binary encoding v = Data_encoding.Binary.to_bytes_exn encoding v

let to_json encoding v = Data_encoding.Json.construct encoding v

(* The chain of the vectors: mainnet. *)
let chain_id = Chain_id.of_b58check_exn "NetXdQprcVkpaWU"

let branch = Block_hash.hash_string ["tezos-pq-test-vectors"]

(* Keys are derived from fixed 32-byte seeds, so that the vectors are
   reproducible. *)
let seed label =
  Tezos_crypto.Blake2B.(
    to_bytes (hash_string ["tezos-pq-test-vectors:"; label]))

type key = {
  label : string;
  algo : Signature.algo;
  seed : bytes;
  pkh : Signature.public_key_hash;
  pk : Signature.public_key;
  sk : Signature.secret_key;
}

let key label algo =
  let seed = seed label in
  let pkh, pk, sk = Signature.generate_key ~algo ~seed () in
  {label; algo; seed; pkh; pk; sk}

let ed25519 = key "ed25519" Signature.Ed25519

let mldsa44 = key "ml-dsa-44" Signature.Mldsa44

let bls = key "bls" Signature.Bls

let slhdsa = key "slh-dsa-sha2-128s" Signature.Slhdsa

(* The rescue key of the accounts of the vectors: an SLH-DSA key, named
   [rescue_key] in every keyring, which never signs operations. *)
let rescue = key "rescue-key" Signature.Slhdsa

let all_keys = [ed25519; bls; mldsa44; slhdsa; rescue]

let rescue_entry = (Authenticator_repr.rescue_key_name, rescue.pk)

let algo_name = function
  | Signature.Ed25519 -> "ed25519"
  | Signature.Secp256k1 -> "secp256k1"
  | Signature.P256 -> "p256"
  | Signature.Bls -> "bls"
  | Signature.Mldsa44 -> "ml-dsa-44"
  | Signature.Slhdsa -> "slh-dsa-sha2-128s"
  | Signature.Bls48 -> "bls48-581"

let bls_proof_json proof : (string * Data_encoding.json) list =
  [
    ("bls_proof", string (Signature.to_b58check proof));
    ("bls_proof_bytes", string (hex (Signature.to_bytes proof)));
  ]

(* Octez signs with ML-DSA-44 and SLH-DSA in hedged mode (fresh
   randomness): its signatures cannot be reproduced. The vectors use the
   deterministic variants of FIPS 204 (randomness of 32 zero bytes) and of
   FIPS 205 (randomness [PK.seed]) over the message Octez signs (the
   Blake2b digest of the watermarked bytes); the test checks them with the
   verification of Octez. *)
let sign ~watermark key bytes =
  let digest () =
    Tezos_crypto.Blake2B.(
      to_bytes
        (hash_bytes
           (match watermark with
           | None -> [bytes]
           | Some w -> [Signature.bytes_of_watermark w; bytes])))
  in
  match key.sk with
  | Signature.Mldsa44 _ ->
      (* The key pair of the seed, as [Signature.generate_key] derives it. *)
      let signing_key, _ =
        WithExceptions.Result.get_ok ~loc:__LOC__
        @@ Octez_ml_dsa.Ml_dsa_44.generate_key_pair ~seed:key.seed
      in
      let signature =
        match
          Octez_ml_dsa.Ml_dsa_44.sign
            ~randomness:
              (Bytes.make Octez_ml_dsa.Ml_dsa_44.signing_randomness_size '\000')
            signing_key
            (digest ())
        with
        | Ok s -> Octez_ml_dsa.Ml_dsa_44.signature_to_bytes s
        | Error e -> Stdlib.failwith e
      in
      (Signature.Mldsa44
         (WithExceptions.Option.get ~loc:__LOC__
         @@ Tezos_crypto.Signature.Mldsa44.of_bytes_opt signature)
        : Signature.t)
  | Signature.Slhdsa sk ->
      let open Octez_slh_dsa.Slh_dsa in
      let secret_key =
        WithExceptions.Option.get ~loc:__LOC__
        @@ secret_key_of_bytes_opt
             Sha2_128s
             (to_binary Tezos_crypto.Signature.Slhdsa.Secret_key.encoding sk)
      in
      (* A public key is [PK.seed] followed by [PK.root]. *)
      let pk_seed =
        Bytes.sub (secret_key_to_public_key secret_key) 0 (seed_size Sha2_128s)
      in
      let signature = sign ~randomness:pk_seed ~secret_key (digest ()) in
      Signature.Slhdsa
        (WithExceptions.Option.get ~loc:__LOC__
        @@ Tezos_crypto.Signature.Slhdsa.of_bytes_opt signature)
  | _ -> Signature.sign ?watermark key.sk bytes

let keyring_proof ~source pk =
  let msg = Operation.keyring_proof_message ~chain_id ~source ~public_key:pk in
  let module Keys = Tezos_client_base.Client_keys in
  let subject : Keys.key_proof_subject =
    {
      purpose = Keyring;
      chain_id;
      account = Implicit_account_repr.to_account_hash source;
      public_key = pk;
    }
  in
  if not (Bytes.equal (Keys.key_proof_message subject) msg) then
    Test.fail "signer and protocol disagree on the keyring proof message" ;
  let proof =
    match List.find (fun k -> Signature.Public_key.equal k.pk pk) all_keys with
    | Some ({sk = Mldsa44 _ | Slhdsa _; _} as k) -> sign ~watermark:None k msg
    | Some k -> Keys.sign_key_proof ~subject k.sk
    | None -> Test.fail "unknown key %a" Signature.Public_key.pp pk
  in
  if not (Operation.check_keyring_proof ~chain_id ~source ~public_key:pk proof)
  then Test.fail "invalid keyring proof" ;
  proof

let check_signature ~watermark key signature bytes =
  if not (Signature.check ?watermark key.pk signature bytes) then
    Test.fail "invalid %s signature in the vectors" (algo_name key.algo)

let key_json k : Data_encoding.json =
  `O
    ([
       ("label", string k.label);
       ("scheme", string (algo_name k.algo));
       ("seed", string (hex k.seed));
       ("secret_key", string (Signature.Secret_key.to_b58check k.sk));
       ("public_key", string (Signature.Public_key.to_b58check k.pk));
       ( "public_key_bytes",
         string (hex (to_binary Signature.Public_key.encoding k.pk)) );
     ]
    @
    (* Post-quantum keys only live in keyrings: their hashes are not
       addresses. *)
    match k.algo with
    | Signature.Mldsa44 | Signature.Slhdsa -> []
    | _ ->
        [
          ( "public_key_hash",
            string (Signature.Public_key_hash.to_b58check k.pkh) );
        ])

let signature_json signature : (string * Data_encoding.json) list =
  [
    ("signature", string (Signature.to_b58check signature));
    ("signature_bytes", string (hex (Signature.to_bytes signature)));
  ]

(* Plain signatures, by each scheme a keyring accepts, of the same
   message, with the watermark of operations. *)
let signatures () =
  let message = Bytes.of_string "Tezos post-quantum test vector" in
  `A
    (List.map
       (fun key ->
         let watermark = Some Signature.Generic_operation in
         let signature = sign ~watermark key message in
         check_signature ~watermark key signature message ;
         `O
           ([
              ("key", string key.label);
              ("message", string (hex message));
              ("watermark", string "03");
            ]
           @ (let watermarked = Bytes.cat (Bytes.of_string "\003") message in
              match key.algo with
              | Signature.Bls ->
                  (* BLS (MinPk, proof-of-possession ciphersuite) signs the
                     watermarked bytes themselves. *)
                  [("signed_bytes", string (hex watermarked))]
              | _ ->
                  (* The other schemes sign the Blake2b digest of the
                     watermarked bytes. *)
                  [
                    ( "signed_digest",
                      string
                        (hex
                           Tezos_crypto.Blake2B.(
                             to_bytes (hash_bytes [watermarked]))) );
                  ])
           @ [
               ( "octez_signs_deterministically",
                 `Bool
                   (match key.algo with
                   | Signature.Mldsa44 | Signature.Slhdsa -> false
                   | _ -> true) );
             ]
           @ signature_json signature))
       all_keys)

(* Keyrings: their storage, its binary encoding, hash and the tza
   addresses they commit. *)
let keyring_keys = [("default", ed25519.pk); ("pq", mldsa44.pk); rescue_entry]

(* The keyring that [%set_keys] installs in place of [keyring_keys] (see
   [keyring_changes]): with a BLS key and an SLH-DSA key. *)
let new_keyring_keys =
  [
    ("default", ed25519.pk);
    ("bls", bls.pk);
    ("slh-dsa", slhdsa.pk);
    rescue_entry;
  ]

(* The keyring of a tza account whose [Init_account] carries the proof of
   possession of a BLS key. *)
let bls_keyring_keys = [("default", ed25519.pk); ("bls", bls.pk); rescue_entry]

let keyring_json keys =
  let storage = Tza_account.initial_storage_expr ~keys in
  let storage_bytes = Tza_account.initial_storage_bytes ~keys in
  `O
    [
      ( "keys",
        `A
          (List.map
             (fun (name, pk) ->
               `O
                 [
                   ("name", string name);
                   ("public_key", string (Signature.Public_key.to_b58check pk));
                 ])
             keys) );
      ("storage_micheline", to_json Script.expr_encoding storage);
      ("storage_bytes", string (hex storage_bytes));
      ( "authenticator_hash",
        string (hex (Authenticator_repr.Hash.of_keyring_bytes storage_bytes)) );
    ]

let tza_address ~keys ~salt =
  match Tza_account.derive ~keys ~salt with
  | Ok a -> a
  | Error e -> Test.fail "%a" pp_print_trace e

let tza_json ~keys ~salt =
  let address = tza_address ~keys ~salt in
  `O
    [
      ("keyring", keyring_json keys);
      ("salt", string (hex salt));
      ("address", string (Implicit_account_repr.to_b58check address));
      ( "address_bytes",
        string (hex (to_binary Implicit_account_repr.encoding address)) );
      ( "contract_bytes",
        string (hex (to_binary Contract.encoding (Contract.Implicit address)))
      );
    ]

let tza_addresses () =
  `A
    [
      tza_json ~keys:[("default", ed25519.pk); rescue_entry] ~salt:Bytes.empty;
      tza_json
        ~keys:[("default", mldsa44.pk); rescue_entry]
        ~salt:(Bytes.of_string "\001");
      tza_json ~keys:keyring_keys ~salt:(Bytes.make 32 '\255');
    ]

(* Operations. *)
let manager ~source ~counter operation =
  Manager_operation
    {
      source;
      fee = Tez.of_mutez_exn 10_000L;
      counter = Manager_counter.Internal_for_tests.of_int counter;
      operation;
      gas_limit = Gas.Arith.integral_of_int_exn 10_000;
      storage_limit = Z.of_int 1_000;
    }

let unsigned_bytes (op : _ operation) =
  Operation.serialize_unsigned_operation Operation.unsigned_encoding op

(* [sign_operation ?key_name ?authenticator_hash key contents] signs
   [contents] as the client does: a plain signature without a key name, a
   named-key signature otherwise. Returns the signed operation and the
   bytes signed (after the watermark). *)
let sign_operation ?key_name ?authenticator_hash ~keys key contents =
  let unsigned : _ Alpha_context.operation =
    {shell = {branch}; protocol_data = {contents; signature = None}}
  in
  let op_bytes = unsigned_bytes unsigned in
  (* The key which signs is the key of the keyring that the signature
     names ([default] for a plain signature). *)
  (match
     Injection.signing_key_of_keyring
       ?key_name
       (Implicit_account_repr.Forbidden.of_pkh key.pkh)
       keys
   with
  | Ok pk when Signature.Public_key.equal pk key.pk -> ()
  | _ -> Test.fail "%s is not the key named in the keyring" key.label) ;
  let signed_bytes =
    Injection.signed_bytes_of_manager_operation
      ~chain_id
      ?authenticator_hash
      ?key_name
      op_bytes
  in
  let watermark = Some Signature.Generic_operation in
  let signature = sign ~watermark key signed_bytes in
  let op : _ Alpha_context.operation =
    {
      unsigned with
      protocol_data =
        {
          contents;
          signature =
            Some
              (Injection.wrap_signature ?authenticator_hash ?key_name signature);
        };
    }
  in
  (* Checked by the protocol, as for any operation of an account. *)
  (match Operation.check_account_op_signature ~chain_id key.pk op with
  | Ok () -> ()
  | Error e -> Test.fail "%a" pp_print_trace (Environment.wrap_tztrace e)) ;
  (op, op_bytes, signed_bytes)

let operation_json ?key_name ?authenticator_hash ?(keys = keyring_keys)
    ~description key contents =
  let op, op_bytes, signed_bytes =
    sign_operation ?key_name ?authenticator_hash ~keys key contents
  in
  let packed = Operation.pack op in
  `O
    [
      ("description", string description);
      ("signer", string key.label);
      ("chain_id", string (Chain_id.to_b58check chain_id));
      ("operation", to_json Operation.encoding packed);
      ("unsigned_bytes", string (hex op_bytes));
      ( "signed_suffix",
        string
          (hex
             (Bytes.sub
                signed_bytes
                (Bytes.length op_bytes)
                (Bytes.length signed_bytes - Bytes.length op_bytes))) );
      ("signed_bytes", string (hex signed_bytes));
      ("watermark", string "03");
      ( "signed_operation_bytes",
        string (hex (to_binary Operation.encoding packed)) );
      ( "operation_hash",
        string (Operation_hash.to_b58check (Operation.hash_packed packed)) );
    ]

let authenticator_hash_of keys =
  Authenticator_repr.Hash.of_keyring_bytes
    (Tza_account.initial_storage_bytes ~keys)

(* The operation creating the tza account of [keys]: its [Init_account]
   (tag 116), with the proofs of possession of its keys, its rescue key
   included. Its named-key signature carries the hash of the keyring which
   the [Init_account] commits. *)
let init_account_salt = Bytes.of_string "salt"

let init_account_contents ~keys =
  let salt = init_account_salt in
  let source = tza_address ~keys ~salt in
  let proven_keys =
    List.map (fun (name, pk) -> (name, pk, keyring_proof ~source pk)) keys
  in
  let init =
    manager
      ~source
      ~counter:1
      (Init_account
         {
           authenticator_code_hash = Tza_account.authenticator_code_hash;
           initial_keyring =
             Script.lazy_expr
               (Tza_account.initial_keyring_expr ~keys:proven_keys);
           salt;
         })
  in
  Single init

let init_account_batch () =
  let contents = init_account_contents ~keys:keyring_keys in
  let bls_contents = init_account_contents ~keys:bls_keyring_keys in
  `A
    [
      operation_json
        ~description:
          "Init_account of a tza account, named-key signature by its default \
           key"
        ~authenticator_hash:(authenticator_hash_of keyring_keys)
        ed25519
        contents;
      operation_json
        ~description:
          "Init_account of a tza account, named-key signature by its key pq"
        ~authenticator_hash:(authenticator_hash_of keyring_keys)
        ~key_name:"pq"
        mldsa44
        contents;
      operation_json
        ~description:
          "Init_account of a tza account whose keyring holds a BLS key: the \
           Init_account carries the proofs of possession of its keys in \
           initial_keyring; named-key signature by its key bls"
        ~keys:bls_keyring_keys
        ~authenticator_hash:(authenticator_hash_of bls_keyring_keys)
        ~key_name:"bls"
        bls
        bls_contents;
    ]

(* The tza account of [keyring_keys], once initialized. *)
let tza_source () = tza_address ~keys:keyring_keys ~salt:init_account_salt

(* A transaction of the tza account of [keyring_keys], once initialized,
   signed by each of its keys; then, once [%set_keys] installed
   [new_keyring_keys], by its SLH-DSA key. *)
let named_key_transactions () =
  let source = tza_source () in
  let transaction ~counter =
    Single
      (manager
         ~source
         ~counter
         (Transaction
            {
              amount = Tez.of_mutez_exn 1_000_000L;
              parameters = Script.unit_parameter;
              entrypoint = Entrypoint.default;
              destination =
                Contract.Implicit
                  (Implicit_account_repr.Forbidden.of_pkh ed25519.pkh);
            }))
  in
  let sign ~keys ~counter ~context (key_name, key) =
    operation_json
      ~description:
        (Format.sprintf
           "Transaction of a stateful account%s, named-key signature by its \
            key %s (%s)"
           context
           key_name
           (algo_name key.algo))
      ~keys
      ~key_name
      ~authenticator_hash:(authenticator_hash_of keys)
      key
      (transaction ~counter)
  in
  `A
    (List.map
       (sign ~keys:keyring_keys ~counter:3 ~context:"")
       [("default", ed25519); ("pq", mldsa44)]
    @ List.map
        (sign
           ~keys:new_keyring_keys
           ~counter:5
           ~context:" (after keyring_changes.set_keys)")
        [("slh-dsa", slhdsa)])

let print_michelson node =
  Format.asprintf
    "%a"
    Micheline_printer.print_expr
    (Micheline_printer.printable
       Michelson_v1_primitives.string_of_prim
       (Micheline.strip_locations node))

(* Calls of the tza account of [keyring_keys] to its keyring, with BLS keys
   and their proofs of possession: [%add_key] and [%set_keys] (which
   installs [new_keyring_keys]), two alternatives from [keyring_keys] (same
   counter), signed by its default key. *)
let keyring_changes () =
  let source = tza_source () in
  let entry (name, pk) = (name, pk, keyring_proof ~source pk) in
  let call ~entrypoint ~description node =
    let contents =
      Single
        (manager
           ~source
           ~counter:4
           (Transaction
              {
                amount = Tez.zero;
                parameters = Script.lazy_expr (Micheline.strip_locations node);
                entrypoint = Entrypoint.of_string_strict_exn entrypoint;
                destination = Contract.Implicit source;
              }))
    in
    [
      ("entrypoint", string entrypoint);
      ("parameter_michelson", string (print_michelson node));
      ( "parameter_micheline",
        to_json Script.expr_encoding (Micheline.strip_locations node) );
      ( "operation",
        operation_json
          ~description
          ~key_name:"default"
          ~authenticator_hash:(authenticator_hash_of keyring_keys)
          ed25519
          contents );
    ]
  in
  let ((_, _, proof) as bls_entry) = entry ("bls", bls.pk) in
  `O
    [
      ( "add_key",
        `O
          (call
             ~entrypoint:"add_key"
             ~description:
               "Call to %add_key of the keyring of a stateful account: a BLS \
                key with its proof of possession (an alternative to the call \
                to %set_keys, from the same keyring)"
             (Client_proto_context.keyring_entry_node bls_entry)
          @ bls_proof_json proof) );
      ( "set_keys",
        `O
          (call
             ~entrypoint:"set_keys"
             ~description:
               "Call to %set_keys of the keyring of a stateful account: the \
                new keyring, with the proofs of possession of its keys; an \
                alternative to the call to %add_key, from the same keyring"
             (Micheline.Seq
                ( 0,
                  List.map
                    (fun k -> Client_proto_context.keyring_entry_node (entry k))
                    new_keyring_keys ))
          @ bls_proof_json proof
          @ [("new_keyring", keyring_json new_keyring_keys)]) );
    ]

(* The upgrade of an implicit account: its acknowledgment and the parameter of
   the upgrader. *)
let upgrade () =
  let account = Implicit_account_repr.Forbidden.of_pkh ed25519.pkh in
  let rescue_public_key = rescue.pk in
  let proof = keyring_proof ~source:account rescue_public_key in
  let statement =
    Upgrader.acknowledgment_statement ~chain_id account rescue_public_key
  in
  let acknowledgment_bytes =
    Upgrader.acknowledgment_bytes ~chain_id account rescue_public_key
  in
  let acknowledgment = sign ~watermark:None ed25519 acknowledgment_bytes in
  check_signature ~watermark:None ed25519 acknowledgment acknowledgment_bytes ;
  `O
    [
      ("account", string (Implicit_account_repr.to_b58check account));
      ("chain_id", string (Chain_id.to_b58check chain_id));
      ( "upgrader",
        string (Contract_hash.to_b58check Contract.upgrader_contract_hash) );
      ( "rescue_public_key",
        string (Signature.Public_key.to_b58check rescue_public_key) );
      ( "rescue_proof_message",
        string
          (hex
             (Operation.keyring_proof_message
                ~chain_id
                ~source:account
                ~public_key:rescue_public_key)) );
      ("rescue_proof", string (Signature.to_b58check proof));
      ("acknowledgment_statement", string statement);
      ("acknowledgment_bytes", string (hex acknowledgment_bytes));
      ("acknowledgment_signature", string (Signature.to_b58check acknowledgment));
      ( "parameter",
        string
          (Client_proto_context.upgrader_parameter
             ~rescue_public_key
             ~rescue_proof:proof
             ~acknowledgment:
               (Format.sprintf "%S" (Signature.to_b58check acknowledgment))) );
    ]

let vectors () : Data_encoding.json =
  `O
    [
      ( "description",
        string
          "Test vectors of stateful and tza accounts and of rescue keys (see \
           docs/alpha/pq_accounts.rst). Generated by \
           src/proto_alpha/lib_client/test/test_pq_test_vectors.ml; do not \
           edit. Hexadecimal strings have no 0x prefix. ML-DSA-44 and SLH-DSA \
           signatures use the deterministic variants of FIPS 204 and FIPS 205; \
           Octez signs in hedged mode, so its signatures differ but verify the \
           same. The keys are derived from their seeds as Octez derives them \
           (for SLH-DSA, a derivation specific to Octez: use the secret keys). \
           Every keyring holds an SLH-DSA key named rescue_key, which never \
           signs operations. The signatures and encodings are checked, but the \
           operations are not validated: branch, fees, counters, gas and \
           storage limits are placeholders. The secret keys and seeds are \
           public: never use these keys on any chain." );
      ( "constants",
        `O
          [
            ("chain_id", string (Chain_id.to_b58check chain_id));
            ("branch", string (Block_hash.to_b58check branch));
            ( "keyring_code_hash",
              string
                (Script_expr_hash.to_b58check
                   Tza_account.authenticator_code_hash) );
            ( "keyring_code_hash_bytes",
              string
                (hex
                   (Script_expr_hash.to_bytes
                      Tza_account.authenticator_code_hash)) );
            ("init_account_tag", `Float 116.);
            ("for_auth_suffix_tag", `Float 254.);
          ] );
      ("keys", `A (List.map key_json all_keys));
      ("signatures", signatures ());
      ("keyring", keyring_json keyring_keys);
      ("tza_addresses", tza_addresses ());
      ("init_account", init_account_batch ());
      ("keyring_changes", keyring_changes ());
      ("named_key_signatures", named_key_transactions ());
      ("upgrade", upgrade ());
    ]

let to_string json =
  Data_encoding.Json.to_string ~newline:true ~minify:false json

let () =
  Test.register
    ~__FILE__
    ~title:(Protocol.name ^ ": PQ test vectors are up to date")
    ~tags:["client"; "pq"; "test_vectors"]
  @@ fun () ->
  let generated = to_string (vectors ()) in
  if Cli.get_bool ~default:false "regenerate" then (
    write_file path ~contents:generated ;
    Log.info "Wrote %s" path ;
    unit)
  else
    let expected = read_file path in
    if not (String.equal generated expected) then
      Test.fail
        "%s is not what the code generates. If the change is deliberate, \
         regenerate it (see the header of %s)."
        path
        __FILE__ ;
    unit
