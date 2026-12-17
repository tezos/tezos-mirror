(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Protocol (keyrings)
    Invocation: dune exec src/proto_027_PsVienna/lib_protocol/test/integration/operations/main.exe \
                  -- --file test_keyring_bls_proofs.ml
    Subject:    Every key enters a keyring with a proof of possession: in
                the [initial_keyring] of an [Init_account], which has the
                type of the argument of [%set_keys], and in the arguments
                of [%set_keys] and [%add_key]. Test scheme, domain, account
                and gas checks. *)

open Protocol
open Alpha_context

let new_bls () = Account.new_account ~algo:Signature.Bls ()

let new_ed25519 () = Account.new_account ~algo:Signature.Ed25519 ()

let proof_of source account =
  Authenticator_helpers.keyring_proof ~source account

let no_proof = Signature.zero

(* A BLS signature of the public key of [account] which is not a proof of
   possession: the same bytes, signed outside of the proof-of-possession
   domain. *)
let not_a_proof (account : Account.t) =
  match (account.sk, account.pk) with
  | Bls sk, Bls pk ->
      Signature.of_bls
        (Signature.Bls.sign
           sk
           (Data_encoding.Binary.to_bytes_exn
              Signature.Bls.Public_key.encoding
              pk))
  | _ -> Stdlib.failwith "not a BLS account"

let expect ~loc predicate errs =
  if
    List.exists
      (function Environment.Ecoproto_error err -> predicate err | _ -> false)
      errs
  then Lwt_result_syntax.return_unit
  else failwith "%s: unexpected errors: %a" loc Error_monad.pp_print_trace errs

let expect_validate_error ~loc predicate blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.validate_operation
      ~expect_failure:(expect ~loc predicate)
      inc
      op
  in
  return_unit

let expect_apply_error ~loc predicate blk op =
  let open Lwt_result_syntax in
  let* inc = Incremental.begin_construction blk in
  let* (_ : Incremental.t) =
    Incremental.add_operation
      ~expect_apply_failure:(expect ~loc predicate)
      inc
      op
  in
  return_unit

(* {2 Init_account} *)

let tza_of ~storage_expr ~salt =
  let storage_bytes =
    Data_encoding.Binary.to_bytes_exn Script.expr_encoding storage_expr
  in
  Implicit_account_repr.hash_tza
    [
      Script_expr_hash.to_bytes Authenticator_repr.keyring_code_hash;
      storage_bytes;
      salt;
    ]

(* The [Init_account] of the tza account committing [keys], followed by
   the rescue key, with [proofs] (in the order of the keys) followed by the
   proof of the rescue key, signed by its [default] key [signer]: the
   operation, the prefunded account, and the block. *)
let init_account ~salt ~signer ~keys ~proofs blk bootstrap =
  let open Lwt_result_syntax in
  let rescue = Authenticator_helpers.rescue_account () in
  let keys = Authenticator_helpers.with_rescue_key ~rescue_key:rescue.pk keys in
  let proofs tza =
    proofs tza @ [Authenticator_helpers.keyring_proof ~source:tza rescue]
  in
  let storage_expr = Authenticator_helpers.keyring_storage keys in
  let salt = Bytes.of_string salt in
  let tza = tza_of ~storage_expr ~salt in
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
      ~salt
      ~proofs:(proofs tza)
      (B blk)
      ~source:tza
      ~keys
  in
  let* op =
    Op.sign (B blk) (signer : Account.t).sk (Context.branch (B blk)) contents
  in
  return (op, tza, blk)

let is_installed blk tza =
  let open Lwt_result_wrap_syntax in
  let* ctxt = Context.get_alpha_ctxt (B blk) in
  let*@ installed = Internal_for_authenticator_contract.is_installed ctxt tza in
  return installed

(* A keyring is committed with the proofs of its keys, in their order;
   then the BLS keys sign for the account. The proofs are not part of the
   address. *)
let test_init_account_with_proofs () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let bls = new_bls () and ed = new_ed25519 () and bls2 = new_bls () in
  let keys = [("default", bls.pk); ("ed", ed.pk); ("b", bls2.pk)] in
  let* op, tza, blk =
    init_account
      ~salt:"with-proofs"
      ~signer:bls
      ~keys
      ~proofs:(fun source -> List.map (proof_of source) [bls; ed; bls2])
      blk
      bootstrap
  in
  let* blk = Block.bake ~operation:op blk in
  let* installed = is_installed blk tza in
  Assert.equal_bool ~loc:__LOC__ installed true

(* The rescue key check must see the stored public key, not the pair
   of that key and its proof in the operation. *)
let test_init_account_rescue_key () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let signer = new_ed25519 () in
  let keys = [("default", signer.pk)] in
  let* op, tza, blk =
    init_account
      ~salt:"rescue"
      ~signer
      ~keys
      ~proofs:(fun source -> [proof_of source signer])
      blk
      bootstrap
  in
  let* blk = Block.bake ~operation:op blk in
  let* stored =
    Authenticator_helpers.read_keyring (B blk) (Contract.Implicit tza)
  in
  let rescue =
    List.assoc_opt ~equal:String.equal Authenticator_repr.rescue_key_name stored
  in
  Assert.equal_bool
    ~loc:__LOC__
    (Option.equal
       Signature.Public_key.equal
       rescue
       (Some (Authenticator_helpers.rescue_key ())))
    true

let test_init_account_all_schemes () =
  let open Lwt_result_syntax in
  let* blk, bootstrap =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let signer = new_ed25519 () in
  let accounts =
    [
      ("default", signer);
      ("secp", Account.new_account ~algo:Secp256k1 ());
      ("p256", Account.new_account ~algo:P256 ());
      ("bls", new_bls ());
      ("ml", Account.new_account ~algo:Mldsa44 ());
      ("slh", Account.new_account ~algo:Slhdsa ());
      ("bls48", Account.new_account ~algo:Bls48 ());
    ]
  in
  let keys =
    List.map (fun (name, (account : Account.t)) -> (name, account.pk)) accounts
  in
  let* op, tza, blk =
    init_account
      ~salt:"all-schemes"
      ~signer
      ~keys
      ~proofs:(fun source ->
        List.map (fun (_, account) -> proof_of source account) accounts)
      blk
      bootstrap
  in
  let* blk = Block.bake ~operation:op blk in
  let* installed = is_installed blk tza in
  Assert.equal_bool ~loc:__LOC__ installed true

let test_wrong_account_all_schemes () =
  let open Lwt_result_syntax in
  let source = Implicit_account_repr.of_pkh (new_ed25519 ()).pkh in
  let other = Implicit_account_repr.of_pkh (new_ed25519 ()).pkh in
  List.iter_es
    (fun algo ->
      let account = Account.new_account ~algo () in
      let proof = proof_of source account in
      let check source =
        Operation.check_keyring_proof
          ~chain_id:Chain_id.zero
          ~source
          ~public_key:account.pk
          proof
      in
      let* () = Assert.equal_bool ~loc:__LOC__ (check source) true in
      Assert.equal_bool ~loc:__LOC__ (check other) false)
    Signature.[Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48]

let test_init_account_bound_proofs () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let ed = new_ed25519 () and extra = new_ed25519 () in
  let wrong_source = Implicit_account_repr.of_pkh ed.pkh in
  List.iter_es
    (fun (salt, make_proof) ->
      let* op, tza, blk =
        init_account
          ~salt
          ~signer:ed
          ~keys:[("default", ed.pk); ("e", extra.pk)]
          ~proofs:(fun source -> [proof_of source ed; make_proof source])
          blk
          bootstrap
      in
      expect_apply_error
        ~loc:__LOC__
        (function
          | Validate_errors.Manager.Invalid_keyring_proof {source; public_key}
            ->
              Implicit_account_repr.equal source tza
              && Signature.Public_key.equal public_key extra.pk
          | _ -> false)
        blk
        op)
    [
      ("account", fun _ -> proof_of wrong_source extra);
      ( "chain",
        fun source ->
          Authenticator_helpers.keyring_proof
            ~chain_id:(Chain_id.of_b58check_exn "NetXdQprcVkpaWU")
            ~source
            extra );
      ( "domain",
        fun source -> Op.consensus_key_proof ~delegate:source extra.sk extra.pk
      );
    ]

(* A BLS key whose proof is not a BLS signature: [Invalid_keyring_proof], at
   validation. *)
let test_init_account_wrong_proof_scheme () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let ed = new_ed25519 () and bls = new_bls () and bls2 = new_bls () in
  let is_wrong_scheme expected = function
    | Validate_errors.Manager.Invalid_keyring_proof {public_key; source = _} ->
        Signature.Public_key.equal public_key expected.Account.pk
    | _ -> false
  in
  let* op, _tza, blk =
    init_account
      ~salt:"missing"
      ~signer:ed
      ~keys:[("default", ed.pk); ("b", bls.pk)]
      ~proofs:(fun source -> [proof_of source ed; no_proof])
      blk
      bootstrap
  in
  let* () = expect_validate_error ~loc:__LOC__ (is_wrong_scheme bls) blk op in
  let* op, _tza, blk =
    init_account
      ~salt:"missing-second"
      ~signer:ed
      ~keys:[("default", ed.pk); ("b", bls.pk); ("c", bls2.pk)]
      ~proofs:(fun source ->
        [proof_of source ed; proof_of source bls; no_proof])
      blk
      bootstrap
  in
  expect_validate_error ~loc:__LOC__ (is_wrong_scheme bls2) blk op

(* The keyring of an [Init_account] has the type of the argument of
   [%set_keys]: for the same keys and proofs, the same Micheline. *)
let test_init_account_keyring_is_set_keys_argument () =
  let ed = new_ed25519 () and bls = new_bls () in
  let source = Implicit_account_repr.of_pkh ed.pkh in
  let keys =
    Authenticator_helpers.with_rescue_key [("default", ed.pk); ("b", bls.pk)]
  in
  let proofs =
    List.map
      (proof_of source)
      [ed; bls; Authenticator_helpers.rescue_account ()]
  in
  let initial_keyring =
    Authenticator_helpers.initial_keyring_of_storage
      (Authenticator_helpers.keyring_storage keys)
      proofs
  in
  let set_keys_argument =
    Authenticator_helpers.keyring_parameter
      (List.map2
         ~when_different_lengths:()
         (fun (name, pk) proof -> (name, pk, proof))
         keys
         proofs
      |> WithExceptions.Result.get_ok ~loc:__LOC__)
  in
  Assert.equal
    ~loc:__LOC__
    (fun a b ->
      Bytes.equal
        (Data_encoding.Binary.to_bytes_exn Script.expr_encoding a)
        (Data_encoding.Binary.to_bytes_exn Script.expr_encoding b))
    "the keyring of an Init_account is the argument of %set_keys"
    Michelson_v1_printer.print_expr
    initial_keyring
    set_keys_argument

(* A keyring without its proofs (the storage of a keyring, which the
   address commits to) or with a proof in Readable form is rejected with
   [Invalid_initial_storage], at validation. *)
let test_init_account_keyring_without_proofs () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let ed = new_ed25519 () in
  let rescue = Authenticator_helpers.rescue_account () in
  let keys = Authenticator_helpers.with_rescue_key [("default", ed.pk)] in
  let storage_expr = Authenticator_helpers.keyring_storage keys in
  let readable_proof source =
    let open Environment.Micheline in
    let pair a b = Prim (0, Michelson_v1_primitives.D_Pair, [a; b], []) in
    strip_locations
      (Seq
         ( 0,
           [
             pair
               (String (0, "default"))
               (pair
                  (Bytes
                     ( 0,
                       Data_encoding.Binary.to_bytes_exn
                         Signature.Public_key.encoding
                         ed.pk ))
                  (String (0, Signature.to_b58check (proof_of source ed))));
             root
               (Authenticator_helpers.keyring_entry_parameter
                  ( Authenticator_repr.rescue_key_name,
                    rescue.pk,
                    proof_of source rescue ));
           ] ))
  in
  List.iter_es
    (fun (salt, initial_keyring) ->
      let salt = Bytes.of_string salt in
      let tza = tza_of ~storage_expr ~salt in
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
          ~salt
          ~initial_keyring:(initial_keyring tza)
          (B blk)
          ~source:tza
          ~keys
      in
      let* op = Op.sign (B blk) ed.sk (Context.branch (B blk)) contents in
      expect_validate_error
        ~loc:__LOC__
        (function
          | Authenticator.Invalid_initial_storage _ -> true | _ -> false)
        blk
        op)
    [("no-proofs", fun _ -> storage_expr); ("readable-proof", readable_proof)]

(* An invalid proof (a signature of the key outside of the
   proof-of-possession domain), and the proof of another key: the
   operation is valid, its application fails with [Invalid_keyring_proof],
   and the account is not initialized. *)
let test_init_account_incorrect_proof () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let ed = new_ed25519 () and bls = new_bls () and other = new_bls () in
  let is_incorrect = function
    | Validate_errors.Manager.Invalid_keyring_proof {public_key; source = _} ->
        Signature.Public_key.equal public_key bls.pk
    | _ -> false
  in
  List.iter_es
    (fun (salt, proof) ->
      let* op, tza, blk =
        init_account
          ~salt
          ~signer:ed
          ~keys:[("default", ed.pk); ("b", bls.pk)]
          ~proofs:(fun source -> [proof_of source ed; proof source])
          blk
          bootstrap
      in
      let* () = expect_apply_error ~loc:__LOC__ is_incorrect blk op in
      (* Included, it fails: the fees are taken. *)
      let* blk = Block.bake ~allow_manager_failures:true ~operation:op blk in
      let* installed = is_installed blk tza in
      Assert.equal_bool ~loc:__LOC__ installed false)
    [
      ("not-a-proof", fun _ -> not_a_proof bls);
      ("other-key", fun source -> proof_of source other);
    ]

(* Each key comes with its own proof: the proofs of two BLS keys swapped
   fail the operation. *)
let test_init_account_proofs_in_order () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let ed = new_ed25519 () and bls = new_bls () and bls2 = new_bls () in
  let* op, tza, blk =
    init_account
      ~salt:"swapped"
      ~signer:ed
      ~keys:[("default", ed.pk); ("b", bls.pk); ("c", bls2.pk)]
      ~proofs:(fun source -> List.map (proof_of source) [ed; bls2; bls])
      blk
      bootstrap
  in
  let* () =
    expect_apply_error
      ~loc:__LOC__
      (function
        | Validate_errors.Manager.Invalid_keyring_proof _ -> true | _ -> false)
      blk
      op
  in
  let* blk = Block.bake ~allow_manager_failures:true ~operation:op blk in
  let* installed = is_installed blk tza in
  Assert.equal_bool ~loc:__LOC__ installed false

(* Validation reserves the gas of the verification of each proof, as for a
   [Reveal]: with less remaining gas, the operation is invalid. *)
let test_init_account_proofs_gas_reserved () =
  let open Lwt_result_syntax in
  let bls = new_bls () and bls2 = new_bls () and ed = new_ed25519 () in
  let source = Implicit_account_repr.of_pkh ed.pkh in
  let keys = [("default", ed.pk); ("b", bls.pk); ("c", bls2.pk)] in
  let cost (account : Account.t) =
    Saturation_repr.to_int
      (Operation_costs.check_keyring_proof_cost ~source ~public_key:account.pk)
  in
  let needed = Gas.fp_of_milligas_int (cost ed + cost bls + cost bls2) in
  let check remaining_gas =
    Environment.wrap_tzresult
      (Authenticator.check_init_account_proofs
         remaining_gas
         source
         (List.map2
            ~when_different_lengths:()
            (fun (name, pk) account -> (name, pk, proof_of source account))
            keys
            [ed; bls; bls2]
         |> WithExceptions.Result.get_ok ~loc:__LOC__))
  in
  let* () =
    match check needed with
    | Ok () -> return_unit
    | Error errs ->
        failwith
          "the reserved gas should suffice: %a"
          Error_monad.pp_print_trace
          errs
  in
  match check (Gas.Arith.sub needed (Gas.fp_of_milligas_int 1)) with
  | Ok () -> failwith "expected Insufficient_gas_for_manager"
  | Error errs ->
      expect
        ~loc:__LOC__
        (function
          | Validate_errors.Manager.Insufficient_gas_for_manager -> true
          | _ -> false)
        errs

(* {2 The entrypoints of the keyring} *)

let is_reject reason = function
  | Script_interpreter_errors.Reject (_, expr, _) -> (
      match Environment.Micheline.root expr with
      | String (_, s) -> String.equal s ("authenticator: " ^ reason)
      | _ -> false)
  | _ -> false

let self_call blk contract entrypoint parameter =
  Op.transaction
    ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
    ~parameters:(Script.lazy_expr parameter)
    (B blk)
    contract
    contract
    Tez.zero

let add_key blk contract entry =
  self_call
    blk
    contract
    "add_key"
    (Authenticator_helpers.keyring_entry_parameter entry)

(* [entries], followed by the rescue key with its proof. *)
let set_keys blk contract entries =
  let rescue = Authenticator_helpers.rescue_account () in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  let entries =
    entries
    @ [
        ( Authenticator_repr.rescue_key_name,
          rescue.pk,
          Authenticator_helpers.keyring_proof ~source rescue );
      ]
  in
  self_call
    blk
    contract
    "set_keys"
    (Authenticator_helpers.keyring_parameter entries)

let keyring_names blk contract =
  let open Lwt_result_syntax in
  let+ keyring = Authenticator_helpers.read_keyring (B blk) contract in
  List.map fst keyring

(* With its proof, a key is added by [%add_key] and set by [%set_keys];
   the proof is not stored. *)
let test_entrypoints_with_proofs () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  let* account = Context.Contract.manager (B blk) contract in
  let bls = new_bls () and bls2 = new_bls () and ed = new_ed25519 () in
  let* op = add_key blk contract ("b", bls.pk, proof_of source bls) in
  let* blk = Block.bake ~operation:op blk in
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  let* () =
    Assert.equal_bool
      ~loc:__LOC__
      (List.exists
         (fun (name, pk) ->
           String.equal name "b" && Signature.Public_key.equal pk bls.pk)
         keyring)
      true
  in
  let* default_proof =
    Authenticator_helpers.proof_of_possession ~source account.pk
  in
  let* op =
    set_keys
      blk
      contract
      [
        ("default", account.pk, default_proof);
        ("c", bls2.pk, proof_of source bls2);
        ("ed", ed.pk, proof_of source ed);
      ]
  in
  let* blk = Block.bake ~operation:op blk in
  let* names = keyring_names blk contract in
  Assert.equal
    ~loc:__LOC__
    (List.equal String.equal)
    "keyring"
    (Format.pp_print_list Format.pp_print_string)
    names
    ["default"; "c"; "ed"; "rescue_key"]

(* Retaining a key does not exempt it from the proof check. Use a
   well-formed SLH-DSA proof for another account to exercise verification
   independently of the signature format. *)
let test_set_keys_retained_proofs () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  let* owner = Context.Contract.manager (B blk) contract in
  let retained = Account.new_account ~algo:Slhdsa () in
  let extra = new_ed25519 () in
  let proof = proof_of source retained in
  let* op = add_key blk contract ("retained", retained.pk, proof) in
  let* blk = Block.bake ~operation:op blk in
  let default_proof = proof_of source owner in
  let extra_proof = proof_of source extra in
  let replace default retained_proof =
    set_keys
      blk
      contract
      [
        ("default", owner.pk, default);
        ("retained", retained.pk, retained_proof);
        ("extra", extra.pk, extra_proof);
      ]
  in
  let reject default retained_proof =
    let* op = replace default retained_proof in
    expect_apply_error ~loc:__LOC__ (is_reject "invalid_keyring_proof") blk op
  in
  let* () = reject no_proof proof in
  let* () =
    reject
      default_proof
      (proof_of (Implicit_account_repr.of_pkh extra.pkh) retained)
  in
  let* op = replace default_proof proof in
  let* blk = Block.bake ~operation:op blk in
  let* names = keyring_names blk contract in
  Assert.equal
    ~loc:__LOC__
    (List.equal String.equal)
    "keyring"
    (Format.pp_print_list Format.pp_print_string)
    names
    ["default"; "retained"; "extra"; "rescue_key"]

(* The shell checks the size of the whole signed operation before parsing
   its contents. Keep the signer and parent block fixed across both calls. *)
let test_set_keys_size () =
  let open Lwt_result_syntax in
  let* blk, contract =
    Context.init_with_constants_gen
      ~algo:Ed25519
      Context.T1
      {Context.default_test_constants with consensus_threshold_size = 0}
  in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  let entry name =
    let key = Account.new_account ~algo:Signature.Slhdsa () in
    (name, key.pk, proof_of source key)
  in
  let eight =
    List.map entry ["default"; "rescue_key"; "a"; "b"; "c"; "d"; "e"; "f"]
  in
  let signed_size entries =
    let+ op =
      self_call
        blk
        contract
        "set_keys"
        (Authenticator_helpers.keyring_parameter entries)
    in
    Data_encoding.Binary.length Operation.encoding op
  in
  let* size_eight = signed_size eight in
  let* size_nine = signed_size (entry "g" :: eight) in
  let limit = Constants_repr.max_operation_data_length in
  let* () = Assert.is_true ~loc:__LOC__ (size_eight <= limit) in
  Assert.is_true ~loc:__LOC__ (size_nine > limit)

let test_entrypoints_reject_proofs () =
  let open Lwt_result_syntax in
  let* blk, contract = Context.init1 ~consensus_threshold_size:0 () in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let source = Implicit_account_repr.of_pkh (Context.Contract.pkh contract) in
  let* account = Context.Contract.manager (B blk) contract in
  let* default_proof =
    Authenticator_helpers.proof_of_possession ~source account.pk
  in
  let bls = new_bls () and other = new_bls () and ed = new_ed25519 () in
  (* An Ed25519 signature is not a BLS signature. *)
  let ed_signature = Signature.sign ed.sk (Bytes.of_string "proof") in
  let cases =
    [
      (fun () ->
        add_key
          blk
          contract
          ("ed", ed.pk, Op.consensus_key_proof ~delegate:source ed.sk ed.pk));
      (fun () -> add_key blk contract ("b", bls.pk, no_proof));
      (fun () -> add_key blk contract ("b", bls.pk, ed_signature));
      (fun () -> add_key blk contract ("b", bls.pk, not_a_proof bls));
      (fun () -> add_key blk contract ("b", bls.pk, proof_of source other));
      (fun () ->
        set_keys
          blk
          contract
          [("default", account.pk, default_proof); ("b", bls.pk, no_proof)]);
      (fun () ->
        set_keys
          blk
          contract
          [
            ("default", account.pk, default_proof);
            ("b", bls.pk, proof_of source other);
          ]);
    ]
  in
  let* () =
    List.iter_es
      (fun op ->
        let* op = op () in
        expect_apply_error
          ~loc:__LOC__
          (is_reject "invalid_keyring_proof")
          blk
          op)
      cases
  in
  let* names = keyring_names blk contract in
  Assert.equal
    ~loc:__LOC__
    (List.equal String.equal)
    "keyring"
    (Format.pp_print_list Format.pp_print_string)
    names
    ["default"; "rescue_key"]

(* Measure just the proof checks. A transaction receipt also includes
   decoding and storage, which can hide a missing verification charge. *)
let test_proof_charges () =
  let open Lwt_result_wrap_syntax in
  let* blk, _ =
    Context.init1 ~consensus_threshold_size:0 ~tz7_account_enable:true ()
  in
  let* ctxt = Context.get_alpha_ctxt (B blk) in
  let before =
    Gas.set_limit
      ctxt
      (Gas.Arith.fp (Constants.hard_gas_limit_per_operation ctxt))
  in
  let constants = Contract_helpers.default_step_constants in
  let source = constants.payer in
  let proven_keys =
    List.mapi
      (fun n algo ->
        let account = Account.new_account ~algo () in
        let name = if n = 0 then "default" else Format.sprintf "key%d" n in
        ((name, account.pk), proof_of source account))
      Signature.[Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48]
  in
  let keys = List.map fst proven_keys in
  let expected public_key =
    Gas.fp_of_milligas_int
      (Saturation_repr.to_int
         (Operation_costs.check_keyring_proof_cost ~source ~public_key))
  in
  let total =
    List.fold_left
      (fun sum (_, pk) -> Gas.Arith.add sum (expected pk))
      Gas.Arith.zero
      keys
  in
  let check label gas after =
    Assert.equal
      ~loc:__LOC__
      Gas.Arith.equal
      label
      Gas.Arith.pp
      (Gas.consumed ~since:before ~until:after)
      gas
  in
  let*?@ after =
    Authenticator.apply_init_account_proofs
      before
      ~chain_id:constants.chain_id
      source
      (List.map (fun ((name, pk), proof) -> (name, pk, proof)) proven_keys)
  in
  let* () = check "Init_account proofs" total after in
  let open Script_typed_ir in
  let entries =
    List.map
      (fun ((name, pk), proof) ->
        ( WithExceptions.Result.get_ok
            ~loc:__LOC__
            (Script_string.of_string name),
          (pk, Script_signature.make proof) ))
      proven_keys
  in
  let run arg =
    let*@ _, after =
      Script_native.execute
        (before, constants)
        Keyring_kind
        arg
        Script_list.empty
    in
    return after
  in
  let* after = run (L (Script_list.of_list entries)) in
  let* () = check "%set_keys proofs" total after in
  List.iter_es
    (fun ((_, (pk, _)) as entry) ->
      let* after = run (R (L entry)) in
      check "%add_key proof" (expected pk) after)
    entries

(* {2 The upgrader} *)

(* The upgrader installs the revealed key of the account: a BLS key was
   revealed with its proof of possession (since protocol S, which
   unrevealed the tz4 accounts revealed before), and needs no other. *)
let test_upgrade_bls_account () =
  let open Lwt_result_syntax in
  let* blk, bootstrap = Context.init1 ~consensus_threshold_size:0 () in
  let bls = new_bls () in
  let contract = Contract.of_pkh bls.pkh in
  let* op =
    Op.transaction (B blk) bootstrap contract (Tez.of_mutez_exn 50_000_000L)
  in
  let* blk = Block.bake ~operation:op blk in
  let* op = Op.revelation (B blk) bls.pk in
  let* blk = Block.bake ~operation:op blk in
  let* blk = Authenticator_helpers.upgrade blk contract in
  let* keyring = Authenticator_helpers.read_keyring (B blk) contract in
  Assert.equal_bool
    ~loc:__LOC__
    (match keyring with
    | [("default", pk); ("rescue_key", _)] ->
        Signature.Public_key.equal pk bls.pk
    | _ -> false)
    true

let tests =
  [
    Tztest.tztest
      "Init_account: store the SLH-DSA rescue key without its proof"
      `Quick
      test_init_account_rescue_key;
    Tztest.tztest
      "Init_account: all key schemes"
      `Quick
      test_init_account_all_schemes;
    Tztest.tztest
      "Init_account: keys with their proofs"
      `Quick
      test_init_account_with_proofs;
    Tztest.tztest
      "Keyring: proofs bind the account for all schemes"
      `Quick
      test_wrong_account_all_schemes;
    Tztest.tztest
      "Init_account: proofs bind the account, chain and purpose"
      `Quick
      test_init_account_bound_proofs;
    Tztest.tztest
      "Init_account: a zero signature cannot stand in for a BLS proof"
      `Quick
      test_init_account_wrong_proof_scheme;
    Tztest.tztest
      "Init_account: its keyring is the argument of %set_keys"
      `Quick
      test_init_account_keyring_is_set_keys_argument;
    Tztest.tztest
      "Init_account: a keyring without its proofs is rejected"
      `Quick
      test_init_account_keyring_without_proofs;
    Tztest.tztest
      "Init_account: invalid proofs and proofs of other keys fail"
      `Quick
      test_init_account_incorrect_proof;
    Tztest.tztest
      "Init_account: the proofs follow the order of the keys"
      `Quick
      test_init_account_proofs_in_order;
    Tztest.tztest
      "Init_account: validation reserves the gas of the proofs"
      `Quick
      test_init_account_proofs_gas_reserved;
    Tztest.tztest
      "%add_key and %set_keys: keys with their proofs"
      `Quick
      test_entrypoints_with_proofs;
    Tztest.tztest
      "%set_keys: eight SLH-DSA proofs fit with an Ed25519 signer, nine exceed \
       the size limit"
      `Quick
      test_set_keys_size;
    Tztest.tztest
      "%set_keys: check proofs for retained keys"
      `Quick
      test_set_keys_retained_proofs;
    Tztest.tztest
      "%add_key and %set_keys: missing and invalid proofs"
      `Quick
      test_entrypoints_reject_proofs;
    Tztest.tztest
      "Init_account, %set_keys and %add_key: exact proof charges"
      `Quick
      test_proof_charges;
    Tztest.tztest
      "the upgrader installs a revealed BLS key"
      `Quick
      test_upgrade_bls_account;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("keyring proofs", tests)]
  |> Lwt_main.run
