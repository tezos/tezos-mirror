(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

open Alpha_context

(* {2 Keyrings, shared with [Init_account]} *)

type error += Invalid_initial_storage of {reason : string}

let () =
  let open Data_encoding in
  register_error_kind
    `Permanent
    ~id:"authenticator.invalid_initial_storage"
    ~title:"Invalid initial storage in Init_account"
    ~description:
      "The initial keyring submitted in the Init_account of a tza account is \
       not a well-formed keyring in Optimized form: a non-empty Michelson \
       sequence of at most 10 (pair string key signature) entries with the \
       keys and their proofs of possession as raw bytes, with distinct and \
       well-formed names, one of them default."
    ~pp:(fun ppf reason ->
      Format.fprintf ppf "Authenticator.Invalid_initial_storage: %s" reason)
    (obj1 (req "reason" (string Plain)))
    (function Invalid_initial_storage {reason} -> Some reason | _ -> None)
    (fun reason -> Invalid_initial_storage {reason})

let keyring_of_initial_storage (expr : Script_repr.expr) :
    Authenticator_repr.keys tzresult =
  let open Result_syntax in
  let open Micheline in
  let invalid reason = tzfail (Invalid_initial_storage {reason}) in
  match root expr with
  | Seq (_, entries) ->
      let* () =
        if Compare.List_length_with.(entries = 0) then invalid "empty keys list"
        else if Compare.List_length_with.(entries > Authenticator_repr.max_keys)
        then invalid "more than 10 keys"
        else return_unit
      in
      let* () =
        record_trace
          (Invalid_initial_storage {reason = "invalid key names"})
          (Contract_manager_storage.check_keyring_names expr)
      in
      List.map_e
        (fun entry ->
          match entry with
          | Prim
              ( _,
                Michelson_v1_primitives.D_Pair,
                [String (_, name); Bytes (_, pk_bytes)],
                [] ) -> (
              match
                Data_encoding.Binary.of_bytes_opt
                  Signature.Public_key.encoding
                  pk_bytes
              with
              | Some pk ->
                  let* () = Authenticator_repr.check_key_name_format name in
                  return (name, pk)
              | None -> invalid "undecodable public-key bytes")
          | Prim (_, Michelson_v1_primitives.D_Pair, [String _; String _], _) ->
              invalid
                "Readable-form key (b58check string); the storage must be \
                 submitted in Optimized form"
          | _ ->
              invalid
                "expected a sequence of (pair string key) entries with keys as \
                 bytes")
        entries
  | _ -> invalid "expected a Michelson sequence"

(* The keyring of an [Init_account]: the Optimized form of the argument of
   [%set_keys], [list (pair (string %name) (key %key) (signature
   %proof_of_possession))]. *)
let decode_initial_keyring (expr : Script_repr.expr) :
    (string * Signature.Public_key.t * Signature.t) list tzresult =
  let open Result_syntax in
  let open Micheline in
  let invalid reason = tzfail (Invalid_initial_storage {reason}) in
  match root expr with
  | Seq (_, entries) ->
      let* () =
        if Compare.List_length_with.(entries = 0) then invalid "empty keys list"
        else if Compare.List_length_with.(entries > Authenticator_repr.max_keys)
        then invalid "more than 10 keys"
        else return_unit
      in
      List.map_e
        (fun entry ->
          match entry with
          | Prim
              ( _,
                Michelson_v1_primitives.D_Pair,
                [
                  String (_, name);
                  Prim
                    ( _,
                      Michelson_v1_primitives.D_Pair,
                      [Bytes (_, pk_bytes); Bytes (_, proof_bytes)],
                      [] );
                ],
                [] ) -> (
              match
                ( Data_encoding.Binary.of_bytes_opt
                    Signature.Public_key.encoding
                    pk_bytes,
                  Data_encoding.Binary.of_bytes_opt
                    Signature.encoding
                    proof_bytes )
              with
              | Some pk, Some proof ->
                  let* () = Authenticator_repr.check_key_name_format name in
                  return (name, pk, proof)
              | None, _ -> invalid "undecodable public-key bytes"
              | Some _, None -> invalid "undecodable proof-of-possession bytes")
          | Prim
              ( _,
                Michelson_v1_primitives.D_Pair,
                [
                  String _;
                  Prim
                    ( _,
                      Michelson_v1_primitives.D_Pair,
                      ([String _; _] | [_; String _]),
                      _ );
                ],
                _ ) ->
              invalid
                "Readable-form key or proof (b58check string); the keyring \
                 must be submitted in Optimized form"
          | _ ->
              invalid
                "expected a sequence of (pair string (pair key signature)) \
                 entries with keys and proofs as bytes")
        entries
  | _ -> invalid "expected a Michelson sequence"

let keys_of_proven_keyring proven : Authenticator_repr.keys =
  List.map (fun (name, pk, _proof) -> (name, pk)) proven

let proven_keyring_of_initial_keyring expr =
  let open Result_syntax in
  let* proven = decode_initial_keyring expr in
  let* () =
    record_trace
      (Invalid_initial_storage {reason = "invalid key names"})
      (Contract_manager_storage.check_decoded_keyring
         (keys_of_proven_keyring proven))
  in
  return proven

let keyring_storage_expr (keys : Authenticator_repr.keys) : Script.expr =
  let open Micheline in
  let loc = dummy_location in
  strip_locations
    (Seq
       ( loc,
         List.map
           (fun (name, pk) ->
             Prim
               ( loc,
                 Michelson_v1_primitives.D_Pair,
                 [
                   String (loc, name);
                   Bytes
                     ( loc,
                       Data_encoding.Binary.to_bytes_exn
                         Signature.Public_key.encoding
                         pk );
                 ],
                 [] ))
           keys ))

(* The cost of the check of the proof of possession of the BLS key [bls_pk]
   of a keyring: as for a [Reveal] or an [Update_consensus_key]. *)
let bls_proof_cost bls_pk =
  let open Saturation_repr.Syntax in
  let size = Bls.Public_key.size bls_pk in
  Operation_costs.serialization_cost size
  + Michelson_v1_gas.Cost_of.Interpreter.check_signature_on_algo Bls size

(* The keyring storage is built from the keyring of the operation (without
   its proofs), serialized and hashed: its bytes are fewer than those of
   the keyring of the operation, which bound these costs. *)
let keyring_checks_cost initial_keyring =
  let open Result_syntax in
  let+ bytes = Script_repr.force_bytes initial_keyring in
  let max_keys = Saturation_repr.safe_int Authenticator_repr.max_keys in
  Gas.(
    (max_keys *@ Michelson_v1_gas.Cost_of.Typechecking.public_key_optimized_max)
    +@ max_keys *@ Michelson_v1_gas.Cost_of.Typechecking.signature_optimized_max
    +@ Script_repr.serialization_cost_estimated_from_bytes (Bytes.length bytes)
    +@ Michelson_v1_gas.Cost_of.Interpreter.blake2b bytes)

let install_keyring ctxt source ~initial_keyring ~check_keys =
  let open Lwt_result_syntax in
  let*? checks_cost = keyring_checks_cost initial_keyring in
  let*? ctxt = Gas.consume ctxt checks_cost in
  let*? initial_keyring, ctxt =
    Script.force_decode_in_context
      ~consume_deserialization_gas:Always
      ctxt
      initial_keyring
  in
  (* Checked during the validation of an [Init_account], and again here:
     the same checks either way. *)
  let*? proven = proven_keyring_of_initial_keyring initial_keyring in
  let*? ctxt = check_keys ctxt proven in
  (* Fees may have emptied the source since validation. *)
  let* () = Contract.must_be_allocated ctxt (Contract.Implicit source) in
  (* The storage of the keyring, which the address of a tza account
     commits to: the keys without their proofs, which are not stored. *)
  let initial_storage = keyring_storage_expr (keys_of_proven_keyring proven) in
  Internal_for_authenticator_contract.install_at_implicit
    ctxt
    source
    ~initial_storage:(Script.lazy_expr initial_storage)

(* {2 The upgrader} *)

type error +=
  | Not_direct_call of {
      sender : Destination.t;
      source : Implicit_account_repr.t;
    }
  | Tza_source of {source : Implicit_account_repr.t}
  | Already_stateful of {source : Implicit_account_repr.t}
  | Non_zero_amount of {amount : Tez.t}
  | Unrevealed_key of {source : Implicit_account_repr.t}
  | Invalid_acknowledgment_signature of {source : Implicit_account_repr.t}

let () =
  let open Data_encoding in
  register_error_kind
    `Permanent
    ~id:"upgrader.not_direct_call"
    ~title:"Upgrader not called directly by the account"
    ~description:
      "The upgrader contract upgrades the account which calls it, and only \
       from a transaction emitted by this account (its sender is its source): \
       a contract cannot upgrade the account which called it."
    ~pp:(fun ppf (sender, source) ->
      Format.fprintf
        ppf
        "The upgrader was called by %a in an operation of %a: it only upgrades \
         an implicit account which calls it directly."
        Destination.pp
        sender
        Implicit_account_repr.pp
        source)
    (obj2
       (req "sender" Destination.encoding)
       (req "source" Implicit_account_repr.encoding))
    (function
      | Not_direct_call {sender; source} -> Some (sender, source) | _ -> None)
    (fun (sender, source) -> Not_direct_call {sender; source}) ;
  register_error_kind
    `Permanent
    ~id:"upgrader.tza_source"
    ~title:"Upgrader called by a tza account"
    ~description:
      "A tza account is a stateful account from its creation: it cannot be \
       upgraded."
    ~pp:(fun ppf source ->
      Format.fprintf
        ppf
        "%a is a tza account: it cannot be upgraded."
        Implicit_account_repr.pp
        source)
    (obj1 (req "source" Implicit_account_repr.encoding))
    (function Tza_source {source} -> Some source | _ -> None)
    (fun source -> Tza_source {source}) ;
  register_error_kind
    `Branch
    ~id:"upgrader.already_stateful"
    ~title:"Account already stateful"
    ~description:
      "The account calling the upgrader is a stateful account already."
    ~pp:(fun ppf source ->
      Format.fprintf
        ppf
        "%a is a stateful account already."
        Implicit_account_repr.pp
        source)
    (obj1 (req "source" Implicit_account_repr.encoding))
    (function Already_stateful {source} -> Some source | _ -> None)
    (fun source -> Already_stateful {source}) ;
  register_error_kind
    `Permanent
    ~id:"upgrader.non_zero_amount"
    ~title:"Tez sent to the upgrader"
    ~description:"The upgrader holds no tez: it must be called with amount 0."
    ~pp:(fun ppf amount ->
      Format.fprintf
        ppf
        "The upgrader was called with %a tez instead of 0."
        Tez.pp
        amount)
    (obj1 (req "amount" Tez.encoding))
    (function Non_zero_amount {amount} -> Some amount | _ -> None)
    (fun amount -> Non_zero_amount {amount}) ;
  register_error_kind
    `Branch
    ~id:"upgrader.unrevealed_key"
    ~title:"Upgrade of an account whose key is not revealed"
    ~description:
      "The upgrader installs the revealed key of the account as the default \
       key of its keyring: the key must be revealed first (possibly by a \
       Reveal earlier in the same batch)."
    ~pp:(fun ppf source ->
      Format.fprintf
        ppf
        "The key of %a must be revealed before it upgrades."
        Implicit_account_repr.pp
        source)
    (obj1 (req "source" Implicit_account_repr.encoding))
    (function Unrevealed_key {source} -> Some source | _ -> None)
    (fun source -> Unrevealed_key {source}) ;
  register_error_kind
    `Permanent
    ~id:"upgrader.invalid_acknowledgment_signature"
    ~title:"Invalid acknowledgment of an upgrade"
    ~description:
      "The acknowledgment given to the upgrader is not a signature, by the \
       revealed key of the account, of the packed acknowledgment statement of \
       the upgrade."
    ~pp:(fun ppf source ->
      Format.fprintf
        ppf
        "The acknowledgment of the upgrade of %a is not a signature of its \
         acknowledgment statement by its key."
        Implicit_account_repr.pp
        source)
    (obj1 (req "source" Implicit_account_repr.encoding))
    (function
      | Invalid_acknowledgment_signature {source} -> Some source | _ -> None)
    (fun source -> Invalid_acknowledgment_signature {source})

(* The reads of the upgrader are charged as storage reads: it is called
   like a contract, possibly many times in a block. [read_bytes] is the
   size of the value read. *)
let read_cost ~read_bytes =
  Storage_costs.read_access
    ~path_length:(3 + Implicit_account_repr.Index.path_length)
    ~read_bytes

let check_call ~(sender : Destination.t) ~source ~amount =
  let open Result_syntax in
  let* () = error_unless Tez.(amount = zero) (Non_zero_amount {amount}) in
  let* () =
    match sender with
    | Contract (Implicit pkh) when Implicit_account_repr.equal pkh source ->
        return_unit
    | _ -> tzfail (Not_direct_call {sender; source})
  in
  error_when (Implicit_account_repr.is_tza source) (Tza_source {source})

let check_not_stateful ctxt source =
  let open Lwt_result_syntax in
  let* ctxt, stateful =
    Internal_for_authenticator_contract.is_installed_carbonated ctxt source
  in
  let*? () = error_when stateful (Already_stateful {source}) in
  return ctxt

let revealed_key ctxt source =
  let open Lwt_result_syntax in
  let*? ctxt = Gas.consume ctxt (read_cost ~read_bytes:0) in
  let* revealed = Contract.is_manager_key_revealed ctxt source in
  let*? () = error_unless revealed (Unrevealed_key {source}) in
  let* public_key = Contract.get_manager_key ctxt source in
  let*? ctxt =
    Gas.consume
      ctxt
      (read_cost
         ~read_bytes:
           (Data_encoding.Binary.length
              Signature.Public_key.encoding
              public_key))
  in
  return (ctxt, public_key)

let check_rescue_key_scheme (rescue_key : Signature.public_key) =
  match rescue_key with
  | Slhdsa _ -> Result_syntax.return_unit
  | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Bls48 _ ->
      Result_syntax.tzfail Contract_manager_storage.Invalid_rescue_key_scheme

let install_own_key ctxt source public_key ~rescue_key =
  let open Lwt_result_syntax in
  (* Built by the protocol from checked keys, the keyring is well formed
     (the key of the account named [default], and the rescue key): it is
     not checked as the keyring of an [Init_account]. It is charged once:
     its serialization, and its hash (as recorded by
     [install_at_implicit]); its write is carbonated. *)
  let storage =
    keyring_storage_expr
      [
        (Authenticator_repr.default_key_name, public_key);
        (Authenticator_repr.rescue_key_name, rescue_key);
      ]
  in
  let*? ctxt = Gas.consume ctxt (Script.micheline_serialization_cost storage) in
  let bytes = Data_encoding.Binary.to_bytes_exn Script.expr_encoding storage in
  let*? ctxt =
    Gas.consume ctxt (Michelson_v1_gas.Cost_of.Interpreter.blake2b bytes)
  in
  let*? ctxt = Gas.consume ctxt (read_cost ~read_bytes:0) in
  let* () = Contract.must_be_allocated ctxt (Contract.Implicit source) in
  Internal_for_authenticator_contract.install_at_implicit
    ctxt
    source
    ~initial_storage:(Script.lazy_expr storage)

(* {3 Acknowledgment} *)

let acknowledgment_statement ~chain_id account rescue_public_key =
  Format.asprintf
    "Tezos: upgrade account %s on chain %s to a stateful account with rescue \
     key %s. The rescue key cannot recover a lost key. It can be used to \
     recover the funds of this account if the network deprecates an insecure \
     signature scheme."
    (Implicit_account_repr.to_b58check account)
    (Chain_id.to_b58check chain_id)
    (Signature.Public_key.to_b58check rescue_public_key)

let acknowledgment_expr ~chain_id account rescue_public_key =
  Micheline.strip_locations
    (Micheline.String
       ( Micheline.dummy_location,
         acknowledgment_statement ~chain_id account rescue_public_key ))

let pack expr =
  Data_encoding.(
    Binary.to_bytes_exn (tup2 (Fixed.string Plain 1) Script.expr_encoding))
    ("\x05", expr)

let acknowledgment_bytes ~chain_id account rescue_public_key =
  pack (acknowledgment_expr ~chain_id account rescue_public_key)

let check_acknowledgment ctxt ~chain_id source ~key ~rescue_public_key
    ~signature =
  let open Result_syntax in
  let expr = acknowledgment_expr ~chain_id source rescue_public_key in
  let* ctxt = Gas.consume ctxt (Script.micheline_serialization_cost expr) in
  let bytes = pack expr in
  let* ctxt =
    Gas.consume
      ctxt
      (Michelson_v1_gas.Cost_of.Interpreter.check_signature key bytes)
  in
  let* () =
    error_unless
      (Signature.check key signature bytes)
      (Invalid_acknowledgment_signature {source})
  in
  return ctxt
