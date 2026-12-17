(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

open Alpha_context

type error +=
  | Authenticator_hash_mismatch of {
      source : Implicit_account_repr.t;
      expected : Authenticator_repr.Hash.t option;
      provided : Authenticator_repr.Hash.t option;
    }

let () =
  let open Data_encoding in
  register_error_kind
    `Branch
    ~id:"authenticator_contract.authenticator_hash_mismatch"
    ~title:"Authenticator hash mismatch"
    ~description:
      "The authenticator hash carried by the signature of a manager operation \
       is not the hash of the current authenticator of its source. Once the \
       authenticator of an account was modified, its operations must be signed \
       with a named-key signature carrying this hash."
    ~pp:(fun ppf (source, expected, provided) ->
      let pp_hash =
        Format.pp_print_option
          ~none:(fun ppf () -> Format.pp_print_string ppf "none")
          Authenticator_repr.Hash.pp
      in
      Format.fprintf
        ppf
        "The operation of %a carries the authenticator hash %a, expected %a."
        Implicit_account_repr.pp
        source
        pp_hash
        provided
        pp_hash
        expected)
    (obj3
       (req "source" Implicit_account_repr.encoding)
       (opt "expected" Authenticator_repr.Hash.encoding)
       (opt "provided" Authenticator_repr.Hash.encoding))
    (function
      | Authenticator_hash_mismatch {source; expected; provided} ->
          Some (source, expected, provided)
      | _ -> None)
    (fun (source, expected, provided) ->
      Authenticator_hash_mismatch {source; expected; provided})

type error +=
  | Tza_account_not_initialized of Implicit_account_repr.t
  | Unknown_key_name of {key_name : string}
  | Rescue_key_cannot_sign

let () =
  let open Data_encoding in
  register_error_kind
    `Branch
    ~id:"authenticator_contract.tza_account_not_initialized"
    ~title:"tza account not initialized"
    ~description:
      "The source of this manager operation is a tza account with no installed \
       authenticator; its first operation must be (or be batched behind) an \
       Init_account committing its keys."
    ~pp:(fun ppf source ->
      Format.fprintf
        ppf
        "The tza account %a is not initialized; submit an Init_account first."
        Implicit_account_repr.pp
        source)
    (obj1 (req "source" Implicit_account_repr.encoding))
    (function Tza_account_not_initialized source -> Some source | _ -> None)
    (fun source -> Tza_account_not_initialized source) ;
  (* Permanent: the name is looked up in the keyring whose hash the
     signature carries (the hashes are compared first), which this hash
     fixes: on any branch, the name is absent from it. *)
  register_error_kind
    `Permanent
    ~id:"authenticator_contract.unknown_key_name"
    ~title:"Signature by an unknown key"
    ~description:
      "The signature of a manager operation names a key absent from the \
       keyring of its source, whose hash it carries."
    ~pp:(fun ppf key_name ->
      Format.fprintf
        ppf
        "The signature names the key %S, which is absent from the keyring."
        key_name)
    (obj1 (req "key_name" (string Plain)))
    (function Unknown_key_name {key_name} -> Some key_name | _ -> None)
    (fun key_name -> Unknown_key_name {key_name}) ;
  (* The rescue key never signs: it is a recovery anchor for a future
     amendment. A key also held under another name signs under that
     name. *)
  register_error_kind
    `Permanent
    ~id:"rescue_key.cannot_sign"
    ~title:"Signature by a rescue key"
    ~description:
      "The signature of an operation names the key rescue_key, which never \
       authorizes an operation."
    ~pp:(fun ppf () ->
      Format.fprintf
        ppf
        "The signature is by the key named \"rescue_key\", which cannot sign.")
    Data_encoding.empty
    (function Rescue_key_cannot_sign -> Some () | _ -> None)
    (fun () -> Rescue_key_cannot_sign)

type keyring = {
  hash : Authenticator_repr.Hash.t;
  keys : (string * Signature.public_key) list;
  access_cost : Gas.cost;
}

type authenticator = Manager_key of Signature.public_key | Keyring of keyring

let is_stateful = function Keyring _ -> true | Manager_key _ -> false

(* The keyring of [source] if it is stateful, read within [gas_limit] (none:
   unlimited, and not measured). Its read is measured, so that the same gas
   is charged on the same context; [access_cost] also covers the read of the
   hash and the decoding of the keys. *)
let stored_keyring ctxt ~gas_limit source =
  let open Lwt_result_syntax in
  let* hash = Internal_for_authenticator_contract.find_hash ctxt source in
  match hash with
  | None -> return_none
  | Some hash ->
      let limited =
        match gas_limit with
        | Some gas_limit -> Gas.set_limit ctxt gas_limit
        | None -> Gas.set_unlimited ctxt
      in
      let* after_read, keyring = Contract.read_keyring limited source in
      let keys = Option.fold ~none:[] ~some:fst keyring in
      let access_cost =
        Gas.(
          Internal_for_authenticator_contract.hash_read_cost (Some hash)
          +@ cost_of_gas (consumed ~since:limited ~until:after_read)
          +@ Saturation_repr.safe_int (List.length keys)
             *@ Michelson_v1_gas.Cost_of.Typechecking.public_key_optimized_max)
      in
      return_some (Keyring {hash; keys; access_cost})

(* The keyring committed by the [initial_keyring] of an [Init_account] of
   gas limit [gas_limit], with the hash it will be stored with. It is
   decoded only if the [Init_account] can pay for its decoding and the
   checks of its keys (as charged by its validation), within the limits of
   an operation: an operation without enough gas is rejected before that
   work, with the (permanent) errors of the validation of the
   [Init_account]. Its [access_cost] is the computation of its hash. *)
let committed_keyring ctxt ~initial_keyring ~gas_limit =
  let open Result_syntax in
  let* () =
    Gas.check_gas_limit
      ~hard_gas_limit_per_operation:
        (Constants.hard_gas_limit_per_operation ctxt)
      ~gas_limit
  in
  let* remaining_gas =
    record_trace Validate_errors.Manager.Gas_quota_exceeded_init_deserialize
    @@ Script.consume_decoding_gas (Gas.Arith.fp gas_limit) initial_keyring
  in
  let* checks_cost = Authenticator.init_account_checks_cost initial_keyring in
  let* (_ : Gas.Arith.fp) =
    record_trace Validate_errors.Manager.Insufficient_gas_for_manager
    @@ Gas.consume_from remaining_gas checks_cost
  in
  let* keyring_expr = Script_repr.force_decode initial_keyring in
  let* proven = Authenticator.proven_keyring_of_initial_keyring keyring_expr in
  let keys = Authenticator.keys_of_proven_keyring proven in
  (* The hash is the one of the stored keyring, which has no proofs. *)
  let storage = Authenticator.keyring_storage_expr keys in
  let* bytes = Script_repr.force_bytes (Script_repr.lazy_expr storage) in
  return
    (Keyring
       {
         hash = Authenticator_repr.Hash.of_keyring ~storage;
         keys;
         access_cost = Michelson_v1_gas.Cost_of.Interpreter.blake2b bytes;
       })

let manager_key public_key = Manager_key public_key

(* Whether [key] is the key of the address of [source] (an implicit account
   upgraded in place). *)
let is_address_key source key =
  match Implicit_account_repr.to_pkh_opt source with
  | Some pkh ->
      Signature.Public_key_hash.equal pkh (Signature.Public_key.hash key)
  | None -> false

(* The authentication rule, for manager and voting operations alike.

   By design, a plain signature of a stateful account, without hash, is
   also accepted if its key (the key named [default]) is still the key of
   the address of the account (an implicit account upgraded in place). This
   is so that upgrading does not penalize the owner of an account: the
   wallets and tools which do not know stateful accounts keep working, with
   the same signatures, until the owner rotates the default key. It is safe
   even when the signature check is skipped: the key of an address never
   changes, so the signature holds against any authenticator of the account
   whose default key it is, and this condition is checked on every
   validation. It does not weaken the account: a named-key signature by the
   same key authorizes the same operations. *)
let signing_key source authenticator (op : _ operation) =
  let open Result_syntax in
  let mismatch provided =
    let expected =
      match authenticator with
      | Keyring {hash; _} -> Some hash
      | Manager_key _ -> None
    in
    Authenticator_hash_mismatch {source; expected; provided}
  in
  match (authenticator, op.protocol_data.signature) with
  | Manager_key public_key, (Some (Signature_alone _) | None) ->
      (* An unsigned operation is refused by the check of its signature,
         unless skipped (simulations skip it, as before stateful
         accounts). *)
      return public_key
  | Manager_key _, Some (For_auth {authenticator_hash; _}) ->
      tzfail (mismatch (Some authenticator_hash))
  | Keyring _, None ->
      (* An unsigned operation of a stateful account is invalid on every
         branch, also when the signature check is skipped. *)
      tzfail Operation.Missing_signature
  | Keyring {hash; keys; _}, Some (For_auth {authenticator_hash; key_name; _})
    -> (
      if not (Authenticator_repr.Hash.equal hash authenticator_hash) then
        tzfail (mismatch (Some authenticator_hash))
      else if String.equal key_name Authenticator_repr.rescue_key_name then
        (* The rescue key never signs. *)
        tzfail Rescue_key_cannot_sign
      else
        match List.assoc_opt ~equal:String.equal key_name keys with
        | Some key -> return key
        | None -> tzfail (Unknown_key_name {key_name}))
  | Keyring {keys; _}, Some (Signature_alone _) -> (
      match
        List.assoc_opt
          ~equal:String.equal
          Authenticator_repr.default_key_name
          keys
      with
      | Some key when is_address_key source key -> return key
      | Some _ | None -> tzfail (mismatch None))

type authorization = {key : Signature.public_key; cost : Gas.cost}

(* The cost of the check of the signature of [op] by [key]: a named-key
   signature also signs a suffix (chain, hash, key name). *)
let signature_check_cost (op : 'kind Kind.manager operation) key =
  let extra_signed_bytes =
    match op.protocol_data.signature with
    | Some (For_auth {key_name; _}) ->
        Operation.for_auth_signed_suffix_length ~key_name
    | Some (Signature_alone _) | None -> 0
  in
  Operation_costs.check_signature_cost
    ~extra_signed_bytes
    (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key key)
    op

let authorization source authenticator (op : 'kind Kind.manager operation) =
  let open Result_syntax in
  let+ key = signing_key source authenticator op in
  let signature_cost = signature_check_cost op key in
  (* The keys which can sign: all but the rescue key. *)
  let signing_keys =
    match authenticator with
    | Manager_key _ -> []
    | Keyring {keys; _} ->
        List.filter
          (fun (name, _) ->
            not (String.equal name Authenticator_repr.rescue_key_name))
          keys
  in
  let cost =
    match (authenticator, op.protocol_data.signature, signing_keys) with
    | Manager_key _, _, _ -> signature_cost
    | Keyring _, Some (Signature_alone _), [(name, key)]
      when String.equal name Authenticator_repr.default_key_name
           && is_address_key source key ->
        (* The legacy path: an upgraded account whose keyring is the key of
           its address alone, besides its rescue key, with a plain
           signature (as made by wallets which do not know stateful
           accounts), costs exactly what it cost before its upgrade: the
           signature check, as for the manager key of an implicit account.
           The read of the keyring is covered like the read of a manager
           key. *)
        signature_cost
    | Keyring {access_cost; _}, _, _ -> Gas.(access_cost +@ signature_cost)
  in
  {key; cost}

let plain_signature_cost_without_keyring {key; cost}
    (op : 'kind Kind.manager operation) =
  match op.protocol_data.signature with
  | Some (Signature_alone _) ->
      let plain = signature_check_cost op key in
      if Compare.Int.(Saturation_repr.compare cost plain > 0) then Some plain
      else None
  | Some (For_auth _) | None -> None

(* The check of the signature of [op], independent of the context: the
   mempool may run it in parallel. *)
let check_signature ~chain_id {key; cost = _}
    (op : 'kind Kind.manager operation) () =
  Operation.check_manager_op_signature ~chain_id key op
