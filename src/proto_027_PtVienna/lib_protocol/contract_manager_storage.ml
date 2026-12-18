(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2021 Nomadic Labs, <contact@nomadic-labs.com>               *)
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

type error +=
  | (* `Branch *) Unrevealed_manager_key of Contract_repr.t
  | (* `Permanent *)
      Inconsistent_hash of {
      public_key : Signature.Public_key.t;
      expected_hash : Implicit_account_repr.t;
      provided_hash : Implicit_account_repr.t;
    }
  | (* `Branch *) Previously_revealed_key of Contract_repr.t
  | (* `Branch *) Missing_manager_contract of Contract_repr.t
  | (* `Permanent *) Duplicate_key_name of {key_name : string}
  | (* `Permanent *) Missing_default_key
  | (* `Permanent *) Missing_rescue_key
  | (* `Permanent *) Invalid_rescue_key_scheme
  | (* `Permanent *) Invalid_keyring_storage

let () =
  register_error_kind
    `Permanent
    ~id:"contract.manager.invalid_keyring_storage"
    ~title:"Invalid keyring storage"
    ~description:
      "The storage of a keyring is not a sequence of (name, public key) \
       entries whose keys decode."
    ~pp:(fun ppf () -> Format.fprintf ppf "Invalid keyring storage.")
    Data_encoding.empty
    (function Invalid_keyring_storage -> Some () | _ -> None)
    (fun () -> Invalid_keyring_storage) ;
  register_error_kind
    `Branch
    ~id:"contract.unrevealed_key"
    ~title:"Manager operation precedes key revelation"
    ~description:
      "One tried to apply a manager operation without revealing the manager \
       public key"
    ~pp:(fun ppf s ->
      Format.fprintf
        ppf
        "Unrevealed manager key for contract %a."
        Contract_repr.pp
        s)
    Data_encoding.(obj1 (req "contract" Contract_repr.encoding))
    (function Unrevealed_manager_key s -> Some s | _ -> None)
    (fun s -> Unrevealed_manager_key s) ;
  register_error_kind
    `Permanent
    ~id:"contract.manager.inconsistent_hash"
    ~title:"Inconsistent public key hash"
    ~description:
      "A revealed manager public key is inconsistent with the announced hash"
    ~pp:(fun ppf (k, eh, ph) ->
      Format.fprintf
        ppf
        "The hash of the manager public key %s is not %a as announced but %a"
        (Signature.Public_key.to_b58check k)
        Implicit_account_repr.pp
        ph
        Implicit_account_repr.pp
        eh)
    Data_encoding.(
      obj3
        (req "public_key" Signature.Public_key.encoding)
        (req "expected_hash" Implicit_account_repr.encoding)
        (req "provided_hash" Implicit_account_repr.encoding))
    (function
      | Inconsistent_hash {public_key; expected_hash; provided_hash} ->
          Some (public_key, expected_hash, provided_hash)
      | _ -> None)
    (fun (public_key, expected_hash, provided_hash) ->
      Inconsistent_hash {public_key; expected_hash; provided_hash}) ;
  register_error_kind
    `Branch
    ~id:"contract.previously_revealed_key"
    ~title:"Manager operation already revealed"
    ~description:"One tried to reveal twice a manager public key"
    ~pp:(fun ppf s ->
      Format.fprintf
        ppf
        "Previously revealed manager key for contract %a."
        Contract_repr.pp
        s)
    Data_encoding.(obj1 (req "contract" Contract_repr.encoding))
    (function Previously_revealed_key s -> Some s | _ -> None)
    (fun s -> Previously_revealed_key s) ;
  register_error_kind
    `Branch
    ~id:"contract.missing_manager_contract"
    ~title:"Missing manager contract"
    ~description:"The manager contract is missing from the storage"
    ~pp:(fun ppf s ->
      Format.fprintf
        ppf
        "The contract %a is missing from the storage."
        Contract_repr.pp
        s)
    Data_encoding.(obj1 (req "contract" Contract_repr.encoding))
    (function Missing_manager_contract s -> Some s | _ -> None)
    (fun s -> Missing_manager_contract s) ;
  register_error_kind
    `Permanent
    ~id:"contract.manager.duplicate_key_name"
    ~title:"Duplicate key name"
    ~description:"Two keys of a keyring have the same name."
    ~pp:(fun ppf key_name ->
      Format.fprintf ppf "The keyring has two keys named %S." key_name)
    Data_encoding.(obj1 (req "key_name" (string Plain)))
    (function Duplicate_key_name {key_name} -> Some key_name | _ -> None)
    (fun key_name -> Duplicate_key_name {key_name}) ;
  register_error_kind
    `Permanent
    ~id:"contract.manager.missing_default_key"
    ~title:"Missing default key"
    ~description:
      "A keyring must hold a key named default: the manager key of the account."
    ~pp:(fun ppf () ->
      Format.fprintf ppf "The keyring has no key named \"default\".")
    Data_encoding.empty
    (function Missing_default_key -> Some () | _ -> None)
    (fun () -> Missing_default_key) ;
  register_error_kind
    `Permanent
    ~id:"rescue_key.missing"
    ~title:"Missing rescue key"
    ~description:
      "A keyring must hold a key named rescue_key: the rescue key of the \
       account."
    ~pp:(fun ppf () ->
      Format.fprintf ppf "The keyring has no key named \"rescue_key\".")
    Data_encoding.empty
    (function Missing_rescue_key -> Some () | _ -> None)
    (fun () -> Missing_rescue_key) ;
  register_error_kind
    `Permanent
    ~id:"rescue_key.invalid_scheme"
    ~title:"Invalid scheme of a rescue key"
    ~description:"The key named rescue_key must be a SLH-DSA-SHA2-128s key."
    ~pp:(fun ppf () ->
      Format.fprintf
        ppf
        "The key named \"rescue_key\" is not a SLH-DSA-SHA2-128s key.")
    Data_encoding.empty
    (function Invalid_rescue_key_scheme -> Some () | _ -> None)
    (fun () -> Invalid_rescue_key_scheme)

let init = Storage.Contract.Manager.init

(* The [Storage.Contract.Manager] slot of an implicit account upgraded to a
   stateful account is deleted when its authenticator is installed
   ([Authenticator_origination.install_at_implicit]): its keyring
   supersedes its manager key. The functions below route through
   [Storage.Authenticator] for stateful accounts:

   - [is_manager_key_revealed]: a stateful account counts as revealed;
   - [reveal_manager_key]: a stateful account cannot be revealed again
     ([Previously_revealed_key]);
   - [get_manager_key]: the [default] key of the keyring. *)

(* The entries of a keyring storage, a sequence of
   [Pair (String name) pk]. *)
let keyring_entries storage_expr =
  match Micheline.root storage_expr with
  | Seq (_, entries) -> Some entries
  | _ -> None

let entry_name = function
  | Micheline.Prim
      (_, Michelson_v1_primitives.D_Pair, [Micheline.String (_, name); _], _) ->
      Some name
  | _ -> None

(* A public key in Readable form (a b58check string) or Optimized form
   (bytes). *)
let parse_pk_node = function
  | Micheline.String (_, pk_b58) -> Signature.Public_key.of_b58check_opt pk_b58
  | Micheline.Bytes (_, pk_bytes) ->
      Data_encoding.Binary.of_bytes_opt Signature.Public_key.encoding pk_bytes
  | _ -> None

let entry_key = function
  | Micheline.Prim (_, Michelson_v1_primitives.D_Pair, [_; pk_node], _) ->
      parse_pk_node pk_node
  | _ -> None

(* Signatures name their key: the names of a keyring must be distinct for
   a name to designate a single key. The key named [default] is the
   manager key of the account (voting, delegate registration, RPCs): it
   must exist, and so must the key named [rescue_key], a SLH-DSA key. A
   keyring has at most 10 entries. Only the key named [rescue_key] is
   decoded: its check is a fixed cost, covered as the check of the names. *)
let check_entries ~entry_name ~(entry_key : _ -> Signature.public_key option)
    entries =
  let open Result_syntax in
  let names = List.filter_map entry_name entries in
  let rec check = function
    | [] -> return_unit
    | name :: rest ->
        if List.mem ~equal:String.equal name rest then
          tzfail (Duplicate_key_name {key_name = name})
        else check rest
  in
  let* () = check names in
  let* () =
    error_unless
      (List.mem ~equal:String.equal Authenticator_repr.default_key_name names)
      Missing_default_key
  in
  let is_rescue_key entry =
    match entry_name entry with
    | Some name -> String.equal name Authenticator_repr.rescue_key_name
    | None -> false
  in
  match List.find is_rescue_key entries with
  | None -> tzfail Missing_rescue_key
  | Some entry -> (
      match entry_key entry with
      | Some (Signature.Slhdsa _) -> return_unit
      | Some
          ( Signature.Ed25519 _ | Signature.Secp256k1 _ | Signature.P256 _
          | Signature.Bls _ | Signature.Mldsa44 _ | Signature.Bls48 _ )
      | None ->
          tzfail Invalid_rescue_key_scheme)

let check_keyring_names storage_expr =
  let entries = Option.value ~default:[] (keyring_entries storage_expr) in
  check_entries ~entry_name ~entry_key entries

let check_decoded_keyring keys =
  check_entries
    ~entry_name:(fun (name, _) -> Some name)
    ~entry_key:(fun (_, key) -> Some key)
    keys

(* The entries of the keyring storage [storage_expr], in Readable form
   (keys as b58check strings) or Optimized form (keys as bytes). An entry
   which does not decode fails the read (rather than being left out, which
   would show an incomplete keyring). *)
let keyring_keys storage_expr =
  let entry = function
    | Micheline.Prim
        ( _,
          Michelson_v1_primitives.D_Pair,
          [Micheline.String (_, name); pk_node],
          _ ) ->
        Option.map (fun pk -> (name, pk)) (parse_pk_node pk_node)
    | _ -> None
  in
  match keyring_entries storage_expr with
  | None -> Result_syntax.tzfail Invalid_keyring_storage
  | Some entries ->
      List.map_e
        (fun e ->
          Option.fold
            ~none:(Result_syntax.tzfail Invalid_keyring_storage)
            ~some:Result_syntax.return
            (entry e))
        entries

let read_keyring ctxt pkh =
  let open Lwt_result_syntax in
  let* ctxt, storage_lazy_opt = Storage.Authenticator.Storage.find ctxt pkh in
  match storage_lazy_opt with
  | None -> return (ctxt, None)
  | Some storage_lazy ->
      let*? storage_bytes = Script_repr.force_bytes storage_lazy in
      let*? storage_expr = Script_repr.force_decode storage_lazy in
      let*? keys = keyring_keys storage_expr in
      return (ctxt, Some (keys, Bytes.length storage_bytes))

(* Manager.find-first dispatch: the authenticator check is reached only
   when [Manager[pkh]] is absent, as for stateful accounts. *)

let is_manager_key_revealed c manager =
  let open Lwt_result_syntax in
  let contract = Contract_repr.Implicit manager in
  let* key_opt = Storage.Contract.Manager.find c contract in
  match key_opt with
  | Some (Manager_repr.Public_key _) -> return_true
  | Some (Manager_repr.Hash _) -> return_false
  | None ->
      (* A stateful account (the install of its keyring deleted the slot),
         a tza account before its [Init_account], or an account which is
         not allocated. A stateful account is always allocated: it is never
         deleted. *)
      let*! installed = Storage.Authenticator.Hash.mem c manager in
      return installed

let check_public_key public_key expected_hash =
  let provided_hash =
    Implicit_account_repr.of_pkh (Signature.Public_key.hash public_key)
  in
  error_unless
    (Implicit_account_repr.equal provided_hash expected_hash)
    (Inconsistent_hash {public_key; expected_hash; provided_hash})

let reveal_manager_key ?(check_consistency = true) c manager public_key =
  let open Lwt_result_syntax in
  let contract = Contract_repr.Implicit manager in
  let* key_opt = Storage.Contract.Manager.find c contract in
  match key_opt with
  | Some (Manager_repr.Public_key _) ->
      tzfail (Previously_revealed_key contract)
  | Some (Manager_repr.Hash expected_hash) ->
      (* Ensure that the manager is equal to the retrieved hash. *)
      let*? () =
        error_unless
          (Option.equal
             Signature.Public_key_hash.equal
             (Implicit_account_repr.to_pkh_opt manager)
             (Some expected_hash))
          (Inconsistent_hash
             {
               public_key;
               expected_hash = Implicit_account_repr.of_pkh expected_hash;
               provided_hash = manager;
             })
      in
      (* TODO tezos/tezos#3078

         We keep the consistency check and the optional argument to
         preserve the semantics of reveal_manager_key prior to
         tezos/tezos!5182, when called outside the scope of
         [apply_operation].

         Inside appply.ml, it is used with
         ?check_consistency=false. Ultimately this parameter should go
         away, and the split check_publick_key / reveal_manager_key
         pattern has to be exported to usage outside apply.ml *)
      let* () =
        when_ check_consistency (fun () ->
            Lwt.return @@ check_public_key public_key manager)
      in
      let pk = Manager_repr.Public_key public_key in
      Storage.Contract.Manager.update c contract pk
  | None ->
      (* Post-install: an installed authenticator means the account
         has already been revealed (the install only happens after
         the reveal supplied the seed public key). Re-Reveal is
         rejected with [Previously_revealed_key]. *)
      let*! installed = Storage.Authenticator.Hash.mem c manager in
      if installed then tzfail (Previously_revealed_key contract)
      else
        (* Truly absent: the storage-missing failure the legacy [.get]
           raised (its path and trace are those of the storage layer, which
           only the storage layer builds). The read cannot succeed: the
           manager is absent. *)
        let* (_ : Manager_repr.t) = Storage.Contract.Manager.get c contract in
        tzfail (Missing_manager_contract contract)

(* The cost of the decoding of a public key in optimized form, the same as
   [Michelson_v1_gas.Cost_of.Typechecking.public_key_optimized_max]. *)
let public_key_decoding_cost =
  Gas_limit_repr.atomic_step_cost
    Michelson_v1_gas_costs.cost_DECODING_PUBLIC_KEY_max

let get_manager_keys_carbonated ?error ctxt pkh =
  let open Lwt_result_syntax in
  let contract = Contract_repr.Implicit pkh in
  let* key_opt = Storage.Contract.Manager.find ctxt contract in
  match key_opt with
  | Some (Manager_repr.Public_key pk) -> return (ctxt, pk, None)
  | Some (Manager_repr.Hash _) -> (
      match error with
      | None -> tzfail (Unrevealed_manager_key contract)
      | Some error -> tzfail error)
  | None -> (
      (* Post-install: return the [default] key from the keyring. *)
      let*! installed = Storage.Authenticator.Hash.mem ctxt pkh in
      if installed then
        let* ctxt, keyring = read_keyring ctxt pkh in
        let keys = Option.fold ~none:[] ~some:fst keyring in
        (* The decoding of the keys of the keyring, charged as by the
           authorization of an operation of the account. *)
        let*? ctxt =
          Raw_context.consume_gas
            ctxt
            Gas_limit_repr.(
              Saturation_repr.safe_int (List.length keys)
              *@ public_key_decoding_cost)
        in
        match
          List.assoc_opt
            ~equal:String.equal
            Authenticator_repr.default_key_name
            keys
        with
        | Some pk -> return (ctxt, pk, Some keys)
        | None -> (
            match error with
            | None -> tzfail (Unrevealed_manager_key contract)
            | Some error -> tzfail error)
      else
        match error with
        | None -> tzfail (Missing_manager_contract contract)
        | Some error -> tzfail error)

let get_manager_key_carbonated ?error ctxt pkh =
  let open Lwt_result_syntax in
  let+ ctxt, pk, _keyring = get_manager_keys_carbonated ?error ctxt pkh in
  (ctxt, pk)

let get_manager_key ?error ctxt pkh =
  let open Lwt_result_syntax in
  let+ _ctxt, pk = get_manager_key_carbonated ?error ctxt pkh in
  pk

let remove_existing = Storage.Contract.Manager.remove_existing
