(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

open Protocol
open Alpha_context

let read_keyring ctxt contract =
  let open Lwt_result_wrap_syntax in
  let* alpha_ctxt = Context.get_alpha_ctxt ctxt in
  let*@ _ctxt, storage_opt = Contract.get_storage alpha_ctxt contract in
  let storage =
    match storage_opt with
    | Some s -> s
    | None ->
        Stdlib.failwith
          (Format.asprintf
             "Authenticator_helpers.read_keyring: no authenticator installed \
              at %a"
             Contract.pp
             contract)
  in
  let parse_pk_node = function
    | Tezos_micheline.Micheline.String (_, pk_b58) ->
        Signature.Public_key.of_b58check_opt pk_b58
    | Tezos_micheline.Micheline.Bytes (_, pk_bytes) ->
        Data_encoding.Binary.of_bytes_opt Signature.Public_key.encoding pk_bytes
    | _ -> None
  in
  let parse_entry = function
    | Tezos_micheline.Micheline.Prim
        ( _,
          Michelson_v1_primitives.D_Pair,
          [Tezos_micheline.Micheline.String (_, name); pk_node],
          _ ) -> (
        match parse_pk_node pk_node with
        | Some pk -> (name, pk)
        | None ->
            Stdlib.failwith
              "Authenticator_helpers.read_keyring: cannot decode pk node under \
               the KeyRing template")
    | _ ->
        Stdlib.failwith
          "Authenticator_helpers.read_keyring: unexpected entry shape under \
           the KeyRing template"
  in
  match Tezos_micheline.Micheline.root storage with
  | Seq (_, entries) -> return (List.map parse_entry entries)
  | _ ->
      Stdlib.failwith
        "Authenticator_helpers.read_keyring: storage is not a sequence of \
         keyring entries"

let keyring_storage keys =
  let open Environment.Micheline in
  let loc = 0 in
  strip_locations
    (Seq
       ( loc,
         List.map
           (fun (name, (pk : Signature.public_key)) ->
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

let keyring_proof ?(chain_id = Chain_id.zero) ~source (account : Account.t) =
  let msg =
    Operation.keyring_proof_message ~chain_id ~source ~public_key:account.pk
  in
  Op.key_proof ~msg account.sk

let proof_of_possession ~source pk =
  let open Lwt_result_syntax in
  let+ account = Account.find (Signature.Public_key.hash pk) in
  keyring_proof ~source account

let proof_michelson proof = Format.asprintf "%S" (Signature.to_b58check proof)

let proof_of_key ~source pk =
  let open Lwt_result_syntax in
  let+ proof = proof_of_possession ~source pk in
  proof_michelson proof

let keyring_entry_node (name, (pk : Signature.public_key), proof) =
  let open Environment.Micheline in
  let loc = 0 in
  let pair a b = Prim (loc, Michelson_v1_primitives.D_Pair, [a; b], []) in
  pair
    (String (loc, name))
    (pair
       (Bytes
          ( loc,
            Data_encoding.Binary.to_bytes_exn Signature.Public_key.encoding pk
          ))
       (Bytes (loc, Data_encoding.Binary.to_bytes_exn Signature.encoding proof)))

let keyring_entry_parameter entry =
  Environment.Micheline.strip_locations (keyring_entry_node entry)

let keyring_parameter entries =
  Environment.Micheline.(
    strip_locations (Seq (0, List.map keyring_entry_node entries)))

let proven_keys ~source keys =
  List.map_es
    (fun (name, pk) ->
      let open Lwt_result_syntax in
      let+ proof = proof_of_possession ~source pk in
      (name, pk, proof))
    keys

let rescue_account =
  let account =
    lazy
      (Account.new_account ~seed:(Bytes.make 32 'r') ~algo:Signature.Slhdsa ())
  in
  fun ?seed () ->
    match seed with
    | Some seed -> Account.new_account ~seed ~algo:Signature.Slhdsa ()
    | None ->
        (* The table of accounts may have been reset since. *)
        let account = Lazy.force account in
        Account.add_account account ;
        account

let rescue_key () = (rescue_account ()).pk

let with_rescue_key ?rescue_key:key keys =
  if List.mem_assoc ~equal:String.equal Authenticator_repr.rescue_key_name keys
  then keys
  else
    let key = match key with Some key -> key | None -> rescue_key () in
    keys @ [(Authenticator_repr.rescue_key_name, key)]

(* The keyring of an [Init_account] committing the keyring storage
   [storage]: each of its [Pair name key] entries with the corresponding
   proof of [proofs] (a placeholder beyond them), [Pair name (Pair key
   proof)]. A storage which is not a sequence of pairs is left as it is. *)
let initial_keyring_of_storage storage proofs =
  let open Environment.Micheline in
  let proof_bytes i =
    let proof = Option.value (List.nth proofs i) ~default:Signature.zero in
    Bytes (0, Data_encoding.Binary.to_bytes_exn Signature.encoding proof)
  in
  match root storage with
  | Seq (_, entries) ->
      strip_locations
        (Seq
           ( 0,
             List.mapi
               (fun i entry ->
                 match entry with
                 | Prim (_, Michelson_v1_primitives.D_Pair, [name; key], annots)
                   ->
                     Prim
                       ( 0,
                         Michelson_v1_primitives.D_Pair,
                         [
                           name;
                           Prim
                             ( 0,
                               Michelson_v1_primitives.D_Pair,
                               [key; proof_bytes i],
                               [] );
                         ],
                         annots )
                 | entry -> entry)
               entries ))
  | _ -> storage

let init_account_operation ?proofs ~source storage ~salt =
  let open Lwt_result_syntax in
  (* By default, the proofs of the keys of the committed keyring (none if
     it is not a well-formed keyring). *)
  let* proofs =
    match proofs with
    | Some proofs -> return proofs
    | None -> (
        match Upgrader.keyring_of_initial_storage storage with
        | Ok keys ->
            let+ proven = proven_keys ~source keys in
            List.map (fun (_, _, proof) -> proof) proven
        | Error _ -> return_nil)
  in
  return
    (Init_account
       {
         authenticator_code_hash = Authenticator_repr.keyring_code_hash;
         initial_keyring =
           Script.lazy_expr (initial_keyring_of_storage storage proofs);
         salt;
       })

let init_account_contents ?(salt = Bytes.empty) ?initial_storage
    ?initial_keyring ?proofs ?(storage_limit = Z.of_int 10_000) ctxt ~source
    ~keys =
  let initial_storage =
    Option.value_f initial_storage ~default:(fun () -> keyring_storage keys)
  in
  let open Lwt_result_syntax in
  let* init_account =
    match initial_keyring with
    | Some initial_keyring ->
        return
          (Init_account
             {
               authenticator_code_hash = Authenticator_repr.keyring_code_hash;
               initial_keyring = Script.lazy_expr initial_keyring;
               salt;
             })
    | None -> init_account_operation ?proofs ~source initial_storage ~salt
  in
  let* counter = Context.Contract.counter ctxt (Contract.Implicit source) in
  Lwt.return @@ Environment.wrap_tzresult
  @@ Operation.of_list
       [
         Contents
           (Manager_operation
              {
                source;
                fee = Tez.of_mutez_exn 1_000_000L;
                counter = Manager_counter.succ counter;
                operation = init_account;
                (* A tz7 proof alone costs over 110,000 gas. *)
                gas_limit = Gas.Arith.integral_of_int_exn 250_000;
                storage_limit;
              });
       ]

let upgrader_hash _ctxt =
  Lwt_result_syntax.return Contract.upgrader_contract_hash

let acknowledgment ?(chain_id = Chain_id.zero) sk rescue_key account =
  Signature.sign sk (Upgrader.acknowledgment_bytes ~chain_id account rescue_key)

let upgrade_parameter ?chain_id ?rescue_public_key ?rescue_proof
    ?acknowledgment:acknowledgment_signature ~sk (rescue_account : Account.t)
    account =
  let open Environment.Micheline in
  let loc = 0 in
  let rescue_public_key =
    Option.value rescue_public_key ~default:rescue_account.pk
  in
  let rescue_proof =
    Option.value_f rescue_proof ~default:(fun () ->
        keyring_proof ?chain_id ~source:account rescue_account)
  in
  let acknowledgment_signature =
    Option.value_f acknowledgment_signature ~default:(fun () ->
        acknowledgment ?chain_id sk rescue_public_key account)
  in
  let pair a b = Prim (loc, Michelson_v1_primitives.D_Pair, [a; b], []) in
  strip_locations
    (pair
       (Bytes
          ( loc,
            Data_encoding.Binary.to_bytes_exn
              Signature.Public_key.encoding
              rescue_public_key ))
       (pair
          (Bytes
             ( loc,
               Data_encoding.Binary.to_bytes_exn Signature.encoding rescue_proof
             ))
          (String (loc, Signature.to_b58check acknowledgment_signature))))

let upgrade_operation ?force_reveal ?rescue_key ?rescue_public_key ?rescue_proof
    ?acknowledgment ?(amount = Tez.zero) ?(entrypoint = "upgrade") ?fee
    ?gas_limit ?storage_limit ?parameter ctxt contract =
  let open Lwt_result_syntax in
  let* account = Context.Contract.manager ctxt contract in
  let source = Context.Contract.pkh contract in
  let rescue_key =
    match rescue_key with Some key -> key | None -> rescue_account ()
  in
  let parameter =
    Option.value_f parameter ~default:(fun () ->
        upgrade_parameter
          ?rescue_public_key
          ?rescue_proof
          ?acknowledgment
          ~sk:account.sk
          rescue_key
          (Implicit_account_repr.of_pkh source))
  in
  let* upgrader = upgrader_hash ctxt in
  Op.transaction
    ?force_reveal
    ?fee
    ?gas_limit
    ?storage_limit
    ~parameters:(Script.lazy_expr parameter)
    ~entrypoint:(Entrypoint.of_string_strict_exn entrypoint)
    ctxt
    contract
    (Contract.Originated upgrader)
    amount

let set_keys ?fee ?key_name ~keys blk contract =
  let open Lwt_result_syntax in
  let* account = Context.Contract.manager (B blk) contract in
  let source =
    match contract with
    | Contract.Implicit source -> source
    | Originated _ -> Stdlib.failwith "set_keys requires an implicit account"
  in
  (* The rescue key of the keyring stays, unless [keys] replace it. *)
  let* keys =
    if
      List.mem_assoc ~equal:String.equal Authenticator_repr.rescue_key_name keys
    then return keys
    else
      let* current = read_keyring (B blk) contract in
      match
        List.assoc_opt
          ~equal:String.equal
          Authenticator_repr.rescue_key_name
          current
      with
      | Some rescue_key -> return (with_rescue_key ~rescue_key keys)
      | None -> return keys
  in
  let* keys = proven_keys ~source keys in
  let* contents =
    Op.manager_operation
      ?fee
      ~source:contract
      (B blk)
      (Transaction
         {
           amount = Tez.zero;
           parameters = Script.lazy_expr (keyring_parameter keys);
           destination = contract;
           entrypoint = Entrypoint.of_string_strict_exn "set_keys";
         })
  in
  let* op =
    Op.sign ?key_name (B blk) account.sk (Context.branch (B blk)) contents
  in
  Block.bake ~operation:op blk

let upgrade ?keys ?rescue_key blk contract =
  let open Lwt_result_syntax in
  let* op = upgrade_operation ?rescue_key (B blk) contract in
  let* blk = Block.bake ~operation:op blk in
  match keys with
  | None -> return blk
  | Some keys -> set_keys ~keys blk contract

let sig_check_cost ctxt source (op : _ Kind.manager operation) =
  let open Lwt_result_syntax in
  let* authenticator =
    Validate.manager_authenticator ctxt source op.protocol_data.contents
  in
  let*? {key = _; cost} =
    Authenticator_contract.authorization source authenticator op
  in
  return cost
