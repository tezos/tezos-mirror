(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

open Protocol

let authenticator_code_hash = Authenticator_repr.keyring_code_hash

let initial_storage_expr ~(keys : (string * Signature.public_key) list) :
    Script_repr.expr =
  let open Environment.Micheline in
  let loc = 0 in
  let entries =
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
      keys
  in
  strip_locations (Seq (loc, entries))

(* The keyring of an [Init_account]: the Optimized form of the argument of
   [%set_keys], each key with its proof of possession. *)
let initial_keyring_expr
    ~(keys : (string * Signature.public_key * Signature.t) list) :
    Script_repr.expr =
  let open Environment.Micheline in
  let loc = 0 in
  let pair a b = Prim (loc, Michelson_v1_primitives.D_Pair, [a; b], []) in
  let entries =
    List.map
      (fun (name, pk, proof) ->
        pair
          (String (loc, name))
          (pair
             (Bytes
                ( loc,
                  Data_encoding.Binary.to_bytes_exn
                    Signature.Public_key.encoding
                    pk ))
             (Bytes
                (loc, Data_encoding.Binary.to_bytes_exn Signature.encoding proof))))
      keys
  in
  strip_locations (Seq (loc, entries))

let initial_storage_bytes ~keys =
  Data_encoding.Binary.to_bytes_exn
    Script_repr.expr_encoding
    (initial_storage_expr ~keys)

let derive ~keys ~salt =
  let open Result_syntax in
  (* Funds sent to an address whose [Init_account] the protocol would
     reject would be locked: check the keyring and the salt as it does. *)
  let* (_ : Authenticator_repr.keys) =
    Environment.wrap_tzresult
      (Authenticator.keyring_of_initial_storage (initial_storage_expr ~keys))
  in
  let* () =
    if Bytes.length salt > 32 then
      error_with "The salt must be at most 32 bytes long."
    else return_unit
  in
  return
    (Implicit_account_repr.hash_tza
       [
         Script_expr_hash.to_bytes authenticator_code_hash;
         initial_storage_bytes ~keys;
         salt;
       ])
