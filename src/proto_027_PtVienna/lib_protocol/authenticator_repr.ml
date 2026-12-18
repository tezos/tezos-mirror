(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** The [(name, pk)] keys of a keyring, and the hash of an
    authenticator. *)

type keys = (string * Signature.Public_key.t) list

let pp_keys fmt keys =
  Format.pp_print_string fmt "[ " ;
  Format.pp_print_list
    ~pp_sep:(fun fmt () -> Format.pp_print_string fmt "; ")
    (fun fmt (name, pk) ->
      Format.fprintf fmt "%s: %a" name Signature.Public_key.pp pk)
    fmt
    keys ;
  Format.pp_print_string fmt " ]"

let keys_encoding =
  Data_encoding.(
    list
      (obj2
         (req "name" (string ~length_kind:`N Plain))
         (req "public_key" Signature.Public_key.encoding)))

let default_key_name = "default"

(* The name of the rescue key of a keyring: a SLH-DSA-SHA2-128s key, which
   every keyring holds and which never signs. *)
let rescue_key_name = "rescue_key"

(* The [authenticator_code_hash] of the keyring of stateful accounts, a
   native contract: the [authenticator_code_hash] of their [Init_account],
   and the first input of the address of tza accounts,
   [tza = Blake2b-20(keyring_code_hash ‖ initial_storage_bytes ‖ salt)]. *)
let keyring_code_hash : Script_expr_hash.t =
  Script_expr_hash.hash_bytes [Bytes.of_string "tezos:native-keyring:1"]

(* The hash of an authenticator (its kind and storage), which the
   manager operations of an account whose authenticator was modified
   carry and sign: the shell may skip the signature check of operations
   it validated before, possibly on another branch, where the
   authenticator differs. The hash is checked on every validation.

   It is a full 32-byte Blake2b hash, unlike the 20-byte hashes of
   addresses: the owner of an account chooses its keyrings, so a
   collision of two keyrings, found offline in about 2^(n/2) work for
   an n-bit hash, is enough for the owner to make nodes disagree on the
   validity of a block, and 2^80 is within reach. *)
module Hash = struct
  type t = bytes

  (* The size of the hashes of [Raw_hashes.blake2b]. *)
  let size = 32

  let encoding = Data_encoding.Fixed.bytes Hex size

  let equal = Compare.Bytes.equal

  let compare = Compare.Bytes.compare

  let pp fmt h =
    let (`Hex h) = Hex.of_bytes h in
    Format.pp_print_string fmt h

  (* The hash of the binary encoding [storage_bytes] of a keyring. *)
  let of_keyring_bytes storage_bytes =
    Raw_hashes.blake2b
      (Bytes.cat (Script_expr_hash.to_bytes keyring_code_hash) storage_bytes)

  let of_keyring ~storage =
    of_keyring_bytes
      (Data_encoding.Binary.to_bytes_exn Script_repr.expr_encoding storage)
end

(* The maximum number of keys of a keyring. *)
let max_keys = 10

(* Maximum byte length of a key name in the authenticator's storage.
   Keeps storage growth bounded and matches the upper bound the client
   enforces locally. *)
let max_key_name_bytes = 31

(* Allowed characters in key names: ASCII alphanumeric plus [_-].
   Rejects:
   - [.], kept out so that names stay plain identifiers;
   - the client's [<name>=<key>] CLI separator [=];
   - [:], which the client uses after its prefixes ([alias:], [file:]...);
   - control bytes and non-ASCII (truncates inconsistently in tooling).
   Keeps "default" and other reasonable identifiers valid. *)
let is_valid_key_name_char c =
  let open Compare.Int in
  let code = Char.code c in
  (Char.code 'a' <= code && code <= Char.code 'z')
  || (Char.code 'A' <= code && code <= Char.code 'Z')
  || (Char.code '0' <= code && code <= Char.code '9')
  || Char.equal c '_' || Char.equal c '-'

type error += Invalid_key_name of {key_name : string; reason : string}

let () =
  let open Data_encoding in
  register_error_kind
    `Permanent
    ~id:"authenticator.invalid_key_name"
    ~title:"Invalid key name in authenticator-contract keys list"
    ~description:
      "The proposed key name is empty, too long, or contains characters that \
       are not a plain identifier (ASCII letters, digits, '_' and '-')."
    ~pp:(fun ppf (key_name, reason) ->
      Format.fprintf
        ppf
        "Authenticator.Invalid_key_name: key_name=%S reason=%s"
        key_name
        reason)
    (obj2 (req "key_name" (string Plain)) (req "reason" (string Plain)))
    (function
      | Invalid_key_name {key_name; reason} -> Some (key_name, reason)
      | _ -> None)
    (fun (key_name, reason) -> Invalid_key_name {key_name; reason})

(* The protocol environment v18 [String] module exposes [iter] but not
   [exists]; roll our own to spot the first invalid byte. *)
let string_for_all p s =
  let rec loop i =
    Compare.Int.(i >= String.length s) || (p (String.get s i) && loop (i + 1))
  in
  loop 0

let check_key_name_format key_name =
  let open Result_syntax in
  let open Compare.Int in
  let len = String.length key_name in
  if len = 0 then tzfail (Invalid_key_name {key_name; reason = "empty"})
  else if len > max_key_name_bytes then
    tzfail
      (Invalid_key_name
         {
           key_name;
           reason =
             Format.sprintf
               "longer than %d bytes (got %d)"
               max_key_name_bytes
               len;
         })
  else if not (string_for_all is_valid_key_name_char key_name) then
    tzfail
      (Invalid_key_name
         {
           key_name;
           reason = "contains characters outside the allowed set [a-zA-Z0-9_-]";
         })
  else return_unit
