(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

type scheme = Ed25519 | Secp256k1 | P256 | Bls | Mldsa44 | Slhdsa | Bls48

type role = Implicit_account | Delegate | Consensus_key | Companion_key

let scheme_of_public_key : Signature.Public_key.t -> scheme = function
  | Ed25519 _ -> Ed25519
  | Secp256k1 _ -> Secp256k1
  | P256 _ -> P256
  | Bls _ -> Bls
  | Mldsa44 _ -> Mldsa44
  | Slhdsa _ -> Slhdsa
  | Bls48 _ -> Bls48

let scheme_of_public_key_hash : Signature.Public_key_hash.t -> scheme = function
  | Ed25519 _ -> Ed25519
  | Secp256k1 _ -> Secp256k1
  | P256 _ -> P256
  | Bls _ -> Bls
  | Mldsa44 _ -> Mldsa44
  | Slhdsa _ -> Slhdsa
  | Bls48 _ -> Bls48

let equal_scheme a b =
  match (a, b) with
  | Ed25519, Ed25519
  | Secp256k1, Secp256k1
  | P256, P256
  | Bls, Bls
  | Mldsa44, Mldsa44
  | Slhdsa, Slhdsa
  | Bls48, Bls48 ->
      true
  | (Ed25519 | Secp256k1 | P256 | Bls | Mldsa44 | Slhdsa | Bls48), _ -> false

let scheme_name = function
  | Ed25519 -> "ed25519"
  | Secp256k1 -> "secp256k1"
  | P256 -> "p256"
  | Bls -> "bls"
  | Mldsa44 -> "mldsa44"
  | Slhdsa -> "slhdsa"
  | Bls48 -> "bls48"

let role_name = function
  | Implicit_account -> "implicit_account"
  | Delegate -> "delegate"
  | Consensus_key -> "consensus_key"
  | Companion_key -> "companion_key"

let allowed ?(allow_bls48_consensus_key = false) scheme role =
  match (scheme, role) with
  | ( (Mldsa44 | Slhdsa),
      (Implicit_account | Delegate | Consensus_key | Companion_key) ) ->
      false
  | Bls48, Implicit_account ->
      (* A tz7 account is gated by [tz7_account_enable], outside this
         policy. *)
      true
  | Bls48, (Consensus_key | Companion_key) ->
      (* Behind the [tz7_consensus_key_enable] constant. *)
      allow_bls48_consensus_key
  | Bls48, Delegate ->
      (* A tz7 key is revealed without a proof of possession, which the
         first consensus key of a delegate would need. *)
      false
  | Bls, Companion_key -> true
  | (Ed25519 | Secp256k1 | P256), Companion_key -> false
  | (Ed25519 | Secp256k1 | P256 | Bls), (Implicit_account | Delegate) -> true
  | (Ed25519 | Secp256k1 | P256 | Bls), Consensus_key -> true

type error += Forbidden_signature_scheme of {scheme : scheme; role : role}

let scheme_encoding =
  let open Data_encoding in
  (* Built from [scheme_name], in this order (which fixes the binary tags):
     the names of the encoding are those of the diagnostics. *)
  string_enum
    (List.map
       (fun scheme -> (scheme_name scheme, scheme))
       [Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48])

let role_encoding =
  let open Data_encoding in
  (* Built from [role_name], in this order (which fixes the binary tags). *)
  string_enum
    (List.map
       (fun role -> (role_name role, role))
       [Implicit_account; Delegate; Consensus_key; Companion_key])

let () =
  register_error_kind
    `Permanent
    ~id:"signature_policy.forbidden_signature_scheme"
    ~title:"Forbidden signature scheme"
    ~description:"A key of this signature scheme cannot be used in this role."
    ~pp:(fun ppf (scheme, role) ->
      Format.fprintf
        ppf
        "Keys of signature scheme %s cannot be used as %s."
        (scheme_name scheme)
        (role_name role))
    Data_encoding.(
      obj2 (req "scheme" scheme_encoding) (req "role" role_encoding))
    (function
      | Forbidden_signature_scheme {scheme; role} -> Some (scheme, role)
      | _ -> None)
    (fun (scheme, role) -> Forbidden_signature_scheme {scheme; role})

type account_role =
  | Smart_rollup_account
  | Dal_publisher
  | Zk_rollup_account
  | Clst_holder

let account_role_name = function
  | Smart_rollup_account -> "smart_rollup_account"
  | Dal_publisher -> "dal_publisher"
  | Zk_rollup_account -> "zk_rollup_account"
  | Clst_holder -> "clst_holder"

let account_allowed account role =
  match role with
  | Smart_rollup_account | Dal_publisher | Zk_rollup_account | Clst_holder ->
      not (Implicit_account_repr.is_tza account)

type error +=
  | Forbidden_tza_account of {
      account : Implicit_account_repr.t;
      role : account_role;
    }

let check_account account role =
  error_unless
    (account_allowed account role)
    (Forbidden_tza_account {account; role})

let key_hash_of_account account role =
  let open Result_syntax in
  let* () = check_account account role in
  match Implicit_account_repr.to_pkh_opt account with
  | Some pkh -> return pkh
  | None -> tzfail (Forbidden_tza_account {account; role})

let account_role_encoding =
  let open Data_encoding in
  (* Built from [account_role_name], in this order (which fixes the binary
     tags). *)
  string_enum
    (List.map
       (fun role -> (account_role_name role, role))
       [Smart_rollup_account; Dal_publisher; Zk_rollup_account; Clst_holder])

let () =
  register_error_kind
    `Permanent
    ~id:"signature_policy.forbidden_tza_account"
    ~title:"Forbidden tza account"
    ~description:"A tza account cannot play this role."
    ~pp:(fun ppf (account, role) ->
      Format.fprintf
        ppf
        "The tza account %a cannot be used as %s."
        Implicit_account_repr.pp
        account
        (account_role_name role))
    Data_encoding.(
      obj2
        (req "account" Implicit_account_repr.encoding)
        (req "role" account_role_encoding))
    (function
      | Forbidden_tza_account {account; role} -> Some (account, role)
      | _ -> None)
    (fun (account, role) -> Forbidden_tza_account {account; role})
