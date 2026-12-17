(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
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

type error += Unregistered_key_scheme of string

type error += Wrong_key_scheme of (string * string)

type error += Invalid_uri of Uri.t

let () =
  register_error_kind
    `Permanent
    ~id:"cli.unregistered_key_scheme"
    ~title:"Unregistered key scheme"
    ~description:
      "A key has been provided with an unregistered scheme (no corresponding \
       plugin)"
    ~pp:(fun ppf s ->
      Format.fprintf ppf "No matching plugin for key scheme %s" s)
    Data_encoding.(obj1 (req "value" string))
    (function Unregistered_key_scheme s -> Some s | _ -> None)
    (fun s -> Unregistered_key_scheme s) ;
  register_error_kind
    `Permanent
    ~id:"cli.key.invalid_uri"
    ~title:"Invalid key uri"
    ~description:"A key has been provided with an invalid uri."
    ~pp:(fun ppf s -> Format.fprintf ppf "Cannot parse the key uri: %s" s)
    Data_encoding.(obj1 (req "value" string))
    (function Invalid_uri s -> Some (Uri.to_string s) | _ -> None)
    (fun s -> Invalid_uri (Uri.of_string s)) ;
  register_error_kind
    `Permanent
    ~id:"cli.wrong_key_scheme"
    ~title:"Wrong key scheme"
    ~description:
      "A certain scheme type has been requested but another one was found"
    ~pp:(fun ppf (expected, found) ->
      Format.fprintf ppf "Expected a %s scheme found a %s one" expected found)
    Data_encoding.(obj2 (req "expected" string) (req "found" string))
    (function
      | Wrong_key_scheme (expected, found) -> Some (expected, found) | _ -> None)
    (fun (expected, found) -> Wrong_key_scheme (expected, found))

module Logging = struct
  let tag = Tag.def ~doc:"Identity" "pk_alias" Format.pp_print_text
end

let uri_encoding =
  let to_uri s =
    let o = Uri.of_string s in
    match Uri.scheme o with
    | None -> Stdlib.failwith "Key URI needs a scheme"
    | Some _ -> o
  in
  Data_encoding.(conv Uri.to_string to_uri string)

type error += Unexisting_scheme of Uri.t

let () =
  register_error_kind
    `Permanent
    ~id:"cli.unexisting_scheme"
    ~title:"Unexisting scheme"
    ~description:"The requested scheme does not exist"
    ~pp:(fun ppf uri ->
      Format.fprintf
        ppf
        "The uri %a does specify a scheme to use"
        Uri.pp_hum
        uri)
    Data_encoding.(obj1 (req "uri" uri_encoding))
    (function Unexisting_scheme uri -> Some uri | _ -> None)
    (fun uri -> Unexisting_scheme uri)

let make_uri (x : Uri.t) : Uri.t tzresult =
  let open Result_syntax in
  match Uri.scheme x with
  | None ->
      tzfail (Exn (Failure "Error while parsing URI: no scheme were found"))
  | Some _ -> return x

let uri_parameter () =
  Tezos_clic.parameter (fun _ s -> Lwt.return @@ make_uri (Uri.of_string s))

let uri_param ?name ?desc params =
  let name = Option.value ~default:"uri" name in
  let desc =
    Option.value
      ~default:
        "remote signer\n\
         Varies from one scheme to the other.\n\
         Use command `list signing schemes` for more information."
      desc
  in
  Tezos_clic.param ~name ~desc (uri_parameter ()) params

type pk_uri = Uri.t

module Pk_uri_hashtbl = Hashtbl.Make (struct
  type t = pk_uri

  let equal = Uri.equal

  let hash = Hashtbl.hash
end)

let make_pk_uri (x : Uri.t) : pk_uri tzresult =
  let open Result_syntax in
  match Uri.scheme x with
  | None ->
      tzfail (Exn (Failure "Error while parsing URI: PK_URI needs a scheme"))
  | Some _ -> return x

type sk_uri = Uri.t

let string_of_sk_uri sk_uri = Uri.to_string sk_uri

let sk_uri_of_string str = Uri.of_string str

module CompareUri = Compare.Make (struct
  type t = Uri.t

  let compare = Uri.compare
end)

let make_sk_uri (x : Uri.t) : sk_uri tzresult =
  let open Result_syntax in
  match Uri.scheme x with
  | None ->
      tzfail (Exn (Failure "Error while parsing URI: SK_URI needs a scheme"))
  | Some _ -> return x

type signer_output = Signature | Proof_of_possession

let signer_output_pp fmt out =
  Format.fprintf
    fmt
    "%s"
    (match out with
    | Signature -> "signature"
    | Proof_of_possession -> "proof of possession")

let signer_output_encoding =
  Data_encoding.string_enum
    [("Signature", Signature); ("Proof of possession", Proof_of_possession)]

type error += Signer_output_mismatch of signer_output * sk_uri

let () =
  register_error_kind
    `Permanent
    ~id:"cli.signer_output_mismatch"
    ~title:"Signer output mismatch"
    ~description:"The signer produced an invalid output"
    ~pp:(fun ppf (out, sk) ->
      Format.fprintf
        ppf
        "The signer for %a produced an invalid %a"
        Uri.pp_hum
        sk
        signer_output_pp
        out)
    Data_encoding.(
      obj2 (req "output" signer_output_encoding) (req "locator" uri_encoding))
    (function Signer_output_mismatch (out, sk) -> Some (out, sk) | _ -> None)
    (fun (out, sk) -> Signer_output_mismatch (out, sk))

type sapling_uri = Uri.t

let make_sapling_uri (x : Uri.t) : sapling_uri tzresult =
  let open Result_syntax in
  match Uri.scheme x with
  | None -> tzfail (Exn (Failure "SAPLING_URI needs a scheme"))
  | Some _ -> return x

let pk_uri_parameter () =
  Tezos_clic.parameter (fun _ s -> Lwt.return @@ make_pk_uri (Uri.of_string s))

let pk_uri_param ?name ?desc params =
  let name = Option.value ~default:"uri" name in
  let desc =
    Option.value
      ~default:
        "public key\n\
         Varies from one scheme to the other.\n\
         Use command `list signing schemes` for more information."
      desc
  in
  Tezos_clic.param ~name ~desc (pk_uri_parameter ()) params

let sk_uri_parameter () =
  Tezos_clic.parameter (fun _ s -> Lwt.return (make_sk_uri @@ Uri.of_string s))

let sk_uri_param ?name ?desc params =
  let name = Option.value ~default:"uri" name in
  let desc =
    Option.value
      ~default:
        "secret key\n\
         Varies from one scheme to the other.\n\
         Use command `list signing schemes` for more information."
      desc
  in
  Tezos_clic.param ~name ~desc (sk_uri_parameter ()) params

type sapling_key = {
  sk : sapling_uri;
  (* zip32 derivation path *)
  path : int32 list;
  (* index of the next address to generate *)
  address_index : Tezos_sapling.Core.Client.Viewing_key.index;
}

module Sapling_key = Client_aliases.Alias (struct
  module S = Tezos_sapling.Core.Client

  let name = "sapling_key"

  type t = sapling_key

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      Compare.or_else (CompareUri.compare a.sk b.sk) (fun () ->
          Compare.or_else (Stdlib.compare a.path b.path) (fun () ->
              Tezos_sapling.Core.Client.Viewing_key.compare_index
                a.address_index
                b.address_index))
  end)

  let encoding =
    let open Data_encoding in
    conv
      (fun k -> (k.sk, k.path, k.address_index))
      (fun (sk, path, address_index) -> {sk; path; address_index})
      (obj3
         (req "sk" uri_encoding)
         (req "path" (list int32))
         (req "address_index" S.Viewing_key.index_encoding))

  let of_source s =
    let open Lwt_result_syntax in
    let open Data_encoding in
    match Json.from_string s with
    | Error _ -> failwith "corrupted wallet"
    | Ok s -> return (Json.destruct encoding s)

  let to_source k =
    let open Data_encoding in
    Lwt.return_ok @@ Json.to_string (Json.construct encoding k)
end)

type proof_purpose = Consensus | Keyring

type key_proof_subject = {
  purpose : proof_purpose;
  chain_id : Chain_id.t;
  account : Tezos_crypto.Hashed.Account_hash.t;
  public_key : Tezos_crypto.Signature.Public_key.t;
}

let key_proof_subject_encoding =
  let open Data_encoding in
  let purpose_encoding =
    string_enum [("consensus", Consensus); ("keyring", Keyring)]
  in
  conv
    (fun {purpose; chain_id; account; public_key} ->
      (purpose, chain_id, account, public_key))
    (fun (purpose, chain_id, account, public_key) ->
      {purpose; chain_id; account; public_key})
    (obj4
       (req "purpose" purpose_encoding)
       (req "chain_id" Chain_id.encoding)
       (req "account" Tezos_crypto.Hashed.Account_hash.encoding)
       (req "public_key" Tezos_crypto.Signature.Public_key.encoding))

let key_proof_message {purpose; chain_id; account; public_key} =
  Bytes.concat
    Bytes.empty
    [
      Bytes.of_string
        (match purpose with
        | Consensus -> "Tezos consensus key"
        | Keyring -> "Tezos proof of possession");
      Chain_id.to_bytes chain_id;
      Data_encoding.Binary.to_bytes_exn
        Data_encoding.(
          tup2
            Tezos_crypto.Hashed.Account_hash.encoding
            Tezos_crypto.Signature.Public_key.encoding)
        (account, public_key);
    ]

let sign_key_proof ~subject (sk : Tezos_crypto.Signature.Secret_key.t) =
  let open Tezos_crypto.Signature in
  let msg = key_proof_message subject in
  match sk with
  | Bls48 sk -> of_bls48 (Bls48.of_bytes_exn (Bls48.pop_prove ~msg sk))
  | Bls sk -> of_bls (Bls.of_bytes_exn (Bls.pop_prove_message ~msg sk))
  | Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ -> sign sk msg

let valid_key_proof_subject ~signer {purpose; public_key; _} =
  let open Tezos_crypto.Signature in
  match (purpose, (public_key : Public_key.t)) with
  | Consensus, Bls _ -> (
      (* A member may prove possession for a group key. *)
      match (signer : Public_key.t) with
      | Bls _ -> true
      | Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _ ->
          false)
  | Consensus, (Mldsa44 _ | Slhdsa _) -> false
  | Consensus, (Ed25519 _ | Secp256k1 _ | P256 _ | Bls48 _)
  | ( Keyring,
      (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _)
    ) ->
      Public_key.equal signer public_key

let verify_key_proof ~signer ~subject proof =
  let open Tezos_crypto.Signature in
  let msg = key_proof_message subject in
  match (signer : Public_key.t) with
  | Bls pk -> (
      match (proof : t) with
      | Bls signature -> Bls.pop_verify_message pk ~msg (Bls.to_bytes signature)
      | Ed25519 _ | Secp256k1 _ | P256 _ | Unknown _ | Mldsa44 _ | Slhdsa _
      | Bls48 _ ->
          false)
  | Bls48 pk -> (
      match (proof : t) with
      | Bls48 signature -> Bls48.pop_verify pk ~msg (Bls48.to_bytes signature)
      | Ed25519 _ | Secp256k1 _ | P256 _ | Unknown _ | Mldsa44 _ | Slhdsa _
      | Bls _ ->
          false)
  | Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ ->
      check signer proof msg

module type COMMON_SIGNER = sig
  val scheme : string

  val title : string

  val description : string

  type pk_uri = private Uri.t

  type sk_uri = private Uri.t

  type public_key_hash

  type public_key

  type secret_key

  type signature

  val neuterize : sk_uri -> pk_uri tzresult Lwt.t

  val import_secret_key :
    io:Client_context.io_wallet ->
    pk_uri ->
    (public_key_hash * public_key option) tzresult Lwt.t

  val public_key : pk_uri -> public_key tzresult Lwt.t

  val public_key_hash :
    pk_uri -> (public_key_hash * public_key option) tzresult Lwt.t
end

module Make_common_type (S : sig
  include Tezos_crypto.Intfs.COMMON_SIGNATURE

  type pk_uri

  type sk_uri
end) =
struct
  type pk_uri = S.pk_uri

  type sk_uri = S.sk_uri

  type public_key_hash = S.Public_key_hash.t

  type public_key = S.Public_key.t

  type secret_key = S.Secret_key.t

  type signature = S.t
end

module type Signature_S = sig
  include
    Tezos_crypto.Intfs.SIGNATURE
      with type watermark = Tezos_crypto.Signature.watermark

  val concat : Bytes.t -> t -> Bytes.t

  val version : Tezos_crypto.Signature.version

  module Adapter : sig
    val public_key_hash :
      Tezos_crypto.Signature.Public_key_hash.t -> Public_key_hash.t tzresult

    val public_key :
      Tezos_crypto.Signature.Public_key.t -> Public_key.t tzresult

    val signature : Tezos_crypto.Signature.t -> t tzresult
  end
end

module type SIMPLE_SIGNER = sig
  include COMMON_SIGNER with type pk_uri = pk_uri and type sk_uri = sk_uri

  val sign :
    ?version:Tezos_crypto.Signature.version ->
    ?watermark:Tezos_crypto.Signature.watermark ->
    sk_uri ->
    Bytes.t ->
    signature tzresult Lwt.t

  val deterministic_nonce : sk_uri -> Bytes.t -> Bytes.t tzresult Lwt.t

  val deterministic_nonce_hash : sk_uri -> Bytes.t -> Bytes.t tzresult Lwt.t

  val supports_deterministic_nonces : sk_uri -> bool tzresult Lwt.t

  val list_known_keys :
    Uri.t -> Tezos_crypto.Signature.Public_key_hash.t list tzresult Lwt.t

  val bls_prove_possession :
    ?override_pk:Tezos_crypto.Signature.Bls.Public_key.t ->
    sk_uri ->
    Tezos_crypto.Signature.Bls.t tzresult Lwt.t

  (** [bls48_prove_possession sk_uri] is the proof of possession of the
      BLS48-581 ([tz7]) key [sk_uri], over its public key. *)
  val bls48_prove_possession :
    sk_uri -> Tezos_crypto.Signature.Bls48.t tzresult Lwt.t
end

module type S = sig
  type public_key_hash

  type public_key

  type secret_key

  type watermark

  type signature

  module Signature_type : sig
    type nonrec public_key_hash = public_key_hash

    type nonrec public_key = public_key

    type nonrec secret_key = secret_key

    type nonrec signature = signature

    type nonrec pk_uri = pk_uri

    type nonrec sk_uri = sk_uri
  end

  module Public_key_hash : Client_aliases.Alias with type t = public_key_hash

  module Public_key :
    Client_aliases.Alias with type t = pk_uri * public_key option

  module Secret_key : Client_aliases.Alias with type t = sk_uri

  val import_secret_key :
    io:Client_context.io_wallet ->
    pk_uri ->
    (public_key_hash * public_key option) tzresult Lwt.t

  val public_key : pk_uri -> public_key tzresult Lwt.t

  val public_key_hash :
    pk_uri -> (public_key_hash * public_key option) tzresult Lwt.t

  val neuterize : sk_uri -> pk_uri tzresult Lwt.t

  val sign :
    #Client_context.wallet ->
    ?watermark:watermark ->
    sk_uri ->
    Bytes.t ->
    signature tzresult Lwt.t

  val append :
    #Client_context.wallet ->
    ?watermark:watermark ->
    sk_uri ->
    Bytes.t ->
    Bytes.t tzresult Lwt.t

  val check :
    ?watermark:watermark ->
    pk_uri ->
    signature ->
    Bytes.t ->
    bool tzresult Lwt.t

  val bls_prove_possession :
    #Client_context.wallet ->
    ?override_pk:Tezos_crypto.Signature.Bls.Public_key.t ->
    sk_uri ->
    Tezos_crypto.Signature.Bls.t tzresult Lwt.t

  (** [bls48_prove_possession cctxt sk_uri] is the proof of possession of
      the BLS48-581 ([tz7]) key [sk_uri], over its public key. The proof is
      checked before it is returned. *)
  val bls48_prove_possession :
    #Client_context.wallet ->
    sk_uri ->
    Tezos_crypto.Signature.Bls48.t tzresult Lwt.t

  (** Request a proof and verify it against the wallet key. *)
  val key_proof :
    #Client_context.wallet ->
    subject:key_proof_subject ->
    sk_uri ->
    signature tzresult Lwt.t

  val deterministic_nonce : sk_uri -> Bytes.t -> Bytes.t tzresult Lwt.t

  val deterministic_nonce_hash : sk_uri -> Bytes.t -> Bytes.t tzresult Lwt.t

  val supports_deterministic_nonces : sk_uri -> bool tzresult Lwt.t

  val list_known_keys :
    Uri.t -> Tezos_crypto.Signature.Public_key_hash.t list tzresult Lwt.t

  val register_key :
    #Client_context.wallet ->
    ?force:bool ->
    public_key_hash * pk_uri * sk_uri ->
    ?public_key:public_key ->
    string ->
    unit tzresult Lwt.t

  val register_keys :
    #Client_context.wallet ->
    (string * public_key_hash * public_key * pk_uri * sk_uri) list ->
    unit tzresult Lwt.t

  val list_keys :
    #Client_context.wallet ->
    (string * public_key_hash * public_key option * sk_uri option) list tzresult
    Lwt.t

  val alias_keys :
    #Client_context.wallet ->
    string ->
    (public_key_hash * public_key option * sk_uri option) option tzresult Lwt.t

  val get_key :
    #Client_context.wallet ->
    public_key_hash ->
    (string * public_key * sk_uri) tzresult Lwt.t

  val get_public_key :
    #Client_context.wallet ->
    public_key_hash ->
    (string * public_key) tzresult Lwt.t

  val get_keys :
    #Client_context.wallet ->
    (string * public_key_hash * public_key * sk_uri) list tzresult Lwt.t

  val force_switch : unit -> (bool, 'ctx) Tezos_clic.arg
end

module type SIGNER = sig
  include
    SIMPLE_SIGNER
      with type public_key_hash = Tezos_crypto.Signature.Public_key_hash.t
       and type public_key = Tezos_crypto.Signature.Public_key.t
       and type secret_key = Tezos_crypto.Signature.Secret_key.t
       and type signature = Tezos_crypto.Signature.t

  val key_proof :
    subject:key_proof_subject -> sk_uri -> signature tzresult Lwt.t
end

type signer = (module SIGNER)

let signers_table : signer String.Hashtbl.t = String.Hashtbl.create 13

let register_signer signer =
  let module Signer = (val signer : SIGNER) in
  String.Hashtbl.replace signers_table Signer.scheme signer

let registered_signers () : (string * signer) list =
  String.Hashtbl.fold (fun k v acc -> (k, v) :: acc) signers_table []

let find_signer_for_key ~scheme : signer tzresult =
  let open Result_syntax in
  match String.Hashtbl.find signers_table scheme with
  | None -> tzfail (Unregistered_key_scheme scheme)
  | Some signer -> return signer

(* This function is used to chose between two aliases associated
   to the same key hash; if we know the secret key for one of them
   we take it, otherwise if we know the public key for one of them
   we take it. *)
let join_keys keys1_opt keys2 =
  match (keys1_opt, keys2) with
  | Some (_, Some _, None), (_, None, None) -> keys1_opt
  | Some (_, _, Some _), _ -> keys1_opt
  | _ -> Some keys2

module Make (Signature : Signature_S) :
  S
    with type public_key_hash := Signature.Public_key_hash.t
     and type public_key := Signature.Public_key.t
     and type secret_key := Signature.Secret_key.t
     and type watermark := Signature.watermark
     and type signature := Signature.t = struct
  module Public_key_hash = struct
    include Client_aliases.Alias (struct
      (* includes t, Compare, encoding *)
      include Signature.Public_key_hash

      let of_source s = Lwt.return (Signature.Public_key_hash.of_b58check s)

      let to_source p = Lwt.return_ok (Signature.Public_key_hash.to_b58check p)

      let name = "public key hash"
    end)
  end

  module Secret_key = Client_aliases.Alias (struct
    let name = "secret_key"

    type t = sk_uri

    include (CompareUri : Compare.S with type t := t)

    let of_source s = Lwt.return (make_sk_uri @@ Uri.of_string s)

    let to_source t = Lwt.return_ok (Uri.to_string t)

    let encoding = uri_encoding
  end)

  module Public_key = Client_aliases.Alias (struct
    let name = "public_key"

    type t = pk_uri * Signature.Public_key.t option

    include Compare.Make (struct
      type nonrec t = t

      let compare (apk, aso) (bpk, bso) =
        Compare.or_else (CompareUri.compare apk bpk) (fun () ->
            Option.compare Signature.Public_key.compare aso bso)
    end)

    let of_source s =
      let open Lwt_result_syntax in
      let*? pk_uri = make_pk_uri @@ Uri.of_string s in
      let public_key = Signature.Public_key.of_b58check_opt (Uri.path pk_uri) in
      return (pk_uri, public_key)

    let to_source (t, _) = Lwt.return_ok (Uri.to_string t)

    let encoding =
      let open Data_encoding in
      union
        [
          case
            Json_only
            ~title:"Locator_only"
            uri_encoding
            (function uri, None -> Some uri | _, Some _ -> None)
            (fun uri -> (uri, None));
          case
            Json_only
            ~title:"Locator_and_full_key"
            (obj2
               (req "locator" uri_encoding)
               (req "key" Signature.Public_key.encoding))
            (function uri, Some key -> Some (uri, key) | _, None -> None)
            (fun (uri, key) -> (uri, Some key));
        ]
  end)

  module Signature_type = Make_common_type (struct
    include Signature

    type nonrec pk_uri = pk_uri

    type nonrec sk_uri = sk_uri
  end)

  module type V_SIGNER =
    SIMPLE_SIGNER
      with type public_key_hash = Signature.Public_key_hash.t
       and type public_key = Signature.Public_key.t
       and type secret_key = Signature.Secret_key.t
       and type signature = Signature.t

  module Adapt (S : SIGNER) : V_SIGNER = struct
    let scheme = S.scheme

    let title = S.title

    let description = S.description

    type pk_uri = Uri.t

    type sk_uri = Uri.t

    type public_key_hash = Signature.Public_key_hash.t

    type public_key = Signature.Public_key.t

    type secret_key = Signature.Secret_key.t

    type signature = Signature.t

    let neuterize = S.neuterize

    let import_secret_key ~io sk =
      let open Lwt_result_syntax in
      let* pkh, pk = S.import_secret_key ~io sk in
      let*? pkh = Signature.Adapter.public_key_hash pkh in
      let*? pk = Option.map_e Signature.Adapter.public_key pk in
      return (pkh, pk)

    let public_key pk =
      let open Lwt_result_syntax in
      let* pk = S.public_key pk in
      let*? pk = Signature.Adapter.public_key pk in
      return pk

    let public_key_hash pk =
      let open Lwt_result_syntax in
      let* pkh, pk = S.public_key_hash pk in
      let*? pkh = Signature.Adapter.public_key_hash pkh in
      let*? pk = Option.map_e Signature.Adapter.public_key pk in
      return (pkh, pk)

    let list_known_keys uri = S.list_known_keys uri

    let sign ?version ?watermark sk msg =
      let open Lwt_result_syntax in
      let* signature = S.sign ?version ?watermark sk msg in
      let*? signature = Signature.Adapter.signature signature in
      return signature

    let deterministic_nonce = S.deterministic_nonce

    let deterministic_nonce_hash = S.deterministic_nonce_hash

    let supports_deterministic_nonces = S.supports_deterministic_nonces

    let bls_prove_possession = S.bls_prove_possession

    let bls48_prove_possession = S.bls48_prove_possession
  end

  let adapt_signer (module Signer : SIGNER) =
    let module V_Signer = Adapt (Signer) in
    (module V_Signer : V_SIGNER)

  let with_scheme_signer (uri : Uri.t) (f : signer -> 'a tzresult Lwt.t) :
      'a tzresult Lwt.t =
    let open Lwt_result_syntax in
    match Uri.scheme uri with
    | None -> tzfail @@ Unexisting_scheme uri
    | Some scheme ->
        let*? signer = find_signer_for_key ~scheme in
        f signer

  let find_simple_signer_for_key ~scheme =
    let open Result_syntax in
    let* signer = find_signer_for_key ~scheme in
    match signer with signer -> return (adapt_signer signer)

  let with_scheme_simple_signer (uri : Uri.t)
      (f : (module V_SIGNER) -> 'a tzresult Lwt.t) : 'a tzresult Lwt.t =
    let open Lwt_result_syntax in
    match Uri.scheme uri with
    | None -> tzfail @@ Unexisting_scheme uri
    | Some scheme ->
        let*? signer = find_simple_signer_for_key ~scheme in
        f signer

  let neuterize (sk_uri : sk_uri) : pk_uri tzresult Lwt.t =
    with_scheme_simple_signer sk_uri (fun (module Signer) ->
        Signer.neuterize sk_uri)

  let public_key pk_uri =
    with_scheme_simple_signer pk_uri (fun (module Signer) ->
        Signer.public_key pk_uri)

  let public_key_hash pk_uri =
    with_scheme_simple_signer pk_uri (fun (module Signer) ->
        Signer.public_key_hash pk_uri)

  let import_secret_key ~io pk_uri =
    with_scheme_simple_signer pk_uri (fun (module Signer) ->
        Signer.import_secret_key ~io pk_uri)

  let list_known_keys uri =
    with_scheme_simple_signer uri (fun (module Signer) ->
        Signer.list_known_keys uri)

  (* The public key of [sk_uri], from the wallet if it is known. *)
  let public_key_of_sk_uri cctxt (module Signer : V_SIGNER) sk_uri =
    let open Lwt_result_syntax in
    let* pk_uri = Signer.neuterize sk_uri in
    let* o = Secret_key.rev_find cctxt sk_uri in
    match o with
    | None -> public_key pk_uri
    | Some name -> (
        let* r = Public_key.find cctxt name in
        match r with
        | _, None ->
            let* pk = public_key pk_uri in
            let* () = Public_key.update cctxt name (pk_uri, Some pk) in
            return pk
        | _, Some pubkey -> return pubkey)

  let sign cctxt ?watermark sk_uri buf =
    let open Lwt_result_syntax in
    with_scheme_simple_signer sk_uri (fun (module Signer) ->
        let* pubkey = public_key_of_sk_uri cctxt (module Signer) sk_uri in
        (* Request the oldest signature version which supports the scheme of
           the key, so that remote signers which predate version 4 keep
           working for the schemes they support: version 3 for the keys it
           can represent, version 4 for the others (SLH-DSA and BLS48-581). *)
        let version : Tezos_crypto.Signature.version =
          match Signature.version with
          | Version_4
            when Option.is_some
                   (Tezos_crypto.Signature.V3.Public_key.of_b58check_opt
                      (Signature.Public_key.to_b58check pubkey)) ->
              Version_3
          | version -> version
        in
        let* signature = Signer.sign ~version ?watermark sk_uri buf in
        let* () =
          fail_unless
            (Signature.check ?watermark pubkey signature buf)
            (Signer_output_mismatch (Signature, sk_uri))
        in
        return signature)

  let bls_prove_possession cctxt ?override_pk sk_uri =
    let open Lwt_result_syntax in
    with_scheme_simple_signer sk_uri (fun (module Signer) ->
        let* proof = Signer.bls_prove_possession ?override_pk sk_uri in
        let* pubkey = public_key_of_sk_uri cctxt (module Signer) sk_uri in
        let* () =
          fail_unless
            (Signature.pop_verify
               pubkey
               ?msg:override_pk
               (Tezos_crypto.Signature.Bls.to_bytes proof))
            (Signer_output_mismatch (Proof_of_possession, sk_uri))
        in
        return proof)

  let bls48_prove_possession cctxt sk_uri =
    let open Lwt_result_syntax in
    with_scheme_simple_signer sk_uri (fun (module Signer) ->
        let* proof = Signer.bls48_prove_possession sk_uri in
        let* pubkey = public_key_of_sk_uri cctxt (module Signer) sk_uri in
        let* () =
          fail_unless
            (Signature.pop_verify
               pubkey
               (Tezos_crypto.Signature.Bls48.to_bytes proof))
            (Signer_output_mismatch (Proof_of_possession, sk_uri))
        in
        return proof)

  let key_proof cctxt ~subject sk_uri =
    let open Lwt_result_syntax in
    with_scheme_signer sk_uri (fun (module Signer : SIGNER) ->
        let* pk =
          public_key_of_sk_uri cctxt (adapt_signer (module Signer)) sk_uri
        in
        let*? signer =
          Tezos_crypto.Signature.Public_key.of_b58check
            (Signature.Public_key.to_b58check pk)
        in
        let* () =
          if valid_key_proof_subject ~signer subject then return_unit
          else
            failwith "Invalid public key for the requested proof of possession"
        in
        let* proof = Signer.key_proof ~subject sk_uri in
        let* () =
          fail_unless
            (verify_key_proof ~signer ~subject proof)
            (Signer_output_mismatch (Proof_of_possession, sk_uri))
        in
        let*? signature = Signature.Adapter.signature proof in
        return signature)

  let append cctxt ?watermark loc buf =
    let open Lwt_result_syntax in
    let+ signature = sign cctxt ?watermark loc buf in
    Signature.concat buf signature

  let check ?watermark pk_uri signature buf =
    let open Lwt_result_syntax in
    let* pk = public_key pk_uri in
    return (Signature.check ?watermark pk signature buf)

  let deterministic_nonce sk_uri data =
    with_scheme_simple_signer sk_uri (fun (module Signer) ->
        Signer.deterministic_nonce sk_uri data)

  let deterministic_nonce_hash sk_uri data =
    with_scheme_simple_signer sk_uri (fun (module Signer) ->
        Signer.deterministic_nonce_hash sk_uri data)

  let supports_deterministic_nonces sk_uri =
    with_scheme_signer sk_uri (function (module Signer : SIGNER) ->
        Signer.supports_deterministic_nonces sk_uri)

  let register_key cctxt ?(force = false) (public_key_hash, pk_uri, sk_uri)
      ?public_key name =
    let open Lwt_result_syntax in
    let* () = Public_key.add ~force cctxt name (pk_uri, public_key) in
    let* () = Secret_key.add ~force cctxt name sk_uri in
    Public_key_hash.add ~force cctxt name public_key_hash

  let register_keys cctxt xs =
    let open Lwt_result_syntax in
    let* () =
      Public_key.add_many
        cctxt
        (List.map
           (fun (name, _, pk, pk_uri, _) -> (name, (pk_uri, Some pk)))
           xs)
    in
    let* () =
      Secret_key.add_many
        cctxt
        (List.map (fun (name, _, _, _, sk_uri) -> (name, sk_uri)) xs)
    in
    let* () =
      Public_key_hash.add_many
        cctxt
        (List.map
           (fun (name, public_key_hash, _, _, _) -> (name, public_key_hash))
           xs)
    in
    return_unit

  (* For efficiency, this function avoids loading the wallet, except for
     the call to [Public_key.update]. Indeed the arguments [pkhs],
     [pks], [sks] represent the already loaded list of public key
     hashes, public keys, and secret keys. *)
  let raw_get_key_aux (cctxt : #Client_context.wallet) pkhs pks sks pkh =
    let open Lwt_result_syntax in
    let rev_find_all list pkh =
      List.filter_map
        (fun (name, pkh') ->
          if Signature.Public_key_hash.equal pkh pkh' then Some name else None)
        list
    in
    let*! r =
      let names = rev_find_all pkhs pkh in
      let* o =
        List.fold_left_es
          (fun keys_opt name ->
            let sk_uri_opt = List.assoc ~equal:String.equal name sks in
            let* pk_opt =
              match List.assoc ~equal:String.equal name pks with
              | None -> return_none
              | Some (_, Some pk) -> return_some pk
              | Some (pk_uri, None) ->
                  let* pk = public_key pk_uri in
                  let* () = Public_key.update cctxt name (pk_uri, Some pk) in
                  return_some pk
            in
            return @@ join_keys keys_opt (name, pk_opt, sk_uri_opt))
          None
          names
      in
      match o with
      | None ->
          failwith
            "no keys for the source contract %a"
            Signature.Public_key_hash.pp
            pkh
      | Some keys -> return keys
    in
    match r with
    | (Ok (_, _, None) | Error _) as initial_result -> (
        (* try to lookup for a remote key *)
        let*! r =
          let*? signer = find_simple_signer_for_key ~scheme:"remote" in
          let module Signer = (val signer) in
          let path = Signature.Public_key_hash.to_b58check pkh in
          let uri = Uri.make ~scheme:Signer.scheme ~path () in
          let* pk = Signer.public_key uri in
          return (path, Some pk, Some uri)
        in
        match r with
        | Error _ -> Lwt.return initial_result
        | Ok _ as success -> Lwt.return success)
    | Ok _ as success -> Lwt.return success

  let raw_get_key (cctxt : #Client_context.wallet) pkh =
    let open Lwt_result_syntax in
    let* pkhs = Public_key_hash.load cctxt in
    let* pks = Public_key.load cctxt in
    let* sks = Secret_key.load cctxt in
    raw_get_key_aux cctxt pkhs pks sks pkh

  let get_key cctxt pkh =
    let open Lwt_result_syntax in
    let* r = raw_get_key cctxt pkh in
    match r with
    | pkh, Some pk, Some sk -> return (pkh, pk, sk)
    | _pkh, _pk, None ->
        failwith "Unknown secret key for %a" Signature.Public_key_hash.pp pkh
    | _pkh, None, _sk ->
        failwith "Unknown public key for %a" Signature.Public_key_hash.pp pkh

  let get_public_key cctxt pkh =
    let open Lwt_result_syntax in
    let* r = raw_get_key cctxt pkh in
    match r with
    | pkh, Some pk, _sk -> return (pkh, pk)
    | _pkh, None, _sk ->
        failwith "Unknown public key for %a" Signature.Public_key_hash.pp pkh

  let get_keys (cctxt : #Client_context.wallet) =
    let open Lwt_result_syntax in
    let* sks = Secret_key.load cctxt in
    let* pkhs = Public_key_hash.load cctxt in
    let* pks = Public_key.load cctxt in
    let*! keys =
      List.filter_map_s
        (fun (name, sk_uri) ->
          let*! r =
            match List.assoc ~equal:String.equal name pkhs with
            | Some pkh ->
                let* pk =
                  match List.assoc ~equal:String.equal name pks with
                  | Some (_, Some pk) -> return pk
                  | Some (pk_uri, None) ->
                      let* pk = public_key pk_uri in
                      let* () =
                        Public_key.update cctxt name (pk_uri, Some pk)
                      in
                      return pk
                  | None -> failwith "no public key alias named %s" name
                in
                return (name, pkh, pk, sk_uri)
            | None -> failwith "no public key hash alias named %s" name
          in
          match r with Ok r -> Lwt.return_some r | Error _ -> Lwt.return_none)
        sks
    in
    return keys

  let list_keys cctxt =
    let open Lwt_result_syntax in
    let* pkhs = Public_key_hash.load cctxt in
    let* pks = Public_key.load cctxt in
    let* sks = Secret_key.load cctxt in
    List.map_es
      (fun (name, pkh) ->
        let*! r = raw_get_key_aux cctxt pkhs pks sks pkh in
        match r with
        | Ok (_name, pk, sk_uri) -> return (name, pkh, pk, sk_uri)
        | Error _ -> return (name, pkh, None, None))
      pkhs

  let alias_keys cctxt name =
    let open Lwt_result_syntax in
    let* pkh = Public_key_hash.find cctxt name in
    let*! r = raw_get_key cctxt pkh in
    match r with
    | Ok (_name, pk, sk_uri) -> return_some (pkh, pk, sk_uri)
    | Error _ -> return_none

  let force_switch () =
    Tezos_clic.switch ~long:"force" ~short:'f' ~doc:"overwrite existing keys" ()
end

module V0 = Make (struct
  include Tezos_crypto.Signature.V0

  let generate_key = generate_key ?algo:None

  module Adapter = struct
    let public_key_hash :
        Tezos_crypto.Signature.Public_key_hash.t -> Public_key_hash.t tzresult =
      let open Result_syntax in
      function
      | Bls _ ->
          tzfail (Exn (Failure "BLS public key hash not supported by V0"))
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 public key hash not supported by V0"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key hash not supported by V0"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key hash not supported by V0"))
      | Ed25519 k -> return (Ed25519 k : Public_key_hash.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key_hash.t)
      | P256 k -> return (P256 k : Public_key_hash.t)

    let public_key :
        Tezos_crypto.Signature.Public_key.t -> Public_key.t tzresult =
      let open Result_syntax in
      function
      | Bls _ -> tzfail (Exn (Failure "BLS public key not supported by V0"))
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 public key not supported by V0"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key not supported by V0"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key not supported by V0"))
      | Ed25519 k -> return (Ed25519 k : Public_key.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key.t)
      | P256 k -> return (P256 k : Public_key.t)

    let signature : Tezos_crypto.Signature.t -> t tzresult =
      let open Result_syntax in
      function
      | Bls _ -> tzfail (Exn (Failure "BLS signature not supported by V0"))
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 signature not supported by V0"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA signature not supported by V0"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 signature not supported by V0"))
      | Ed25519 k -> return (Ed25519 k : t)
      | Secp256k1 k -> return (Secp256k1 k : t)
      | P256 k -> return (P256 k : t)
      | Unknown k -> return (Unknown k : t)
  end
end)

module V1 = Make (struct
  include Tezos_crypto.Signature.V1

  let generate_key = generate_key ?algo:None

  module Adapter = struct
    let public_key_hash :
        Tezos_crypto.Signature.Public_key_hash.t -> Public_key_hash.t tzresult =
      let open Result_syntax in
      function
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 public key hash not supported by V1"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key hash not supported by V1"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key hash not supported by V1"))
      | Bls k -> return (Bls k : Public_key_hash.t)
      | Ed25519 k -> return (Ed25519 k : Public_key_hash.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key_hash.t)
      | P256 k -> return (P256 k : Public_key_hash.t)

    let public_key :
        Tezos_crypto.Signature.Public_key.t -> Public_key.t tzresult =
      let open Result_syntax in
      function
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 public key not supported by V1"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key not supported by V1"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key not supported by V1"))
      | Bls k -> return (Bls k : Public_key.t)
      | Ed25519 k -> return (Ed25519 k : Public_key.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key.t)
      | P256 k -> return (P256 k : Public_key.t)

    let signature : Tezos_crypto.Signature.t -> t tzresult =
      let open Result_syntax in
      function
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 signature not supported by V1"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA signature not supported by V1"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 signature not supported by V1"))
      | Bls k -> return (Bls k : t)
      | Ed25519 k -> return (Ed25519 k : t)
      | Secp256k1 k -> return (Secp256k1 k : t)
      | P256 k -> return (P256 k : t)
      | Unknown k -> return (Unknown k : t)
  end
end)

module V2 = Make (struct
  include Tezos_crypto.Signature.V2

  let generate_key = generate_key ?algo:None

  module Adapter = struct
    let public_key_hash :
        Tezos_crypto.Signature.Public_key_hash.t -> Public_key_hash.t tzresult =
      let open Result_syntax in
      function
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 public key hash not supported by V2"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key hash not supported by V2"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key hash not supported by V2"))
      | Bls k -> return (Bls k : Public_key_hash.t)
      | Ed25519 k -> return (Ed25519 k : Public_key_hash.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key_hash.t)
      | P256 k -> return (P256 k : Public_key_hash.t)

    let public_key :
        Tezos_crypto.Signature.Public_key.t -> Public_key.t tzresult =
      let open Result_syntax in
      function
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 public key not supported by V2"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key not supported by V2"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key not supported by V2"))
      | Bls k -> return (Bls k : Public_key.t)
      | Ed25519 k -> return (Ed25519 k : Public_key.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key.t)
      | P256 k -> return (P256 k : Public_key.t)

    let signature : Tezos_crypto.Signature.t -> t tzresult =
      let open Result_syntax in
      function
      | Mldsa44 _ ->
          tzfail (Exn (Failure "ML-DSA-44 signature not supported by V2"))
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA signature not supported by V2"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 signature not supported by V2"))
      | Bls k -> return (Bls k : t)
      | Ed25519 k -> return (Ed25519 k : t)
      | Secp256k1 k -> return (Secp256k1 k : t)
      | P256 k -> return (P256 k : t)
      | Unknown k -> return (Unknown k : t)
  end
end)

module V3 = Make (struct
  include Tezos_crypto.Signature.V3

  let generate_key = generate_key ?algo:None

  module Adapter = struct
    let public_key_hash :
        Tezos_crypto.Signature.Public_key_hash.t -> Public_key_hash.t tzresult =
      let open Result_syntax in
      function
      | Ed25519 k -> return (Ed25519 k : Public_key_hash.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key_hash.t)
      | P256 k -> return (P256 k : Public_key_hash.t)
      | Bls k -> return (Bls k : Public_key_hash.t)
      | Mldsa44 k -> return (Mldsa44 k : Public_key_hash.t)
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key hash not supported by V3"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key hash not supported by V3"))

    let public_key :
        Tezos_crypto.Signature.Public_key.t -> Public_key.t tzresult =
      let open Result_syntax in
      function
      | Ed25519 k -> return (Ed25519 k : Public_key.t)
      | Secp256k1 k -> return (Secp256k1 k : Public_key.t)
      | P256 k -> return (P256 k : Public_key.t)
      | Bls k -> return (Bls k : Public_key.t)
      | Mldsa44 k -> return (Mldsa44 k : Public_key.t)
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA public key not supported by V3"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 public key not supported by V3"))

    let signature : Tezos_crypto.Signature.t -> t tzresult =
      let open Result_syntax in
      function
      | Ed25519 k -> return (Ed25519 k : t)
      | Secp256k1 k -> return (Secp256k1 k : t)
      | P256 k -> return (P256 k : t)
      | Bls k -> return (Bls k : t)
      | Unknown k -> return (Unknown k : t)
      | Mldsa44 k -> return (Mldsa44 k : t)
      | Slhdsa _ ->
          tzfail (Exn (Failure "SLH-DSA signature not supported by V3"))
      | Bls48 _ ->
          tzfail (Exn (Failure "BLS48-581 signature not supported by V3"))
  end
end)

module V_latest = Make (struct
  include Tezos_crypto.Signature.V_latest

  let generate_key = generate_key ?algo:None

  module Adapter = struct
    let identity x = Ok x

    let public_key_hash = identity

    let public_key = identity

    let signature = identity
  end
end)

module V4 = V_latest
include V_latest

module Mnemonic = struct
  let new_random = Bip39.of_entropy (Tezos_crypto.Hacl.Rand.gen 32)

  let to_32_bytes mnemonic =
    let seed_64_to_seed_32 (seed_64 : bytes) : bytes =
      assert (Bytes.length seed_64 = 64) ;
      let first_32 = Bytes.sub seed_64 0 32 in
      let second_32 = Bytes.sub seed_64 32 32 in
      let seed_32 = Bytes.create 32 in
      for i = 0 to 31 do
        Bytes.set
          seed_32
          i
          (Char.chr
             (Char.code (Bytes.get first_32 i)
             lxor Char.code (Bytes.get second_32 i)))
      done ;
      seed_32
    in
    seed_64_to_seed_32 (Bip39.to_seed mnemonic)

  let words_pp = Format.(pp_print_list ~pp_sep:pp_print_space pp_print_string)
end

let seed_parameter ~size () =
  Tezos_clic.parameter (fun (cctxt : #Client_context.io_wallet) arg ->
      let open Lwt_result_syntax in
      let of_hex s =
        let s = String.trim s in
        let s =
          Option.value (TzString.remove_prefix ~prefix:"0x" s) ~default:s
        in
        match Hex.to_bytes (`Hex s) with
        | Some b when Compare.Int.(Bytes.length b = size) -> return b
        | Some _ -> failwith "the seed must be exactly %d bytes long" size
        | None -> failwith "invalid hexadecimal seed"
      in
      if String.equal arg "-" then
        let* seed =
          cctxt#prompt_password
            "Enter the seed (%d bytes, in hexadecimal): "
            size
        in
        of_hex (Bytes.to_string seed)
      else
        match TzString.remove_prefix ~prefix:"file:" arg with
        | Some path ->
            let* content = cctxt#read_file path in
            of_hex content
        | None -> of_hex arg)

let seed_parameter_doc =
  "Give it as [file:<path>] (a file holding the seed in hexadecimal) or as [-] \
   (prompted for, without echo). A seed given in hexadecimal on the command \
   line is unsafe: it is visible to the other users of the machine (in the \
   list of processes) and stays in the shell history."
