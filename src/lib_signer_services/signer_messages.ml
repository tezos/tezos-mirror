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

type pkh =
  | Pkh_with_version of
      Tezos_crypto.Signature.Public_key_hash.t * Tezos_crypto.Signature.version
  | Pkh of Tezos_crypto.Signature.Public_key_hash.t

(* This encoding should be kept compatible with the one in
   [Lib_crypto.Signature_V<n>.raw_encoding] especially if a new case is
   added. *)
let pkh_encoding =
  let open Data_encoding in
  def
    "signer_messages.public_key_hash"
    ~description:"signer messages public key hash encoding"
  @@ union
       [
         case
           (Tag 0)
           Tezos_crypto.Signature.Ed25519.Public_key_hash.encoding
           ~title:"Ed25519"
           (function Pkh (Ed25519 x) -> Some x | _ -> None)
           (function x -> Pkh (Ed25519 x));
         case
           (Tag 1)
           Tezos_crypto.Signature.Secp256k1.Public_key_hash.encoding
           ~title:"Secp256k1"
           (function Pkh (Secp256k1 x) -> Some x | _ -> None)
           (function x -> Pkh (Secp256k1 x));
         case
           (Tag 2)
           ~title:"P256"
           Tezos_crypto.Signature.P256.Public_key_hash.encoding
           (function Pkh (P256 x) -> Some x | _ -> None)
           (function x -> Pkh (P256 x));
         case
           (Tag 3)
           ~title:"Bls"
           (with_decoding_guard
              (function
                | (Bls _ : Tezos_crypto.Signature.Public_key_hash.t), _ -> Ok ()
                | _ -> Error "expected a BLS public key hash")
              (obj2
                 (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
                 (req "version" Tezos_crypto.Signature.version_encoding)))
           (function
             | Pkh (Bls _ as x) ->
                 (* Version 3, which signers predating version 4 support:
                    BLS signatures are the same in both. *)
                 Some (x, Tezos_crypto.Signature.Version_3)
             | Pkh_with_version ((Bls _ as x), version) -> Some (x, version)
             | _ -> None)
           (function x, version -> Pkh_with_version (x, version));
         case
           (Tag 4)
           ~title:"Mldsa44"
           Tezos_crypto.Signature.Mldsa44.Public_key_hash.encoding
           (function Pkh (Mldsa44 x) -> Some x | _ -> None)
           (function x -> Pkh (Mldsa44 x));
         case
           (Tag 5)
           ~title:"Slhdsa"
           Tezos_crypto.Signature.Slhdsa.Public_key_hash.encoding
           (function Pkh (Slhdsa x) -> Some x | _ -> None)
           (function x -> Pkh (Slhdsa x));
         case
           (Tag 7)
           ~title:"Bls48"
           Tezos_crypto.Signature.Bls48.Public_key_hash.encoding
           (function Pkh (Bls48 x) -> Some x | _ -> None)
           (function x -> Pkh (Bls48 x));
       ]

let request_pkh ?version (pkh : Tezos_crypto.Signature.Public_key_hash.t) =
  match (pkh, version) with
  | _, None -> Pkh pkh
  | (Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _), Some _
    ->
      Pkh pkh
  | Bls _, Some version -> Pkh_with_version (pkh, version)

(* [to_sign_with_tag ~tag ~pkh ~data] is the payload an authorized key signs to
   authenticate a request, as [\x04 | tag | pkh | data]. [\x04] is the magic
   byte of authenticated signing requests, which no Tezos operation uses, so
   that signing such a payload cannot produce a usable operation signature.
   [tag] identifies the request kind, so that an authorization cannot be
   replayed on another kind. *)
let to_sign_with_tag ~tag ~pkh ~data =
  let tag_bytes = Bytes.make 1 '0' in
  TzEndian.set_int8 tag_bytes 0 tag ;
  Bytes.concat
    Bytes.empty
    [
      Bytes.of_string "\x04";
      tag_bytes;
      Tezos_crypto.Signature.Public_key_hash.to_bytes pkh;
      data;
    ]

module type Authenticated_signing_request = sig
  type t = {
    pkh : pkh;
    data : Bytes.t;
    signature : Tezos_crypto.Signature.t option;
  }

  val to_sign :
    pkh:Tezos_crypto.Signature.Public_key_hash.t -> data:Bytes.t -> Bytes.t

  val encoding : t Data_encoding.t
end

module type Tag = sig
  val tag : int
end

module Make_authenticated_signing_request (T : Tag) :
  Authenticated_signing_request = struct
  type t = {
    pkh : pkh;
    data : Bytes.t;
    signature : Tezos_crypto.Signature.t option;
  }

  let to_sign ~pkh ~data = to_sign_with_tag ~tag:T.tag ~pkh ~data

  let encoding =
    let open Data_encoding in
    conv
      (fun {pkh; data; signature} -> (pkh, data, signature))
      (fun (pkh, data, signature) -> {pkh; data; signature})
      (obj3
         (req "pkh" pkh_encoding)
         (req "data" bytes)
         (opt "signature" Tezos_crypto.Signature.encoding))
end

module Sign = struct
  module Request = Make_authenticated_signing_request (struct
    let tag = 1
  end)

  module Response = struct
    type t = Tezos_crypto.Signature.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.sign.response"
      @@ obj1 (req "signature" Tezos_crypto.Signature.encoding)
  end
end

module type Authenticated_request = sig
  type t = {
    pkh : Tezos_crypto.Signature.Public_key_hash.t;
    data : Bytes.t;
    signature : Tezos_crypto.Signature.t option;
  }

  val to_sign :
    pkh:Tezos_crypto.Signature.Public_key_hash.t -> data:Bytes.t -> Bytes.t

  val encoding : t Data_encoding.t
end

module Make_authenticated_request (T : Tag) : Authenticated_request = struct
  type t = {
    pkh : Tezos_crypto.Signature.Public_key_hash.t;
    data : Bytes.t;
    signature : Tezos_crypto.Signature.t option;
  }

  let to_sign ~pkh ~data = to_sign_with_tag ~tag:T.tag ~pkh ~data

  let encoding =
    let open Data_encoding in
    conv
      (fun {pkh; data; signature} -> (pkh, data, signature))
      (fun (pkh, data, signature) -> {pkh; data; signature})
      (obj3
         (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
         (req "data" bytes)
         (opt "signature" Tezos_crypto.Signature.encoding))
end

module Deterministic_nonce = struct
  module Request = Make_authenticated_request (struct
    let tag = 2
  end)

  module Response = struct
    type t = Bytes.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.deterministic_nonce.response"
      @@ obj1 (req "deterministic_nonce" bytes)
  end
end

module Deterministic_nonce_hash = struct
  module Request = Make_authenticated_request (struct
    let tag = 3
  end)

  module Response = struct
    type t = Bytes.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.deterministic_nonce_hash.response"
      @@ obj1 (req "deterministic_nonce_hash" bytes)
  end
end

module Supports_deterministic_nonces = struct
  module Request = struct
    type t = Tezos_crypto.Signature.Public_key_hash.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.supports_deterministic_nonces.request"
      @@ obj1 (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
  end

  module Response = struct
    type t = bool

    let encoding =
      let open Data_encoding in
      def "signer_messages.supports_deterministic_nonces.response"
      @@ obj1 (req "bool" bool)
  end
end

module Public_key = struct
  module Request = struct
    type t = Tezos_crypto.Signature.Public_key_hash.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.public_key.request"
      @@ obj1 (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
  end

  module Response = struct
    type t = Tezos_crypto.Signature.Public_key.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.public_key.response"
      @@ obj1 (req "pubkey" Tezos_crypto.Signature.Public_key.encoding)
  end
end

module Authorized_keys = struct
  module Response = struct
    type t =
      | No_authentication
      | Authorized_keys of Tezos_crypto.Signature.Public_key_hash.t list

    let encoding =
      let open Data_encoding in
      union
        [
          case
            (Tag 0)
            ~title:"No_authentication"
            (constant "no_authentication_required")
            (function No_authentication -> Some () | _ -> None)
            (fun () -> No_authentication);
          case
            (Tag 1)
            ~title:"Authorized_keys"
            (list Tezos_crypto.Signature.Public_key_hash.encoding)
            (function Authorized_keys l -> Some l | _ -> None)
            (fun l -> Authorized_keys l);
        ]
  end
end

module Known_keys = struct
  module Response = struct
    type t = Tezos_crypto.Signature.Public_key_hash.t list

    let encoding =
      let open Data_encoding in
      def "signer_messages.known_keys.response"
      @@ obj1
           (req
              "known_keys"
              (list Tezos_crypto.Signature.Public_key_hash.encoding))
  end
end

module Bls_prove_possession = struct
  module Request = struct
    type t = {
      pkh : Tezos_crypto.Signature.Public_key_hash.t;
      override_pk : Tezos_crypto.Signature.Bls.Public_key.t option;
      signature : Tezos_crypto.Signature.t option;
    }

    (* Distinct from the [Sign] (1), [Deterministic_nonce] (2) and
       [Deterministic_nonce_hash] (3) tags: an authentication signature must
       never be replayable across request kinds. In particular a proof of
       possession authorization must not be usable to make the signer sign
       the same bytes under the regular signing ciphersuite. *)
    let tag = 4

    (* [override_pk] is the [data] of the payload. The signer protocol has
       no freshness, so what an authentication signature covers is the only
       thing that scopes it: were it bound to [pkh] alone, a single captured
       authorization would authorize a proof of possession over *any* public
       key. *)
    let to_sign ~pkh ~override_pk =
      let data =
        match override_pk with
        | None -> Bytes.empty
        | Some pk ->
            Data_encoding.Binary.to_bytes_exn
              Tezos_crypto.Signature.Bls.Public_key.encoding
              pk
      in
      to_sign_with_tag ~tag ~pkh ~data

    let encoding =
      let open Data_encoding in
      def "signer_messages.bls_prove_possession.request"
      @@ conv
           (fun {pkh; override_pk; signature} -> (pkh, override_pk, signature))
           (fun (pkh, override_pk, signature) -> {pkh; override_pk; signature})
           (obj3
              (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
              (opt "override_pk" Tezos_crypto.Signature.Bls.Public_key.encoding)
              (opt "signature" Tezos_crypto.Signature.encoding))
  end

  module Response = struct
    type t = Tezos_crypto.Signature.Bls.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.bls_prove_possession.response"
      @@ obj1 (req "bls_prove_possession" Tezos_crypto.Signature.Bls.encoding)
  end
end

module Bls48_prove_possession = struct
  module Request = struct
    type t = {
      pkh : Tezos_crypto.Signature.Public_key_hash.t;
      signature : Tezos_crypto.Signature.t option;
    }

    (* Distinct from the tags of the other authenticated requests: [Sign]
       (1), [Deterministic_nonce] (2), [Deterministic_nonce_hash] (3),
       [Bls_prove_possession] (4) and [Key_proof] (5). *)
    let tag = 6

    (* The proof is over the public key of [pkh] alone: the payload has no
       data. *)
    let to_sign ~pkh = to_sign_with_tag ~tag ~pkh ~data:Bytes.empty

    let encoding =
      let open Data_encoding in
      def "signer_messages.bls48_prove_possession.request"
      @@ conv
           (fun {pkh; signature} -> (pkh, signature))
           (fun (pkh, signature) -> {pkh; signature})
           (obj2
              (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
              (opt "signature" Tezos_crypto.Signature.encoding))
  end

  module Response = struct
    type t = Tezos_crypto.Signature.Bls48.t

    let encoding =
      let open Data_encoding in
      def "signer_messages.bls48_prove_possession.response"
      @@ obj1
           (req "bls48_prove_possession" Tezos_crypto.Signature.Bls48.encoding)
  end
end

module Key_proof = struct
  module Request = struct
    type t = {
      pkh : Tezos_crypto.Signature.Public_key_hash.t;
      subject : Client_keys.key_proof_subject;
      signature : Tezos_crypto.Signature.t option;
    }

    let to_sign ~pkh ~subject =
      to_sign_with_tag ~tag:5 ~pkh ~data:(Client_keys.key_proof_message subject)

    let encoding =
      let open Data_encoding in
      conv
        (fun {pkh; subject; signature} -> (pkh, subject, signature))
        (fun (pkh, subject, signature) -> {pkh; subject; signature})
        (obj3
           (req "pkh" Tezos_crypto.Signature.Public_key_hash.encoding)
           (req "subject" Client_keys.key_proof_subject_encoding)
           (opt "signature" Tezos_crypto.Signature.encoding))
  end
end

module Request = struct
  type t =
    | Sign of Sign.Request.t
    | Public_key of Public_key.Request.t
    | Authorized_keys
    | Deterministic_nonce of Deterministic_nonce.Request.t
    | Deterministic_nonce_hash of Deterministic_nonce_hash.Request.t
    | Supports_deterministic_nonces of Supports_deterministic_nonces.Request.t
    | Known_keys
    | Bls_prove_possession of Bls_prove_possession.Request.t
    | Bls48_prove_possession of Bls48_prove_possession.Request.t
    | Key_proof of Key_proof.Request.t

  let encoding =
    let open Data_encoding in
    def "signer_messages.request"
    @@ union
         [
           case
             (Tag 0)
             ~title:"Sign"
             (merge_objs
                (obj1 (req "kind" (constant "sign")))
                Sign.Request.encoding)
             (function Sign req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Sign req);
           case
             (Tag 1)
             ~title:"Public_key"
             (merge_objs
                (obj1 (req "kind" (constant "public_key")))
                Public_key.Request.encoding)
             (function Public_key req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Public_key req);
           case
             (Tag 2)
             ~title:"Authorized_keys"
             (obj1 (req "kind" (constant "authorized_keys")))
             (function Authorized_keys -> Some () | _ -> None)
             (fun () -> Authorized_keys);
           case
             (Tag 3)
             ~title:"Deterministic_nonce"
             (merge_objs
                (obj1 (req "kind" (constant "deterministic_nonce")))
                Deterministic_nonce.Request.encoding)
             (function Deterministic_nonce req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Deterministic_nonce req);
           case
             (Tag 4)
             ~title:"Deterministic_nonce_hash"
             (merge_objs
                (obj1 (req "kind" (constant "deterministic_nonce_hash")))
                Deterministic_nonce_hash.Request.encoding)
             (function
               | Deterministic_nonce_hash req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Deterministic_nonce_hash req);
           case
             (Tag 5)
             ~title:"Supports_deterministic_nonces"
             (merge_objs
                (obj1 (req "kind" (constant "supports_deterministic_nonces")))
                Supports_deterministic_nonces.Request.encoding)
             (function
               | Supports_deterministic_nonces req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Supports_deterministic_nonces req);
           case
             (Tag 6)
             ~title:"Known_keys"
             (obj1 (req "kind" (constant "known_keys")))
             (function Known_keys -> Some () | _ -> None)
             (fun () -> Known_keys);
           case
             (Tag 7)
             ~title:"Bls_prove_possession"
             (merge_objs
                (obj1 (req "kind" (constant "Bls_prove_possession")))
                Bls_prove_possession.Request.encoding)
             (function Bls_prove_possession req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Bls_prove_possession req);
           case
             (Tag 8)
             ~title:"Key_proof"
             (merge_objs
                (obj1 (req "kind" (constant "key_proof")))
                Key_proof.Request.encoding)
             (function Key_proof req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Key_proof req);
           case
             (Tag 9)
             ~title:"Bls48_prove_possession"
             (merge_objs
                (obj1 (req "kind" (constant "bls48_prove_possession")))
                Bls48_prove_possession.Request.encoding)
             (function
               | Bls48_prove_possession req -> Some ((), req) | _ -> None)
             (fun ((), req) -> Bls48_prove_possession req);
         ]
end

let () =
  let open Data_encoding.Registration in
  register Request.encoding ;
  register Sign.Response.encoding ;
  register Deterministic_nonce.Response.encoding ;
  register Deterministic_nonce_hash.Response.encoding ;
  register Supports_deterministic_nonces.Response.encoding ;
  register Public_key.Response.encoding ;
  register Known_keys.Response.encoding ;
  register Bls_prove_possession.Response.encoding ;
  register Bls48_prove_possession.Response.encoding
