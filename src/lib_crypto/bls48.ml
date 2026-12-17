(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2021-2026 Nomadic Labs <contact@nomadic-labs.com> *)
(*                                                                           *)
(*****************************************************************************)

(* BLS48-581 (tz7).

   Same MinPk arrangement as {!Bls}: public keys in G1, signatures in G2. Over a
   degree-48 extension those are 73 and 584 bytes, instead of 48 and 96, and
   secret keys are 65 bytes, as the group order has 518 bits.

   The cryptography is [Bls48_581_signature] (octez-libs.bls48-581-signature,
   on MIRACL Core), whose API is that of the BLS12-381 library; its README
   specifies the ciphersuite. *)

module B = Bls48_581_signature

module Public_key_hash = struct
  include
    Blake2B.Make
      (Base58)
      (struct
        let name = "Bls48_581.Public_key_hash"

        let title = "A Bls48_581 public key hash"

        let b58check_prefix = Base58.Prefix.bls48_581_public_key_hash

        let size = Some 20
      end)

  module Logging = struct
    let tag = Tag.def ~doc:title name pp
  end
end

let () = Base58.check_encoded_prefix Public_key_hash.b58check_encoding "tz7" 36

module Public_key = struct
  open B.MinPk

  type t = B.MinPk.pk

  let name = "Bls48_581.Public_key"

  let title = "A Bls48_581 public key"

  let to_bytes = pk_to_bytes

  let to_string s = Bytes.to_string (to_bytes s)

  let of_bytes_opt = pk_of_bytes_opt

  let of_string_opt s = of_bytes_opt (Bytes.of_string s)

  let of_bytes_without_validation = of_bytes_opt

  let size _pk = pk_size_in_bytes

  type Base58.data += Data of t

  let b58check_encoding =
    Base58.register_encoding
      ~prefix:Base58.Prefix.bls48_581_public_key
      ~length:(size ())
      ~to_raw:to_string
      ~of_raw:of_string_opt
      ~wrap:(fun x -> Data x)

  let () = Base58.check_encoded_prefix b58check_encoding "B8pk" 110

  let hash v = Public_key_hash.hash_bytes [to_bytes v]

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      Bytes.compare (B.MinPk.pk_to_bytes a) (B.MinPk.pk_to_bytes b)
  end)

  include Helpers.MakeRaw (struct
    type nonrec t = t

    let name = name

    let of_bytes_opt = of_bytes_opt

    let of_string_opt = of_string_opt

    let to_string = to_string
  end)

  include Helpers.MakeB58 (struct
    type nonrec t = t

    let name = name

    let b58check_encoding = b58check_encoding
  end)

  include Helpers.MakeEncoder (struct
    type nonrec t = t

    let name = name

    let title = title

    (* Decoded lazily, like signatures: decoding a key from an operation
       does not check its point, which costs about 0.65 ms. *)
    let raw_encoding =
      let open Data_encoding in
      conv to_bytes unsafe_pk_of_bytes (Fixed.bytes (size ()))

    let of_b58check = of_b58check

    let of_b58check_opt = of_b58check_opt

    let of_b58check_exn = of_b58check_exn

    let to_b58check = to_b58check

    let to_short_b58check = to_short_b58check
  end)

  let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)
end

let check_public_key pk =
  Bls48_581_signature.Primitive.g1_check (Public_key.to_bytes pk)

module Secret_key = struct
  type t = B.sk

  let name = "Bls48_581.Secret_key"

  let title = "A Bls48_581 secret key"

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      let a = B.sk_to_bytes a and b = B.sk_to_bytes b in
      Bytes.compare a b
  end)

  let size = B.sk_size_in_bytes

  let to_bytes = B.sk_to_bytes

  let to_string s = Bytes.to_string (to_bytes s)

  (* Exactly [size] bytes: [B.sk_of_bytes_opt] also accepts shorter inputs,
     which would give a value several encodings. *)
  let of_bytes_opt b =
    if Compare.Int.(Bytes.length b = size) then B.sk_of_bytes_opt b else None

  let of_string_opt s = of_bytes_opt (Bytes.of_string s)

  let to_public_key = B.MinPk.derive_pk

  type Base58.data += Data of t

  let b58check_encoding =
    Base58.register_encoding
      ~prefix:Base58.Prefix.bls48_581_secret_key
      ~length:size
      ~to_raw:to_string
      ~of_raw:of_string_opt
      ~wrap:(fun sk -> Data sk)

  let of_b58check_opt s = Base58.simple_decode b58check_encoding s

  let of_b58check_exn s =
    match of_b58check_opt s with
    | Some x -> x
    | None -> Format.kasprintf Stdlib.failwith "Unexpected data (%s)" name

  let of_b58check s =
    match of_b58check_opt s with
    | Some x -> Ok x
    | None ->
        Error_monad.error_with
          "Failed to read a b58check_encoding data (%s): %S"
          name
          s

  let to_b58check s = Base58.simple_encode b58check_encoding s

  let to_short_b58check s =
    String.sub
      (to_b58check s)
      0
      (10 + String.length (Base58.prefix b58check_encoding))

  let () = Base58.check_encoded_prefix b58check_encoding "B8sk" 99

  include Helpers.MakeRaw (struct
    type nonrec t = t

    let name = name

    let of_bytes_opt = of_bytes_opt

    let of_string_opt = of_string_opt

    let to_string = to_string
  end)

  include Helpers.MakeEncoder (struct
    type nonrec t = t

    let name = name

    let title = title

    let raw_encoding =
      let open Data_encoding in
      conv to_bytes of_bytes_exn (Fixed.bytes size)

    let of_b58check = of_b58check

    let of_b58check_opt = of_b58check_opt

    let of_b58check_exn = of_b58check_exn

    let to_b58check = to_b58check

    let to_short_b58check = to_short_b58check
  end)

  let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)
end

type t = B.MinPk.signature

type watermark = Bytes.t

let name = "Bls48_581_signature"

let title = "A Bls48_581 signature"

let size = B.MinPk.signature_size_in_bytes

let to_bytes = B.MinPk.signature_to_bytes

(* Signatures are decoded lazily: only their length is checked here. Their
   decompression and subgroup check (about 2 ms) are left to the functions
   which use them, all of which check them ([check], [pop_verify], the
   aggregations), so that decoding an operation does not cost them. *)
let of_bytes_opt b =
  if Bytes.length b = size then Some (B.MinPk.unsafe_signature_of_bytes b)
  else None

let to_string s = Bytes.to_string (to_bytes s)

let of_string_opt s = of_bytes_opt (Bytes.of_string s)

type Base58.data += Data of t

let b58check_encoding =
  Base58.register_encoding
    ~prefix:Base58.Prefix.bls48_581_signature
    ~length:size
    ~to_raw:to_string
    ~of_raw:of_string_opt
    ~wrap:(fun x -> Data x)

let () = Base58.check_encoded_prefix b58check_encoding "B8sig" 809

include Helpers.MakeB58 (struct
  type nonrec t = t

  let name = name

  let b58check_encoding = b58check_encoding
end)

include Helpers.MakeRaw (struct
  type nonrec t = t

  let name = name

  let of_bytes_opt = of_bytes_opt

  let of_string_opt = of_string_opt

  let to_string = to_string
end)

include Compare.Make (struct
  type nonrec t = t

  let compare a b =
    let a = to_bytes a and b = to_bytes b in
    Bytes.compare a b
end)

include Helpers.MakeEncoder (struct
  type nonrec t = t

  let name = name

  let title = title

  let raw_encoding =
    Data_encoding.conv to_bytes of_bytes_exn (Data_encoding.Fixed.bytes size)

  let of_b58check = of_b58check

  let of_b58check_opt = of_b58check_opt

  let of_b58check_exn = of_b58check_exn

  let to_b58check = to_b58check

  let to_short_b58check = to_short_b58check
end)

let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)

let zero = B.MinPk.signature_of_bytes_exn B.Primitive.g2_zero

let sign ?watermark sk msg =
  let msg =
    match watermark with None -> msg | Some prefix -> Bytes.cat prefix msg
  in
  B.MinPk.Pop.sign sk msg

let sign_aug ?watermark sk msg =
  let msg =
    match watermark with None -> msg | Some prefix -> Bytes.cat prefix msg
  in
  B.MinPk.Aug.sign sk msg

let check_aug ?watermark pk signature msg =
  let msg =
    match watermark with None -> msg | Some prefix -> Bytes.cat prefix msg
  in
  B.MinPk.Aug.verify pk msg signature

let check ?watermark pk signature msg =
  let msg =
    match watermark with None -> msg | Some prefix -> Bytes.cat prefix msg
  in
  B.MinPk.Pop.verify pk msg signature

(* A proof of possession is a signature: it has the size of a signature. *)
let pop_prove ?msg sk = B.MinPk.Pop.pop_prove ?msg sk

let pop_verify pk ?msg proof = B.MinPk.Pop.pop_verify pk ?msg proof

(* [seed] must be at least of 32 bytes or [B.generate_sk] will throw an
   error. *)
let generate_key ?seed () =
  let seed =
    match seed with
    | Some seed -> seed
    | None ->
        (* same source of random as other signature, should be safe. Bls needs
           bytes of 32 *)
        Hacl.Rand.gen 32
  in
  let sk = B.generate_sk seed in
  let pk = B.MinPk.derive_pk sk in
  let pkh = Public_key.hash pk in
  (pkh, pk, sk)

let deterministic_nonce sk msg =
  let key = Secret_key.to_bytes sk in
  Hacl.Hash.SHA256.HMAC.digest ~key ~msg

let deterministic_nonce_hash sk msg =
  Blake2B.to_bytes (Blake2B.hash_bytes [deterministic_nonce sk msg])

let share_secret_key secret_key ~m ~n =
  if not Compare.Int.(1 < m && m <= n) then
    raise
      (Invalid_argument
         (Printf.sprintf "Invalid parameters for N = %d and M = %d" n m)) ;

  let s_0 = secret_key in
  (* Secret polynomial:
     s(x) = s_0 + s_1 * x + s_2 * x^2 + .. + s_{m-1} * x^{m-1}
     - s_0 is a master secret key
     - s_1, .., s_{m-1} are random secret keys *)
  let poly_s =
    s_0
    :: Stdlib.List.init (m - 1) (fun _i -> B.generate_sk @@ Hacl.Rand.gen 32)
  in
  B.share_secret_key poly_s ~n

let generate_threshold_key sk ~m ~n =
  let pk = B.MinPk.derive_pk sk in
  let pkh = Public_key.hash pk in
  let proof = pop_prove sk in
  let secret_shares = share_secret_key sk ~n ~m in
  (pk, pkh, proof, secret_shares)

let threshold_signature_opt = B.MinPk.threshold_signature_opt

let aggregate_check pk_msg_list signature =
  let pk_msg_list =
    List.map
      (fun (pk, watermark, msg) ->
        let msg =
          match watermark with
          | None -> msg
          | Some prefix -> Bytes.cat prefix msg
        in
        (pk, msg))
      pk_msg_list
  in
  B.MinPk.Aug.aggregate_verify pk_msg_list signature

let aggregate_signature_opt = B.MinPk.aggregate_signature_opt

let aggregate_signature_weighted_opt = B.MinPk.aggregate_signature_weighted_opt

let aggregate_public_key_opt = B.MinPk.aggregate_public_key_opt

let aggregate_public_key_weighted_opt =
  B.MinPk.aggregate_public_key_weighted_opt

module Primitive = B.Primitive
