(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2025 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

open Error_monad

type public_key_hash =
  | Ed25519 of Ed25519.Public_key_hash.t
  | Secp256k1 of Secp256k1.Public_key_hash.t
  | P256 of P256.Public_key_hash.t
  | Bls of Bls.Public_key_hash.t
  | Mldsa44 of Mldsa44.Public_key_hash.t
  | Slhdsa of Slhdsa.Public_key_hash.t
  | Bls48 of Bls48.Public_key_hash.t

type public_key =
  | Ed25519 of Ed25519.Public_key.t
  | Secp256k1 of Secp256k1.Public_key.t
  | P256 of P256.Public_key.t
  | Bls of Bls.Public_key.t
  | Mldsa44 of Mldsa44.Public_key.t
  | Slhdsa of Slhdsa.Public_key.t
  | Bls48 of Bls48.Public_key.t

type secret_key =
  | Ed25519 of Ed25519.Secret_key.t
  | Secp256k1 of Secp256k1.Secret_key.t
  | P256 of P256.Secret_key.t
  | Bls of Bls.Secret_key.t
  | Mldsa44 of Mldsa44.Secret_key.t
  | Slhdsa of Slhdsa.Secret_key.t
  | Bls48 of Bls48.Secret_key.t

type watermark = Signature_v0.watermark =
  | Block_header of Chain_id.t
  | Endorsement of Chain_id.t
  | Generic_operation
  | Custom of Bytes.t

module Public_key_hash = struct
  type t = public_key_hash =
    | Ed25519 of Ed25519.Public_key_hash.t
    | Secp256k1 of Secp256k1.Public_key_hash.t
    | P256 of P256.Public_key_hash.t
    | Bls of Bls.Public_key_hash.t
    | Mldsa44 of Mldsa44.Public_key_hash.t
    | Slhdsa of Slhdsa.Public_key_hash.t
    | Bls48 of Bls48.Public_key_hash.t

  let name = "Signature.Public_key_hash"

  let title =
    "A Ed25519, Secp256k1, P256, BLS, Mldsa44, SLH-DSA or BLS48 public key hash"

  let is_bls : t -> bool = function
    | Bls _ -> true
    | Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _ -> false

  type Base58.data += Data of t (* unused *)

  let b58check_encoding =
    (* unused *)
    Base58.register_encoding
      ~prefix:"\255\255"
      ~length:2
      ~to_raw:(fun _ -> assert false)
      ~of_raw:(fun _ -> None)
      ~wrap:(fun x -> Data x)

  let raw_encoding =
    let open Data_encoding in
    def "public_key_hash" ~description:title
    @@ union
         [
           case
             (Tag 0)
             Ed25519.Public_key_hash.encoding
             ~title:"Ed25519"
             (function Ed25519 x -> Some x | _ -> None)
             (function x -> Ed25519 x);
           case
             (Tag 1)
             Secp256k1.Public_key_hash.encoding
             ~title:"Secp256k1"
             (function Secp256k1 x -> Some x | _ -> None)
             (function x -> Secp256k1 x);
           case
             (Tag 2)
             ~title:"P256"
             P256.Public_key_hash.encoding
             (function P256 x -> Some x | _ -> None)
             (function x -> P256 x);
           case
             (Tag 3)
             ~title:"Bls"
             Bls.Public_key_hash.encoding
             (function Bls x -> Some x | _ -> None)
             (function x -> Bls x);
           case
             (Tag 4)
             ~title:"Mldsa44"
             Mldsa44.Public_key_hash.encoding
             (function Mldsa44 x -> Some x | _ -> None)
             (function x -> Mldsa44 x);
           case
             (Tag 5)
             ~title:"Slhdsa"
             Slhdsa.Public_key_hash.encoding
             (function Slhdsa x -> Some x | _ -> None)
             (function x -> Slhdsa x);
           case
             (Tag 7)
             ~title:"Bls48"
             Bls48.Public_key_hash.encoding
             (function Bls48 x -> Some x | _ -> None)
             (function x -> Bls48 x);
         ]

  let to_bytes s = Data_encoding.Binary.to_bytes_exn raw_encoding s

  let of_bytes_opt s = Data_encoding.Binary.of_bytes_opt raw_encoding s

  let to_string s = Bytes.to_string (to_bytes s)

  let of_string_opt s = of_bytes_opt (Bytes.of_string s)

  let size = 1 + Ed25519.size

  let zero = Ed25519 Ed25519.Public_key_hash.zero

  include Helpers.MakeRaw (struct
    type nonrec t = t

    let name = name

    let of_bytes_opt = of_bytes_opt

    let of_string_opt = of_string_opt

    let to_string = to_string
  end)

  let of_b58check_opt s =
    match Base58.decode s with
    | Some (Ed25519.Public_key_hash.Data pkh) -> Some (Ed25519 pkh)
    | Some (Secp256k1.Public_key_hash.Data pkh) -> Some (Secp256k1 pkh)
    | Some (P256.Public_key_hash.Data pkh) -> Some (P256 pkh)
    | Some (Bls.Public_key_hash.Data pkh) -> Some (Bls pkh)
    | Some (Mldsa44.Public_key_hash.Data pkh) -> Some (Mldsa44 pkh)
    | Some (Slhdsa.Public_key_hash.Data pkh) -> Some (Slhdsa pkh)
    | Some (Bls48.Public_key_hash.Data pkh) -> Some (Bls48 pkh)
    | _ -> None

  let of_b58check_exn s =
    match of_b58check_opt s with
    | Some x -> x
    | None -> Format.kasprintf Stdlib.failwith "Unexpected data (%s)" name

  let of_b58check s =
    match of_b58check_opt s with
    | Some x -> Ok x
    | None ->
        error_with "Failed to read a b58check_encoding data (%s): %S" name s

  let to_b58check = function
    | Ed25519 pkh -> Ed25519.Public_key_hash.to_b58check pkh
    | Secp256k1 pkh -> Secp256k1.Public_key_hash.to_b58check pkh
    | P256 pkh -> P256.Public_key_hash.to_b58check pkh
    | Bls pkh -> Bls.Public_key_hash.to_b58check pkh
    | Mldsa44 pkh -> Mldsa44.Public_key_hash.to_b58check pkh
    | Slhdsa pkh -> Slhdsa.Public_key_hash.to_b58check pkh
    | Bls48 pkh -> Bls48.Public_key_hash.to_b58check pkh

  let to_short_b58check = function
    | Ed25519 pkh -> Ed25519.Public_key_hash.to_short_b58check pkh
    | Secp256k1 pkh -> Secp256k1.Public_key_hash.to_short_b58check pkh
    | P256 pkh -> P256.Public_key_hash.to_short_b58check pkh
    | Bls pkh -> Bls.Public_key_hash.to_short_b58check pkh
    | Mldsa44 pkh -> Mldsa44.Public_key_hash.to_short_b58check pkh
    | Slhdsa pkh -> Slhdsa.Public_key_hash.to_short_b58check pkh
    | Bls48 pkh -> Bls48.Public_key_hash.to_short_b58check pkh

  let to_path key l =
    match key with
    | Ed25519 h -> "ed25519" :: Ed25519.Public_key_hash.to_path h l
    | Secp256k1 h -> "secp256k1" :: Secp256k1.Public_key_hash.to_path h l
    | P256 h -> "p256" :: P256.Public_key_hash.to_path h l
    | Bls h -> "bls" :: Bls.Public_key_hash.to_path h l
    | Mldsa44 h -> "mldsa44" :: Mldsa44.Public_key_hash.to_path h l
    | Slhdsa h -> "slhdsa" :: Slhdsa.Public_key_hash.to_path h l
    | Bls48 h -> "bls48" :: Bls48.Public_key_hash.to_path h l

  let of_path = function
    | "ed25519" :: q -> (
        match Ed25519.Public_key_hash.of_path q with
        | Some pkh -> Some (Ed25519 pkh)
        | None -> None)
    | "secp256k1" :: q -> (
        match Secp256k1.Public_key_hash.of_path q with
        | Some pkh -> Some (Secp256k1 pkh)
        | None -> None)
    | "p256" :: q -> (
        match P256.Public_key_hash.of_path q with
        | Some pkh -> Some (P256 pkh)
        | None -> None)
    | "bls" :: q -> (
        match Bls.Public_key_hash.of_path q with
        | Some pkh -> Some (Bls pkh)
        | None -> None)
    | "mldsa44" :: q -> (
        match Mldsa44.Public_key_hash.of_path q with
        | Some pkh -> Some (Mldsa44 pkh)
        | None -> None)
    | "slhdsa" :: q -> (
        match Slhdsa.Public_key_hash.of_path q with
        | Some pkh -> Some (Slhdsa pkh)
        | None -> None)
    | "bls48" :: q -> (
        match Bls48.Public_key_hash.of_path q with
        | Some pkh -> Some (Bls48 pkh)
        | None -> None)
    | _ -> assert false

  (* FIXME classification des erreurs *)

  let of_path_exn = function
    | "ed25519" :: q -> Ed25519 (Ed25519.Public_key_hash.of_path_exn q)
    | "secp256k1" :: q -> Secp256k1 (Secp256k1.Public_key_hash.of_path_exn q)
    | "p256" :: q -> P256 (P256.Public_key_hash.of_path_exn q)
    | "bls" :: q -> Bls (Bls.Public_key_hash.of_path_exn q)
    | "mldsa44" :: q -> Mldsa44 (Mldsa44.Public_key_hash.of_path_exn q)
    | "slhdsa" :: q -> Slhdsa (Slhdsa.Public_key_hash.of_path_exn q)
    | _ -> assert false

  (* FIXME classification des erreurs *)

  let path_length =
    let l1 = Ed25519.Public_key_hash.path_length
    and l2 = Secp256k1.Public_key_hash.path_length
    and l3 = P256.Public_key_hash.path_length
    and l4 = Bls.Public_key_hash.path_length
    and l5 = Mldsa44.Public_key_hash.path_length
    and l6 = Slhdsa.Public_key_hash.path_length
    and l7 = Bls48.Public_key_hash.path_length in
    assert (Compare.Int.(l1 = l2)) ;
    assert (Compare.Int.(l1 = l3)) ;
    assert (Compare.Int.(l1 = l4)) ;
    assert (Compare.Int.(l1 = l5)) ;
    assert (Compare.Int.(l1 = l6)) ;
    assert (Compare.Int.(l1 = l7)) ;
    1 + l1

  let prefix_path _ = assert false (* unused *)

  let seeded_hash = Stdlib.Hashtbl.seeded_hash

  let hash = Stdlib.Hashtbl.hash

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      match (a, b) with
      | Ed25519 x, Ed25519 y -> Ed25519.Public_key_hash.compare x y
      | Secp256k1 x, Secp256k1 y -> Secp256k1.Public_key_hash.compare x y
      | P256 x, P256 y -> P256.Public_key_hash.compare x y
      | Bls x, Bls y -> Bls.Public_key_hash.compare x y
      | Mldsa44 x, Mldsa44 y -> Mldsa44.Public_key_hash.compare x y
      | Slhdsa x, Slhdsa y -> Slhdsa.Public_key_hash.compare x y
      | Bls48 x, Bls48 y -> Bls48.Public_key_hash.compare x y
      | ( Ed25519 _,
          (Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( Secp256k1 _,
          (Ed25519 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( P256 _,
          (Ed25519 _ | Secp256k1 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( Bls _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( Mldsa44 _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Slhdsa _ | Bls48 _) )
      | ( Slhdsa _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Bls48 _) )
      | ( Bls48 _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _) ) ->
          Stdlib.compare a b
  end)

  include Helpers.MakeEncoder (struct
    type nonrec t = t

    let name = name

    let title = title

    let raw_encoding = raw_encoding

    let of_b58check = of_b58check

    let of_b58check_opt = of_b58check_opt

    let of_b58check_exn = of_b58check_exn

    let to_b58check = to_b58check

    let to_short_b58check = to_short_b58check
  end)

  include Helpers.MakeIterator (struct
    type nonrec t = t

    let hash = hash

    let seeded_hash = seeded_hash

    let compare = compare

    let equal = equal

    let encoding = encoding
  end)

  let rpc_arg =
    Tezos_rpc.Arg.like
      rpc_arg
      ~descr:"A Secp256k1 of a Ed25519 public key hash (Base58Check-encoded)"
      "pkh"

  module Logging = struct
    let tag = Tag.def ~doc:title name pp
  end
end

module Public_key = struct
  type t = public_key =
    | Ed25519 of Ed25519.Public_key.t
    | Secp256k1 of Secp256k1.Public_key.t
    | P256 of P256.Public_key.t
    | Bls of Bls.Public_key.t
    | Mldsa44 of Mldsa44.Public_key.t
    | Slhdsa of Slhdsa.Public_key.t
    | Bls48 of Bls48.Public_key.t

  let name = "Signature.Public_key"

  let title =
    "A Ed25519, Secp256k1, P256, BLS, Mldsa44, SLH-DSA or BLS48 public key"

  let hash pk =
    match pk with
    | Ed25519 pk -> Public_key_hash.Ed25519 (Ed25519.Public_key.hash pk)
    | Secp256k1 pk -> Public_key_hash.Secp256k1 (Secp256k1.Public_key.hash pk)
    | P256 pk -> Public_key_hash.P256 (P256.Public_key.hash pk)
    | Bls pk -> Public_key_hash.Bls (Bls.Public_key.hash pk)
    | Mldsa44 pk -> Public_key_hash.Mldsa44 (Mldsa44.Public_key.hash pk)
    | Slhdsa pk -> Public_key_hash.Slhdsa (Slhdsa.Public_key.hash pk)
    | Bls48 pk -> Public_key_hash.Bls48 (Bls48.Public_key.hash pk)

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      match (a, b) with
      | Ed25519 x, Ed25519 y -> Ed25519.Public_key.compare x y
      | Secp256k1 x, Secp256k1 y -> Secp256k1.Public_key.compare x y
      | P256 x, P256 y -> P256.Public_key.compare x y
      | Bls x, Bls y -> Bls.Public_key.compare x y
      | Mldsa44 x, Mldsa44 y -> Mldsa44.Public_key.compare x y
      | Slhdsa x, Slhdsa y -> Slhdsa.Public_key.compare x y
      | Bls48 x, Bls48 y -> Bls48.Public_key.compare x y
      | ( Ed25519 _,
          (Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) ) ->
          -1
      | Secp256k1 _, (P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) -> -1
      | P256 _, (Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) -> -1
      | Bls _, (Mldsa44 _ | Slhdsa _ | Bls48 _) -> -1
      | Mldsa44 _, (Slhdsa _ | Bls48 _) -> -1
      | Slhdsa _, Bls48 _ -> -1
      | Slhdsa _, (Mldsa44 _ | Bls _ | P256 _ | Secp256k1 _ | Ed25519 _) -> 1
      | ( Bls48 _,
          (Slhdsa _ | Mldsa44 _ | Bls _ | P256 _ | Secp256k1 _ | Ed25519 _) ) ->
          1
      | Mldsa44 _, (Bls _ | P256 _ | Secp256k1 _ | Ed25519 _) -> 1
      | Bls _, (P256 _ | Secp256k1 _ | Ed25519 _) -> 1
      | P256 _, (Secp256k1 _ | Ed25519 _) -> 1
      | Secp256k1 _, Ed25519 _ -> 1
  end)

  type Base58.data += Data of t (* unused *)

  let b58check_encoding =
    (* unused *)
    Base58.register_encoding
      ~prefix:"\255\255"
      ~length:2
      ~to_raw:(fun _ -> assert false)
      ~of_raw:(fun _ -> None)
      ~wrap:(fun x -> Data x)

  let of_b58check_opt s =
    match Base58.decode s with
    | Some (Ed25519.Public_key.Data public_key) -> Some (Ed25519 public_key)
    | Some (Secp256k1.Public_key.Data public_key) -> Some (Secp256k1 public_key)
    | Some (P256.Public_key.Data public_key) -> Some (P256 public_key)
    | Some (Bls.Public_key.Data public_key) -> Some (Bls public_key)
    | Some (Mldsa44.Public_key.Data public_key) -> Some (Mldsa44 public_key)
    | Some (Slhdsa.Public_key.Data public_key) -> Some (Slhdsa public_key)
    | Some (Bls48.Public_key.Data public_key) -> Some (Bls48 public_key)
    | _ -> None

  let of_b58check_exn s =
    match of_b58check_opt s with
    | Some x -> x
    | None -> Format.kasprintf Stdlib.failwith "Unexpected data (%s)" name

  let of_b58check s =
    match of_b58check_opt s with
    | Some x -> Ok x
    | None ->
        error_with "Failed to read a b58check_encoding data (%s): %S" name s

  let to_b58check = function
    | Ed25519 pk -> Ed25519.Public_key.to_b58check pk
    | Secp256k1 pk -> Secp256k1.Public_key.to_b58check pk
    | P256 pk -> P256.Public_key.to_b58check pk
    | Bls pk -> Bls.Public_key.to_b58check pk
    | Mldsa44 pk -> Mldsa44.Public_key.to_b58check pk
    | Slhdsa pk -> Slhdsa.Public_key.to_b58check pk
    | Bls48 pk -> Bls48.Public_key.to_b58check pk

  let to_short_b58check = function
    | Ed25519 pk -> Ed25519.Public_key.to_short_b58check pk
    | Secp256k1 pk -> Secp256k1.Public_key.to_short_b58check pk
    | P256 pk -> P256.Public_key.to_short_b58check pk
    | Bls pk -> Bls.Public_key.to_short_b58check pk
    | Mldsa44 pk -> Mldsa44.Public_key.to_short_b58check pk
    | Slhdsa pk -> Slhdsa.Public_key.to_short_b58check pk
    | Bls48 pk -> Bls48.Public_key.to_short_b58check pk

  let of_bytes_without_validation b =
    if Int.equal (Bytes.length b) 0 then None
    else
      let tag = Bytes.(get_int8 b 0) in
      let b = Bytes.(sub b 1 (length b - 1)) in
      match tag with
      | 0 ->
          Option.bind
            (Ed25519.Public_key.of_bytes_without_validation b)
            (fun pk -> Some (Ed25519 pk))
      | 1 ->
          Option.bind
            (Secp256k1.Public_key.of_bytes_without_validation b)
            (fun pk -> Some (Secp256k1 pk))
      | 2 ->
          Option.bind (P256.Public_key.of_bytes_without_validation b) (fun pk ->
              Some (P256 pk))
      | 3 ->
          Option.bind (Bls.Public_key.of_bytes_without_validation b) (fun pk ->
              Some (Bls pk))
      | 4 ->
          Option.bind
            (Mldsa44.Public_key.of_bytes_without_validation b)
            (fun pk -> Some (Mldsa44 pk))
      | 5 ->
          Option.bind
            (Slhdsa.Public_key.of_bytes_without_validation b)
            (fun pk -> Some (Slhdsa pk))
      | 7 ->
          Option.bind
            (Bls48.Public_key.of_bytes_without_validation b)
            (fun pk -> Some (Bls48 pk))
      | _ -> None

  include Helpers.MakeEncoder (struct
    type nonrec t = t

    let name = name

    let title = title

    let raw_encoding =
      let open Data_encoding in
      def "public_key" ~description:title
      @@ union
           [
             case
               (Tag 0)
               Ed25519.Public_key.encoding
               ~title:"Ed25519"
               (function Ed25519 x -> Some x | _ -> None)
               (function x -> Ed25519 x);
             case
               (Tag 1)
               Secp256k1.Public_key.encoding
               ~title:"Secp256k1"
               (function Secp256k1 x -> Some x | _ -> None)
               (function x -> Secp256k1 x);
             case
               ~title:"P256"
               (Tag 2)
               P256.Public_key.encoding
               (function P256 x -> Some x | _ -> None)
               (function x -> P256 x);
             case
               ~title:"Bls"
               (Tag 3)
               Bls.Public_key.encoding
               (function Bls x -> Some x | _ -> None)
               (function x -> Bls x);
             case
               ~title:"Mldsa44"
               (Tag 4)
               Mldsa44.Public_key.encoding
               (function Mldsa44 x -> Some x | _ -> None)
               (function x -> Mldsa44 x);
             case
               ~title:"Slhdsa"
               (Tag 5)
               Slhdsa.Public_key.encoding
               (function Slhdsa x -> Some x | _ -> None)
               (function x -> Slhdsa x);
             case
               (Tag 7)
               ~title:"Bls48"
               Bls48.Public_key.encoding
               (function Bls48 x -> Some x | _ -> None)
               (function x -> Bls48 x);
           ]

    let of_b58check = of_b58check

    let of_b58check_opt = of_b58check_opt

    let of_b58check_exn = of_b58check_exn

    let to_b58check = to_b58check

    let to_short_b58check = to_short_b58check
  end)

  let size pk = Data_encoding.Binary.length encoding pk

  let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)
end

module Secret_key = struct
  type t = secret_key =
    | Ed25519 of Ed25519.Secret_key.t
    | Secp256k1 of Secp256k1.Secret_key.t
    | P256 of P256.Secret_key.t
    | Bls of Bls.Secret_key.t
    | Mldsa44 of Mldsa44.Secret_key.t
    | Slhdsa of Slhdsa.Secret_key.t
    | Bls48 of Bls48.Secret_key.t

  let name = "Signature.Secret_key"

  let title =
    "A Ed25519, Secp256k1, P256, Bls, Mldsa44, SLH-DSA or BLS48 secret key"

  let to_public_key = function
    | Ed25519 sk -> Public_key.Ed25519 (Ed25519.Secret_key.to_public_key sk)
    | Secp256k1 sk ->
        Public_key.Secp256k1 (Secp256k1.Secret_key.to_public_key sk)
    | P256 sk -> Public_key.P256 (P256.Secret_key.to_public_key sk)
    | Bls sk -> Public_key.Bls (Bls.Secret_key.to_public_key sk)
    | Mldsa44 sk -> Public_key.Mldsa44 (Mldsa44.Secret_key.to_public_key sk)
    | Slhdsa sk -> Public_key.Slhdsa (Slhdsa.Secret_key.to_public_key sk)
    | Bls48 sk -> Public_key.Bls48 (Bls48.Secret_key.to_public_key sk)

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      match (a, b) with
      | Ed25519 x, Ed25519 y -> Ed25519.Secret_key.compare x y
      | Secp256k1 x, Secp256k1 y -> Secp256k1.Secret_key.compare x y
      | P256 x, P256 y -> P256.Secret_key.compare x y
      | Bls x, Bls y -> Bls.Secret_key.compare x y
      | Mldsa44 x, Mldsa44 y -> Mldsa44.Secret_key.compare x y
      | Slhdsa x, Slhdsa y -> Slhdsa.Secret_key.compare x y
      | Bls48 x, Bls48 y -> Bls48.Secret_key.compare x y
      | ( Ed25519 _,
          (Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( Secp256k1 _,
          (Ed25519 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( P256 _,
          (Ed25519 _ | Secp256k1 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( Bls _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
      | ( Mldsa44 _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Slhdsa _ | Bls48 _) )
      | ( Slhdsa _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Bls48 _) )
      | ( Bls48 _,
          (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _) ) ->
          Stdlib.compare a b
  end)

  type Base58.data += Data of t (* unused *)

  let b58check_encoding =
    (* unused *)
    Base58.register_encoding
      ~prefix:"\255\255"
      ~length:2
      ~to_raw:(fun _ -> assert false)
      ~of_raw:(fun _ -> None)
      ~wrap:(fun x -> Data x)

  let of_b58check_opt b =
    match Base58.decode b with
    | Some (Ed25519.Secret_key.Data sk) -> Some (Ed25519 sk)
    | Some (Secp256k1.Secret_key.Data sk) -> Some (Secp256k1 sk)
    | Some (P256.Secret_key.Data sk) -> Some (P256 sk)
    | Some (Bls.Secret_key.Data sk) -> Some (Bls sk)
    | Some (Mldsa44.Secret_key.Data sk) -> Some (Mldsa44 sk)
    | Some (Slhdsa.Secret_key.Data sk) -> Some (Slhdsa sk)
    | Some (Bls48.Secret_key.Data sk) -> Some (Bls48 sk)
    | _ -> None

  let of_b58check_exn s =
    match of_b58check_opt s with
    | Some x -> x
    | None -> Format.kasprintf Stdlib.failwith "Unexpected data (%s)" name

  let of_b58check s =
    match of_b58check_opt s with
    | Some x -> Ok x
    | None -> error_with "Failed to read a b58check_encoding data (%s)" name

  let to_b58check = function
    | Ed25519 sk -> Ed25519.Secret_key.to_b58check sk
    | Secp256k1 sk -> Secp256k1.Secret_key.to_b58check sk
    | P256 sk -> P256.Secret_key.to_b58check sk
    | Bls sk -> Bls.Secret_key.to_b58check sk
    | Mldsa44 sk -> Mldsa44.Secret_key.to_b58check sk
    | Slhdsa sk -> Slhdsa.Secret_key.to_b58check sk
    | Bls48 sk -> Bls48.Secret_key.to_b58check sk

  let to_short_b58check = function
    | Ed25519 sk -> Ed25519.Secret_key.to_short_b58check sk
    | Secp256k1 sk -> Secp256k1.Secret_key.to_short_b58check sk
    | P256 sk -> P256.Secret_key.to_short_b58check sk
    | Bls sk -> Bls.Secret_key.to_short_b58check sk
    | Mldsa44 sk -> Mldsa44.Secret_key.to_short_b58check sk
    | Slhdsa sk -> Slhdsa.Secret_key.to_short_b58check sk
    | Bls48 sk -> Bls48.Secret_key.to_short_b58check sk

  include Helpers.MakeEncoder (struct
    type nonrec t = t

    let name = name

    let title = title

    let raw_encoding =
      let open Data_encoding in
      def "secret_key" ~description:title
      @@ union
           [
             case
               (Tag 0)
               Ed25519.Secret_key.encoding
               ~title:"Ed25519"
               (function Ed25519 x -> Some x | _ -> None)
               (function x -> Ed25519 x);
             case
               (Tag 1)
               Secp256k1.Secret_key.encoding
               ~title:"Secp256k1"
               (function Secp256k1 x -> Some x | _ -> None)
               (function x -> Secp256k1 x);
             case
               (Tag 2)
               ~title:"P256"
               P256.Secret_key.encoding
               (function P256 x -> Some x | _ -> None)
               (function x -> P256 x);
             case
               (Tag 3)
               ~title:"Bls"
               Bls.Secret_key.encoding
               (function Bls x -> Some x | _ -> None)
               (function x -> Bls x);
             case
               (Tag 4)
               ~title:"Mldsa44"
               Mldsa44.Secret_key.encoding
               (function Mldsa44 x -> Some x | _ -> None)
               (function x -> Mldsa44 x);
             case
               (Tag 5)
               ~title:"Slhdsa"
               Slhdsa.Secret_key.encoding
               (function Slhdsa x -> Some x | _ -> None)
               (function x -> Slhdsa x);
             case
               (Tag 7)
               ~title:"Bls48"
               Bls48.Secret_key.encoding
               (function Bls48 x -> Some x | _ -> None)
               (function x -> Bls48 x);
           ]

    let of_b58check = of_b58check

    let of_b58check_opt = of_b58check_opt

    let of_b58check_exn = of_b58check_exn

    let to_b58check = to_b58check

    let to_short_b58check = to_short_b58check
  end)

  (* As [of_b58check], does not echo its input. *)
  let rpc_arg =
    Tezos_rpc.Arg.make
      ~name
      ~descr:(Format.asprintf "%s (Base58Check-encoded)" name)
      ~destruct:(fun s ->
        match of_b58check_opt s with
        | None ->
            Error
              (Format.asprintf
                 "failed to decode Base58Check-encoded data (%s)"
                 name)
        | Some v -> Ok v)
      ~construct:to_b58check
      ()

  let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)
end

type signature =
  | Ed25519 of Ed25519.t
  | Secp256k1 of Secp256k1.t
  | P256 of P256.t
  | Bls of Bls.t
  | Mldsa44 of Mldsa44.t
  | Slhdsa of Slhdsa.t
  | Bls48 of Bls48.t
  | Unknown of Bytes.t

type prefix =
  | Bls_prefix of Bytes.t
  | Mldsa44_prefix of Bytes.t
  | Slhdsa_prefix of Bytes.t
  | Bls48_prefix of Bytes.t

type splitted = {prefix : prefix option; suffix : Bytes.t}

type t = signature

let name = "Signature.V4"

let title =
  "A Ed25519, Secp256k1, P256, BLS, Mldsa44, SLH-DSA or BLS48 signature"

let to_bytes = function
  | Ed25519 b -> Ed25519.to_bytes b
  | Secp256k1 b -> Secp256k1.to_bytes b
  | P256 b -> P256.to_bytes b
  | Bls b -> Bls.to_bytes b
  | Mldsa44 b -> Mldsa44.to_bytes b
  | Slhdsa b -> Slhdsa.to_bytes b
  | Bls48 b -> Bls48.to_bytes b
  | Unknown b -> b

let of_bytes_opt s =
  let len = Bytes.length s in
  if len = Bls.size then Option.map (fun b -> Bls b) (Bls.of_bytes_opt s)
  else if len = Mldsa44.size then
    Option.map (fun b -> Mldsa44 b) (Mldsa44.of_bytes_opt s)
  else if len = Slhdsa.size then
    Option.map (fun b -> Slhdsa b) (Slhdsa.of_bytes_opt s)
  else if len = Bls48.size then
    Option.map (fun b -> Bls48 b) (Bls48.of_bytes_opt s)
  else if len = Ed25519.size then Some (Unknown s)
  else None

let () =
  assert (Ed25519.size = 64) ;
  assert (Secp256k1.size = 64) ;
  assert (P256.size = 64) ;
  assert (Bls.size = 96) ;
  assert (Mldsa44.size = 2420) ;
  assert (Slhdsa.size = 7856) ;
  assert (Bls48.size = 584)

type Base58.data += Data_unknown of Bytes.t

let unknown_b58check_encoding =
  Base58.register_encoding
    ~prefix:Base58.Prefix.generic_signature
    ~length:Ed25519.size
    ~to_raw:Bytes.to_string
    ~of_raw:(fun s -> Some (Bytes.of_string s))
    ~wrap:(fun x -> Data_unknown x)

let () = Base58.check_encoded_prefix unknown_b58check_encoding "sig" 96

type Base58.data += Data of t (* unused *)

let b58check_encoding =
  (* unused *)
  Base58.register_encoding
    ~prefix:"\255\255"
    ~length:2
    ~to_raw:(fun _ -> assert false)
    ~of_raw:(fun _ -> None)
    ~wrap:(fun x -> Data x)

include Compare.Make (struct
  type nonrec t = t

  (* The order of the bytes of the signatures ({!Bytes.compare}: lexicographic,
     then by length), computed natively, as Michelson charges [COMPARE] on
     signatures (the model of the comparison of bytes). The large ML-DSA-44
     and SLH-DSA signatures are not copied. *)
  let compare a b =
    let with_bytes s f =
      match s with
      | Mldsa44 s -> Mldsa44.with_bytes s f
      | Slhdsa s -> Slhdsa.with_bytes s f
      | s -> f (to_bytes s)
    in
    with_bytes a (fun a -> with_bytes b (fun b -> Bytes.compare a b))
end)

let of_b58check_opt s =
  if TzString.has_prefix ~prefix:Ed25519.b58check_encoding.encoded_prefix s then
    Option.map (fun x -> Ed25519 x) (Ed25519.of_b58check_opt s)
  else if
    TzString.has_prefix ~prefix:Secp256k1.b58check_encoding.encoded_prefix s
  then Option.map (fun x -> Secp256k1 x) (Secp256k1.of_b58check_opt s)
  else if TzString.has_prefix ~prefix:P256.b58check_encoding.encoded_prefix s
  then Option.map (fun x -> P256 x) (P256.of_b58check_opt s)
  else if TzString.has_prefix ~prefix:Bls.b58check_encoding.encoded_prefix s
  then Option.map (fun x -> Bls x) (Bls.of_b58check_opt s)
  else if TzString.has_prefix ~prefix:Mldsa44.b58check_encoding.encoded_prefix s
  then Option.map (fun x -> Mldsa44 x) (Mldsa44.of_b58check_opt s)
  else if TzString.has_prefix ~prefix:Slhdsa.b58check_encoding.encoded_prefix s
  then Option.map (fun x -> Slhdsa x) (Slhdsa.of_b58check_opt s)
  else if TzString.has_prefix ~prefix:Bls48.b58check_encoding.encoded_prefix s
  then Option.map (fun x -> Bls48 x) (Bls48.of_b58check_opt s)
  else
    Option.map
      (fun x -> Unknown x)
      (Base58.simple_decode unknown_b58check_encoding s)

let of_b58check_exn s =
  match of_b58check_opt s with
  | Some x -> x
  | None -> Format.kasprintf Stdlib.failwith "Unexpected data (%s)" name

let of_b58check s =
  match of_b58check_opt s with
  | Some x -> Ok x
  | None -> error_with "Failed to read a b58check_encoding data (%s): %S" name s

let to_b58check = function
  | Ed25519 b -> Ed25519.to_b58check b
  | Secp256k1 b -> Secp256k1.to_b58check b
  | P256 b -> P256.to_b58check b
  | Bls b -> Bls.to_b58check b
  | Mldsa44 b -> Mldsa44.to_b58check b
  | Slhdsa b -> Slhdsa.to_b58check b
  | Bls48 b -> Bls48.to_b58check b
  | Unknown b -> Base58.simple_encode unknown_b58check_encoding b

let to_short_b58check = function
  | Ed25519 b -> Ed25519.to_short_b58check b
  | Secp256k1 b -> Secp256k1.to_short_b58check b
  | P256 b -> P256.to_short_b58check b
  | Bls b -> Bls.to_short_b58check b
  | Mldsa44 b -> Mldsa44.to_short_b58check b
  | Slhdsa b -> Slhdsa.to_short_b58check b
  | Bls48 b -> Bls48.to_short_b58check b
  | Unknown b -> Base58.simple_encode unknown_b58check_encoding b

let raw_encoding =
  conv
    to_bytes
    (fun b ->
      match of_bytes_opt b with
      | None ->
          Format.kasprintf
            Stdlib.failwith
            "Not a valid signature: %a"
            Hex.pp
            (Hex.of_bytes b)
      | Some s -> s)
    Variable.bytes

include Helpers.MakeEncoder (struct
  type nonrec t = t

  let name = name

  let title = title

  let raw_encoding = raw_encoding

  let of_b58check = of_b58check

  let of_b58check_opt = of_b58check_opt

  let of_b58check_exn = of_b58check_exn

  let to_b58check = to_b58check

  let to_short_b58check = to_short_b58check
end)

let to_bytes s = Data_encoding.Binary.to_bytes_exn raw_encoding s

let of_bytes_opt s = Data_encoding.Binary.of_bytes_opt raw_encoding s

let to_string s = Bytes.to_string (to_bytes s)

let of_string_opt s = of_bytes_opt (Bytes.of_string s)

include Helpers.MakeRaw (struct
  type nonrec t = t

  let name = name

  let of_bytes_opt = of_bytes_opt

  let of_string_opt = of_string_opt

  let to_string = to_string
end)

(* The length of the binary encoding of [t], without encoding it (which
   would copy large signatures). *)
let size = function
  | Ed25519 _ -> Ed25519.size
  | Secp256k1 _ -> Secp256k1.size
  | P256 _ -> P256.size
  | Bls _ -> Bls.size
  | Mldsa44 _ -> Mldsa44.size
  | Slhdsa _ -> Slhdsa.size
  | Bls48 _ -> Bls48.size
  | Unknown b -> Bytes.length b

let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)

let of_ed25519 s = Ed25519 s

let of_secp256k1 s = Secp256k1 s

let of_p256 s = P256 s

let of_bls s = Bls s

let of_mldsa44 s = Mldsa44 s

let of_slhdsa s = Slhdsa s

let of_bls48 s = Bls48 s

let zero = of_ed25519 Ed25519.zero

(* We reserve the tags 0, 1, 2 and 255 for tags of the other signatures if we
   decide to unify signature representation one day.*)
let prefix_encoding =
  let open Data_encoding in
  def
    "signature_prefix"
    ~description:
      "The prefix of a BLS, Mldsa44, SLH-DSA or BLS48 signature, i.e. the \
       signature with the last 64 bytes removed."
  @@ union
       [
         case
           (Tag 3)
           ~title:"Bls_prefix"
           (Fixed.bytes (Bls.size - Ed25519.size))
           (function Bls_prefix x -> Some x | _ -> None)
           (function x -> Bls_prefix x);
         case
           (Tag 4)
           ~title:"Mldsa44_prefix"
           (Fixed.bytes (Mldsa44.size - Ed25519.size))
           (function Mldsa44_prefix x -> Some x | _ -> None)
           (function x -> Mldsa44_prefix x);
         case
           (Tag 5)
           ~title:"Slhdsa_prefix"
           (Fixed.bytes (Slhdsa.size - Ed25519.size))
           (function Slhdsa_prefix x -> Some x | _ -> None)
           (function x -> Slhdsa_prefix x);
         case
           (Tag 13)
           ~title:"Bls48_prefix"
           (Fixed.bytes (Bls48.size - Ed25519.size))
           (function Bls48_prefix x -> Some x | _ -> None)
           (function x -> Bls48_prefix x);
       ]

let split_signature = function
  | (Ed25519 _ | Secp256k1 _ | P256 _) as s ->
      {prefix = None; suffix = to_bytes s}
  | Bls s ->
      let s = Bls.to_bytes s in
      let prefix = Bytes.sub s 0 32 in
      let suffix = Bytes.sub s 32 64 in
      {prefix = Some (Bls_prefix prefix); suffix}
  | Mldsa44 s ->
      let s = Mldsa44.to_bytes s in
      let prefix = Bytes.sub s 0 (Mldsa44.size - 64) in
      let suffix = Bytes.sub s (Mldsa44.size - 64) 64 in
      {prefix = Some (Mldsa44_prefix prefix); suffix}
  | Slhdsa s ->
      let s = Slhdsa.to_bytes s in
      let prefix = Bytes.sub s 0 (Slhdsa.size - 64) in
      let suffix = Bytes.sub s (Slhdsa.size - 64) 64 in
      {prefix = Some (Slhdsa_prefix prefix); suffix}
  | Bls48 s ->
      let s = Bls48.to_bytes s in
      let prefix = Bytes.sub s 0 (Bls48.size - 64) in
      let suffix = Bytes.sub s (Bls48.size - 64) 64 in
      {prefix = Some (Bls48_prefix prefix); suffix}
  | Unknown s ->
      assert (Compare.Int.(Bytes.length s = 64)) ;
      {prefix = None; suffix = s}

let of_splitted {prefix; suffix} =
  let open Option_syntax in
  match prefix with
  | None -> of_bytes_opt suffix
  | Some (Bls_prefix prefix) ->
      let+ s = Bls.of_bytes_opt (Bytes.cat prefix suffix) in
      Bls s
  | Some (Mldsa44_prefix prefix) ->
      let+ s = Mldsa44.of_bytes_opt (Bytes.cat prefix suffix) in
      Mldsa44 s
  | Some (Slhdsa_prefix prefix) ->
      let+ s = Slhdsa.of_bytes_opt (Bytes.cat prefix suffix) in
      Slhdsa s
  | Some (Bls48_prefix prefix) ->
      let+ s = Bls48.of_bytes_opt (Bytes.cat prefix suffix) in
      Bls48 s

let bytes_of_watermark = function
  | Block_header chain_id ->
      Bytes.cat (Bytes.of_string "\x01") (Chain_id.to_bytes chain_id)
  | Endorsement chain_id ->
      Bytes.cat (Bytes.of_string "\x02") (Chain_id.to_bytes chain_id)
  | Generic_operation -> Bytes.of_string "\x03"
  | Custom bytes -> bytes

let pp_watermark ppf =
  let open Format in
  function
  | Block_header chain_id -> fprintf ppf "Block-header: %a" Chain_id.pp chain_id
  | Endorsement chain_id -> fprintf ppf "Endorsement: %a" Chain_id.pp chain_id
  | Generic_operation -> pp_print_string ppf "Generic-operation"
  | Custom bytes ->
      let hexed = Hex.of_bytes bytes |> Hex.show in
      fprintf
        ppf
        "Custom: 0x%s"
        (try String.sub hexed 0 10 ^ "..." with Invalid_argument _ -> hexed)

let sign ?watermark secret_key message =
  let watermark = Option.map bytes_of_watermark watermark in
  match secret_key with
  | Secret_key.Ed25519 sk -> of_ed25519 (Ed25519.sign ?watermark sk message)
  | Secp256k1 sk -> of_secp256k1 (Secp256k1.sign ?watermark sk message)
  | P256 sk -> of_p256 (P256.sign ?watermark sk message)
  | Bls sk -> of_bls (Bls.sign ?watermark sk message)
  | Mldsa44 sk -> of_mldsa44 (Mldsa44.sign ?watermark sk message)
  | Slhdsa sk -> of_slhdsa (Slhdsa.sign ?watermark sk message)
  | Bls48 sk -> of_bls48 (Bls48.sign ?watermark sk message)

let check ?watermark public_key signature message =
  let watermark = Option.map bytes_of_watermark watermark in
  match (public_key, signature) with
  | Public_key.Ed25519 pk, Unknown signature -> (
      match Ed25519.of_bytes_opt signature with
      | Some s -> Ed25519.check ?watermark pk s message
      | None -> false)
  | Public_key.Secp256k1 pk, Unknown signature -> (
      match Secp256k1.of_bytes_opt signature with
      | Some s -> Secp256k1.check ?watermark pk s message
      | None -> false)
  | Public_key.P256 pk, Unknown signature -> (
      match P256.of_bytes_opt signature with
      | Some s -> P256.check ?watermark pk s message
      | None -> false)
  | Public_key.Bls pk, Unknown signature -> (
      match Bls.of_bytes_opt signature with
      | Some s -> Bls.check ?watermark pk s message
      | None -> false)
  | Public_key.Mldsa44 pk, Unknown signature -> (
      match Mldsa44.of_bytes_opt signature with
      | Some s -> Mldsa44.check ?watermark pk s message
      | None -> false)
  | Public_key.Ed25519 pk, Ed25519 signature ->
      Ed25519.check ?watermark pk signature message
  | Public_key.Secp256k1 pk, Secp256k1 signature ->
      Secp256k1.check ?watermark pk signature message
  | Public_key.P256 pk, P256 signature ->
      P256.check ?watermark pk signature message
  | Public_key.Bls pk, Bls signature ->
      Bls.check ?watermark pk signature message
  | Public_key.Mldsa44 pk, Mldsa44 signature ->
      Mldsa44.check ?watermark pk signature message
  | Public_key.Slhdsa pk, Slhdsa signature ->
      Slhdsa.check ?watermark pk signature message
  | Public_key.Slhdsa _, Unknown _ ->
      (* No SLH-DSA signature has the length of an unknown signature. *)
      false
  | Public_key.Bls48 pk, Bls48 signature ->
      Bls48.check ?watermark pk signature message
  | Public_key.Bls48 _, Unknown _ ->
      (* A BLS48-581 signature does not have the length of an unknown
         signature. *)
      false
  | ( Public_key.Ed25519 _,
      (Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
  | ( Public_key.Secp256k1 _,
      (Ed25519 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
  | ( Public_key.P256 _,
      (Ed25519 _ | Secp256k1 _ | Bls _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
  | ( Public_key.Bls _,
      (Ed25519 _ | Secp256k1 _ | P256 _ | Mldsa44 _ | Slhdsa _ | Bls48 _) )
  | ( Public_key.Mldsa44 _,
      (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Slhdsa _ | Bls48 _) )
  | ( Public_key.Slhdsa _,
      (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Bls48 _) )
  | ( Public_key.Bls48 _,
      (Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ | Slhdsa _) ) ->
      false

type algo = Ed25519 | Secp256k1 | P256 | Bls | Mldsa44 | Slhdsa | Bls48

(* Derived from a fixed seed on first use. *)
let hardcoded_slhdsa_sk =
  lazy
    (let _, _, sk = Slhdsa.generate_key ~seed:(Bytes.make 48 '\042') () in
     (Secret_key.Slhdsa sk : Secret_key.t))

(* BLS48-581, derived from a fixed seed on first use: the key generation
   would otherwise run at the start-up of every binary. *)
let hardcoded_bls48_sk =
  lazy
    (let _, _, sk = Bls48.generate_key ~seed:(Bytes.make 32 '\042') () in
     (Secret_key.Bls48 sk : Secret_key.t))

let hardcoded_bls48_pk =
  lazy (Secret_key.to_public_key (Lazy.force hardcoded_bls48_sk))

let hardcoded_sk =
  let ed, secp, p, bls, mldsa44 =
    ( Secret_key.of_b58check_exn
        "edsk3gUfUPyBSfrS9CCgmCiQsTCHGkviBDusMxDJstFtojtc1zcpsh",
      Secret_key.of_b58check_exn
        "spsk2XJu4wuYsHeuDaCktD3ECnnpn574ceSWHEJVvXTt7JP6ztySCL",
      Secret_key.of_b58check_exn
        "p2sk2k6YAkNJ8CySZCS3vGA5Ht6Lj6LXG3yb8UrHvMKZy7Ab8JUtWh",
      Secret_key.of_b58check_exn
        "BLsk1hfuv6V8JJRaLDBJgPTRGLKusTZnTmWGrvSKYzUaMuzvPLmeGG",
      Secret_key.of_b58check_exn
        "mdsk74QYZBrbijZV8ZoQv7ygtbiUtUh4HnkBa5Qb31WRwnH86CbyPjFBQxwnixXZ9nyMRNFWZWkr9aasFwySvbwAqk2yxtPBGd2VPRJTYXuofE2VjQ8iJHHviS2KDGkadQUAZwo2AGhJ6mbsYy9svduYpGmdFXftAvZpCsxGSs9wP5oSrGqomC525Ja12bWk2fnd6TAU26tnTNwX4bDtErHtmsk5UqFok768iiYobJd4ubyK49bUHWcNMdEp4W13Rc9dbxTtYiXmgh1eiGmXSCedyZomxH3oEDyCrybfLdWydVQNQxBTmrYVcVKKi23g7GiJSkbuAMiEWcZgqDwdWxtigvCuypKd6bcFujp1jMdJC547QtGMcV9T1JLSK93GGppdfYnpLoLKBPA4AQswd1NyHN2dKKZ4izsuV5sbjVWijKH7VAZmTCAfyUGq59nJYXv7hJvdN6V4Vefv7roY4VPg4HZD9e7rEoK3a8Jt4NWotgn3swJakHkL4FMgif7hxhkAqh6zxQaFbmvECi4pgBPeT4eRv9dWq3aqYzWu6FGffj59inj6HfTaNkeq8i4nRL6twunQjQd8qbmp8fNLcxmgfxwz9pHpXsTxveuhZCs1xTxECaxMWfthKQTpiF5bj4GBUMAdnRAd9o9fU7iwN7Pmt8o3ip8MgkVRfWb4xa567oPN56XJTm41vHbjWNUGnsXKfe9SLuSJrXRFGZP3bHqgLgwnJ8Ts3AgyxvyQDMUCVFixyxm8jnfzCECmZ7NguzpBnk3Y6yA1uKbcALFNonP2JAHf1eZZMJaci6jLhpdr4wZuNdh41v5pTPLfESFWQK3bd5mnzdnJXYFpMZmdweHTQADUVfzaHTjo1wRYAPU8PmweP4hoZHHeCWNW2QQpPXWyabJtkZYcxAbCDjgNsjztkKF61Q6U89HF9dDaTK4MQDuygfBee3GdvGRsKDBjtfTJrVJjwxUB4pVpDPFNhViSnBpk6ZKN9yUQ8dgPF8XAKDsKMe3UrQqrtGk2YXA1n89UCtVeL1S7yUE3BAapPAvSqRFS9snYgkuu8ECCSng5jLXzhPFKG8LkTNaBHsjC1X8HtNcfGRwZa1Z1RvkxQb59k3hVkWtwEBL94KFYX9o9Cnyywt9SLNHeTdTxSKisLha3hGUA4Kt8uUQ2wHGATcLrhgoDXVyyoQsds3ZxZziZLHxQYfMMHL3koPm2CZ2y9VFFYXvsxjMFhxxRtsdo85Cyph8c6XdvziASqY9ZvypXSo5wDZaBncJr6pSE2hBd9f6EnNqbEDSWPif9VvVofNx7icqBh9mDyC5rnckBFciGJNaZuTd7njD8TWhgE7Q285rawUSvcwHVCPnSeucXua2YYC9YMy7r7z8E4SeBu1GoaRCG4GBZNwYP17wFK1p25SSoGxFmeRdBAXGyu1vMAeNBpVvbMpjT1DHhUBfKrZjho5Vry6rW4iY1yi7WC3CzotdNapWYStWARS1BmL8FzNbPZ2Ed8bdun6sL9VDH3UcP1anRVY3rXMBLHqQMcNREdmx7My8mZjqL8q6PVwwU1X1ts1Q7ZKZv2vNCeiAbCQgnPAoxtTCkvdY7AxsPqdyMX3EbpQXK5n4T4ME6m9ZJa9dzjo4z5AtmyY6ibVxrsfEzKCQoeVG1TY4m7sbXP42pBHQcy5iYYwyev5YY9mVm51pWzoWtvzYrDjYKpQDtVWJaTFVASeizrZXqEmgSvAAw1XrekuZUc2gpQWc3voAy4Y65fXS5JEtdCeWYFA3Zg4Z1Xy5LcDPNhX73QQfxwpTTMSyGELf2cAcVMiXqL2Y6mCp482yqwSNBXVyBwBasDXhQMWX7fTxPJLPVWsx7CkkuiDztsWVPdXt5idQz2gzoD3nV5fz149bLiKYztYdByuLz9nV6XeAizDpKrtM8UKi1AeYoSu2qw1xR8Ac2iaHHxR73pZCViWUtJYRjYttWNwN9nyYoXDumxxVLGvzaB8AMRAV858rVK8MYySRkD5QV8G1xJQUkg9noZiePXie5w48gmorgknygMSDKLz7Y7SsJaU9KFJcfRAwsNmvghxPKahtMdKvaZ4C6aAEq7AvhL7JPrHG5EFrKkNSpPmRNg2ndVFN48s6eek9k5tqs5EBPkUoZLhG4uZkhk613fedgbnx8eCaWqCSv1uVTGyaxJGAaWt1b2pXpzX5ZrTd1QGc8Cp6atvXJbN9R5jJ3ufr5UsgJGLJxrfrPwcBMhVavT3KFfHf68Er5iD9BQp4gcvVN3kRi59vYmGMXRCwEFrWz1Vzxp2UeP5jdDMhueu7g61W1C3SEnXajhsizeB6kEzwjavHyK6qeKFGdforAzh23gD3gxaXPDWHjiFx1KiQY2WVwazrVE1BMmbzSJyw45iMk2pa9yYsUNpuzDorpPrYzz16MAf1zU9GZAQuHCBdphUgFP9dp6ipZjHL6XkwguCuziLutvNmdyj9BJGRyDK7Z1PxGxqEMbTvVqyK75hJPWmYqkgSwjkfgGnXA2gzzS1pVUVy8DuFJGjAvDdoMF9j1suoRAMqbJyUwv2Ru4UzUS2YZLB22Y96HBGu95nSmkx9AGeXBDfEfynPCKj7MWh9ftH7bhyKh5mtLYCZAtwV4oAVH5ag3Ch3863aarevKUT5WDFerRLgZjvHMk7rkZT57SEzhVzyPa7LM2MKptP5X5VbhaSMPJKZjsCyMVsir74LptoZoitKbcLL2oNwtNB4mdHAq8APkW8ihamuLmde8eKTZhaCPtNs7E2t7ZJbpntnwNjVgfpQYg4wphRVHxLanLvvpzQyYcjDAUd3qZQGMe5j9upwpTogfuMzCLtQQb7bSSc83kSFHKQ8WCZNqi4VDtm1t3x19hNRjmf9nTrJdrrefCqPZudAZyKevt5DGBGENMQhVz1jzXb66iZDW4a14eBUL1tC8oqLur7gqzFmALvhWwrpYSrZDsqmq1p1Thi7ErDzbwwBRzkNgavVcsLcStLmdtVPmPQA62d7Lv6GXMbi99uXPC66hBxY95UzsSnSTroic8xdm9eLG6ZAbZrrewFTSp3VsGmbwrqS7ttV9tWTiizJ2PXtoS9twmNmYij8gGiJBh3UcLzbvERzWhegPpWcZAkc4Ym4pjUfv7iSfNg5xV49Trcw5XHWqxgKr6HZDu7cBAmnpVRbv1oPFhwrS28mRJmXKpBvrY6qoVTmGLkcDiiWDekrH29fLLRcY1crtn12LRf5LTqDcB8otRH6dLgKw7TT2NfNVuNB8sX1gpX41hyrF2RzKCnaM46ADMvAaG3j2DSqqCdGiCZ4QpAmnSvYc3PzdZQnMPEVwc8E2RLFzGeHxpJ8MQFNxerd2TyvofbjHHBfFEqC7yX6szcqWo8BcJxJgMXSxiMh6Ypf433WsfYdstdvETVpYfLJAczpisy3WMw3kp1sYmRpJ6vru5MrT2E56CTpgDR59M1niCPDzAFe8VCgz4NoKLbFAthT3eXTAv9DCfCZEK3hv9sWY1ftxhPruQwcjjYtoPMieudhYE6M5LU6dQucsSiyajMwHbyg4LsD7CCnb6EFZ2BZaWjUSQUuWsVPPMVEVbADG5kXzhFr1Zs9A6hWFwem4EdLXvNvK4uQQsWRgNLVjewZL1fRtc7bMsQnVNMWeiY7q1ujUQUWuR4azMcBFb6Zemw8fN1y4K6cH62WZfoDS5futZHmZDefN4J1Ng9eisu86gsUVNf1XiiQFSuX3SSKjXTFbqVgfukS2WFEdiDGGMTuGm98UbvjVod9arapAXFV75mJbnb872UBHzjewKkbHz2y6NoxGeo1aP8b6BZVvXrTRWtvifySidJCwVjk2JNwSWHTG7YakFVj3tnUTmBGvvQuStun2xuZRi9VCowM5VVacNtPRbRvrgfzSsmHQXRsbK969hKg5dckEwec88XA2yhreq2SdGSmpNVJZMeKB3ukWsDxSDV4EYapjhuDei8RJP9ubwcxyriHTaEzzuqG4im7cto1QcoLEAdYxWehutaFxEtGytVnMqvj6XCjgBJfN6ErQLwLn5wWcPt3reRJXJTo7nqBfB3NHtDrpQnbZZhdk2Cgcqvo9ET17jxkhdmi55o2nfXdsuRs1yogBZMpqbP4XgC8ZnxtZJwCf46WUQpUYdV1MWNgACDhc6Cd39XdHsJN1biGYYa2NFaQH2Tb79u85ePk5ERvithRbdTYKpacbUt4rHFYLNNDDqYTRefWmSmwXRpcavBuY1zneCUEve127wzDqGThro4Xqy8vytHJX4RqBUCx8NHhmFXQWhPhGuqH8x9XjPiN7GBHTaFXm3xTBA3P1BW2Rf5z2LF4Hn6KExeVQCZKrAtRmwKQAw927xHuQ3LGsSqDXgrruahcrCFGXMP8r6LgRg6wZUiKQBiupLJaaebARMkoWeuW6vwamfTwyrHTtor5uqkx7WcAJf2KxtqgCc3GAKdfB6Ff9o8BWfzmbcjXB9USAQgc37FMc5sfBhF6ZorrfZXwmy4RSaHyYR2F2Z7nBJiwXFHrr7gkgihWYUSBCgVbnzLFBhmfQg2zgsP7SSsyjKaDxJ38Sck9BkKCqdPmxYeFAANDY1qc7CE9Qpfdpf6XzB67TVRfrDSttT7vhxGouNaCRxDLsfuoVeBrBJ57AArU4AGXLS5gGUx457iR8bmFv4th43YpubyxvVc1X7U7dcspEqBNXKtfoSZ5vm7x1eb4bqTu1nvt7CvST4V5MTEThNEPVfncPmGhqxTXCcxVKVg9R31oMUbhtSZB3RRFxbFLQvJRwazdTMAhpuZ2PBMLrAtjxwqeGRqXpRF5v9Y68D4UuZum1mqj1LYQpNLEinLTivA7NJ7dtgkyehQa3nQcJFhH93DZDZtwWcEf15DNKRTGH4JDcYxjuPairRR96bTGuRhGs4HENA9k6thtttUos5SKij4WK9U43WJs5hWf2hf7Z6atZ9QLtbVNzy48vCooEFhPadH7rwV5Kjz1cZSJDCkT1gVSgrHGxrpvDMvsPE8ecrTA5VQAVzERvaoBP6W1HMrHFJp6AAyVXCoSoMQRXTxTsMBrPG4maAdHZ22RraPU6uQftDHmycd7BjTuWAeaxwVyqEmnf2ZHyNcKGFFNfdnDTmGiQhmke1gsUgWPutLaPxmmop9PcwKewZysVaorj5yQrQVUANM8AA3csGBxkE7XCfNMpDdnqoyjE2AszJE3rt9xbt4acjjfMAXnghMqJVnAMHP4nNrCvqETEJx7HArmjNciHEw4pCZrvRLyCrTjWJrSaH6gGSW22nECHzXoqwgzZDBJYSJPnNPTdsi"
    )
  in
  function
  | Ed25519 -> ed
  | Secp256k1 -> secp
  | P256 -> p
  | Bls -> bls
  | Mldsa44 -> mldsa44
  | Slhdsa -> Lazy.force hardcoded_slhdsa_sk
  | Bls48 -> Lazy.force hardcoded_bls48_sk

let hardcoded_pk =
  (* precompute signatures *)
  let ed, secp, p, bls, mldsa44 =
    ( Secret_key.to_public_key (hardcoded_sk Ed25519),
      Secret_key.to_public_key (hardcoded_sk Secp256k1),
      Secret_key.to_public_key (hardcoded_sk P256),
      Secret_key.to_public_key (hardcoded_sk Bls),
      Secret_key.to_public_key (hardcoded_sk Mldsa44) )
  in
  function
  | Ed25519 -> ed
  | Secp256k1 -> secp
  | P256 -> p
  | Bls -> bls
  | Mldsa44 -> mldsa44
  | Slhdsa -> Secret_key.to_public_key (hardcoded_sk Slhdsa)
  | Bls48 -> Lazy.force hardcoded_bls48_pk

let hardcoded_msg = Bytes.of_string "Cheers"

(* Computed on first use: every binary links this module, and signing
   (with SLH-DSA in particular) at its initialisation would cost them all at
   start-up. *)
let hardcoded_sigs =
  lazy
    ( sign (hardcoded_sk Ed25519) hardcoded_msg,
      sign (hardcoded_sk Secp256k1) hardcoded_msg,
      sign (hardcoded_sk P256) hardcoded_msg,
      sign (hardcoded_sk Bls) hardcoded_msg,
      sign (hardcoded_sk Mldsa44) hardcoded_msg,
      sign (hardcoded_sk Slhdsa) hardcoded_msg,
      sign (hardcoded_sk Bls48) hardcoded_msg )

(* Forced at once when fake signatures are in use (they are used from
   several domains, which [Lazy.force] does not support), and never
   otherwise. *)
let () =
  if Helpers.is_yes_crypto_enabled then (
    ignore (Lazy.force hardcoded_bls48_pk) ;
    ignore (Lazy.force hardcoded_sigs))

let hardcoded_sig algo =
  let ed, secp, p, bls, mldsa44, slhdsa, bls48 = Lazy.force hardcoded_sigs in
  match algo with
  | Ed25519 -> ed
  | Secp256k1 -> secp
  | P256 -> p
  | Bls -> bls
  | Mldsa44 -> mldsa44
  | Slhdsa -> slhdsa
  | Bls48 -> bls48

let fast_fake_sign ?watermark:_ (sk : Secret_key.t) _msg =
  let algo =
    match sk with
    | Ed25519 _ -> Ed25519
    | Secp256k1 _ -> Secp256k1
    | P256 _ -> P256
    | Bls _ -> Bls
    | Mldsa44 _ -> Mldsa44
    | Slhdsa _ -> Slhdsa
    | Bls48 _ -> Bls48
  in
  hardcoded_sig algo

(* Fast checking does not simulate computation and directly returns true*)
let fast_fake_check ?watermark:_ _pk _signature _msg = true

let fake_check ?watermark:_ (pk : Public_key.t) _signature _msg =
  (* call a successfull [check] to simulate crypto costs *)
  let algo =
    match pk with
    | Ed25519 _ -> Ed25519
    | Secp256k1 _ -> Secp256k1
    | P256 _ -> P256
    | Bls _ -> Bls
    | Mldsa44 _ -> Mldsa44
    | Slhdsa _ -> Slhdsa
    | Bls48 _ -> Bls48
  in
  ignore (check (hardcoded_pk algo) (hardcoded_sig algo) hardcoded_msg) ;
  true

(* yes_crypto semantics:
   - Yes: use the normal [sign] and [check] functions to simulate crypto costs,
     but [check] always returns true.
   - Fast: return hardcoded signatures and skip any crypto costs.
   In both modes, verification always succeeds. *)
let sign =
  match Helpers.yes_crypto_kind with
  | Fast -> fast_fake_sign
  | Yes -> sign
  | No -> sign

let check =
  match Helpers.yes_crypto_kind with
  | Fast -> fast_fake_check
  | Yes -> fake_check
  | No -> check

let append ?watermark sk msg = Bytes.cat msg (to_bytes (sign ?watermark sk msg))

let concat msg signature = Bytes.cat msg (to_bytes signature)

let algos = [Ed25519; Secp256k1; P256; Bls; Mldsa44; Slhdsa; Bls48]

let fake_generate_key (pkh, pk, true_sk) =
  let sk_of_pk (pk : public_key) : secret_key =
    let pk_b = Data_encoding.Binary.to_bytes_exn Public_key.encoding pk in
    let sk_b = Bytes.sub pk_b 0 33 in
    let sk = Data_encoding.Binary.of_bytes_exn Secret_key.encoding sk_b in
    sk
  in
  match (pk : public_key) with
  | Slhdsa _ ->
      (* An SLH-DSA public key is shorter than a secret key. *)
      (pkh, pk, true_sk)
  | Bls48 _ ->
      (* A BLS48-581 secret key takes 66 bytes in its encoding, not the 33
         taken. *)
      (pkh, pk, true_sk)
  | Ed25519 _ | Secp256k1 _ | P256 _ | Bls _ | Mldsa44 _ ->
      let fake_sk = sk_of_pk pk in
      (pkh, pk, fake_sk)

let generate_key ?(algo = Ed25519) ?seed () =
  match algo with
  | Ed25519 ->
      let pkh, pk, sk = Ed25519.generate_key ?seed () in
      (Public_key_hash.Ed25519 pkh, Public_key.Ed25519 pk, Secret_key.Ed25519 sk)
  | Secp256k1 ->
      let pkh, pk, sk = Secp256k1.generate_key ?seed () in
      ( Public_key_hash.Secp256k1 pkh,
        Public_key.Secp256k1 pk,
        Secret_key.Secp256k1 sk )
  | P256 ->
      let pkh, pk, sk = P256.generate_key ?seed () in
      (Public_key_hash.P256 pkh, Public_key.P256 pk, Secret_key.P256 sk)
  | Bls ->
      let pkh, pk, sk = Bls.generate_key ?seed () in
      (Public_key_hash.Bls pkh, Public_key.Bls pk, Secret_key.Bls sk)
  | Mldsa44 ->
      let pkh, pk, sk = Mldsa44.generate_key ?seed () in
      (Public_key_hash.Mldsa44 pkh, Public_key.Mldsa44 pk, Secret_key.Mldsa44 sk)
  | Slhdsa ->
      let pkh, pk, sk = Slhdsa.generate_key ?seed () in
      (Public_key_hash.Slhdsa pkh, Public_key.Slhdsa pk, Secret_key.Slhdsa sk)
  | Bls48 ->
      let pkh, pk, sk = Bls48.generate_key ?seed () in
      (Public_key_hash.Bls48 pkh, Public_key.Bls48 pk, Secret_key.Bls48 sk)

let fake_generate_key ?(algo = Ed25519) ?seed () =
  let true_keys = generate_key ~algo ?seed () in
  fake_generate_key true_keys

let generate_key =
  match Helpers.yes_crypto_kind with
  | Fast | Yes ->
      (* We keep the original keys generation to stay as close as possible of the
               initial performance. *)
      fake_generate_key
  | No -> generate_key

let deterministic_nonce sk msg =
  match sk with
  | Secret_key.Ed25519 sk -> Ed25519.deterministic_nonce sk msg
  | Secret_key.Secp256k1 sk -> Secp256k1.deterministic_nonce sk msg
  | Secret_key.P256 sk -> P256.deterministic_nonce sk msg
  | Secret_key.Bls sk -> Bls.deterministic_nonce sk msg
  | Secret_key.Mldsa44 sk -> Mldsa44.deterministic_nonce sk msg
  | Secret_key.Slhdsa sk -> Slhdsa.deterministic_nonce sk msg
  | Secret_key.Bls48 sk -> Bls48.deterministic_nonce sk msg

let deterministic_nonce_hash sk msg =
  match sk with
  | Secret_key.Ed25519 sk -> Ed25519.deterministic_nonce_hash sk msg
  | Secret_key.Secp256k1 sk -> Secp256k1.deterministic_nonce_hash sk msg
  | Secret_key.P256 sk -> P256.deterministic_nonce_hash sk msg
  | Secret_key.Bls sk -> Bls.deterministic_nonce_hash sk msg
  | Secret_key.Mldsa44 sk -> Mldsa44.deterministic_nonce_hash sk msg
  | Secret_key.Slhdsa sk -> Slhdsa.deterministic_nonce_hash sk msg
  | Secret_key.Bls48 sk -> Bls48.deterministic_nonce_hash sk msg

let pop_verify pubkey ?msg proof =
  match pubkey with
  | Public_key.Bls pk -> Bls.pop_verify pk ?msg proof
  | Public_key.Bls48 pk -> (
      (* [msg] is typed as a BLS12-381 key, so a message given here could
         never contain the tz7 key: a proof over a message without its key
         allows rogue keys (see [Bls48_581_signature.MinPk.Pop]). Such a
         message is refused; [Bls48.pop_verify] takes raw bytes. *)
      match msg with
      | None -> Bls48.pop_verify pk proof
      | Some _ -> false)
  | _ -> false

module Of_V0 = struct
  let public_key_hash : Signature_v0.Public_key_hash.t -> Public_key_hash.t =
    function
    | Signature_v0.Ed25519 k -> Ed25519 k
    | Signature_v0.Secp256k1 k -> Secp256k1 k
    | Signature_v0.P256 k -> P256 k

  let public_key : Signature_v0.Public_key.t -> Public_key.t = function
    | Signature_v0.Ed25519 k -> Ed25519 k
    | Signature_v0.Secp256k1 k -> Secp256k1 k
    | Signature_v0.P256 k -> P256 k

  let secret_key : Signature_v0.Secret_key.t -> Secret_key.t = function
    | Signature_v0.Ed25519 k -> Ed25519 k
    | Signature_v0.Secp256k1 k -> Secp256k1 k
    | Signature_v0.P256 k -> P256 k

  let signature : Signature_v0.t -> t = function
    | Signature_v0.Ed25519 k -> Ed25519 k
    | Signature_v0.Secp256k1 k -> Secp256k1 k
    | Signature_v0.P256 k -> P256 k
    | Signature_v0.Unknown k -> Unknown k
end

module Of_V1 = struct
  let public_key_hash : Signature_v1.Public_key_hash.t -> Public_key_hash.t =
    function
    | Signature_v1.Ed25519 k -> Ed25519 k
    | Signature_v1.Secp256k1 k -> Secp256k1 k
    | Signature_v1.P256 k -> P256 k
    | Signature_v1.Bls k -> Bls k

  let public_key : Signature_v1.Public_key.t -> Public_key.t = function
    | Signature_v1.Ed25519 k -> Ed25519 k
    | Signature_v1.Secp256k1 k -> Secp256k1 k
    | Signature_v1.P256 k -> P256 k
    | Signature_v1.Bls k -> Bls k

  let secret_key : Signature_v1.Secret_key.t -> Secret_key.t = function
    | Signature_v1.Ed25519 k -> Ed25519 k
    | Signature_v1.Secp256k1 k -> Secp256k1 k
    | Signature_v1.P256 k -> P256 k
    | Signature_v1.Bls k -> Bls k

  let signature : Signature_v1.t -> t = function
    | Signature_v1.Ed25519 k -> Ed25519 k
    | Signature_v1.Secp256k1 k -> Secp256k1 k
    | Signature_v1.P256 k -> P256 k
    | Signature_v1.Unknown k -> Unknown k
    | Signature_v1.Bls k -> Bls k
end

module Of_V2 = struct
  let public_key_hash : Signature_v2.Public_key_hash.t -> Public_key_hash.t =
    function
    | Signature_v2.Ed25519 k -> Ed25519 k
    | Signature_v2.Secp256k1 k -> Secp256k1 k
    | Signature_v2.P256 k -> P256 k
    | Signature_v2.Bls k -> Bls k

  let public_key : Signature_v2.Public_key.t -> Public_key.t = function
    | Signature_v2.Ed25519 k -> Ed25519 k
    | Signature_v2.Secp256k1 k -> Secp256k1 k
    | Signature_v2.P256 k -> P256 k
    | Signature_v2.Bls k -> Bls k

  let secret_key : Signature_v2.Secret_key.t -> Secret_key.t = function
    | Signature_v2.Ed25519 k -> Ed25519 k
    | Signature_v2.Secp256k1 k -> Secp256k1 k
    | Signature_v2.P256 k -> P256 k
    | Signature_v2.Bls k -> Bls k

  let signature : Signature_v2.t -> t = function
    | Signature_v2.Ed25519 k -> Ed25519 k
    | Signature_v2.Secp256k1 k -> Secp256k1 k
    | Signature_v2.P256 k -> P256 k
    | Signature_v2.Unknown k -> Unknown k
    | Signature_v2.Bls k -> Bls k
end

module Of_V3 = struct
  let public_key_hash : Signature_v3.Public_key_hash.t -> Public_key_hash.t =
    function
    | Signature_v3.Ed25519 k -> Ed25519 k
    | Signature_v3.Secp256k1 k -> Secp256k1 k
    | Signature_v3.P256 k -> P256 k
    | Signature_v3.Bls k -> Bls k
    | Signature_v3.Mldsa44 k -> Mldsa44 k

  let public_key : Signature_v3.Public_key.t -> Public_key.t = function
    | Signature_v3.Ed25519 k -> Ed25519 k
    | Signature_v3.Secp256k1 k -> Secp256k1 k
    | Signature_v3.P256 k -> P256 k
    | Signature_v3.Bls k -> Bls k
    | Signature_v3.Mldsa44 k -> Mldsa44 k

  let secret_key : Signature_v3.Secret_key.t -> Secret_key.t = function
    | Signature_v3.Ed25519 k -> Ed25519 k
    | Signature_v3.Secp256k1 k -> Secp256k1 k
    | Signature_v3.P256 k -> P256 k
    | Signature_v3.Bls k -> Bls k
    | Signature_v3.Mldsa44 k -> Mldsa44 k

  let signature : Signature_v3.t -> t = function
    | Signature_v3.Ed25519 k -> Ed25519 k
    | Signature_v3.Secp256k1 k -> Secp256k1 k
    | Signature_v3.P256 k -> P256 k
    | Signature_v3.Unknown k -> Unknown k
    | Signature_v3.Bls k -> Bls k
    | Signature_v3.Mldsa44 k -> Mldsa44 k
end
