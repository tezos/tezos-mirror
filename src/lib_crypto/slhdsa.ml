(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

open Error_monad
module B = Octez_slh_dsa.Slh_dsa

let parameter_set = B.Sha2_128s

let public_key_size = B.public_key_size parameter_set

let secret_key_size = B.secret_key_size parameter_set

(* Best effort: the GC may have copied the buffer. *)
let wipe b = Bytes.fill b 0 (Bytes.length b) '\000'

module Public_key_hash = struct
  include
    Blake2B.Make
      (Base58)
      (struct
        let name = "SLH_DSA.Public_key_hash"

        let title = "An SLH-DSA public key hash"

        let b58check_prefix = Base58.Prefix.slhdsa_public_key_hash

        let size = Some 20
      end)

  module Logging = struct
    let tag = Tag.def ~doc:title name pp
  end
end

let () = Base58.check_encoded_prefix Public_key_hash.b58check_encoding "tz6" 36

module Public_key = struct
  (* Invariant: a FIPS 205 public key (PK.seed, PK.root). *)
  type t = Bytes.t

  let name = "SLH_DSA.Public_key"

  let title = "An SLH-DSA public key"

  let size _ = public_key_size

  let to_string s = Bytes.to_string s

  let of_bytes_opt b =
    if Bytes.length b = public_key_size then Some (Bytes.copy b) else None

  let of_string_opt s = of_bytes_opt (Bytes.of_string s)

  let of_bytes_without_validation = of_bytes_opt

  type Base58.data += Data of t

  let b58check_encoding =
    Base58.register_encoding
      ~prefix:Base58.Prefix.slhdsa_public_key
      ~length:public_key_size
      ~to_raw:to_string
      ~of_raw:of_string_opt
      ~wrap:(fun x -> Data x)

  let () = Base58.check_encoded_prefix b58check_encoding "SLpk" 54

  let hash v = Public_key_hash.hash_bytes [v]

  include (Compare.Bytes : Compare.S with type t := t)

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

    let raw_encoding =
      let open Data_encoding in
      conv Fun.id of_bytes_exn (Fixed.bytes public_key_size)

    let of_b58check = of_b58check

    let of_b58check_opt = of_b58check_opt

    let of_b58check_exn = of_b58check_exn

    let to_b58check = to_b58check

    let to_short_b58check = to_short_b58check
  end)

  let pp ppf t = Format.fprintf ppf "%s" (to_b58check t)
end

module Secret_key = struct
  (* A FIPS 205 secret key (SK.seed, SK.prf, PK.seed, PK.root), held outside
     the OCaml heap and zeroised when collected. *)
  type t = B.secret_key

  let name = "SLH_DSA.Secret_key"

  let title = "An SLH-DSA secret key"

  let to_bytes = B.secret_key_to_bytes

  (* No further copy of the key: [to_bytes] is fresh, [of_bytes_opt] only
     reads. *)
  let to_string s = Bytes.unsafe_to_string (to_bytes s)

  (* The FIPS 205 encoding of a secret key holds its public key, unchecked:
     it is recomputed from the seeds. *)
  let of_bytes_opt b =
    if Bytes.length b <> secret_key_size then None
    else
      let n = B.seed_size parameter_set in
      let sk_seed = Bytes.sub b 0 n and sk_prf = Bytes.sub b n n in
      let sk, pk =
        B.keygen_internal
          parameter_set
          ~sk_seed
          ~sk_prf
          ~pk_seed:(Bytes.sub b (2 * n) n)
      in
      wipe sk_seed ;
      wipe sk_prf ;
      if Bytes.equal pk (Bytes.sub b (2 * n) (2 * n)) then Some sk else None

  let of_string_opt s = of_bytes_opt (Bytes.unsafe_of_string s)

  let to_public_key = B.secret_key_to_public_key

  type Base58.data += Data of t

  let b58check_encoding =
    Base58.register_encoding
      ~prefix:Base58.Prefix.slhdsa_secret_key
      ~length:secret_key_size
      ~to_raw:to_string
      ~of_raw:of_string_opt
      ~wrap:(fun x -> Data x)

  let () = Base58.check_encoded_prefix b58check_encoding "SLsk" 97

  let to_b58check sk = Base58.simple_encode b58check_encoding sk

  let to_short_b58check sk =
    String.sub
      (to_b58check sk)
      0
      (10 + String.length (Base58.prefix b58check_encoding))

  let of_b58check_opt s = Base58.simple_decode b58check_encoding s

  let of_b58check_exn s =
    match of_b58check_opt s with
    | Some x -> x
    | None -> Format.kasprintf Stdlib.failwith "Unexpected data (%s)" name

  let of_b58check s =
    match of_b58check_opt s with
    | Some x -> Ok x
    | None ->
        (* Unlike public keys, do not echo the input: it may be a
           mistyped secret key. *)
        error_with "Failed to read a b58check_encoding data (%s)" name

  include Compare.Make (struct
    type nonrec t = t

    let compare a b =
      let a = to_bytes a and b = to_bytes b in
      let c = Bytes.compare a b in
      wipe a ;
      wipe b ;
      c
  end)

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
      conv to_bytes of_bytes_exn (Fixed.bytes secret_key_size)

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

(* Invariant: [size] bytes. *)
type t = Bytes.t

type watermark = Bytes.t

let name = "SLH_DSA"

let title = "An SLH-DSA signature"

let size = B.signature_size parameter_set

let to_bytes s = Bytes.copy s

(* Comparisons of large signatures without a copy: the buffer of [s] is only
   read, never retained. *)
let with_bytes s f = f s

let to_string s = Bytes.to_string (to_bytes s)

let of_bytes_opt s = if Bytes.length s = size then Some (Bytes.copy s) else None

let of_string_opt s = of_bytes_opt (Bytes.of_string s)

type Base58.data += Data of t

(* Multipart (Base58Check decoding is quadratic in the length: signatures
   are encoded in 1024-byte chunks). *)
let b58check_encoding =
  Base58.register_multipart_encoding
    ~prefix:Base58.Prefix.slhdsa_signature
    ~chunk_length:1024
    ~length:size
    ~to_raw:to_string
    ~of_raw:of_string_opt
    ~wrap:(fun x -> Data x)

let () =
  Base58.check_encoded_prefix
    b58check_encoding
    "SLsig"
    b58check_encoding.Base58.encoded_length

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

let zero = Bytes.make size '\000'

(* As for ML-DSA-44, the signed message is the Blake2b digest of
   the watermark and the payload. *)
let digest ?watermark msg =
  Blake2B.to_bytes @@ Blake2B.hash_bytes
  @@ match watermark with None -> [msg] | Some prefix -> [prefix; msg]

(* Hedged signing, as for ML-DSA-44. *)
let sign ?watermark sk msg =
  let randomness = Rand.generate (B.seed_size parameter_set) in
  B.sign ~randomness ~secret_key:sk (digest ?watermark msg)

let check ?watermark pk signature msg =
  Bytes.length signature = size
  && B.verify
       parameter_set
       ~public_key:pk
       ~msg:(digest ?watermark msg)
       signature

(* Deterministic key generation: the three FIPS 205 seeds (SK.seed, SK.prf,
   PK.seed) are derived from the seed by Blake2b. The secret buffers it
   allocates are zeroised. *)
let generate_key ?seed () =
  (match seed with
  | Some seed when Bytes.length seed < 32 ->
      invalid_arg
        (Printf.sprintf
           "Slhdsa.generate_key: seed must be at least 32 bytes long (got %d)"
           (Bytes.length seed))
  | Some _ | None -> ()) ;
  let seed, fresh =
    match seed with
    | Some seed -> (seed, false)
    | None -> (Rand.generate 32, true)
  in
  let derive i =
    let input =
      Bytes.concat
        Bytes.empty
        [Bytes.of_string "tezos-slhdsa-keygen"; Bytes.make 1 (Char.chr i); seed]
    in
    let (Hacl.Blake2b.Hash digest) = Hacl.Blake2b.direct input Blake2B.size in
    let derived = Bytes.sub digest 0 (B.seed_size parameter_set) in
    wipe input ;
    wipe digest ;
    derived
  in
  let sk_seed = derive 0 in
  let sk_prf = derive 1 in
  let pk_seed = derive 2 in
  let sk, pk = B.keygen_internal parameter_set ~sk_seed ~sk_prf ~pk_seed in
  wipe sk_seed ;
  wipe sk_prf ;
  if fresh then wipe seed ;
  (Public_key.hash pk, pk, sk)

let deterministic_nonce sk msg =
  let key = Secret_key.to_bytes sk in
  let nonce = Hacl.Hash.SHA256.HMAC.digest ~key ~msg in
  wipe key ;
  nonce

let deterministic_nonce_hash sk msg =
  Blake2B.to_bytes (Blake2B.hash_bytes [deterministic_nonce sk msg])

let pop_verify _ ?msg:_ _ = false

include (Compare.Bytes : Compare.S with type t := t)
