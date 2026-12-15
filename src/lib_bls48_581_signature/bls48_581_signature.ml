(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

module Stubs = struct
  external order : Bytes.t -> unit = "caml_bls48_581_order_stubs"

  external g1_check : Bytes.t -> bool -> int = "caml_bls48_581_g1_check_stubs"

  external g2_check : Bytes.t -> bool -> int = "caml_bls48_581_g2_check_stubs"

  external g1_generator : Bytes.t -> unit = "caml_bls48_581_g1_generator_stubs"

  external g2_generator : Bytes.t -> unit = "caml_bls48_581_g2_generator_stubs"

  external keygen : Bytes.t -> Bytes.t -> Bytes.t -> unit
    = "caml_bls48_581_keygen_stubs"

  external poly_eval : Bytes.t -> Bytes.t array -> int -> unit
    = "caml_bls48_581_poly_eval_stubs"

  external sk_to_pk : Bytes.t -> Bytes.t -> unit
    = "caml_bls48_581_sk_to_pk_stubs"

  external hash_to_g2 : Bytes.t -> Bytes.t -> Bytes.t -> unit
    = "caml_bls48_581_hash_to_g2_stubs"

  external hash_to_g2_raw : Bytes.t -> Bytes.t -> Bytes.t -> unit
    = "caml_bls48_581_hash_to_g2_raw_stubs"

  external sign : Bytes.t -> Bytes.t -> Bytes.t -> bool
    = "caml_bls48_581_sign_stubs"

  external core_aggregate_verify :
    Bytes.t array -> Bytes.t array -> Bytes.t -> bool
    = "caml_bls48_581_core_aggregate_verify_stubs"

  external pairing_check : Bytes.t array -> Bytes.t array -> bool
    = "caml_bls48_581_pairing_check_stubs"

  external g1_aggregate :
    Bytes.t -> Bytes.t array -> Bytes.t array -> bool -> int
    = "caml_bls48_581_g1_aggregate_stubs"

  external expand_message_xmd : Bytes.t -> Bytes.t -> Bytes.t -> unit
    = "caml_bls48_581_expand_message_xmd_stubs"

  external g2_aggregate :
    Bytes.t -> Bytes.t array -> Bytes.t array -> bool -> int
    = "caml_bls48_581_g2_aggregate_stubs"
end

(* Status codes of the stubs. *)
let ok = 0

let g1_size_in_bytes = 73

let g2_size_in_bytes = 584

let sk_size_in_bytes = 65

(* r = u^16 - u^8 + 1 for u = -1 + 2^7 - 2^10 - 2^30 - 2^32. The tests check
   it against MIRACL's constant. *)
let order =
  let open Z in
  let u = ~$(-1) + (one lsl 7) - (one lsl 10) - (one lsl 30) - (one lsl 32) in
  pow u 16 - pow u 8 + one

let scalar_of_z z =
  let z = Z.erem z order in
  let bits = Z.to_bits z in
  let b = Bytes.make sk_size_in_bytes '\000' in
  (* [Z.to_bits] is little-endian and may carry trailing zero bytes. *)
  Bytes.blit_string bits 0 b 0 (min (String.length bits) sk_size_in_bytes) ;
  b

let z_of_scalar b = Z.of_bits (Bytes.to_string b)

type sk = Bytes.t

let sk_of_bytes_opt bytes =
  let len = Bytes.length bytes in
  if len > sk_size_in_bytes then None
  else
    let b = Bytes.make sk_size_in_bytes '\000' in
    Bytes.blit bytes 0 b 0 len ;
    if Z.lt (z_of_scalar b) order then Some b else None

let sk_of_bytes_exn bytes =
  match sk_of_bytes_opt bytes with
  | Some sk -> sk
  | None -> raise (Invalid_argument "Bls48_581_signature: invalid secret key")

let sk_to_bytes sk = Bytes.copy sk

let generate_sk ?(key_info = Bytes.empty) ikm =
  (* draft-irtf-cfrg-bls-signature-05, section 2.3: IKM MUST be at least 32
     bytes long. 256 bits of entropy match the security level of the curve. *)
  if Bytes.length ikm < 32 then
    raise
      (Invalid_argument "generate_sk: ikm argument must be at least 32 bytes")
  else if Bytes.length key_info > 512 then
    raise
      (Invalid_argument "generate_sk: key_info must be at most 512 bytes long")
  else
    let sk = Bytes.create sk_size_in_bytes in
    Stubs.keygen sk ikm key_info ;
    sk

let share_secret_key secret_polynomial ~n =
  let coefficients = Array.of_list secret_polynomial in
  let m = Array.length coefficients in
  if m < 2 then
    invalid_arg "share_secret_key: the polynomial needs at least 2 coefficients"
  else if n < m then
    invalid_arg
      "share_secret_key: n must be at least the number of coefficients" ;
  (* Shares are the evaluations of the polynomial at 1, ..., n; never at 0,
     which is the secret. *)
  List.init n (fun i ->
      let id = i + 1 in
      let share = Bytes.create sk_size_in_bytes in
      Stubs.poly_eval share coefficients id ;
      (id, share))

let g1_check ?(subgroup_check = true) b = Stubs.g1_check b subgroup_check = ok

let g2_check ?(subgroup_check = true) b = Stubs.g2_check b subgroup_check = ok

let aggregate ~size stub ~subgroup_check points scalars =
  let out = Bytes.create size in
  if stub out (Array.of_list points) (Array.of_list scalars) subgroup_check = ok
  then Some out
  else None

let g1_aggregate =
  aggregate ~size:g1_size_in_bytes (fun out points scalars subgroup_check ->
      Stubs.g1_aggregate out points scalars subgroup_check)

let g2_aggregate =
  aggregate ~size:g2_size_in_bytes (fun out points scalars subgroup_check ->
      Stubs.g2_aggregate out points scalars subgroup_check)

module Primitive_values = struct
  let g1_generator =
    let b = Bytes.create g1_size_in_bytes in
    Stubs.g1_generator b ;
    b

  let g2_generator =
    let b = Bytes.create g2_size_in_bytes in
    Stubs.g2_generator b ;
    b

  (* Compressed and infinity flags set, every other bit zero. *)
  let zero size = Bytes.init size (fun i -> if i = 0 then '\xc0' else '\000')

  let g1_zero = zero g1_size_in_bytes

  let g2_zero = zero g2_size_in_bytes
end

let hash_to_g2 ~dst msg =
  let out = Bytes.create g2_size_in_bytes in
  Stubs.hash_to_g2 out msg dst ;
  out

(* Hashing to G2 is about 40% of the cost of a signature check and 70% of
   the cost of signing, and many signatures are on the same message: all the
   attestations of a block, for instance. [Hash_cache] keeps the hashes of the
   last few messages, in the uncompressed form of the stubs.

   The cache is bounded ([capacity] entries of at most [max_msg_size] bytes of
   message). Its keys are private copies: callers may mutate their bytes
   afterwards. Its points are computed here, never taken from outside, and
   never handed out. It is an immutable list in an [Atomic.t]: concurrent
   domains may lose each other's insertions, which costs a recomputation and
   nothing else. *)
module Hash_cache = struct
  let capacity = 8

  let max_msg_size = 4096

  let raw_size = 1 + (2 * g2_size_in_bytes)

  type entry = {dst : Bytes.t; msg : Bytes.t; point : Bytes.t}

  let entries : entry list Atomic.t = Atomic.make []

  let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []

  let hash ~dst msg =
    match
      List.find_opt
        (fun e -> Bytes.equal e.msg msg && Bytes.equal e.dst dst)
        (Atomic.get entries)
    with
    | Some e ->
        (* Move to front: the least recently used entry is evicted. An
           entry stays only if it is used again before [capacity] other
           messages are hashed: one aggregate check over [capacity] distinct
           messages or keys, or a peer sending [capacity] new messages,
           flushes it. The gain is a best case. *)
        (match Atomic.get entries with
        | first :: _ when first == e -> ()
        | current ->
            Atomic.set
              entries
              (e :: take (capacity - 1) (List.filter (fun x -> x != e) current))) ;
        e.point
    | None ->
        (* The key is copied before hashing, and the copy is hashed: the
           stub runs without the runtime lock, and another domain could
           change the caller's bytes meanwhile. The cache would then keep the
           hash of one message under another. *)
        let cached = Bytes.length msg <= max_msg_size in
        let msg = if cached then Bytes.copy msg else msg in
        let dst = Bytes.copy dst in
        let point = Bytes.create raw_size in
        Stubs.hash_to_g2_raw point msg dst ;
        if cached then
          Atomic.set
            entries
            ({dst; msg; point} :: take (capacity - 1) (Atomic.get entries)) ;
        point

  let clear () = Atomic.set entries []

  let length () = List.length (Atomic.get entries)

  let mem msg =
    List.exists (fun e -> Bytes.equal e.msg msg) (Atomic.get entries)
end

(* Lagrange coefficients at 0 for the points [ids]: l_i = prod_{j <> i} x_j /
   (x_j - x_i) mod r. Identifiers are public, Zarith is fine here. *)
let lagrange_coefficients_at_zero ids =
  let ids = List.map Z.of_int ids in
  List.map
    (fun xi ->
      let num, den =
        List.fold_left
          (fun (num, den) xj ->
            if Z.equal xi xj then (num, den)
            else (Z.mul num xj, Z.mul den (Z.sub xj xi)))
          (Z.one, Z.one)
          ids
      in
      Z.erem (Z.mul num (Z.invert (Z.erem den order) order)) order)
    ids

let distinct_positive ids =
  List.for_all (fun id -> id > 0) ids
  && List.compare_lengths (List.sort_uniq Int.compare ids) ids = 0

module MinPk = struct
  type pk = Bytes.t

  let pk_size_in_bytes = g1_size_in_bytes

  let signature_size_in_bytes = g2_size_in_bytes

  let unsafe_pk_of_bytes = Bytes.copy

  let pk_of_bytes_opt b = if g1_check b then Some (Bytes.copy b) else None

  let pk_of_bytes_exn b =
    match pk_of_bytes_opt b with
    | Some pk -> pk
    | None ->
        raise
          (Invalid_argument
             (Printf.sprintf
                "%s is not a valid public key"
                Hex.(show (of_bytes b))))

  let pk_to_bytes = Bytes.copy

  let derive_pk sk =
    let pk = Bytes.create pk_size_in_bytes in
    Stubs.sk_to_pk pk sk ;
    pk

  type signature = Bytes.t

  let unsafe_signature_of_bytes = Bytes.copy

  let signature_of_bytes_opt b =
    if g2_check b then Some (Bytes.copy b) else None

  let signature_of_bytes_exn b =
    match signature_of_bytes_opt b with
    | Some s -> s
    | None ->
        raise
          (Invalid_argument
             (Printf.sprintf
                "%s is not a valid signature"
                Hex.(show (of_bytes b))))

  let signature_to_bytes = Bytes.copy

  let aggregate_signature_opt ?(subgroup_check = true) signatures =
    g2_aggregate ~subgroup_check signatures []

  let aggregate_signature_weighted_opt ?(subgroup_check = true) weighted =
    let weights, signatures = List.split weighted in
    g2_aggregate ~subgroup_check signatures (List.map scalar_of_z weights)

  let threshold_signature_opt ids_signatures =
    let ids, signatures = List.split ids_signatures in
    match ids_signatures with
    | [] | [_] -> None
    | _ when not (distinct_positive ids) -> None
    | _ ->
        let coefficients = lagrange_coefficients_at_zero ids in
        g2_aggregate
          ~subgroup_check:true
          signatures
          (List.map scalar_of_z coefficients)

  let aggregate_public_key_opt ?(subgroup_check = true) pks =
    g1_aggregate ~subgroup_check pks []

  let aggregate_public_key_weighted_opt ?(subgroup_check = true) weighted =
    let weights, pks = List.split weighted in
    g1_aggregate ~subgroup_check pks (List.map scalar_of_z weights)

  let core_sign sk msg dst =
    let s = Bytes.create signature_size_in_bytes in
    (* The stub fails only on a malformed hash, which [Hash_cache] never
       produces. *)
    if not (Stubs.sign s sk (Hash_cache.hash ~dst msg)) then
      invalid_arg "Bls48_581_signature: invalid hashed message" ;
    s

  let core_aggregate_verify pks_with_msgs signature dst =
    let pks, msgs = List.split pks_with_msgs in
    Stubs.core_aggregate_verify
      (Array.of_list pks)
      (Array.of_list (List.map (Hash_cache.hash ~dst) msgs))
      signature

  let core_verify pk msg signature dst =
    core_aggregate_verify [(pk, msg)] signature dst

  (* Domain separation tags, following the naming scheme of the BLS draft,
     section 4.2. *)
  let dst suffix =
    Bytes.of_string ("BLS_SIG_BLS48581G2_XMD:SHA-512_SVDW_RO_" ^ suffix ^ "_")

  module Basic = struct
    let dst = dst "NUL"

    let sign sk msg = core_sign sk msg dst

    let verify pk msg signature = core_verify pk msg signature dst

    let aggregate_verify pks_with_msgs signature =
      let msgs = List.map snd pks_with_msgs in
      if List.compare_lengths (List.sort_uniq Bytes.compare msgs) msgs <> 0 then
        raise (Invalid_argument "Messages must be distinct")
      else core_aggregate_verify pks_with_msgs signature dst
  end

  module Aug = struct
    let dst = dst "AUG"

    let sign sk msg = core_sign sk (Bytes.cat (derive_pk sk) msg) dst

    let verify pk msg signature =
      core_verify pk (Bytes.cat pk msg) signature dst

    let aggregate_verify pks_with_msgs signature =
      core_aggregate_verify
        (List.map (fun (pk, msg) -> (pk, Bytes.cat pk msg)) pks_with_msgs)
        signature
        dst
  end

  module Pop = struct
    type proof = Bytes.t

    let dst = dst "POP"

    let pop_dst = Bytes.of_string "BLS_POP_BLS48581G2_XMD:SHA-512_SVDW_RO_POP_"

    let sign sk msg = core_sign sk msg dst

    let verify pk msg signature = core_verify pk msg signature dst

    let pop_prove ?msg sk =
      let msg = match msg with Some m -> m | None -> derive_pk sk in
      core_sign sk msg pop_dst

    let pop_verify pk ?msg proof =
      let msg = Option.value ~default:pk msg in
      core_verify pk msg proof pop_dst

    let aggregate_verify pks_with_pops msg signature =
      match pks_with_pops with
      | [] -> false
      | _ -> (
          let pks = List.map fst pks_with_pops in
          List.for_all (fun (pk, proof) -> pop_verify pk proof) pks_with_pops
          &&
          match aggregate_public_key_opt pks with
          | None -> false
          | Some pk -> verify pk msg signature)
  end
end

module Primitive = struct
  let order = order

  let g1_size_in_bytes = g1_size_in_bytes

  let g2_size_in_bytes = g2_size_in_bytes

  let g1_generator = Primitive_values.g1_generator

  let g2_generator = Primitive_values.g2_generator

  let g1_zero = Primitive_values.g1_zero

  let g2_zero = Primitive_values.g2_zero

  let g1_check = g1_check

  let g2_check = g2_check

  let hash_to_g2 = hash_to_g2

  let pairing_check pairs =
    let g1s, g2s = List.split pairs in
    Stubs.pairing_check (Array.of_list g1s) (Array.of_list g2s)

  let g1_mul p z = g1_aggregate ~subgroup_check:true [p] [scalar_of_z z]

  let g2_mul q z = g2_aggregate ~subgroup_check:true [q] [scalar_of_z z]

  let g1_add p q = g1_aggregate ~subgroup_check:true [p; q] []

  let g2_add p q = g2_aggregate ~subgroup_check:true [p; q] []
end

module Internal_for_tests = struct
  let miracl_order () =
    let b = Bytes.create sk_size_in_bytes in
    Stubs.order b ;
    z_of_scalar b

  let hash_cache_capacity = Hash_cache.capacity

  let hash_cache_length = Hash_cache.length

  let clear_hash_cache = Hash_cache.clear

  let hash_cache_mem = Hash_cache.mem

  let expand_message_xmd ~dst msg len =
    let out = Bytes.create len in
    Stubs.expand_message_xmd out msg dst ;
    out
end
