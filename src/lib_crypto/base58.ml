(*****************************************************************************)
(*                                                                           *)
(* Open Source License                                                       *)
(* Copyright (c) 2018 Dynamic Ledger Solutions, Inc. <contact@tezos.com>     *)
(* Copyright (c) 2020 Metastate AG <hello@metastate.dev>                     *)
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

open Lwt.Syntax

let base = 58

let zbase = Z.of_int base

module Alphabet = struct
  type t = {encode : string; decode : string}

  let make alphabet =
    if String.length alphabet <> base then
      invalid_arg "Base58: invalid alphabet (length)" ;
    let bytes = Bytes.make 256 '\255' in
    for i = 0 to String.length alphabet - 1 do
      let char = int_of_char alphabet.[i] in
      if Bytes.get bytes char <> '\255' then
        Format.kasprintf
          invalid_arg
          "Base58: invalid alphabet (dup '%c' %d %d)"
          (char_of_int char)
          (int_of_char @@ Bytes.get bytes char)
          i ;
      Bytes.set bytes char (char_of_int i)
    done ;
    let decode = Bytes.unsafe_to_string bytes in
    {encode = alphabet; decode}

  let bitcoin =
    make "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz"

  let ripple = make "rpshnaf39wBUDNEGHJKLM4PQRST7VWXYZ2bcdeCg65jkm8oFqi1tuvAxyz"

  let flickr = make "123456789abcdefghijkmnopqrstuvwxyzABCDEFGHJKLMNPQRSTUVWXYZ"

  let default = bitcoin

  let all_in_alphabet ?(ignore_case = false) alphabet string =
    let ok = Array.make 256 false in
    String.iter
      (fun x ->
        if ignore_case then ok.(Char.code x) <- true
        else (
          ok.(Char.code (Char.lowercase_ascii x)) <- true ;
          ok.(Char.code (Char.uppercase_ascii x)) <- true))
      alphabet.encode ;
    let res = ref true in
    for i = 0 to String.length string - 1 do
      res := !res && ok.(Char.code string.[i])
    done ;
    !res

  let pp ppf {encode; _} = Format.fprintf ppf "%s" encode
end

let count_trailing_char s c =
  let len = String.length s in
  let rec loop i =
    if i < 0 then len else if s.[i] <> c then len - i - 1 else loop (i - 1)
  in
  loop (len - 1)

let count_leading_char s c =
  let len = String.length s in
  let rec loop i =
    if i = len then len else if s.[i] <> c then i else loop (i + 1)
  in
  loop 0

let of_char ?(alphabet = Alphabet.default) x =
  let pos = alphabet.decode.[int_of_char x] in
  match pos with '\255' -> None | _ -> Some (int_of_char pos)

let to_char ?(alphabet = Alphabet.default) x = alphabet.encode.[x]

let raw_encode ?(alphabet = Alphabet.default) s =
  let len = String.length s in
  let s = String.init len (fun i -> s.[len - i - 1]) in
  let zero = alphabet.encode.[0] in
  let zeros = count_trailing_char s '\000' in
  let res_len = ((len * 8) + 4) / 5 in
  let res = Bytes.make res_len '\000' in
  let s = Z.of_bits s in
  let rec loop s i =
    if s = Z.zero then i
    else
      let s, r = Z.div_rem s zbase in
      Bytes.set res i (to_char ~alphabet (Z.to_int r)) ;
      loop s (i - 1)
  in
  let i = loop s (res_len - 1) in
  let ress = Bytes.sub_string res (i + 1) (res_len - i - 1) in
  String.make zeros zero ^ ress

let raw_decode_unbounded ~alphabet s =
  let open Tezos_lwt_result_stdlib.Lwtreslib.Bare.Monad.Option_syntax in
  let slen = String.length s in
  let rec decode acc index =
    if index >= slen then return acc
    else
      match of_char ~alphabet s.[index] with
      | Some i ->
          let acc = Z.(add (of_int i) (mul acc zbase)) in
          (decode [@ocaml.tailcall]) acc (index + 1)
      | _ -> fail
  in
  let* res = decode Z.zero 0 in
  let res = Z.to_bits res in
  let res_tzeros = count_trailing_char res '\000' in
  let len = String.length res - res_tzeros in
  let zeros = count_leading_char s alphabet.encode.[0] in
  let v =
    String.make zeros '\000' ^ String.init len (fun i -> res.[len - i - 1])
  in
  return v

(* Upper bound, with headroom above the longest Base58Check encoding the shell
   registers ("mdesk", the encrypted ML-DSA-44 secret key, 5332 characters), on
   the length of an input accepted by the decoders. [raw_decode] is quadratic in
   its input length, so decoding is bounded to this value unconditionally, and
   [register_encoding] refuses any encoding that would exceed it. *)
let encoded_max_length = 8192

(* Internal helper: rejects inputs longer than [min max_size encoded_max_length]
   (or [encoded_max_length] when [max_size] is [None]) before decoding. Used by
   {!simple_decode} and {!Make.decode} to apply a tighter, per-encoding bound.
   The public {!raw_decode}/{!safe_decode} always bound to the generic
   [encoded_max_length]; no caller ever needed a tighter external bound, so they
   do not expose a [max_size] argument. *)
let raw_decode_bounded ?(alphabet = Alphabet.default) ~max_size s =
  let max_size =
    match max_size with
    | Some m -> min m encoded_max_length
    | None -> encoded_max_length
  in
  if String.length s > max_size then None else raw_decode_unbounded ~alphabet s

let raw_decode ?alphabet s = raw_decode_bounded ?alphabet ~max_size:None s

let checksum_length = 4

let checksum s =
  let hash = Hacl.Hash.SHA256.(digest (digest (Bytes.of_string s))) in
  Bytes.sub_string hash 0 checksum_length

(* Append a 4-bytes cryptographic checksum before encoding string s *)
let safe_encode ?alphabet s = raw_encode ?alphabet (s ^ checksum s)

let checked decoded =
  let open Tezos_lwt_result_stdlib.Lwtreslib.Bare.Monad.Option_syntax in
  let* s = decoded in
  let len = String.length s in
  if len < checksum_length then fail
  else
    (* only if the string is long enough to extract a checksum do we check it *)
    let msg = String.sub s 0 (len - checksum_length) in
    let msg_hash = String.sub s (len - checksum_length) checksum_length in
    if msg_hash <> checksum msg then fail else return msg

let safe_decode_bounded ?alphabet ~max_size s =
  checked (raw_decode_bounded ?alphabet ~max_size s)

let safe_decode ?alphabet s = safe_decode_bounded ?alphabet ~max_size:None s

type data = ..

type 'a encoding = {
  prefix : string;
  length : int;
  encoded_prefix : string;
  encoded_length : int;
  to_raw : 'a -> string;
  of_raw : string -> 'a option;
  wrap : 'a -> data;
  multipart : multipart option;
}

(* A multipart encoding appends its checksum to [prefix ^ to_raw v], splits
   the result into chunks of [chunk_length] bytes (the last one possibly
   shorter), Base58Check-encodes each chunk separately and joins them with
   [multipart_separator]. Only the first chunk carries the version prefix, so
   the text starts with the usual human-readable prefix. The checksum of the
   whole value binds the chunks together: the checksum of a chunk does not
   cover its position. Decoding is linear in the total length (each chunk is
   quadratic only in [chunk_length]), which keeps very long values (e.g.
   post-quantum signatures) out of the quadratic decoder and below
   [encoded_max_length] per chunk. *)
and multipart = {
  chunk_sizes : int list;
      (** Raw size of each chunk, including the prefix and the checksum of the
          value. *)
  chunk_max_encoded_lengths : int list;
}

let multipart_separator = '.'

(* The chunks of a multipart encoding are separated by
   [multipart_separator]: an alphabet containing it would make the split
   ambiguous. *)
let alphabet_allows_multipart = function
  | None -> true
  | Some {Alphabet.encode; _} ->
      not (String.contains encode multipart_separator)

let prefix {prefix; _} = prefix

let split_chunks sizes s =
  let rec go offset acc = function
    | [] -> List.rev acc
    | size :: sizes ->
        go (offset + size) (String.sub s offset size :: acc) sizes
  in
  go 0 [] sizes

(* The number of parts, then the prefix of the first chunk, are checked
   before the other chunks are decoded: a text which is not of this encoding
   costs at most the decoding of one chunk. *)
let decode_multipart ?alphabet ~prefix
    {chunk_sizes; chunk_max_encoded_lengths; _} s =
  let open Tezos_lwt_result_stdlib.Lwtreslib.Bare.Monad.Option_syntax in
  let rec go acc parts sizes bounds =
    match (parts, sizes, bounds) with
    | [], [], [] -> checked (return (String.concat "" (List.rev acc)))
    | part :: parts, size :: sizes, bound :: bounds ->
        let* chunk =
          safe_decode_bounded ?alphabet ~max_size:(Some bound) part
        in
        let is_first = match acc with [] -> true | _ :: _ -> false in
        if String.length chunk <> size then fail
        else if is_first && not (TzString.has_prefix ~prefix chunk) then fail
        else go (chunk :: acc) parts sizes bounds
    | _ -> fail
  in
  let separators =
    String.fold_left
      (fun n c -> if Char.equal c multipart_separator then n + 1 else n)
      0
      s
  in
  if List.compare_length_with chunk_sizes (separators + 1) <> 0 then fail
  else
    go
      []
      (String.split_on_char multipart_separator s)
      chunk_sizes
      chunk_max_encoded_lengths

let simple_decode ?alphabet {prefix; of_raw; encoded_length; multipart; _} s =
  let open Tezos_lwt_result_stdlib.Lwtreslib.Bare.Monad.Option_syntax in
  (* A valid input for this specific encoding is never longer than
     [encoded_length] characters (exactly that long for single-part
     encodings, see [make_encoded_prefix]); reject anything longer upfront
     rather than relying only on the generic [encoded_max_length] cap, so
     callers that decode a single known encoding fail fast on oversized
     garbage. *)
  let* s =
    match multipart with
    | None -> safe_decode_bounded ?alphabet ~max_size:(Some encoded_length) s
    | Some multipart ->
        if
          String.length s > encoded_length
          || not (alphabet_allows_multipart alphabet)
        then fail
        else decode_multipart ?alphabet ~prefix multipart s
  in
  let* s = TzString.remove_prefix ~prefix s in
  of_raw s

let simple_encode ?alphabet {prefix; to_raw; multipart; _} d =
  let raw = prefix ^ to_raw d in
  match multipart with
  | None -> safe_encode ?alphabet raw
  | Some {chunk_sizes; _} ->
      if not (alphabet_allows_multipart alphabet) then
        invalid_arg
          "Base58.simple_encode: the alphabet of a multipart encoding cannot \
           contain the chunk separator '.'" ;
      String.concat
        (String.make 1 multipart_separator)
        (List.map
           (safe_encode ?alphabet)
           (split_chunks chunk_sizes (raw ^ checksum raw)))

type registered_encoding = Encoding : 'a encoding -> registered_encoding

(* A registered multipart encoding: its raw prefix, raw length and chunk
   length, which identify it, the encoded prefix of its first chunk, the
   encoded length of its first chunk and its total encoded length. *)
type multipart_prefix = {
  raw_prefix : string;
  raw_length : int;
  chunk_length : int;
  first_chunk_prefix : string;
  first_chunk_length : int;
  text_length : int;
}

module MakeEncodings (E : sig
  val encodings : registered_encoding list

  val multipart_prefixes : multipart_prefix list
end) =
struct
  let encodings = ref E.encodings

  (* The multipart encodings are not in [encodings] (see
     [register_multipart_encoding]), but their prefixes must not be
     ambiguous either. *)
  let multipart_prefixes = ref E.multipart_prefixes

  let fail_if_ambiguous ~caller ~prefix ~length (s, l) =
    if
      length = l
      && (TzString.remove_prefix ~prefix:s prefix <> None
         || TzString.remove_prefix ~prefix s <> None)
    then
      Format.ksprintf
        invalid_arg
        "Base58.%s: duplicate prefix: %S, %S."
        caller
        s
        prefix

  (* [prefix] and [length] are encoded: they are compared with the encoded
     prefix and length of the registered encodings, except those with the
     same raw prefix and raw length, which are not ambiguous but the same
     encoding registered again, possibly for another type: the generic
     signatures (prefix ["sig"]), and their placeholders (raw prefix
     ["\255\255"]), registered by each version of [Signature] for its own
     type, or the hashes and keys which the protocols register again in the
     encodings of their environment (e.g. ["B"], ["tz4"], ["sr1"]). *)
  let check_ambiguous_prefix ~raw_prefix ~raw_length prefix length encodings =
    List.iter
      (fun (Encoding
              {
                prefix = p;
                length = l0;
                encoded_prefix = s;
                encoded_length = l;
                _;
              })
         ->
        if not (String.equal p raw_prefix && l0 = raw_length) then
          fail_if_ambiguous ~caller:"register_encoding" ~prefix ~length (s, l))
      encodings

  (* The prefix [prefix] of an encoding whose texts are [length] characters
     long (at most) must not be ambiguous with that of a multipart encoding.
     Only the length of its first chunk is exact: a single-part text cannot
     be taken for it. Its total length is an upper bound, and the separator
     already tells its texts from single-part ones: that comparison only
     keeps the human-readable prefixes apart. Those for which [is_same]
     holds are skipped. *)
  let check_ambiguous_multipart_prefix ~caller ?(is_same = fun _ -> false)
      prefix length =
    List.iter
      (fun ({first_chunk_prefix = s; first_chunk_length; text_length; _} as m)
         ->
        if not (is_same m) then (
          fail_if_ambiguous ~caller ~prefix ~length (s, first_chunk_length) ;
          fail_if_ambiguous ~caller ~prefix ~length (s, text_length)))
      !multipart_prefixes

  let make_encoded_prefix prefix len =
    let zeros = safe_encode (prefix ^ String.make len '\000')
    and ones = safe_encode (prefix ^ String.make len '\255') in
    let len = String.length zeros in
    if String.length ones <> len then
      Format.ksprintf
        invalid_arg
        "Base58.registered_encoding: variable length encoding." ;
    let rec loop i =
      if i = len then len else if zeros.[i] = ones.[i] then loop (i + 1) else i
    in
    let len = loop 0 in
    if len = 0 then invalid_arg "Base58.register_encoding: not a unique prefix." ;
    (String.sub zeros 0 len, String.length zeros)

  let register_encoding ~prefix ~length ~to_raw ~of_raw ~wrap =
    let to_raw x =
      let s = to_raw x in
      assert (String.length s = length) ;
      s
    in
    let of_raw s =
      (* [s] comes from decoding untrusted input: a checksum-valid string
         with the right binary prefix but a payload of the wrong length must
         be rejected, not crash. The decode length bounds do not prevent
         this: an undersized payload yields a text shorter than
         [encoded_length], and the generic [decode] only bounds the text to
         [max_encoded_size ()]. *)
      if String.length s <> length then None else of_raw s
    in
    let encoded_prefix, encoded_length = make_encoded_prefix prefix length in
    if encoded_length > encoded_max_length then
      Format.ksprintf
        invalid_arg
        "Base58.register_encoding: encoded length %d of prefix %S exceeds the \
         maximum %d"
        encoded_length
        encoded_prefix
        encoded_max_length ;
    check_ambiguous_prefix
      ~raw_prefix:prefix
      ~raw_length:length
      encoded_prefix
      encoded_length
      !encodings ;
    check_ambiguous_multipart_prefix
      ~caller:"register_encoding"
      encoded_prefix
      encoded_length ;
    let encoding =
      {
        prefix;
        length;
        encoded_prefix;
        encoded_length;
        to_raw;
        of_raw;
        wrap;
        multipart = None;
      }
    in
    encodings := Encoding encoding :: !encodings ;
    encoding

  let register_multipart_encoding ~prefix ~chunk_length ~length ~to_raw ~of_raw
      ~wrap =
    let total = String.length prefix + length in
    if chunk_length <= String.length prefix || total <= chunk_length then
      invalid_arg
        "Base58.register_multipart_encoding: the value must span several \
         chunks, and the first chunk must extend past the prefix." ;
    let to_raw x =
      let s = to_raw x in
      assert (String.length s = length) ;
      s
    in
    let of_raw s = if String.length s <> length then None else of_raw s in
    let chunk_sizes =
      let rec go remaining acc =
        if remaining <= 0 then List.rev acc
        else
          let size = min chunk_length remaining in
          go (remaining - size) (size :: acc)
      in
      go (total + checksum_length) []
    in
    (* The first chunk starts with the version prefix, which pins its encoded
       length and its human-readable prefix; the other chunks are bounded by
       the encoding of their maximal value. *)
    let encoded_prefix, first_encoded_length =
      make_encoded_prefix prefix (chunk_length - String.length prefix)
    in
    let chunk_max_encoded_lengths =
      match chunk_sizes with
      | [] -> []
      | _first :: others ->
          first_encoded_length
          :: List.map
               (fun size ->
                 String.length (safe_encode (String.make size '\255')))
               others
    in
    List.iter
      (fun l ->
        if l > encoded_max_length then
          invalid_arg
            "Base58.register_multipart_encoding: chunk_length is too large.")
      chunk_max_encoded_lengths ;
    let encoded_length =
      List.fold_left ( + ) 0 chunk_max_encoded_lengths
      + List.length chunk_sizes - 1
    in
    (* As for [register_encoding]: its prefix must not be ambiguous with
       that of another encoding of the same (first chunk or total) encoded
       length, except the same multipart encoding registered again (same raw
       prefix, raw length and chunk length). A single-part encoding is never
       the same encoding. *)
    let caller = "register_multipart_encoding" in
    let is_same m =
      String.equal m.raw_prefix prefix
      && m.raw_length = length
      && m.chunk_length = chunk_length
    in
    List.iter
      (fun length ->
        List.iter
          (fun (Encoding {encoded_prefix = s; encoded_length = l; _}) ->
            fail_if_ambiguous ~caller ~prefix:encoded_prefix ~length (s, l))
          !encodings ;
        check_ambiguous_multipart_prefix ~caller ~is_same encoded_prefix length)
      [first_encoded_length; encoded_length] ;
    multipart_prefixes :=
      {
        raw_prefix = prefix;
        raw_length = length;
        chunk_length;
        first_chunk_prefix = encoded_prefix;
        first_chunk_length = first_encoded_length;
        text_length = encoded_length;
      }
      :: !multipart_prefixes ;
    (* Multipart encodings are not added to [encodings]: they are only
       decoded through [simple_decode], so they neither extend the generic
       [decode] nor raise [max_encoded_size]. *)
    {
      prefix;
      length;
      encoded_prefix;
      encoded_length;
      to_raw;
      of_raw;
      wrap;
      multipart = Some {chunk_sizes; chunk_max_encoded_lengths};
    }

  let check_encoded_prefix enc p l =
    if enc.encoded_prefix <> p then
      Format.kasprintf
        Stdlib.failwith
        "Unexpected prefix %s (expected %s)"
        p
        enc.encoded_prefix ;
    if enc.encoded_length <> l then
      Format.kasprintf
        Stdlib.failwith
        "Unexpected encoded length %d for %s (expected %d)"
        l
        p
        enc.encoded_length

  let max_encoded_size () =
    List.fold_left
      (fun acc (Encoding {encoded_length; _}) ->
        if encoded_length > acc then encoded_length else acc)
      0
      !encodings

  let decode ?alphabet s =
    let open Tezos_lwt_result_stdlib.Lwtreslib.Bare.Monad.Option_syntax in
    (* No single registered encoding is known ahead of time here (unlike
       [simple_decode], which is handed one specific encoding), but no
       valid decode of *any* currently-registered encoding can exceed
       [max_encoded_size ()] either -- so bounding to it, instead of only
       the much looser global [encoded_max_length], never rejects a valid
       input, while still rejecting oversized garbage before the checksum
       and per-encoding [of_raw] checks below ever run. *)
    let* s =
      safe_decode_bounded ?alphabet ~max_size:(Some (max_encoded_size ())) s
    in
    List.find_map
      (fun (Encoding {prefix; of_raw; wrap; _}) ->
        let* msg = TzString.remove_prefix ~prefix s in
        let+ v = of_raw msg in
        wrap v)
      !encodings
end

type 'a resolver =
  | Resolver : {
      encoding : 'h encoding;
      resolver : 'a -> string -> 'h list Lwt.t;
    }
      -> 'a resolver

module MakeResolvers (R : sig
  type context
end) =
struct
  let resolvers = ref []

  let register_resolver (type a) (encoding : a encoding)
      (resolver : R.context -> string -> a list Lwt.t) =
    (* The completion decodes the request as a single Base58 number: it
       cannot complete the chunks of a multipart encoding. *)
    if Option.is_some encoding.multipart then
      invalid_arg
        "Base58.register_resolver: multipart encodings cannot be completed" ;
    resolvers := Resolver {encoding; resolver} :: !resolvers

  let partial_decode ?(alphabet = Alphabet.default) request len =
    let zero = alphabet.encode.[0] in
    let last = alphabet.encode.[base - 1] in
    let n = String.length request in
    let min = raw_decode ~alphabet (request ^ String.make (len - n) zero) in
    let max = raw_decode ~alphabet (request ^ String.make (len - n) last) in
    match (min, max) with
    | Some min, Some max ->
        let prefix_len = TzString.common_prefix min max in
        Some (String.sub min 0 prefix_len)
    | _ -> None

  let complete ?alphabet context request =
    let rec find s = function
      | [] -> Lwt.return_nil
      | Resolver {encoding; resolver} :: resolvers -> (
          if not (TzString.has_prefix ~prefix:encoding.encoded_prefix s) then
            find s resolvers
          else
            match partial_decode ?alphabet request encoding.encoded_length with
            | None -> find s resolvers
            | Some prefix ->
                let len = String.length prefix in
                let ignored = String.length encoding.prefix in
                let msg =
                  if len <= ignored then ""
                  else (
                    assert (String.sub prefix 0 ignored = encoding.prefix) ;
                    String.sub prefix ignored (len - ignored))
                in
                let+ msgs = resolver context msg in
                List.filter_map
                  (fun msg ->
                    let res = simple_encode encoding ?alphabet msg in
                    TzString.remove_prefix ~prefix:request res
                    |> Option.map (fun _ -> res))
                  msgs)
    in
    find request !resolvers
end

include MakeEncodings (struct
  let encodings = []

  let multipart_prefixes = []
end)

include MakeResolvers (struct
  type context = unit
end)

let register_resolver enc f = register_resolver enc (fun () s -> f s)

let complete ?alphabet s = complete ?alphabet () s

module Make (C : sig
  type context
end) =
struct
  include MakeEncodings (struct
    let encodings = !encodings

    let multipart_prefixes = !multipart_prefixes
  end)

  include MakeResolvers (struct
    type context = C.context
  end)
end

module Internal_for_tests = struct
  let iter_encodings f =
    List.iter
      (fun (Encoding {prefix; length; encoded_length; _}) ->
        f ~prefix ~length ~encoded_length)
      !encodings
end

module Prefix = struct
  (* These encoded prefixes are computed using scripts/base58_prefix.py
     $ ./scripts/base58_prefix.py tz1 20
     36 434591 [6L, 161L, 159L]
     $ dune utop src/lib_crypto
     utop # Tezos_crypto.Base58.make_encoded_prefix "\006\161\159" 20 ;;
     - : string * int = ("tz1", 36)
  *)

  (* 32 *)
  let block_hash = "\001\052" (* B(51) *)

  let operation_hash = "\005\116" (* o(51) *)

  let operation_list_hash = "\133\233" (* Lo(52) *)

  let operation_list_list_hash = "\029\159\109" (* LLo(53) *)

  let protocol_hash = "\002\170" (* P(51) *)

  let context_hash = "\079\199" (* Co(52) *)

  let block_metadata_hash = "\234\249" (* bm(52) *)

  let operation_metadata_hash = "\005\183" (* r(51) *)

  let operation_metadata_list_hash = "\134\039" (* Lr(52) *)

  let operation_metadata_list_list_hash = "\029\159\182" (* LLr(53) *)

  (* 20 *)
  let ed25519_public_key_hash = "\006\161\159" (* tz1(36) *)

  let secp256k1_public_key_hash = "\006\161\161" (* tz2(36) *)

  let p256_public_key_hash = "\006\161\164" (* tz3(36) *)

  let bls12_381_public_key_hash = "\006\161\166" (* tz4(36) *)

  let mldsa44_public_key_hash = "\006\161\169" (* tz5(36) *)

  let tza_account_hash = "\006\161\241" (* tza(36) *)

  let smart_rollup_address = "\006\124\117" (* sr1(36) *)

  (* 16 *)
  let cryptobox_public_key_hash = "\153\103" (* id(30) *)

  (* 32 *)
  let ed25519_seed = "\013\015\058\007" (* edsk(54) *)

  let ed25519_public_key = "\013\015\037\217" (* edpk(54) *)

  let secp256k1_secret_key = "\017\162\224\201" (* spsk(54) *)

  let p256_secret_key = "\016\081\238\189" (* p2sk(54) *)

  let smart_rollup_commitment = "\017\165\134\138" (* src1(54) *)

  let smart_rollup_state = "\017\165\235\240" (* srs1(54) *)

  let smart_rollup_inbox = "\003\255\138\145\110" (* srib1(55) *)

  let smart_rollup_merkelized_payload = "\003\255\138\145\140" (* srib2(55) *)

  (* 56 *)
  let ed25519_encrypted_seed = "\007\090\060\179\041" (* edesk(88) *)

  let secp256k1_encrypted_secret_key = "\009\237\241\174\150" (* spesk(88) *)

  let p256_encrypted_secret_key = "\009\048\057\115\171" (* p2esk(88) *)

  (* 60 *)
  let secp256k1_encrypted_scalar = "\001\131\036\086\248" (* seesk(93) *)

  (* 33 *)
  let secp256k1_public_key = "\003\254\226\086" (* sppk(55) *)

  let p256_public_key = "\003\178\139\127" (* p2pk(55) *)

  let secp256k1_scalar = "\038\248\136" (* SSp(53) *)

  let secp256k1_element = "\005\092\000" (* GSp(54) *)

  (* 64 *)
  let ed25519_secret_key = "\043\246\078\007" (* edsk(98) *)

  let ed25519_signature = "\009\245\205\134\018" (* edsig(99) *)

  let secp256k1_signature = "\013\115\101\019\063" (* spsig1(99) *)

  let p256_signature = "\054\240\044\052" (* p2sig(98) *)

  let generic_signature = "\004\130\043" (* sig(96) *)

  (* 4 *)
  let chain_id = "\087\082\000" (* Net(15) *)

  (* 169 *)
  let sapling_spending_key = "\011\237\020\092" (* sask(241) *)

  (* 43 *)
  let sapling_address = "\018\071\040\223" (* zet1(69) *)

  (* 96 *)
  let generic_aggregate_signature = "\002\075\234\101" (* asig(141) *)

  (* 96 *)
  let bls12_381_signature = "\040\171\064\207" (* BLsig(142) *)

  (* 48 *)
  let bls12_381_public_key = "\006\149\135\204" (* BLpk(76) *)

  (* 32 *)
  let bls12_381_secret_key = "\003\150\192\040" (* BLsk(54) *)

  (* 56 *)
  let bls12_381_encrypted_secret_key = "\002\005\030\053\025" (* BLesk(88) *)

  (* 48 *)
  let slot_header = "\002\116\180" (* sh(74) *)

  (* 1312 *)
  let mldsa44_public_key = "\013\007\237\067" (* mdpk(1802) *)

  (* 3872 *)
  let mldsa44_secret_key = "\009\057\116\057" (* mdsk(5298) *)

  (* 3896 *)
  let mldsa44_encrypted_secret_key = "\005\049\133\039\172" (* mdesk(5332) *)

  (* 2420 *)
  let mldsa44_signature = "\001\156\045\210\003" (* mdsig(3316) *)

  (* BLS48-581. Same MinPk arrangement as BLS12-381: public keys in
     G1, signatures in G2 -- but over a degree-48 extension, so a public key is
     73 bytes and a signature 584 bytes instead of 48 and 96.

     Prefixes derived with scripts/b58_prefix/b58_prefix.py. Secret keys are 65
     bytes, as the group order has 518 bits. *)
  let bls48_581_public_key_hash = "\006\161\174" (* tz7(36) *)

  (* 73 *)
  let bls48_581_public_key = "\003\162\016\082" (* B8pk(110) *)

  (* 65 *)
  let bls48_581_secret_key = "\002\174\177\115" (* B8sk(99) *)

  (* 89 *)
  let bls48_581_encrypted_secret_key = "\001\130\128\114\036" (* B8esk(133) *)

  (* 584 *)
  let bls48_581_signature = "\001\129\089\184\154" (* B8sig(809) *)

  (* SLH-DSA-SHA2-128s (FIPS 205) *)
  let slhdsa_public_key_hash = "\006\161\171" (* tz6(36) *)

  (* 32 *)
  let slhdsa_public_key = "\008\203\035\064" (* SLpk(54) *)

  (* 64 *)
  let slhdsa_secret_key = "\130\168\237" (* SLsk(97) *)

  (* 88 *)
  let slhdsa_encrypted_secret_key = "\073\142\210\003" (* SLesk(131) *)

  (* 7856, multipart: version bytes for the first 1024-byte chunk, i.e. a
     1019-byte payload. *)
  let slhdsa_signature = "\002\239\024\075\137" (* SLsig *)
end
