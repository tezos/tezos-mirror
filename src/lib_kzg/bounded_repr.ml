(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

let decode_string buf pos_ref =
  let len = Repr.Binary.Varint.decode buf pos_ref in
  let pos = !pos_ref in
  if len < 0 || len > String.length buf - pos then
    invalid_arg "Bounded_repr: length prefix exceeds the remaining input" ;
  pos_ref := pos + len ;
  String.sub buf pos len

let string =
  Repr.like
    ~bin:
      ( Repr.unstage (Repr.encode_bin Repr.string),
        decode_string,
        Repr.Size.t Repr.string )
    Repr.string

let bytes =
  Repr.like
    ~bin:
      ( Repr.unstage (Repr.encode_bin Repr.bytes),
        (fun buf pos_ref -> Bytes.unsafe_of_string (decode_string buf pos_ref)),
        Repr.Size.t Repr.bytes )
    Repr.bytes
