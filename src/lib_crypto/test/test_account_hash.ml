(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Crypto
    Invocation:   dune exec src/lib_crypto/test/main.exe \
                  -- --file test_account_hash.ml
    Subject:      Account_hash: the pkh|tza account-identifier sum.
                  Checks b58check and binary-encoding roundtrips for
                  both classes, binary compatibility of the pkh class
                  with [Signature.Public_key_hash.encoding], the
                  storage-path roundtrip, and the class predicates. *)

module Account_hash = Hashed.Account_hash

let pkh_account = Account_hash.Forbidden.of_pkh Signature.Public_key_hash.zero

let tza_account =
  Account_hash.hash_tza [Bytes.of_string "template"; Bytes.of_string "salt"]

let test_b58_roundtrip () =
  let check account =
    let b58 = Account_hash.to_b58check account in
    match Account_hash.of_b58check_opt b58 with
    | Some account' ->
        if not (Account_hash.equal account account') then
          Alcotest.failf "b58 roundtrip mismatch for %s" b58
    | None -> Alcotest.failf "of_b58check_opt failed for %s" b58
  in
  check pkh_account ;
  check tza_account

let test_tza_b58_shape () =
  let b58 = Account_hash.to_b58check tza_account in
  if not (String.length b58 = 36) then
    Alcotest.failf "expected a 36-character tza address, got %S" b58 ;
  if not (String.sub b58 0 3 = "tza") then
    Alcotest.failf "expected a \"tza\" prefix, got %S" b58

let test_binary_roundtrip () =
  let check account =
    let bytes =
      Data_encoding.Binary.to_bytes_exn Account_hash.encoding account
    in
    let account' =
      Data_encoding.Binary.of_bytes_exn Account_hash.encoding bytes
    in
    if not (Account_hash.equal account account') then
      Alcotest.failf
        "binary roundtrip mismatch for %s"
        (Account_hash.to_b58check account)
  in
  check pkh_account ;
  check tza_account

(* The binary form of a pkh-backed account hash must be byte-identical to
   the bare public key hash it wraps: the manager-op [source] field and
   several storage values reuse this encoding, and pre-existing pkh
   serializations must keep decoding. *)
let test_pkh_binary_compat () =
  let pkh = Signature.Public_key_hash.zero in
  let as_pkh =
    Data_encoding.Binary.to_bytes_exn Signature.Public_key_hash.encoding pkh
  in
  let as_account =
    Data_encoding.Binary.to_bytes_exn
      Account_hash.encoding
      (Account_hash.Forbidden.of_pkh pkh)
  in
  if not (Bytes.equal as_pkh as_account) then
    Alcotest.failf
      "pkh-backed account hash is not binary-compatible with the bare pkh \
       encoding (%a vs %a)"
      Hex.pp
      (Hex.of_bytes as_pkh)
      Hex.pp
      (Hex.of_bytes as_account)

let test_path_roundtrip () =
  let check account =
    let path = Account_hash.Path.to_path account [] in
    if List.compare_length_with path Account_hash.Path.path_length <> 0 then
      Alcotest.failf
        "path length mismatch for %s"
        (Account_hash.to_b58check account) ;
    match Account_hash.Path.of_path path with
    | Some account' ->
        if not (Account_hash.equal account account') then
          Alcotest.failf
            "path roundtrip mismatch for %s"
            (Account_hash.to_b58check account)
    | None ->
        Alcotest.failf
          "of_path failed for %s"
          (Account_hash.to_b58check account)
  in
  check pkh_account ;
  check tza_account

let test_class_predicates () =
  if Account_hash.is_tza pkh_account then
    Alcotest.fail "is_tza must be false on a pkh-backed account hash" ;
  if not (Account_hash.is_tza tza_account) then
    Alcotest.fail "is_tza must be true on a tza account hash" ;
  if Account_hash.is_tz5 tza_account then
    Alcotest.fail "is_tz5 must be false on a tza account hash"

let test_forbidden_to_pkh_partial () =
  (match Account_hash.Forbidden.to_pkh pkh_account with
  | pkh ->
      if
        not (Signature.Public_key_hash.equal pkh Signature.Public_key_hash.zero)
      then Alcotest.fail "Forbidden.to_pkh must roundtrip with of_pkh") ;
  match Account_hash.Forbidden.to_pkh tza_account with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "Forbidden.to_pkh must raise on a tza account hash"

let tests =
  [
    ( "AccountHash",
      [
        ("b58 roundtrip (pkh and tza)", `Quick, test_b58_roundtrip);
        ("tza b58 shape", `Quick, test_tza_b58_shape);
        ("binary roundtrip (pkh and tza)", `Quick, test_binary_roundtrip);
        ("pkh binary compatibility", `Quick, test_pkh_binary_compat);
        ("storage-path roundtrip (pkh and tza)", `Quick, test_path_roundtrip);
        ("class predicates", `Quick, test_class_predicates);
        ("Forbidden.to_pkh partiality", `Quick, test_forbidden_to_pkh_partial);
      ] );
  ]
