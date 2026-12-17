(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs, <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

type t = CLST | Keyring | Upgrader

type with_storage = {kind : t; storage : Script_repr.lazy_expr}

module CLST_contract = struct
  let token_metadata_id0 =
    let open Micheline in
    let open Michelson_v1_primitives in
    let elt key value =
      Prim
        ( dummy_location,
          D_Elt,
          [String (dummy_location, key); Bytes (dummy_location, value)],
          [] )
    in
    Prim
      ( dummy_location,
        D_Elt,
        [
          Int (dummy_location, Z.zero);
          Prim
            ( dummy_location,
              D_Pair,
              [
                Int (dummy_location, Z.zero);
                Seq
                  ( dummy_location,
                    [
                      elt "decimals" (Bytes.of_string "6");
                      elt "name" (Bytes.of_string "Staked Tez");
                      elt "symbol" (Bytes.of_string "sTez");
                      elt "tokenKind" (Bytes.of_string "fungible");
                    ] );
              ],
              [] );
        ],
        [] )

  let initial_storage =
    Micheline.(
      Prim
        ( dummy_location,
          Michelson_v1_primitives.D_Pair,
          [
            Seq (dummy_location, []);
            Prim
              ( dummy_location,
                Michelson_v1_primitives.D_Pair,
                [
                  Int (dummy_location, Z.zero);
                  Prim
                    ( dummy_location,
                      Michelson_v1_primitives.D_Pair,
                      [
                        Seq (dummy_location, []);
                        Seq (dummy_location, [token_metadata_id0]);
                      ],
                      [] );
                ],
                [] );
          ],
          [] ))
    |> Micheline.strip_locations |> Script_repr.lazy_expr

  let with_initial_storage = {kind = CLST; storage = initial_storage}
end

module Upgrader_contract = struct
  let contract_hash =
    Contract_hash.of_b58check_exn "KT1UpgradeToStatefuLAccountNow2YZN5k"

  let with_initial_storage =
    {
      kind = Upgrader;
      storage =
        Script_repr.lazy_expr
          (Micheline.strip_locations
             (Micheline.Prim
                ( Micheline.dummy_location,
                  Michelson_v1_primitives.D_Unit,
                  [],
                  [] )));
    }
end

let encoding : t Data_encoding.t =
  let open Data_encoding in
  union
    [
      case
        (Tag 2)
        ~title:"upgrader"
        (* Distinct in JSON (the JSON decoder of [unit], for sTEZ, accepts
           any value: the cases with a constant are tried first); the same
           binary encoding, the tag alone. *)
        (constant "upgrader")
        (function Upgrader -> Some () | CLST | Keyring -> None)
        (fun () -> Upgrader);
      case
        (Tag 1)
        ~title:"keyring"
        (* Distinct in JSON as well (tried before sTEZ, whose JSON form
           [{}] is released and unchanged). *)
        (constant "keyring")
        (function Keyring -> Some () | CLST | Upgrader -> None)
        (fun () -> Keyring);
      case
        (Tag 0)
        ~title:"sTEZ"
        unit
        (function CLST -> Some () | Keyring | Upgrader -> None)
        (fun () -> CLST);
    ]

let with_storage_encoding =
  Data_encoding.(
    conv
      (fun {kind; storage} -> (kind, storage))
      (fun (kind, storage) -> {kind; storage})
      (obj2
         (req "kind" encoding)
         (req "storage" Script_repr.lazy_expr_encoding)))

let to_string = function
  | CLST -> "sTEZ"
  | Keyring -> "keyring"
  | Upgrader -> "upgrader"

let of_string = function
  | "sTEZ" -> Ok CLST
  | "keyring" -> Ok Keyring
  | "upgrader" -> Ok Upgrader
  | s -> Error (Format.sprintf "Unknown native contract kind %S" s)

let rpc_arg =
  RPC_arg.make
    ~descr:"A native contract kind"
    ~name:"kind"
    ~construct:to_string
    ~destruct:of_string
    ()

let equal k1 k2 =
  match (k1, k2) with
  | CLST, CLST | Keyring, Keyring | Upgrader, Upgrader -> true
  | (CLST | Keyring | Upgrader), _ -> false
