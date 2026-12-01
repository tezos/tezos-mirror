(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs <contact@nomadic-labs.com>                *)
(* Copyright (c) 2025 Functori <contact@functori.com>                        *)
(*                                                                           *)
(*****************************************************************************)

type t = Shanghai | Cancun | Prague | Osaka | Amsterdam

let to_string = function
  | Shanghai -> "shanghai"
  | Cancun -> "cancun"
  | Prague -> "prague"
  | Osaka -> "osaka"
  | Amsterdam -> "amsterdam"

let to_solidity_evm_version = function
  | Shanghai -> "shanghai"
  | Cancun -> "cancun"
  | Prague -> "prague"
  (* solc 0.8.30 does not know Amsterdam yet. *)
  | Osaka | Amsterdam -> "osaka"

let number = function
  | Shanghai -> 0
  | Cancun -> 1
  | Prague -> 2
  | Osaka -> 3
  | Amsterdam -> 4

let compare a b = number a - number b

let ( < ) a b = compare a b < 0

let ( >= ) a b = compare a b >= 0

let max a b = if a >= b then a else b

let is_pre_cancun a = a < Cancun
