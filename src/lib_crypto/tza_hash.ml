(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs, <contact@nomadic-labs.com>     *)
(*                                                                           *)
(*****************************************************************************)

include
  Blake2B.Make
    (Base58)
    (struct
      let name = "Tza_hash"

      let title = "A tza account identifier"

      let b58check_prefix = Base58.Prefix.tza_account_hash

      let size = Some 20
    end)

let () = Base58.check_encoded_prefix b58check_encoding "tza" 36
