(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(* The rescue key of a stateful account is the key named [rescue_key] of
   its keyring. *)
let find ctxt account =
  let open Lwt_result_syntax in
  let+ _ctxt, keyring = Contract_manager_storage.read_keyring ctxt account in
  match keyring with
  | None -> None
  | Some (keys, _) ->
      List.assoc_opt ~equal:String.equal Authenticator_repr.rescue_key_name keys
