(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Protocol (Signature_policy)
    Invocation:   dune exec src/proto_027_PsVienna/lib_protocol/test/unit/main.exe \
                  -- --file test_signature_policy.ml
    Subject:      The roles of accounts: a tza account plays none of the
                  roles of [Signature_policy.account_role], and pkh-backed
                  accounts (tz1 to tz4) play all of them.
*)

open Protocol

let roles =
  Signature_policy.
    [Smart_rollup_account; Dal_publisher; Zk_rollup_account; Clst_holder]

(* Does not compile when a role is added: add it to [roles] too. *)
let (_ : Signature_policy.account_role -> unit) = function
  | Smart_rollup_account | Dal_publisher | Zk_rollup_account | Clst_holder -> ()

let tza =
  match
    Implicit_account_repr.of_b58check_opt
      (Environment.Account_hash.to_b58check
         (Environment.Account_hash.hash_tza [Bytes.of_string "policy"]))
  with
  | Some tza -> tza
  | None -> Stdlib.failwith "a tza address is an implicit account"

let pkhs =
  List.map
    (fun algo ->
      let pkh, _, _ = Signature.generate_key ~algo () in
      pkh)
    Signature.[Ed25519; Secp256k1; P256; Bls]

let is_forbidden ~account ~role = function
  | Error
      [
        Environment.Ecoproto_error
          (Signature_policy.Forbidden_tza_account {account = a; role = r});
      ] ->
      Implicit_account_repr.equal a account
      && String.equal
           (Signature_policy.account_role_name r)
           (Signature_policy.account_role_name role)
  | _ -> false

let test_tza_refused () =
  let open Lwt_result_syntax in
  List.iter_es
    (fun role ->
      let name = Signature_policy.account_role_name role in
      let* () =
        Assert.equal_bool
          ~loc:(__LOC__ ^ name)
          (Signature_policy.account_allowed tza role)
          false
      in
      let* () =
        Assert.equal_bool
          ~loc:(__LOC__ ^ name)
          (is_forbidden
             ~account:tza
             ~role
             (Environment.wrap_tzresult
                (Signature_policy.check_account tza role)))
          true
      in
      Assert.equal_bool
        ~loc:(__LOC__ ^ name)
        (is_forbidden
           ~account:tza
           ~role
           (Environment.wrap_tzresult
              (Signature_policy.key_hash_of_account tza role)))
        true)
    roles

let test_pkh_allowed () =
  let open Lwt_result_syntax in
  List.iter_es
    (fun role ->
      List.iter_es
        (fun pkh ->
          let account = Implicit_account_repr.of_pkh pkh in
          let loc =
            Format.asprintf
              "%s (%s, %a)"
              __LOC__
              (Signature_policy.account_role_name role)
              Signature.Public_key_hash.pp
              pkh
          in
          let* () =
            Assert.equal_bool
              ~loc
              (Signature_policy.account_allowed account role)
              true
          in
          let*? () =
            Environment.wrap_tzresult
              (Signature_policy.check_account account role)
          in
          let*? key_hash =
            Environment.wrap_tzresult
              (Signature_policy.key_hash_of_account account role)
          in
          Assert.equal_bool
            ~loc
            (Signature.Public_key_hash.equal key_hash pkh)
            true)
        pkhs)
    roles

let tests =
  [
    Tztest.tztest "tza accounts play no role" `Quick test_tza_refused;
    Tztest.tztest "tz1 to tz4 accounts play every role" `Quick test_pkh_allowed;
  ]

let () =
  Alcotest_lwt.run ~__FILE__ Protocol.name [("Signature_policy", tests)]
  |> Lwt_main.run
