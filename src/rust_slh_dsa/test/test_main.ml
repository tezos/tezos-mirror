(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    SLH-DSA bindings
    Invocation:   dune exec src/rust_slh_dsa/test/main.exe
    Subject:      Bindings of the RustCrypto slh-dsa crate
*)

let tests =
  [
    ( "Bindings",
      [
        ("Sizes and names", `Quick, Test_bindings.test_sizes);
        ("Key generation", `Quick, Test_bindings.test_keygen);
        ("Sign and verify", `Quick, Test_bindings.test_sign_verify);
        ( "Runtime lock released while signing",
          `Quick,
          Test_bindings.test_sign_releases_runtime_lock );
        ("Invalid inputs", `Quick, Test_bindings.test_invalid_inputs);
        ("ACVP keyGen", `Quick, Test_bindings.test_acvp_keygen);
        ("ACVP sigGen", `Quick, Test_bindings.test_acvp_siggen);
      ] );
  ]

let () = Alcotest.run ~__FILE__ "SLH-DSA" tests
