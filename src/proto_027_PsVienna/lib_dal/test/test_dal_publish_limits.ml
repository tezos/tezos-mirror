(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:  Dal_node Dal_publish_limits
    Invocation: dune exec src/proto_027_PsVienna/lib_dal/test/main.exe \
                  -- --file test_dal_publish_limits.ml
    Subject:    The fee and gas limit of the commitments published by the
                DAL node for a stateful account cover the mempool minimal
                fees and the signature check of the key of any scheme.
*)

open Protocol
open Alpha_context

(* Default minimal fees of the mempool, in mutez: 100 mutez, plus 1 mutez
   per byte and 0.1 mutez per gas unit. *)
let mempool_minimal_fee ~size ~gas = 100 + size + ((gas + 9) / 10)

let to_int_gas g = Z.to_int (Gas.Arith.integral_to_z g)

let publish_operation ~source ~fee ~gas_limit =
  Manager_operation
    {
      source;
      fee;
      counter = Manager_counter.Internal_for_tests.of_int 1;
      operation =
        Dal_publish_commitment
          {
            slot_index = Dal.Slot_index.zero;
            commitment = Dal.Slot.Commitment.zero;
            commitment_proof = Dal.Slot.Commitment_proof.zero;
          };
      gas_limit;
      storage_limit = Z.of_int 100;
    }

let stateful_limits_cover algo () =
  let open Lwt_result_syntax in
  let _pkh, pk, sk = Tezos_crypto.Signature.V_latest.generate_key ~algo () in
  let*? pk = Signature.Of_V_latest.get_public_key pk in
  let*? sk = Signature.Of_V_latest.get_secret_key sk in
  let source = Implicit_account_repr.of_pkh (Signature.Public_key.hash pk) in
  let branch = Block_hash.zero in
  let authenticator_hash = Bytes.make Authenticator_repr.Hash.size '\000' in
  let unsigned_size =
    Data_encoding.Binary.length
      Operation.unsigned_encoding
      ( {branch},
        Contents_list
          (Single
             (publish_operation
                ~source
                ~fee:Dal_publish_limits.plain_fee
                ~gas_limit:Dal_publish_limits.plain_gas_limit)) )
  in
  let fee, gas_limit =
    Dal_publish_limits.stateful
      ~public_key:pk
      ~authenticator_hash
      ~unsigned_size
  in
  let signature =
    Signature.sign
      ~watermark:Signature.Generic_operation
      sk
      (Bytes.of_string "signed bytes")
  in
  let operation : packed_operation =
    {
      shell = {branch};
      protocol_data =
        Operation_data
          {
            contents = Single (publish_operation ~source ~fee ~gas_limit);
            signature =
              Some
                (For_auth
                   {
                     authenticator_hash;
                     key_name = Authenticator_repr.default_key_name;
                     signature;
                   });
          };
    }
  in
  let size = Data_encoding.Binary.length Operation.encoding operation in
  let gas = to_int_gas gas_limit in
  let fee = Int64.to_int (Tez.to_mutez fee) in
  let minimal_fee = mempool_minimal_fee ~size ~gas in
  let* () =
    fail_unless
      (fee >= minimal_fee)
      (error_of_fmt
         "fee %d mutez below the mempool minimum %d (%d bytes, %d gas)"
         fee
         minimal_fee
         size
         gas)
  in
  let check_gas =
    (Saturation_repr.to_int
       (Michelson_v1_gas.Cost_of.Interpreter.check_signature_on_algo
          (Michelson_v1_gas.Cost_of.Interpreter.algo_of_public_key pk)
          size)
    + 999)
    / 1000
  in
  let plain_gas = to_int_gas Dal_publish_limits.plain_gas_limit in
  fail_unless
    (gas >= plain_gas + check_gas)
    (error_of_fmt
       "gas limit %d does not cover the signature check (%d) on top of the \
        plain limit (%d)"
       gas
       check_gas
       plain_gas)

let tests =
  List.map
    (fun (name, algo) ->
      Tztest.tztest
        (Format.sprintf
           "the limits of a stateful account with a %s key cover its operation"
           name)
        `Quick
        (stateful_limits_cover algo))
    Tezos_crypto.Signature.
      [
        ("Ed25519", Ed25519);
        ("Secp256k1", Secp256k1);
        ("P256", P256);
        ("BLS", Bls);
        ("ML-DSA-44", Mldsa44);
      ]

let () =
  Alcotest_lwt.run
    ~__FILE__
    Protocol.name
    [Test_helpers.Unit_test.spec "Dal_publish_limits" tests]
  |> Lwt_main.run
