(*****************************************************************************)
(*                                                                           *)
(* MIT License                                                               *)
(* Copyright (c) 2022 Nomadic Labs <contact@nomadic-labs.com>                *)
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

module External
    (MP :
      Plonk.Main_protocol.S with type public_inputs = Plompiler.S.t array list) =
struct
  module H = Plonk_test.Helpers.Make (MP)

  let test_encodings ~zero_knowledge () =
    let open Plonk.Circuit in
    let open Plonk_test.Cases in
    let module Main = H.Singleton in
    let {circuit; witness; _} = General.non_zero_values in
    let pp_prover, pp_verifier =
      Main.setup ~zero_knowledge circuit ~srs:Plonk_test.Helpers.srs
    in
    let inputs = [H.make_secret pp_prover circuit.input_com_sizes witness] in
    let verifier_inputs =
      Main.to_verifier_inputs pp_prover (Kzg.SMap.singleton "" inputs)
      |> Kzg.SMap.choose |> snd
    in
    let b_pp_verifier =
      Data_encoding.Binary.to_bytes_exn
        Main.verifier_public_parameters_encoding
        pp_verifier
    in
    let pp_verifier' =
      Data_encoding.Binary.of_bytes_exn
        Main.verifier_public_parameters_encoding
        b_pp_verifier
    in
    let proof = Main.prove pp_prover ~inputs in
    let b_proof = Data_encoding.Binary.to_bytes_exn Main.proof_encoding proof in
    let proof' =
      Data_encoding.Binary.of_bytes_exn Main.proof_encoding b_proof
    in
    assert (Main.verify pp_verifier' ~inputs:verifier_inputs proof') ;
    (* Json *)
    let b_pp_verifier =
      Data_encoding.Json.construct
        Main.verifier_public_parameters_encoding
        pp_verifier
    in
    let _pp_verifier' =
      Data_encoding.Json.destruct
        Main.verifier_public_parameters_encoding
        b_pp_verifier
    in
    let proof = Main.prove pp_prover ~inputs in
    let b_proof = Data_encoding.Json.construct Main.proof_encoding proof in
    let proof' = Data_encoding.Json.destruct Main.proof_encoding b_proof in
    assert (Main.verify pp_verifier ~inputs:verifier_inputs proof')

  (* [verifier_public_parameters_encoding] decodes a single [Data_encoding.bytes]
     blob through Repr's binary decoder. Repr reads a length-prefixed [bytes]
     field with [Bytes.create len] before checking the remaining input, and its
     [of_bin_string] only turns [Invalid_argument] into an error, so
     [Out_of_memory] propagates; [Data_encoding] in turn re-raises it past
     [of_bytes_opt]. A tiny input with an oversized length prefix thus drives an
     unbounded allocation that escapes the decoder the shell uses to parse
     operations.

     For every offset of a valid blob, the test replaces the rest of the blob
     with an oversized LEB128 length, so that every length-prefixed field
     (strings, bytes, map keys, lists) is hit, and checks that [of_bytes_opt]
     never raises. *)
  let test_oversized_length_prefix ~zero_knowledge () =
    let open Plonk_test.Cases in
    let module Main = H.Singleton in
    let {circuit; _} = General.non_zero_values in
    let _pp_prover, pp_verifier =
      Main.setup ~zero_knowledge circuit ~srs:Plonk_test.Helpers.srs
    in
    let repr = Main.verifier_public_parameters_t in
    let enc = Main.verifier_public_parameters_encoding in
    let blob = Plompiler.Utils.to_bytes repr pp_verifier in
    let leb128 v =
      let b = Buffer.create 10 in
      let rec aux v =
        if v < 128 then Buffer.add_char b (Char.chr v)
        else (
          Buffer.add_char b (Char.chr (0x80 lor (v land 0x7f))) ;
          aux (v lsr 7))
      in
      aux v ;
      Buffer.to_bytes b
    in
    (* 2^48 bytes is above the 47-bit user address space of common 64-bit
       platforms, so the allocation is refused immediately whatever the
       overcommit policy, and below [Sys.max_string_length], so [Bytes.create]
       attempts it instead of raising [Invalid_argument]. *)
    let huge = leb128 (1 lsl 48) in
    let frame b = Data_encoding.Binary.to_bytes_exn Data_encoding.bytes b in
    if Option.is_none (Data_encoding.Binary.of_bytes_opt enc (frame blob)) then
      Alcotest.fail "failed to decode valid verifier public parameters" ;
    for p = 0 to Bytes.length blob - 1 do
      let framed = frame (Bytes.cat (Bytes.sub blob 0 p) huge) in
      match Data_encoding.Binary.of_bytes_opt enc framed with
      | _ -> ()
      | exception e ->
          Alcotest.failf
            "of_bytes_opt raised %s on a %d-byte input (length prefix at \
             offset %d)"
            (Printexc.to_string e)
            (Bytes.length framed)
            p
    done

  let tests_quick pc_name =
    let open Plonk_test in
    let aggregated_cases =
      let open Cases.General in
      let open Cases.Unit_tests_for_each_selector in
      let ql = linear_selector_test 0 in
      let qr = linear_selector_test 1 in
      let qlg = next_linear_selector_test 0 in
      let qrg = next_linear_selector_test 1 in
      let qog = next_linear_selector_test 2 in
      [
        [zero_values; non_zero_values];
        [zero_values; zero_values];
        [ql; qr; qlg; qrg; qog; qm];
      ]
      @ Cases.Lookup.
          [
            [qplookup; lookup_zero_values];
            [lookup_non_zero_values; lookup_no_public_inputs];
            [lookup_wrong_arith_values; lookup_wrong_arith_values];
            [qplookup_two_tables; qplookup_two_tables];
          ]
    in
    List.map
      (fun case ->
        Cases.
          ( case.name,
            H.run_test_case {case with name = pc_name ^ "." ^ case.name} ))
      (Cases.list @ Cases.Lookup.list)
    @ List.map (H.test_aggregated_cases ~prefix:pc_name) aggregated_cases
    @ [
        ("test_encodings", test_encodings);
        ("test_oversized_length_prefix", test_oversized_length_prefix);
      ]

  let tests_slow pc_name =
    let open Plonk_test in
    List.map
      (fun case ->
        let case = Cases.{case with name = pc_name ^ "." ^ case.name} in
        (Cases.(case.name), H.run_test_case case))
      Cases.list_slow

  let several_circuits_one_input ~zero_knowledge () =
    let open Plonk_test.Cases in
    let qc = Unit_tests_for_each_selector.qc in
    let ql = Unit_tests_for_each_selector.linear_selector_test 0 in
    let circuits =
      Kzg.SMap.of_list [(qc.name, (qc.circuit, 1)); (ql.name, (ql.circuit, 1))]
    in
    let inputs = Kzg.SMap.singleton qc.name [qc.witness] in
    H.test_circuits
      ~name:"several_circuits_one_input"
      ~zero_knowledge
      circuits
      inputs
end

module External_Kzg = External (Plonk.Main_protocol)
module PP_Pack =
  Aggregation.Polynomial_protocol.Make_aggregation
    (Aggregation.Polynomial_commitment)
    (Plonk.Main_protocol.Input_commitment)
module External_Kzg_pack = External (Plonk.Main_protocol.Make (PP_Pack))

(* Valid public parameters only carry [X] and [GX] evaluation points, so the
     sweep above never reaches the string of a [Custom] one, which an attacker
     can still write. *)
let test_oversized_eval_point_label ~zero_knowledge:_ () =
  let open Plonk.Identities.Identities in
  (* Constructor tag 2 ([Custom]) followed by a 2^48-byte label length. *)
  let input = "\x02\x80\x80\x80\x80\x80\x80\x40" in
  match Repr.(unstage (of_bin_string eval_point_t)) input with
  | Ok _ -> Alcotest.fail "decoded an oversized eval point label"
  | Error _ -> ()
  | exception e -> Alcotest.failf "decoding raised %s" (Printexc.to_string e)

let tests =
  let quick =
    let tests_kzg = External_Kzg.tests_quick "KZG" in
    let tests_kzg_pack = External_Kzg_pack.tests_quick "KZG_Pack" in
    List.map
      (fun (n, f) -> Alcotest.test_case n `Quick (f ~zero_knowledge:false))
      (tests_kzg @ tests_kzg_pack
      @ [
          ("Subset of proofs (KZG)", External_Kzg.several_circuits_one_input);
          ( "Subset of proofs (Pack)",
            External_Kzg_pack.several_circuits_one_input );
          ("test_oversized_eval_point_label", test_oversized_eval_point_label);
        ])
  in
  let slow =
    let tests_kzg = External_Kzg.tests_slow "KZG" in
    let tests_kzg_pack = External_Kzg_pack.tests_slow "KZG_Pack" in
    List.map
      (fun (n, f) ->
        Alcotest.
          [
            test_case n `Slow (f ~zero_knowledge:false);
            test_case (n ^ " zk") `Slow (f ~zero_knowledge:true);
          ])
      (tests_kzg @ tests_kzg_pack)
    |> List.flatten
  in
  quick @ slow
