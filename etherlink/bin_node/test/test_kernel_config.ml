(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Bin_evm_node
    Invocation:   cd etherlink/bin_node/test/ ;
                  dune exec ./test_kernel_config.exe
    Subject:      Encoding of the installer configuration entries read by
                  the kernel. *)

open Evm_node_lib_dev
open Evm_node_lib_dev_tezlink

(* The kernel reads the EVM version as the 4 little-endian bytes of a [u32]. *)
let test_evm_version_encoding () =
  let storage_version = 65 in
  Lwt_main.run
  @@ List.iter_es
       (fun (evm_version, expected) ->
         let open Lwt_result_syntax in
         let output = Temp.file "installer_config.yaml" in
         let* () =
           Kernel_config.make
             ~storage_version
             ~eth_bootstrap_balance:Z.zero
             ~tez_bootstrap_balance:Tezos_types.Tez.zero
             ~evm_version
             ~output
             ()
         in
         let*? instrs =
           Octez_smart_rollup.Installer_config.parse_yaml (read_file output)
         in
         let values =
           List.filter_map
             (fun (Octez_smart_rollup.Installer_config.Set {value; to_}) ->
               if String.equal to_ "/evm/world_state/evm_version" then
                 Some value
               else None)
             instrs
         in
         Check.(
           (values = [expected])
             (list string)
             ~error_msg:"expected evm_version entries %R, got %L") ;
         return_unit)
       Kernel_config.
         [
           (Shanghai, "\000\000\000\000");
           (Cancun, "\001\000\000\000");
           (Prague, "\002\000\000\000");
           (Osaka, "\003\000\000\000");
           (Amsterdam, "\004\000\000\000");
         ]
  |> function
  | Ok () -> ()
  | Error err -> Test.fail "%a" pp_print_trace err

let test_evm_version_decoding () =
  let le n = Bytes.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 0xff)) in
  let pp ppf v =
    Format.pp_print_string
      ppf
      Kernel_config.(
        match v with
        | Shanghai -> "Shanghai"
        | Cancun -> "Cancun"
        | Prague -> "Prague"
        | Osaka -> "Osaka"
        | Amsterdam -> "Amsterdam")
  in
  let check ~name bytes expected =
    Check.(
      (Durable_storage.decode_evm_version bytes = expected)
        (equalable pp Stdlib.( = ))
        ~error_msg:(name ^ ": expected %R, got %L"))
  in
  Kernel_config.
    [
      ("shanghai", le 0, Shanghai);
      ("cancun", le 1, Cancun);
      ("prague", le 2, Prague);
      ("osaka", le 3, Osaka);
      ("amsterdam", le 4, Amsterdam);
      ("unknown value", le 5, Osaka);
      ("large value", Bytes.of_string "\000\000\000\128", Osaka);
      ("empty", Bytes.empty, Osaka);
      ("short", Bytes.of_string "\004", Osaka);
      ("long", Bytes.of_string "\004\000\000\000\000", Osaka);
    ]
  |> List.iter (fun (name, bytes, expected) -> check ~name bytes expected)

let tests =
  [
    ( "kernel_config",
      [
        ("evm_version encoding", `Quick, test_evm_version_encoding);
        ("evm_version decoding", `Quick, test_evm_version_decoding);
      ] );
  ]

let () = Alcotest.run ~__FILE__ "kernel_config" tests

let () = Test.run ()
