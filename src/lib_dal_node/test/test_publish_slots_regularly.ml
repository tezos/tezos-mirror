(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Trilitech <contact@trili.tech>               *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Dal node publish-slots-regularly option
   Invocation:   dune exec src/lib_dal_node/test/main.exe \
                  -- --file test_publish_slots_regularly.ml
   Subject:      The publishing account of the test publication of slots
                 may differ from the account of its secret key (a stateful
                 account whose default key is that secret key): it is
                 accepted by the command line and the configuration file,
                 and optional in both.
*)

let () =
  Test.register
    ~__FILE__
    ~title:"publish-slots-regularly: optional publishing account"
    ~tags:["dal"; "configuration"; "publish_slots_regularly"]
  @@ fun () ->
  let _pkh, _pk, sk = Signature.generate_key () in
  let source, _, _ = Signature.generate_key () in
  let sk_b58 = Signature.Secret_key.to_b58check sk in
  let parse s =
    match Cli.Term.publish_slots_regularly_arg.parse s with
    | Ok v -> v
    | Error m -> Test.fail "could not parse %S: %s" s m
  in
  let check_source ~expected s =
    let v = parse s in
    if not (Option.equal Signature.Public_key_hash.equal v.source expected) then
      Test.fail "unexpected publishing account in %S" s
  in
  check_source ~expected:None (Format.sprintf "2-3-%s" sk_b58) ;
  (* Invalid arguments are errors, not exceptions. *)
  List.iter
    (fun s ->
      match Cli.Term.publish_slots_regularly_arg.parse s with
      | Error _ -> ()
      | Ok _ -> Test.fail "%S was accepted" s
      | exception exn -> Test.fail "%S raised %s" s (Printexc.to_string exn))
    [
      Format.sprintf "x-3-%s" sk_b58;
      "2-3-notakey";
      Format.sprintf "2-x-%s" sk_b58;
      Format.sprintf "0-3-%s" sk_b58;
      Format.sprintf "65536-3-%s" sk_b58;
      Format.sprintf "2-65536-%s" sk_b58;
      Format.sprintf "2-3-%s-notanaddress" sk_b58;
    ] ;
  check_source
    ~expected:(Some source)
    (Format.asprintf "2-3-%s-%a" sk_b58 Signature.Public_key_hash.pp source) ;
  let roundtrip (v : Configuration_file.publish_slots_regularly) =
    let json =
      Data_encoding.Json.construct
        Configuration_file.publish_slots_regularly_encoding
        v
    in
    let v' =
      Data_encoding.Json.destruct
        Configuration_file.publish_slots_regularly_encoding
        json
    in
    if
      not
        (Option.equal Signature.Public_key_hash.equal v.source v'.source
        && v.frequency = v'.frequency
        && v.slot_index = v'.slot_index)
    then Test.fail "publish_slots_regularly does not round-trip"
  in
  roundtrip {frequency = 2; slot_index = 3; secret_key = sk; source = None} ;
  (* The configuration file rejects a frequency of 0 (slots are published
     every [frequency] blocks). *)
  let json =
    Data_encoding.Json.construct
      Configuration_file.publish_slots_regularly_encoding
      {frequency = 2; slot_index = 3; secret_key = sk; source = None}
  in
  let json =
    match json with
    | `O fields ->
        `O
          (List.map
             (function
               | "frequency", _ -> ("frequency", `Float 0.) | field -> field)
             fields)
    | _ -> Test.fail "unexpected encoding of publish_slots_regularly"
  in
  (match
     Data_encoding.Json.destruct
       Configuration_file.publish_slots_regularly_encoding
       json
   with
  | exception _ -> ()
  | _ -> Test.fail "a frequency of 0 was accepted in the configuration file") ;
  roundtrip
    {frequency = 2; slot_index = 3; secret_key = sk; source = Some source} ;
  unit
