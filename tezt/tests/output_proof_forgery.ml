(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Functori <contact@functori.com>              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Smart rollup / output proof verification
   Invocation:   dune exec tezt/tests/main.exe -- --file output_proof_forgery.ml
   Subject:      A forged smart-rollup output proof, built with the Irmin
                 stable-inode proof-poisoning bypass, must be rejected by L1.
                 On vulnerable code the forged proof is accepted and an
                 attacker-chosen outbox transaction fires (fund theft); this
                 test fails in that case.

   The forged proof is produced by [Tezt_output_proof_forger]
   ([tezt/output_proof_forger/]). *)

(* The echo kernel the forger uses to rebuild the genesis PVM state must be the
   exact boot sector originated on chain, otherwise the forged proof's start
   state would not match the genesis commitment. The canonical in-repo echo
   kernel is used for both. *)
let echo_kernel_base =
  "src/proto_alpha/lib_protocol/test/integration/wasm_kernel"

let echo_kernel_path = project_root // echo_kernel_base // "echo.wasm"

(* A contract that accepts [unit] at its default entrypoint: the destination of
   the attacker-chosen outbox transaction. *)
let target_script =
  "{ parameter unit; storage unit; code { CDR; NIL operation; PAIR } }"

let to_hex (s : string) : string =
  String.concat
    ""
    (List.init (String.length s) (fun i ->
         Printf.sprintf "%02x" (Char.code s.[i])))

(* Pure base58check decoder (no bignum): KT1 addresses contain no leading '1',
   so the decoded value has no leading zero bytes. *)
let base58_decode (s : string) : string =
  let alphabet = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz" in
  let idx c =
    match String.index_opt alphabet c with
    | Some i -> i
    | None -> Test.fail "base58_decode: invalid character %c" c
  in
  let n = String.length s in
  let b = Bytes.make n '\000' in
  String.iter
    (fun c ->
      let carry = ref (idx c) in
      for j = n - 1 downto 0 do
        let x = (Char.code (Bytes.get b j) * 58) + !carry in
        Bytes.set b j (Char.chr (x land 0xff)) ;
        carry := x lsr 8
      done ;
      if !carry <> 0 then Test.fail "base58_decode: overflow")
    s ;
  let start = ref 0 in
  while !start < n && Bytes.get b !start = '\000' do
    incr start
  done ;
  Bytes.sub_string b !start (n - !start)

(* 20-byte originated-contract hash of a KT1 address. *)
let kt1_hash_bytes (kt1 : string) : string =
  let decoded = base58_decode kt1 in
  (* 3-byte KT1 prefix + 20-byte hash + 4-byte checksum. *)
  if String.length decoded <> 27 then
    Test.fail
      "kt1_hash_bytes: unexpected decoded length %d for %s"
      (String.length decoded)
      kt1 ;
  String.sub decoded 3 20

(* Serialised outbox message: an atomic batch with a single transaction calling
   [target]'s %default entrypoint with [Unit]. *)
let outbox_message ~target =
  "\x00\x00\x00\x00\x23\x03\x0b\x01" ^ kt1_hash_bytes target
  ^ "\x00\x00\x00\x00\x07default"

let test_forged_output_proof_rejected protocol =
  let* _node, client = Sc_rollup_helpers.setup_l1 protocol in
  (* Destination of the forged outbox transaction. *)
  let* target =
    Client.originate_contract
      ~alias:"target"
      ~amount:Tez.zero
      ~src:Constant.bootstrap2.alias
      ~prg:target_script
      ~init:"Unit"
      ~burn_cap:(Tez.of_int 1)
      client
  in
  let* () = Client.bake_for_and_wait client in
  (* Rollup running the echo kernel: its genesis commitment state is exactly the
     boot sector, which the forger reconstructs. *)
  let boot_sector = Sc_rollup_helpers.read_kernel "echo" in
  let* sc_rollup =
    Sc_rollup_helpers.originate_sc_rollup
      ~kind:"wasm_2_0_0"
      ~parameters_ty:"bytes"
      ~boot_sector
      ~src:Constant.bootstrap1.alias
      client
  in
  (* A few blocks so the origination level is well past the forged outbox
     level. *)
  let* () = repeat 4 (fun () -> Client.bake_for_and_wait client) in
  let* genesis_info =
    Client.RPC.call client
    @@ RPC.get_chain_block_context_smart_rollups_smart_rollup_genesis_info
         sc_rollup
  in
  let genesis_commitment =
    JSON.(genesis_info |-> "commitment_hash" |> as_string)
  in
  Log.info "rollup %s, genesis commitment %s" sc_rollup genesis_commitment ;
  (* Forge an output proof claiming an outbox message at (level 2, index 0) that
     the kernel never emitted, starting from the genesis commitment state. *)
  let* proof =
    Tezt_output_proof_forger.forge
      ~kernel:(read_file echo_kernel_path)
      ~message:(outbox_message ~target)
  in
  let proof_hex = "0x" ^ to_hex proof in
  (* Submit the forged proof against the (cemented) genesis commitment. *)
  let process =
    (Client.Sc_rollup.execute_outbox_message
       ~rollup:sc_rollup
       ~src:Constant.bootstrap1.alias
       ~commitment_hash:genesis_commitment
       ~proof:proof_hex
       ~burn_cap:(Tez.of_int 5)
       client)
      .value
  in
  let* status = Process.wait process in
  match status with
  | Unix.WEXITED 0 ->
      Test.fail
        "Forged output proof ACCEPTED by L1 - an attacker-chosen outbox \
         transaction to %s would fire (fund theft)."
        target
  | _ ->
      Log.info "forged output proof rejected by L1 as expected" ;
      unit

let register ~protocols =
  (* The forged proof is rejected by proto 026's block-validation plugin
     ([well_formed_tree_proof]); the forger's genesis constants target 026. *)
  let protocols = List.filter (fun p -> Protocol.number p = 026) protocols in
  if protocols <> [] then
    Protocol.register_test
      ~__FILE__
      ~title:"Smart rollup: forged output proof is rejected"
      ~tags:["sc_rollup"; "outbox"; "proof"; "forgery"; "security"]
      test_forged_output_proof_rejected
      protocols
