(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)
(*                                                                           *)
(*****************************************************************************)

(** Testing
    -------
    Component:    Bin_evm_node / observer shadow kernel
    Invocation:   dune exec etherlink/tezt/tests/main.exe -- \
                    --file shadow_kernel.ml
    Subject:      An observer started with [--shadow-kernel] also applies each
                  blueprint with the shadow kernel, on the same pre-state, and
                  reports in its metrics the blocks on which the shadow kernel
                  diverges from the kernel of the node.
*)

open Test_helpers

(* Reads a metric of [evm_node], [None] if it is not (yet) exported. *)
let metric evm_node name =
  let* body =
    Runnable.run
    @@ Curl.get_raw
         ~name:("curl#" ^ Evm_node.name evm_node)
         (Evm_node.endpoint evm_node ^ "/metrics")
  in
  let re = rex (sf "^%s ([0-9.]+)$" (Re.Str.quote name)) in
  List.find_map
    (fun line -> line =~* re |> Option.map float_of_string)
    (String.split_on_char '\n' body)
  |> return

(* Waits until the observer has compared [level] with the shadow kernel (or
   skipped it, which the tests prevent by producing few blocks). *)
let wait_for_shadow_comparison observer ~level =
  let name = "octez_evm_node_shadow_compared_level" in
  let rec loop attempts =
    let* compared = metric observer name in
    match compared with
    | Some compared when compared >= float_of_int level -> unit
    | _ when attempts = 0 ->
        Test.fail "the shadow kernel did not compare the level %d in time" level
    | _ ->
        let* () = Lwt_unix.sleep 0.5 in
        loop (attempts - 1)
  in
  loop 240

(* The blocks are empty: what is compared is the block itself (and, if it
   differs, the receipts of its transactions, of which there are none here). *)
let produce_blocks {sandbox; observer} ~nb_blocks =
  let open Rpc.Syntax in
  let* () =
    Lwt_list.iter_s
      (fun level ->
        let*@ (_ : int) = Rpc.produce_block sandbox in
        Evm_node.wait_for_blueprint_applied observer level)
      (List.init nb_blocks (fun i -> i + 1))
  in
  wait_for_shadow_comparison observer ~level:nb_blocks

let shadow_arguments ?(compare_state_root = false) ~shadow_kernel () =
  ["--shadow-kernel"; Uses.path shadow_kernel]
  @ if compare_state_root then ["--shadow-compare-state-root"] else []

let register_shadow_test ~title ~tags ?compare_state_root ~sequencer_kernel
    ~shadow_kernel body =
  register_sandbox_with_observer
    ~__FILE__
    ~kernel:sequencer_kernel
    ~title
    ~tags:("shadow" :: "observer" :: tags)
    ~extra_uses:[shadow_kernel]
    ~observer_extra_arguments:
      (shadow_arguments ?compare_state_root ~shadow_kernel)
    body

(* The genesis block, applied when the observer starts, is compared as the
   blocks produced afterwards are. *)
let compared_blocks ~nb_blocks = nb_blocks + 1

let check_diverged_blocks observer ~expected =
  let* diverged_blocks =
    let* value = metric observer "octez_evm_node_shadow_diverged_blocks" in
    return (Option.value ~default:nan value)
  in
  Check.(
    (diverged_blocks = float_of_int expected)
      float
      ~error_msg:"Expected %R diverged blocks in the metrics, got %L") ;
  unit

(* Number of differences reported for each level on which the shadow kernel
   diverged, as logged by [observer]. *)
let record_divergences observer =
  let divergences = ref [] in
  Evm_node.on_event observer (fun {name; value; _} ->
      if name = "shadow_kernel_diverged.v0" then
        divergences :=
          ( int_of_string JSON.(value |-> "level" |> as_string),
            JSON.(value |-> "rows" |> as_int) )
          :: !divergences) ;
  fun ~level -> List.assoc_opt level !divergences

let nb_blocks = 3

let test_same_kernel_does_not_diverge () =
  register_shadow_test
    ~title:"Shadow kernel: the same kernel never diverges"
    ~tags:["same_kernel"]
    ~sequencer_kernel:Kernel.Latest
    ~shadow_kernel:(Kernel.to_uses Kernel.Latest)
  @@ fun setup ->
  let* () = produce_blocks setup ~nb_blocks in
  check_diverged_blocks setup.observer ~expected:0

(* The sink kernel does nothing, hence produces no block: the shadow
   execution fails on each blueprint, which is reported, whereas the node
   applies the blueprints as usual. *)
let test_shadow_kernel_without_block () =
  register_shadow_test
    ~title:"Shadow kernel: a kernel producing no block is reported"
    ~tags:["failure"]
    ~sequencer_kernel:Kernel.Latest
    ~shadow_kernel:Constant.WASM.sink
  @@ fun setup ->
  let* () = produce_blocks setup ~nb_blocks in
  check_diverged_blocks setup.observer ~expected:(compared_blocks ~nb_blocks)

(* The diverging kernel is the latest one with two changes in each EVM block:
   an extra data field, and a state root with its bits flipped. Executing the
   same blueprints, it produces valid blocks that differ on every level: by
   their extra data, and by their state roots when they are compared. *)
let test_different_kernels_diverge ~compare_state_root =
  register_shadow_test
    ~title:
      (sf
         "Shadow kernel: different kernel versions are reported (state root %s)"
         (if compare_state_root then "compared" else "ignored"))
    ~tags:
      [
        "different_kernels";
        (if compare_state_root then "state_root" else "no_state_root");
      ]
    ~compare_state_root
    ~sequencer_kernel:Kernel.Latest
    ~shadow_kernel:Constant.WASM.diverging
  @@ fun setup ->
  let divergence = record_divergences setup.observer in
  let* () = produce_blocks setup ~nb_blocks in
  Check.(
    (divergence ~level:nb_blocks = Some (if compare_state_root then 2 else 1))
      (option int)
      ~error_msg:"Expected %R differences on the last level, got %L") ;
  check_diverged_blocks setup.observer ~expected:(compared_blocks ~nb_blocks)

(* With the preconfirmation stream, the observer assembles its blocks from the
   transactions it already executed instead of applying their blueprint: there
   is nothing to compare the shadow kernel with. *)
let test_shadow_kernel_refused_with_preconfirmations () =
  let shadow_kernel = Kernel.to_uses Kernel.Latest in
  register_shadow_test
    ~title:"Shadow kernel: refused with the preconfirmation stream"
    ~tags:["preconfirmation"]
    ~sequencer_kernel:Kernel.Latest
    ~shadow_kernel
  @@ fun {observer; _} ->
  let* () = Evm_node.terminate observer in
  let* () =
    Evm_node.Config_file.update
      observer
      (Evm_node.patch_config_with_experimental_feature
         ~preconfirmation_stream_enabled:true
         ())
  in
  Process.check_error
    ~msg:(rex "cannot be used with the preconfirmation stream")
    (Evm_node.spawn_run
       ~extra_arguments:(shadow_arguments ~shadow_kernel ())
       observer)

let () =
  test_same_kernel_does_not_diverge () ;
  test_shadow_kernel_without_block () ;
  test_different_kernels_diverge ~compare_state_root:false ;
  test_different_kernels_diverge ~compare_state_root:true ;
  test_shadow_kernel_refused_with_preconfirmations ()
