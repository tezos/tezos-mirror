(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(* This file defines jobs that were migrated to Cacio,
   but which are not yet part of a component.

   As such, the jobs are defined in the [Shared] component,
   and are added to the [scheduled_extended_test] pipeline. *)

module CI = Cacio.Shared

let job_check_lift_limits_patch =
  CI.job
    "oc.check_lift_limits_patch"
    ~__POS__
    ~stage:Test
    ~description:
      "Check that src/bin_tps_evaluation/lift_limits.patch still applies."
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~only_if:
      (Cacio.Condition.changes
         [
           "src/bin_tps_evaluation/lift_limits.patch";
           "src/proto_alpha/lib_protocol/main.ml";
         ])
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        (* Check that the patch only modifies the src/proto_alpha/lib_protocol. *)
        "[ $(git apply --numstat src/bin_tps_evaluation/lift_limits.patch | \
         cut -f3) = \"src/proto_alpha/lib_protocol/main.ml\" ]";
        "git apply src/bin_tps_evaluation/lift_limits.patch";
        "scripts/ci/dune.sh build @src/proto_alpha/lib_protocol/check";
      ]

let job_python_check =
  CI.job
    "oc.python_check"
    ~__POS__
    ~stage:Test
    ~description:
      "Run Python checks (environment in sync. with the image, lint, \
       typecheck)."
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~only_if:
      (Cacio.Condition.changes ["poetry.lock"; "pyproject.toml"; "**/*.py"])
    ~script:
      [
        "./scripts/ci/take_ownership.sh";
        ". ./scripts/version.sh";
        Tezos_ci.Python.activate_venv;
        "./scripts/ci/lint_misc_python_check.sh";
      ]

let job_integration_compiler_rejections =
  CI.job
    "oc.integration:compiler-rejections"
    ~__POS__
    ~stage:Test
    ~description:"Run the tests defined under dune alias @runtest_rejections."
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        "scripts/ci/dune.sh build @runtest_rejections";
      ]

let job_script_test_gen_genesis =
  CI.job
    "oc.script:test-gen-genesis"
    ~__POS__
    ~stage:Test
    ~description:"Check that scripts/gen-genesis/gen_genesis.exe still builds."
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~cargo_cache:true
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~script:
      [
        "eval $(opam env)";
        "scripts/ci/dune.sh build scripts/gen-genesis/gen_genesis.exe";
      ]

let job_script_snapshot_alpha_and_link =
  CI.job
    "oc.script:snapshot_alpha_and_link"
    ~__POS__
    ~stage:Test
    ~description:
      "Test that Alpha can be snapshotted using snapshot_alpha_and_link.sh."
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~cpu:Very_high
    ~variables:[("DUNE_BUILD_JOBS", "-j 12")]
    ~only_if:
      (Cacio.Condition.changes
         [
           "src/proto_alpha/**/*";
           "scripts/snapshot_alpha_and_link.sh";
           "scripts/snapshot_alpha.sh";
           "scripts/user_activated_upgrade.sh";
         ])
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:
      [
        "./scripts/ci/take_ownership.sh";
        ". ./scripts/version.sh";
        "eval $(opam env)";
        "./scripts/ci/script:snapshot_alpha_and_link.sh";
      ]

(* Requires Python.
   Can be changed to a python image, but using the build docker image
   to keep in sync with the python version used for the tests. *)
let job_script_b58_prefix =
  CI.job
    "oc.script:b58_prefix"
    ~__POS__
    ~stage:Test
    ~description:""
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~only_if:
      (Cacio.Condition.changes
         [
           "scripts/b58_prefix/b58_prefix.py";
           "scripts/b58_prefix/test_b58_prefix.py";
         ])
    ~script:
      [
        ". ./scripts/version.sh";
        Tezos_ci.Python.activate_venv;
        "poetry run pylint scripts/b58_prefix/b58_prefix.py \
         --disable=missing-docstring --disable=invalid-name";
        "poetry run pytest scripts/b58_prefix/test_b58_prefix.py";
      ]

let job_test_liquidity_baking_scripts =
  CI.job
    "oc.test-liquidity-baking-scripts"
    ~__POS__
    ~stage:Test
    ~description:"Test the liquidity baking scripts."
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~needs:
      [
        (Artifacts, Build.job_build_released Amd64);
        (Artifacts, Build.job_build_extra_dev Amd64);
        (Artifacts, Build.job_build_exp Amd64);
      ]
    ~only_if:
      (Cacio.Condition.changes
         [
           "src/**/*";
           "scripts/ci/test_liquidity_baking_scripts.sh";
           "scripts/check-liquidity-baking-scripts.sh";
         ])
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        "./scripts/ci/test_liquidity_baking_scripts.sh";
      ]

let job_script_test_proto_manager_docs =
  CI.job
    "oc.script:test_proto_manager_docs"
    ~__POS__
    ~stage:Test
    ~description:"Test protocol changelog generation and finalization."
    ~image:Tezos_ci.Images.Base_images.debian_build_trixie
    ~only_if:
      (Cacio.Condition.changes
         [
           "scripts/proto_manager.sh";
           "scripts/test_proto_manager_docs.sh";
           "docs/protocols/alpha.rst";
         ])
    ~script:["bash scripts/test_proto_manager_docs.sh"]

let job_oc_script_test_release_versions =
  CI.job
    "oc.script:test_octez_release_versions"
    ~__POS__
    ~stage:Test
    ~description:"Test how src/lib_version parses Git tags."
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~only_if:
      (Cacio.Condition.changes
         ["scripts/test_octez_release_version.sh"; "src/lib_version/**/*"])
    ~script:
      [
        "./scripts/ci/take_ownership.sh";
        ". ./scripts/version.sh";
        "eval $(opam env)";
        "./scripts/test_octez_release_version.sh";
      ]

let job_test_release_versions =
  CI.job
    "oc:scripts:release_script_values"
    ~__POS__
    ~description:
      "Test the values defined in scripts/ci/octez-packages-version.sh."
    ~image:Tezos_ci.Images.Base_images.alpine_prebuild
    ~stage:Test
    ~only_if:
      (Cacio.Condition.changes
         [
           "scripts/releases/octez-release.sh";
           "scripts/ci/octez-packages-version.sh";
           "scripts/ci/test_release_values.sh";
         ])
    ~script:["scripts/ci/test_release_values.sh"]

let job_resto_unit =
  Cacio.parameterize @@ fun arch ->
  CI.job
    ("resto.unit:" ^ Tezos_ci.Runner.Arch.show_easy_to_distinguish arch)
    ~__POS__
    ~description:"Run unit tests for resto."
    ~arch
    ?storage:(match arch with Arm64 -> Some Ramfs | _ -> None)
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Test
    ~timeout:(Minutes 10)
    ~only_if:(Cacio.Condition.changes ["resto/**/*"])
    ~script:["eval $(opam env)"; "dune runtest resto"]

(* "de" stands for "data-encoding". *)
let job_de_unit =
  Cacio.parameterize @@ fun arch ->
  CI.job
    ("de.unit:" ^ Tezos_ci.Runner.Arch.show_easy_to_distinguish arch)
    ~__POS__
    ~description:"Run unit tests for data-encoding."
    ~arch
    ?storage:(match arch with Arm64 -> Some Ramfs | _ -> None)
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Test
    ~only_if:(Cacio.Condition.changes ["data-encoding/**/*"])
    ~script:["eval $(opam env)"; "dune runtest data-encoding"]

let job_oc_unit_protocol_compiles =
  CI.job
    "oc.unit:protocol_compiles"
    ~__POS__
    ~description:
      "Check that all protocols can still be compiled by \
       octez-protocol-compiler."
    ~arch:Amd64
    ~cpu:Very_high
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~stage:Test
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        "scripts/ci/dune.sh build @runtest_compile_protocol";
      ]

let job_oc_unit_webassembly_x86_64 =
  CI.job
    "oc.unit:webassembly-x86_64"
    ~__POS__
    ~description:"Run the tests for WASM."
    ~arch:Amd64 (* The wasm tests are written in Python *)
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~cargo_cache:true
    ~stage:Test
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~timeout:(Minutes 20)
      (* TODO: https://gitlab.com/tezos/tezos/-/issues/4663
         This test takes around 2 to 4min to complete, but it sometimes
         hangs. We use a timeout to retry the test in this case. The
         underlying issue should be fixed eventually, turning this timeout
         unnecessary. *)
    ~script:
      [". ./scripts/version.sh"; "eval $(opam env)"; "make test-webassembly"]

(* Artifacts that are generated by test_wrapper.sh. *)
let artifacts_test_results_xml arch =
  Gitlab_ci.Util.artifacts
    ~name:
      ("$CI_JOB_NAME-$CI_COMMIT_SHA-"
      ^ Tezos_ci.Runner.Arch.show_easy_to_distinguish arch)
    ["test_results"]
    ~reports:(Gitlab_ci.Util.reports ~junit:"test_results/*.xml" ())
    ~expire_in:(Duration (Days 1))
    ~when_:Always

let job_oc_unit_non_proto_x86_64 =
  CI.job
    "oc.unit:non-proto-x86_64"
    ~__POS__
    ~description:
      "Run unit tests for the non-protocol parts of Octez (on amd64)."
    ~stage:Test
    ~retry:Tezos_ci.retry_twice
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~image:Tezos_ci.Images.Base_images.alpine_test
      (* use the test image because [lib_benchmark] require Python *)
    ~arch:Amd64
    ~needs:[(Artifacts, Kernels.job_build_kernels)]
    ~variables:[("DUNE_ARGS", "-j 12")]
    ~artifacts:(artifacts_test_results_xml Amd64)
    ~dune_cache:true
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        (* [test-webassembly] is only tested on arm64. *)
        "make test-nonproto-unit";
      ]

let job_oc_unit_non_proto_arm64 =
  CI.job
    "oc.unit:non-proto-arm64"
    ~__POS__
    ~description:
      "Run unit tests for the non-protocol parts of Octez (on arm64)."
    ~stage:Test
    ~retry:Tezos_ci.retry_twice
    ~parallel:(Vector 2)
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~image:Tezos_ci.Images.Base_images.alpine_test
      (* use the test image because [lib_benchmark] require Python *)
    ~arch:Arm64
    ~storage:Ramfs
    ~needs:[(Artifacts, Kernels.job_build_kernels)]
    ~variables:
      [
        (* Make sure that [scripts/test_wrapper.sh] partitions
           the set of @runtest targets to build. *)
        ("DISTRIBUTE_TESTS_TO_PARALLELS", "true");
        ("DUNE_ARGS", "-j 12");
      ]
    ~artifacts:(artifacts_test_results_xml Arm64)
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~timeout:
      ((* https://gitlab.com/tezos/tezos/-/work_items/8295
         This job is particularly flaky.
         When it succeeds it succeeds in less than 10 minutes.
         When it fails it times out.
         We set a lower timeout than the default so that at least when it fails,
         it fails relatively early. *)
         Minutes
         20)
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        "make test-nonproto-unit test-webassembly";
      ]

let job_oc_unit_proto_x86_64 =
  CI.job
    "oc.unit:proto-x86_64"
    ~__POS__
    ~description:"Run unit tests for the protocol parts of Octez."
    ~stage:Test
    ~retry:Tezos_ci.retry_twice
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~arch:Amd64
    ~cpu:Very_high
    ~variables:[("DUNE_ARGS", "-j 12")]
    ~artifacts:(artifacts_test_results_xml Amd64)
    ~dune_cache:true
    ~script:
      [". ./scripts/version.sh"; "eval $(opam env)"; "make test-proto-unit"]
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())

(* TODO: the changeset is silly since this tests non-Octez parts of the repository. *)
let job_oc_unit_other_x86_64 =
  CI.job
    "oc.unit:other-x86_64"
    ~__POS__
    ~description:"Run unit tests for some non-Octez parts of the repository."
    ~stage:Test
    ~retry:Tezos_ci.retry_twice
    ~only_if:
      (Cacio.Condition.changes
         (Tezos_ci.Changeset.encode Changesets.changeset_octez))
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~arch:Amd64
    ~cpu:High
    ~variables:[("DUNE_ARGS", "-j 12")]
    ~artifacts:(artifacts_test_results_xml Amd64)
    ~script:
      [". ./scripts/version.sh"; "eval $(opam env)"; "make test-other-unit"]
    ~dune_cache:true
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())

(* [ledgerwallet] is installed in the CI images and is a dependency of
   [octez-deps], so [@check] below only ever typechecks
   [src/lib_signer_backends/unix/ledger.available.ml]. Its fallback,
   [ledger.none.ml], is selected when the package is absent and is typechecked
   nowhere, so it can stop compiling without anything noticing -- which is what
   happened when [Client_keys.SIGNER] gained members.

   Removing the package and rechecking only that library costs about a second,
   so it runs in every pipeline rather than daily.

   The manifest's only other [select] dependency, [utop], needs no such step: it
   is not installed in the CI images (it is not among the roots that
   [images/ci/scripts/create_opam_repo.sh] filters the opam repository to), so
   [devtools/tztop/tztop.vanilla.ml] is already the branch that [@check]
   compiles. *)
let job_ocaml_check =
  CI.job
    "ocaml-check"
    ~__POS__
    ~description:"Typecheck all OCaml code with 'dune build @check'."
    ~cpu:Very_high
    ~image:Tezos_ci.Images.Base_images.alpine_build
    ~stage:Test
    ~only_if:
      (Cacio.Condition.changes
         ["src/**/*"; "tezt/**/*"; "devtools/**/*"; "**/*.ml"; "**/*.mli"])
    ~variables:[("CARGO_NET_OFFLINE", "false")]
    ~dune_cache:true
    ~script:
      [
        "./scripts/ci/take_ownership.sh";
        ". ./scripts/version.sh";
        "eval $(opam env)";
        (* Stops on first error for easier detection of problems in
           the log and to reduce time to merge of other MRs further
           down the merge train. *)
        "scripts/ci/dune.sh build @check --stop-on-first-error";
        (* Must come last: this removes a package from the switch. *)
        "opam remove --yes ledgerwallet";
        "scripts/ci/dune.sh build @src/lib_signer_backends/unix/check";
      ]

let job_test_sdk_rust =
  CI.job
    "test_sdk_rust"
    ~__POS__
    ~description:"Run the tests for sdk/rust/."
    ~image:Tezos_ci.Images.Base_images.debian_rust_trixie
    ~stage:Test
    ~only_if:
      (* Rerun when [sdk/rust/] changes, or when the [debian-rust] base image
         this job runs in is rebuilt.
         NB: [debian-rust] is on top of base [debian] thus rebuilt when base [debian] image is. *)
      (Cacio.Condition.changes
         (Base_images.Files.(debian_rust_build @ debian_base)
         @ ["sdk/rust/**/*"]))
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ~policy:Pull_push ())
    ~script:["make -C sdk/rust check"; "make -C sdk/rust test"]

let () =
  Tezos_ci_pipelines.register_merge_request_jobs
    [
      (Auto, job_check_lift_limits_patch);
      (Auto, job_python_check);
      (Auto, job_integration_compiler_rejections);
      (Auto, job_script_test_gen_genesis);
      (Auto, job_script_snapshot_alpha_and_link);
      (Auto, job_script_b58_prefix);
      (Auto, job_test_liquidity_baking_scripts);
      (Auto, job_script_test_proto_manager_docs);
      (Auto, job_oc_script_test_release_versions);
      (Auto, job_test_release_versions);
      (Auto, job_resto_unit Amd64);
      (Auto, job_resto_unit Arm64);
      (Auto, job_de_unit Amd64);
      (Auto, job_de_unit Arm64);
      (Auto, job_oc_unit_protocol_compiles);
      (Auto, job_oc_unit_webassembly_x86_64);
      (Auto, job_oc_unit_non_proto_x86_64);
      (Auto, job_oc_unit_non_proto_arm64);
      (Auto, job_oc_unit_proto_x86_64);
      (Auto, job_oc_unit_other_x86_64);
      (Auto, job_ocaml_check);
      (Auto, job_test_sdk_rust);
    ] ;
  Cacio.register_jobs
    Tezos_ci_pipelines.schedule_extended_test
    [
      (Auto, job_check_lift_limits_patch);
      (Auto, job_python_check);
      (Auto, job_integration_compiler_rejections);
      (Auto, job_script_test_gen_genesis);
      (Auto, job_script_snapshot_alpha_and_link);
      (Auto, job_script_b58_prefix);
      (Auto, job_test_liquidity_baking_scripts);
      (Auto, job_script_test_proto_manager_docs);
      (Auto, job_oc_script_test_release_versions);
      (Auto, job_test_release_versions);
      (Auto, job_resto_unit Amd64);
      (Auto, job_resto_unit Arm64);
      (Auto, job_de_unit Amd64);
      (Auto, job_de_unit Arm64);
      (Auto, job_oc_unit_protocol_compiles);
      (Auto, job_oc_unit_webassembly_x86_64);
      (Auto, job_oc_unit_non_proto_x86_64);
      (Auto, job_oc_unit_non_proto_arm64);
      (Auto, job_oc_unit_proto_x86_64);
      (Auto, job_oc_unit_other_x86_64);
      (Auto, job_ocaml_check);
      (Auto, job_test_sdk_rust);
    ] ;
  ()
