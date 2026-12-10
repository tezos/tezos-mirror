(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2025 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

module Files = struct
  let rst = ["**/*.rst"]

  let python_install_script =
    [
      "docs/developer/install-python-debian-ubuntu.sh";
      "pyproject.toml";
      "poetry.lock";
    ]

  let tzinit_install_script = ["docs/scripts/install-bin-tzinit-deb.sh"]

  (* Copied from changeset_octez_docs in common.ml,
     which will be removed once all documentation jobs are migrated to Cacio.
     In particular, the TODO was copy-pasted as-is, it does not come from this MR. *)
  let odoc =
    [
      (* TODO: refine scripts. *)
      "scripts/**/*/";
      "script-inputs/**/*/";
      "src/**/*.ml*";
      "tezt/**/*.ml*";
      "brassaia/**/*.ml*";
      "irmin/**/*.ml*";
      "etherlink/**/*.ml*";
      "data-encoding/**/*.ml*";
      "vendors/**/*.ml*";
      "dune";
      "dune-project";
      "dune-workspace";
      "**/*.rst";
      (* Nota: stays as it is, many non-rst files in this folder *)
      "docs/**/*";
      "grafazos/doc/**/*";
    ]

  let all = rst @ python_install_script @ tzinit_install_script @ odoc
end

module CI = Cacio.Make (struct
  let name = "documentation"

  let paths = Files.all
end)

let job_rst_check =
  CI.job
    "rst-check"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Test
    ~description:"Check ReStructured Text files."
    ~only_if:(Cacio.Condition.changes Files.rst)
    ~script:[". $HOME/.venv/bin/activate"; "make --silent -C docs sphinx-check"]

let job_install_python =
  Cacio.parameterize @@ fun os_distribution ->
  Cacio.parameterize @@ fun branch ->
  let os_distribution_name, image =
    let open Tezos_ci in
    match os_distribution with
    | `ubuntu_24_04 -> ("24_04", Images.Base_images.ubuntu_24_04)
    | `debian_trixie -> ("trixie", Images.Base_images.debian_trixie)
  in
  let project, branch =
    match branch with
    | `master -> ("tezos/tezos", "master")
    | `current_branch ->
        ( "${CI_MERGE_REQUEST_SOURCE_PROJECT_PATH:-tezos/tezos}",
          "${CI_MERGE_REQUEST_SOURCE_BRANCH_NAME:-master}" )
  in
  CI.job
    ("install_python_" ^ os_distribution_name)
    ~__POS__
    ~image
    ~stage:Test
    ~description:
      "Check that the Python installation script from the documentation \
       actually work."
    ~only_if:
      Cacio.Condition.(
        changes Files.python_install_script || mr_has_label "ci--docs")
    ~script:
      [
        sf
          "./docs/developer/install-python-debian-ubuntu.sh %s %s"
          project
          branch;
      ]

(* The Tzinit packages are published by a third party, not by this
   repository: this job only checks that the installation documented in
   tzinit-packages.rst still works, on the distributions it lists. *)
let job_install_tzinit_packages =
  Cacio.parameterize @@ fun os_distribution ->
  let os_distribution_name, image =
    let open Tezos_ci in
    match os_distribution with
    | `ubuntu_24_04 -> ("24_04", Images.Base_images.ubuntu_24_04)
    | `debian_trixie -> ("trixie", Images.Base_images.debian_trixie)
  in
  CI.job
    ("install_tzinit_packages_" ^ os_distribution_name)
    ~__POS__
    ~image
    ~stage:Test
    ~description:"Check that the Octez Tzinit packages can be installed."
    ~only_if:
      Cacio.Condition.(
        changes Files.tzinit_install_script || mr_has_label "ci--docs")
    ~script:["./docs/scripts/install-bin-tzinit-deb.sh"]

let job_odoc =
  Cacio.parameterize @@ fun mode ->
  let target = match mode with `lite -> "odoc-lite" | `full -> "odoc" in
  CI.job
    "odoc"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Build
    ~description:
      ("Build the documentation of our OCaml libraries (make -C docs " ^ target
     ^ ").")
    ~cpu:Tezos_ci.Runner.CPU.Very_high
    ~only_if:Cacio.Condition.(changes Files.odoc || mr_has_label "ci--docs")
    ~artifacts:
      (Gitlab_ci.Util.artifacts
         ~when_:Always
         ~expire_in:(Duration (Hours 4))
         (* Path must be terminated with / to expose artifact (gitlab-org/gitlab#/36706) *)
         ["docs/_build/api/odoc/"; "docs/odoc.log"])
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:["eval $(opam env)"; "make -C docs " ^ target]

let job_manuals =
  CI.job
    "manuals"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Build
    ~description:
      "Build the command-line interface manuals (man pages) of Octez \
       executables."
    ~needs:
      [
        (Artifacts, Tezos_ci_jobs.Build.job_build_released Amd64);
        (Artifacts, Tezos_ci_jobs.Build.job_build_extra_dev Amd64);
        (* octez-smart-rollup-node is an experimental executable (released on
           its own dated tag), and [make -C docs octez-gen] runs it to generate
           developer/rollup_metrics.csv. *)
        (Artifacts, Tezos_ci_jobs.Build.job_build_exp Amd64);
      ]
    ~only_if:Cacio.Condition.(changes Files.odoc || mr_has_label "ci--docs")
    ~artifacts:
      (Gitlab_ci.Util.artifacts
         ~expire_in:(Duration (Weeks 1))
         [
           "docs/*/octez-*.html";
           "docs/api/octez-*.txt";
           "docs/developer/metrics.csv";
           "docs/developer/rollup_metrics.csv";
           "docs/user/node-config.json";
         ])
    ~script:["eval $(opam env)"; "make -C docs -j octez-gen"]

let job_docgen =
  CI.job
    "docgen"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Build
    ~description:
      "Build various generated reference material. This includes the RPC, P2P \
       and error reference."
    ~cpu:Tezos_ci.Runner.CPU.Very_high
    ~only_if:Cacio.Condition.(changes Files.odoc || mr_has_label "ci--docs")
    ~artifacts:
      (Gitlab_ci.Util.artifacts
         ~expire_in:(Duration (Weeks 1))
         [
           "docs/alpha/rpc.rst";
           "docs/shell/rpc.rst";
           "docs/user/default-acl.json";
           "docs/api/errors.rst";
           "docs/shell/p2p_api.rst";
         ])
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~script:["eval $(opam env)"; "make -C docs -j docexes-gen"]

let job_build_all =
  Cacio.parameterize @@ fun mode ->
  CI.job
    "build_all"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Build
    ~description:"Build the RSTs. Include material from previous build jobs."
    ~only_if:Cacio.Condition.(changes Files.odoc || mr_has_label "ci--docs")
    ~needs:
      [
        (Artifacts, job_odoc mode);
        (Artifacts, job_manuals);
        (Artifacts, job_docgen);
      ]
    ~artifacts:
      (Gitlab_ci.Util.artifacts
         ~expose_as:"Documentation - excluding old protocols"
         ~expire_in:(Duration (Weeks 1))
         (* Path must be terminated with / to expose artifact (gitlab-org/gitlab#/36706) *)
         ["docs/_build/"])
    ~script:
      [
        "eval $(opam env)";
        ". $HOME/.venv/bin/activate";
        "make -C docs -j sphinx";
        "make -C docs -j _build/octezdoc.txt";
      ]

let job_linkcheck =
  Cacio.parameterize @@ fun mode ->
  CI.job
    "linkcheck"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Test
    ~description:"Check links in the documentation."
    ~only_if:Cacio.Condition.(changes Files.odoc || mr_has_label "ci--docs")
    ~needs:
      [
        (Artifacts, job_manuals);
        (Artifacts, job_docgen);
        (Artifacts, job_build_all mode);
      ]
    ~allow_failure:Yes
    ~script:
      [
        ". ./scripts/version.sh";
        "eval $(opam env)";
        ". $HOME/.venv/bin/activate";
        "make -C docs redirectcheck";
        "make -C docs linkcheck";
      ]

let job_publish =
  CI.job
    "publish"
    ~__POS__
    ~image:Tezos_ci.Images.Base_images.alpine_test
    ~stage:Publish
    ~description:"Publish the documentation to octez.com/docs."
    ~needs:[(Artifacts, job_build_all `full)]
    ~cargo_cache:true
    ~sccache:(Cacio.sccache ())
    ~environment:Gitlab_ci.Types.{name = "documentation"; action = Some Access}
    ~script:
      [
        (* Assert that all variables scoped to the [documentation]
           environment are actually injected. Without this guard,
           [doc_publish.sh] skips early on non-master branches and an
           empty value would be silently written into the SSH key files. *)
        {|test -n "${CI_PK_GITLAB_DOC}" || { echo "CI_PK_GITLAB_DOC is empty"; exit 1; }|};
        {|test -n "${CI_KH}" || { echo "CI_KH is empty"; exit 1; }|};
        {|test -n "${AWS_ACCESS_KEY_ID}" || { echo "AWS_ACCESS_KEY_ID is empty"; exit 1; }|};
        {|test -n "${AWS_SECRET_ACCESS_KEY}" || { echo "AWS_SECRET_ACCESS_KEY is empty"; exit 1; }|};
        "eval $(opam env)";
        ". $HOME/.venv/bin/activate";
        {|echo "${CI_PK_GITLAB_DOC}" > ~/.ssh/id_ed25519|};
        {|echo "${CI_KH}" > ~/.ssh/known_hosts|};
        "chmod 400 ~/.ssh/id_ed25519";
        "./scripts/ci/doc_publish.sh";
      ]

let () =
  Tezos_ci_pipelines.register_merge_request_jobs
    [
      (Immediate, job_rst_check);
      (Auto, job_install_python `debian_trixie `current_branch);
      (Auto, job_install_tzinit_packages `debian_trixie);
      (Auto, job_build_all `lite);
      (Manual, job_linkcheck `lite);
    ] ;
  CI.register_scheduled_pipeline
    "daily"
    ~description:"Daily tests to run for the documentation."
    [
      (Auto, job_rst_check);
      (Auto, job_install_python `ubuntu_24_04 `master);
      (Auto, job_install_python `debian_trixie `master);
      (Auto, job_install_tzinit_packages `ubuntu_24_04);
      (Auto, job_install_tzinit_packages `debian_trixie);
      (Auto, job_build_all `lite);
      (Auto, job_linkcheck `lite);
    ] ;
  CI.register_scheduled_pipeline
    "update"
    ~description:
      "Generate and push the documentation to octez.tezos.com/docs without \
       being interrupted."
    [(Auto, job_publish)] ;
  ()
