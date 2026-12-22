(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2026 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

module CI = Cacio.Shared

(* Short name for the Docker version these jobs run under. It is defined by the
   [alpine-docker-ci] base image they use: the DOCKER_VERSION they pass, that
   image's tag and the [dind] service built from it all have to agree, which is
   why they share one definition (see [Base_images] in [tezos_ci.ml]). Also
   read as [Docker.version] by [release_tag.ml]. *)
let version = Tezos_ci.Images.Base_images.docker_version

(* Variables and environment of jobs that build or merge Docker images,
   depending on where they push the images:
   - [`docker_hub]: Docker Hub on protected refs of tezos/tezos,
     GCP otherwise;
   - [`test]: GCP, signed with the dev-only signer;
   - [`release]: GCP, signed with the production signer on protected refs
     (see [docker_sign.sh]), so that the images can then be copied
     to Docker Hub by another job.
   Docker Hub credentials (CI_DOCKER_AUTH) and the production signer are
   scoped to the [docker-publish] environment. *)
let docker_hub_variable mode =
  ( "CI_DOCKER_HUB",
    match mode with `docker_hub -> "true" | `test | `release -> "false" )

let docker_publish_environment = function
  | `docker_hub | `release ->
      Some Gitlab_ci.Types.{name = "docker-publish"; action = Some Access}
  | `test -> None

let make_job_docker ~__POS__ ~name ~description ~scripts contents mode arch =
  let arch_str = Tezos_ci.Runner.Arch.show_uniform arch in
  CI.job
    name
    ~__POS__
    ~description
    ~stage:Build
    ~only_if:
      (Cacio.Condition.changes
         [
           "build.Dockerfile";
           "Dockerfile";
           "docker-bake.hcl";
           (* The job runs this script, which in turn calls create_docker_image.sh. *)
           "scripts/ci/docker_release.sh";
           "scripts/create_docker_image.sh";
           (* build.Dockerfile COPYs and runs these via [make build-deps]. *)
           "scripts/install_build_deps.sh";
           "scripts/install_build_deps.rust.sh";
         ])
    ~allow_failure:No
    ~retry:Tezos_ci.dind_retry
      (* A run takes about 45 minutes on [master], which leaves too little
         margin under the default 60 minutes. The amd64 job has long shared
         its node with other jobs, so its duration depends on their load:
         https://gitlab.com/tezos/tezos/-/issues/8276
         A recent, temporary failure of sccache makes runs slower still
         until it is fixed: https://gitlab.com/tezos/tezos/-/issues/8424 *)
    ~timeout:(Gitlab_ci.Types.Minutes 90)
    ~arch
    ~image:Tezos_ci.Images.Base_images.alpine_docker_ci
    ~services:[{name = Tezos_ci.Images.Base_images.dind_service}]
    ~variables:
      [
        ("DOCKER_VERSION", version);
        docker_hub_variable mode;
        ("IMAGE_ARCH_PREFIX", arch_str ^ "_");
        ( "EXECUTABLE_FILES",
          match contents with
          | `experimental ->
              "script-inputs/released-executables \
               script-inputs/experimental-executables"
          | `released -> "script-inputs/released-executables" );
      ]
    ?environment:(docker_publish_environment mode)
    ~script:scripts

let job_docker_snapshot =
  Cacio.parameterize @@ fun contents ->
  Cacio.parameterize @@ fun arch ->
  make_job_docker
    ~__POS__
    ~name:("oc.docker:snapshot:" ^ Tezos_ci.Runner.Arch.show_uniform arch)
    ~description:
      "Build the Docker image for Octez for the specified architecture, tagged \
       as [master-YYYYMMDD] for publishing to DockerHub."
    ~scripts:
      [
        "./scripts/ci/docker_initialize.sh --image-names";
        (* Override the image tag computed by [docker_initialize.sh --image-names]
           (which defaults to the branch name) with a dated master tag. *)
        "./scripts/ci/docker_image_names.sh --image-tag master-$(date +%Y%m%d)";
        Tezos_ci.docker_release_script;
      ]
    contents
    `docker_hub
    arch

let job_docker =
  Cacio.parameterize @@ fun contents ->
  Cacio.parameterize @@ fun mode ->
  Cacio.parameterize @@ fun arch ->
  make_job_docker
    ~__POS__
    ~name:("oc.docker:" ^ Tezos_ci.Runner.Arch.show_uniform arch)
    ~description:
      "Build the Docker image for Octez for the specified architecture, with \
       experimental executables."
    ~scripts:
      [
        "./scripts/ci/docker_initialize.sh --image-names";
        Tezos_ci.docker_release_script;
      ]
    contents
    mode
    arch

let make_job_docker_merge_manifests ~__POS__ ~name ~description ~needs ~scripts
    mode =
  CI.job
    name
    ~__POS__
    ~description
    ~stage:
      (match mode with
      (* In [`release] mode, images stay in the GCP registry:
         publishing them is the job of other jobs. *)
      | `release -> Build
      | `test | `docker_hub -> Publish)
    ~retry:Tezos_ci.no_retry
    ~image:Tezos_ci.Images.Base_images.alpine_docker_ci
    ~needs
    ~services:[{name = Tezos_ci.Images.Base_images.dind_service}]
    ~variables:[("DOCKER_VERSION", version); docker_hub_variable mode]
    ?environment:(docker_publish_environment mode)
    ~script:scripts

let job_docker_merge_manifests_snapshot =
  Cacio.parameterize @@ fun contents ->
  make_job_docker_merge_manifests
    ~__POS__
    ~name:"docker:merge_manifests:snapshot"
    ~description:
      "Merge the Docker snapshot images generated by jobs \
       oc.docker:snapshot:{amd64,arm64} into a single multi-architecture image \
       tagged [master-YYYYMMDD]."
    ~needs:
      [
        (Job, job_docker_snapshot contents Amd64);
        (Job, job_docker_snapshot contents Arm64);
      ]
    ~scripts:
      [
        "./scripts/ci/docker_initialize.sh --image-names";
        (* Override the image tag computed by [docker_initialize.sh --image-names]
           (which defaults to the branch name) with a dated master tag. *)
        "./scripts/ci/docker_image_names.sh --image-tag master-$(date +%Y%m%d)";
        "./scripts/ci/docker_merge_manifests.sh";
      ]
    `docker_hub

let job_docker_merge_manifests =
  Cacio.parameterize @@ fun contents ->
  Cacio.parameterize @@ fun mode ->
  make_job_docker_merge_manifests
    ~__POS__
    ~name:"docker:merge_manifests"
    ~description:
      "Merge the Docker images generated by jobs oc.docker:{amd64,arm64} into \
       a single multi-architecture image."
    ~needs:
      [
        (Job, job_docker contents mode Amd64);
        (Job, job_docker contents mode Arm64);
      ]
    ~scripts:
      [
        "./scripts/ci/docker_initialize.sh --image-names";
        "./scripts/ci/docker_merge_manifests.sh";
      ]
    mode

let job_docker_mirror_to_gitlab_registry =
  Cacio.parameterize @@ fun contents ->
  Cacio.parameterize @@ fun mode ->
  CI.job
    "docker:mirror_to_gitlab_registry"
    ~__POS__
    ~description:
      "Copy the published multi-architecture Docker tags into this \
       repository's GitLab container registry. Manual: the distribution is \
       published to Docker Hub or to the GCP registry, and this mirrors it on \
       demand."
    ~stage:Publish
    ~retry:Tezos_ci.no_retry
    ~image:Tezos_ci.Images.Base_images.alpine_docker_ci
    ~needs:[(Job, job_docker_merge_manifests contents mode)]
      (* No dind service, and no docker_initialize.sh: the job copies registry
         to registry with regctl, which talks to the registry API directly and
         never needs a Docker daemon. docker_image_names.sh is pure shell. *)
    ~variables:[docker_hub_variable mode]
    ?environment:(docker_publish_environment mode)
    ~script:
      [
        "./scripts/ci/docker_image_names.sh";
        "./scripts/ci/docker_copy_images.sh --to gitlab-registry";
      ]

let job_docker_promote_weekly =
  CI.job
    "docker:promote_weekly"
    ~__POS__
    ~description:
      "Promote the master snapshot Docker image to the rolling [weekly] tag."
    ~stage:Publish
    ~retry:Tezos_ci.no_retry
    ~needs:[(Job, job_docker_merge_manifests_snapshot `experimental)]
    ~image:Tezos_ci.Images.Base_images.alpine_docker_ci
    ~services:[{name = "docker:${DOCKER_VERSION}-dind"}]
    ~variables:[("DOCKER_VERSION", version); ("CI_DOCKER_HUB", "true")]
    ~environment:Gitlab_ci.Types.{name = "docker-publish"; action = Some Access}
    ~script:
      [
        "./scripts/ci/docker_initialize.sh";
        "./scripts/ci/docker_image_names.sh --image-tag master-$(date +%Y%m%d)";
        "./scripts/ci/docker-promote.sh --target-tag weekly";
      ]

let job_script_docker_verify_image =
  Cacio.parameterize @@ fun arch ->
  let arch_string = Tezos_ci.Runner.Arch.show_uniform arch in
  CI.job
    ("oc.script.docker_verify_image_" ^ arch_string)
    ~__POS__
    ~description:"Verify the signature of the Docker image."
    ~stage:Test
    ~only_if:
      (Cacio.Condition.changes
         [
           "build.Dockerfile";
           "Dockerfile";
           "docker-bake.hcl";
           (* Scripts that are directly called by this job. *)
           "scripts/ci/docker_initialize.sh";
           "scripts/ci/docker_verify_signature.sh";
           "scripts/ci/docker_verify_attestation.sh";
           (* Scripts that are called by [docker_initialize.sh]. *)
           "scripts/ci/docker_wait_for_daemon.sh";
           "scripts/ci/docker_check_version.sh";
           "scripts/ci/docker_registry_auth.sh";
           (* Scripts that are called by [docker_initialize.sh --image-names]. *)
           "scripts/ci/docker_image_names.sh";
           (* Scripts that are called by [docker_image_names.sh]. *)
           "scripts/ci/docker_registry.inc.sh";
           (* Scripts that are called by the Docker build jobs that this job depends on. *)
           "scripts/ci/docker_release.sh";
           (* Scripts that are called by [docker_release.sh]. *)
           "scripts/create_docker_image.sh";
           "scripts/ci/docker_smoke_test.sh";
           "scripts/ci/docker_sign.sh";
           (* TODO: since the Docker build jobs already call [docker_verify_signature.sh],
           why have a job dedicated to running [docker_verify_signature.sh]? *)
           "scripts/ci/docker_verify_signature.sh";
           (* Scripts that are called by [create_docker_image.sh]. *)
           "scripts/version.sh";
         ])
    ~needs:[(Job, job_docker `experimental `test arch)]
    ~image:Tezos_ci.Images.Base_images.alpine_docker_ci
    ~retry:Tezos_ci.dind_retry
    ~variables:
      [("DOCKER_VERSION", version); ("IMAGE_ARCH_PREFIX", arch_string ^ "_")]
    ~services:[{name = Tezos_ci.Images.Base_images.dind_service}]
    ~script:
      [
        "./scripts/ci/docker_initialize.sh --image-names";
        "./scripts/ci/docker_verify_signature.sh";
      ]

let () =
  Cacio.register_jobs
    Tezos_ci_pipelines.before_merging
    [
      (Auto, job_docker `experimental `test Amd64);
      (Auto, job_docker `experimental `test Arm64);
      (Manual, job_script_docker_verify_image Amd64);
      (Manual, job_script_docker_verify_image Arm64);
    ] ;
  Cacio.register_jobs
    Tezos_ci_pipelines.merge_train
    [
      (Auto, job_docker `experimental `test Amd64);
      (Auto, job_docker `experimental `test Arm64);
    ] ;
  Cacio.register_jobs
    Tezos_ci_pipelines.master_branch
    [(Auto, job_docker_merge_manifests `experimental `docker_hub)] ;
  Cacio.register_jobs
    Tezos_ci_pipelines.schedule_docker_build_pipeline
    [(Auto, job_docker_merge_manifests `experimental `docker_hub)] ;
  Cacio.register_jobs
    Tezos_ci_pipelines.schedule_docker_master_snapshot
    [
      (Auto, job_docker_merge_manifests_snapshot `experimental);
      (Auto, job_docker_promote_weekly);
    ] ;
  ()
