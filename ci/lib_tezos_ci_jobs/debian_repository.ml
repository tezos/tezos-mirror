(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2024 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(* This module defines the jobs of the [debian_repository] child
   pipeline.

   This pipeline builds the old and old Debian (and Ubuntu)
   packages. *)

open Tezos_ci
module CI = Cacio.Shared

(* Types for the repository pipelines.
   - Release: we run all the release jobs, but no tests
   - Partial: we run only a subset of the tests jobs
   - Full: we run the complete test matrix *)
type repository_pipeline = Full | Partial | Release

let supported_releases (distro : Distro.name) = function
  | Full | Release -> Distro.supported_releases distro
  | Partial -> ( match distro with Debian -> ["trixie"] | Ubuntu -> ["24.04"])

let tag_amd64 = Runner.Tag.show Gcp_very_high_cpu

let tag_arm64 = Runner.Tag.show Gcp_arm64

(* Points to [(debian|ubuntu)-build] static images. *)
let build_dependency_image =
  Image.mk_external
    ~image_path:
      (sf
         "${GCP_PROTECTED_REGISTRY}/tezos/tezos/$DISTRIBUTION-build:$RELEASE-%s"
         Tezos_ci.Images.Base_images.base_images_tag)

(* This is a hack to enable Cargo networking for jobs in child pipelines.

   Global variables of the parent pipeline
   are passed to the child pipeline. Inside the child
   pipeline, variables received from the parent pipeline take
   precedence over job-level variables. It's bit strange. So
   to override the default [CARGO_NET_OFFLINE=true], we cannot
   just set it in the job-level variables of this job.

   [enable_sccache] adds the cache directive for [$CI_PROJECT_DIR/_sccache].

   See
   {{:https://docs.gitlab.com/ee/ci/variables/index.html#cicd-variable-precedence}here}
   for more info. *)
let cargo_network_hack = "export CARGO_NET_OFFLINE=false"

let make_package_build_job ?tag ~target =
  CI.job
    ~image:build_dependency_image
    ~stage:Build
    ?tag
    ~artifacts:(Gitlab_ci.Util.artifacts ["packages/$DISTRIBUTION/$RELEASE"])
    ~script:
      [cargo_network_hack; "./scripts/ci/build-debian-packages.sh " ^ target]

(* data packages. we build them once *)
let job_build_data_packages =
  make_package_build_job
    "oc.build-data_packages"
    ~__POS__
    ~description:"Build the Debian packages that contain Tezos data."
    ~variables:[("DISTRIBUTION", "debian"); ("RELEASE", "trixie")]
    ~target:"zcash"

(* These jobs build the packages in a matrix using the
   build dependencies images *)
let job_build =
  Cacio.parameterize @@ fun distro ->
  Cacio.parameterize @@ fun pipeline_type ->
  let matrix =
    (* Set of distro/release/architecture combinations for which we build deb packages.
       A dependency image will be built once for each combination of [RELEASE] and [TAGS]. *)
    [
      [
        ("RELEASE", supported_releases distro pipeline_type);
        ( "TAGS",
          match pipeline_type with
          | Partial -> [tag_amd64]
          | Full | Release -> [tag_amd64; tag_arm64] );
      ];
    ]
  in
  make_package_build_job
    ("oc.build-" ^ Distro.name_for_scripts distro)
    ~__POS__
    ~description:
      (sf "Build the Debian packages for %s." (Distro.name_for_humans distro))
    ~variables:
      [
        ("DISTRIBUTION", Distro.name_for_scripts distro);
        ("DUNE_BUILD_JOBS", "-j 12");
      ]
    ~parallel:(Matrix matrix)
    ~sccache:(Cacio.sccache ())
    ~target:"binaries"
    ~tag:Dynamic

let () =
  (* No merge-request registration: the packages are deprecated and will not
     ship in v26, so paying for them on every merge request and on the merge
     train buys little. debian.daily, below, is what catches packaging
     breakage while v25-release is maintained. See #8406. *)
  Cacio.register_jobs
    Tezos_ci_pipelines.debian_daily
    [
      (Auto, job_build Debian Full);
      (Auto, job_build Ubuntu Full);
      (Auto, job_build_data_packages);
    ] ;
  ()

(* Jobs exported outside this module.
   For now we do not need the Distro module outside of this module,
   so we export instances instead of the functions themselves. *)

let job_build_debian = job_build Debian

let job_build_ubuntu = job_build Ubuntu
