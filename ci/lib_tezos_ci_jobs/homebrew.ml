(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2024 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

let only_if =
  Cacio.Condition.changes
    [
      "scripts/packaging/homebrew_release.sh";
      "images/scripts/install-gcloud.sh";
      "scripts/packaging/homebrew_install.sh";
      "scripts/packaging/octez/homebrew/Formula/*";
      "scripts/version.sh";
    ]

open Tezos_ci
module CI = Cacio.Shared

let image = Images.Base_images.debian_homebrew_trixie

let job_create_homebrew_formula =
  CI.job
    "oc.create-homebrew-formula"
    ~__POS__
    ~stage:Build
    ~description:
      "Create a Homebrew formula from a template using the homebrew_release.sh \
       script"
    ~arch:Amd64
    ~image
    ~artifacts:
      (Gitlab_ci.Util.artifacts
         ~expire_in:(Duration (Days 1))
         ["public/homebrew/*"])
    ~only_if
    ~script:["./scripts/packaging/homebrew_release.sh"]

let () =
  (* No merge-request registration: the formula is deprecated and will not
     ship in v26, so paying for it on every merge request and holding the
     merge train on it buys little. homebrew.daily, below, is what catches
     breakage while v25-release is maintained. See #8406. *)
  Cacio.register_jobs
    Tezos_ci_pipelines.homebrew_daily
    [(Auto, job_create_homebrew_formula)]
