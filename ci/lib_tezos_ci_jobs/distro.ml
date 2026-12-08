(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) 2026 Nomadic Labs. <contact@nomadic-labs.com>               *)
(*                                                                           *)
(*****************************************************************************)

(* "Distribution" would be a more proper name but the "Distro" slang
   makes it more clear that we are talking about a Linux distribution
   and not about the distribution of something else. (Also it's shorter.) *)

type name = Debian | Ubuntu

let name_for_humans = function Debian -> "Debian" | Ubuntu -> "Ubuntu"

let name_for_scripts distro = String.lowercase_ascii (name_for_humans distro)

(* The set of Debian/Ubuntu releases Octez ships packages for.
   Editing this affects base-image builds (base_images.ml),
   the Full debian-repository test matrix (debian_repository.ml),
   and security scans (security_scans.ml). *)
let supported_releases = function
  | Debian -> ["trixie"]
  | Ubuntu -> ["22.04"; "24.04"; "26.04"]
