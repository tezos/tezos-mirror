#!/bin/sh

set -e

script_dir="$(cd "$(dirname "$0")" && echo "$(pwd -P)/")"
src_dir="$(dirname "$script_dir")"

#shellcheck source=scripts/version.sh
. "$script_dir"/version.sh

# make sure that this variable is declared
ocaml_version=${ocaml_version:?}

create_opam_switch() {
  [ -n "$1" ] || {
    echo "create_opam_switch expects a non-empty argument"
    return 1
  }
  opam switch create "$1" --repositories=tezos "ocaml-base-compiler.$ocaml_version" --no-install
}

if [ "$1" = "--dev" ]; then
  dev=yes
else
  dev=
fi

# if the variable is defined in the environment, re-export them for
# opam to pick them up. Otherwise they are ignored.
if [ -e "$KISSCACHE" ]; then
  export KISSCACHE="$KISSCACHE"
  export OPAMFETCH="$OPAMFETCH"
fi

# $OPAMSWITCH variable makes the following commands fail if the switch referred
# to by it does not exist. Since we're going to create it later, for now let's
# pretend it's not set.
opamswitch="$OPAMSWITCH"
unset OPAMSWITCH

echo "Use opam repository commit: $opam_repository_tag"
opam_repository="https://github.com/ocaml/opam-repository.git#$opam_repository_tag"
# [set-url] fails when the repository is not registered yet (a fresh opam root),
# which is expected, so only its output is silenced. [add] is the fallback that
# must work: let it report, and fail the script if it does not -- otherwise the
# repository is missing and the build only fails much later, with an unrelated
# message such as "dune: not found".
if ! opam repository set-url tezos --dont-select "$opam_repository" > /dev/null 2>&1; then
  opam repository add tezos --dont-select "$opam_repository"
fi

# Note: there should be no need to 'opam update' since 'opam repository add/set-url'
# should have fetched already and the repository cannot change since it is
# a specific commit.

OPAMSWITCH="$opamswitch"

# If $OPAMSWITCH is set to a non-existent switch, such a switch should be created.
if [ -n "$OPAMSWITCH" ]; then
  if ! opam env --set-switch > /dev/null; then
    echo "Creating local switch $OPAMSWITCH..."
    create_opam_switch "$OPAMSWITCH"
  else
    echo "$OPAMSWITCH already exists. Installing dependencies."
  fi
  eval "$(opam env --switch="$OPAMSWITCH" --set-switch)"
else
  if [ ! -d "$src_dir/_opam" ]; then
    create_opam_switch "$src_dir"
  fi

  if [ ! -d "$src_dir/_opam" ]; then
    echo "Failed to create the opam switch"
    exit 1
  fi
fi

eval "$(opam env --shell=sh)"

# Check if the default opam repo was set in this switch
default_switch=
if opam remote -s | grep -q default; then
  default_switch=yes
fi

# remove the default repo so install tezos dependencies
opam repository remove default > /dev/null 2>&1

if [ "$(ocaml -vnum)" != "$ocaml_version" ]; then
  # If not removed, automatically installed dependencies would be
  # (tried to be) rebuilt in their old version with the new compiler
  # while they will probably be updated (and at least reinstalled)
  # by the next steps of the script
  opam remove -a --yes
  OPAMCLI=2.0 opam install --yes --unlock-base "ocaml-base-compiler.$ocaml_version"
fi

OPAMREQV="2.3.0"
OPAMV="$(opam --version)"

# Use the opam cache by default
# Third party packages are too often unreliable
if [ "$(printf '%s\n' "$OPAMREQV" "$OPAMV" | sort -V | head -n1)" = "$OPAMREQV" ]; then
  opam option --global 'archive-mirrors="https://opam.ocaml.org/cache"'
else
  echo "Your opam version is less than the advised ${OPAMREQV}. The installation may fail and we suggest to upgrade opam."
  echo "The recommended way to install/upgrade opam is by doing"
  echo '  bash -c "sh <(curl -fsSL https://opam.ocaml.org/install.sh)"'
  echo "See: https://opam.ocaml.org/doc/Install.html#Binary-distribution"
fi

# Must be done before using 'opam install' to install packages that depend on Rust.
"$script_dir"/install_build_deps.rust.sh

# Opam < 2.1 requires opam-depext as a plugin, later versions include it
# natively:
case $(opam --version) in
2.0.*)
  opam install --yes opam-depext
  ;;
esac

export OPAMYES="${OPAMYES:=true}"

# install_build_deps.sh calls install_build_deps.rust.sh which checks whether
# Rust is installed with the right version and explains how to install it if
# needed, so here we only make opam acknowledge that we have a Rust compiler
# we installed on our own.
# If we use opam depext, it will probably not install the right version.
OPAMASSUMEDEPEXTS=true opam install conf-rust conf-rust-2021

# Opam < 2.1 uses opam-depext as a plugin, later versions provide the option `--depext-only`.
# We assume Opam >= 2.0.0 (2.0.0 was released in 2018; Debian Buster already had Opam 2.0.3).
case $(opam --version) in
2.0.*)
  opam pin add -n -y --locked=locked octez-deps opam/virtual/ && opam depext octez-deps
  opam pin remove octez-deps
  ;;
*) opam install --depext-only opam/virtual/octez-deps.opam.locked ;;
esac

opam install opam/virtual/octez-deps.opam.locked --deps-only --criteria="-notuptodate,-changed,-removed"

if [ "$1" = "--tps" ]; then
  opam install caqti-driver-postgresql
fi

# Install the Sapling parameters where Octez executables look for them
# (see [find_params] in src/lib_sapling/rustzcash.ml). They are committed in
# this repository, in images/ci/zcash-params.
#
# Two Docker builds copy this script without that directory, so the [else]
# branch only reports and continues:
# - build.Dockerfile: the executables it produces run in the alpine runtime
#   image, which has the parameters in /usr/share/zcash-params (see
#   images/ci/Dockerfile.runtime), the last directory [find_params] tries;
# - images/base-images/Dockerfile.debian-build: the jobs that use the image
#   (docs/introduction/compile-sources.sh) clone the repository and run
#   [make build-deps] again, which installs the parameters.
zcash_params_src="$src_dir/images/ci/zcash-params"
if [ -d "$zcash_params_src" ]; then
  mkdir -p "$OPAM_SWITCH_PREFIX/share/zcash-params"
  cp "$zcash_params_src"/sapling-output.params \
    "$zcash_params_src"/sapling-spend.params \
    "$OPAM_SWITCH_PREFIX/share/zcash-params/"
else
  echo "$zcash_params_src not found, not installing the Sapling parameters."
fi

# add back the default repo if asked to or it was present in the first
# place.  we add the rank here even if it wasn't there just to be on
# the safe side
if [ -n "$default_switch" ] || [ -n "$dev" ]; then
  opam remote add default --rank=-1 > /dev/null 2>&1 || true
fi

# install dev dependencies if asked
if [ -n "$dev" ]; then
  # Note: ocaml-lsp-server.1.6.0 dependencies are not constrained
  # enough (for [ppx_yojson_conv_lib] in particular), so we add a
  # minimal bound to ensure it won’t be picked by opam.
  # utop is constrained to avoid reinstalling in all the times.
  opam install --yes opam/virtual/octez-deps.opam.locked opam/virtual/octez-dev-deps.opam opam/virtual/release-tools-deps.opam --deps-only --criteria="-changed,-removed"
fi
