#!/usr/bin/env bash
# Test the different Octez installation scenarios documented in howtoget.rst.
#
# The scenarios are implemented by separate scripts, which are both:
# - called by this script within the appropriate Docker containers, and
# - included in howtoget.rst, wholly or in smaller chunks.
# Exception: the install-bin-* scenarios run install-bin-tzinit-deb.sh, which
# installs the Tzinit packages described in tzinit-packages.rst.
#
# The scenarios tested by this script can be called by the Makefile
# so that you can test them locally before committing.

# Ubuntu Noble 24.04 LTS:
UBUNTU_24_04=public.ecr.aws/lts/ubuntu:24.04_stable

# Ubuntu 26.04 LTS:
UBUNTU_26_04=ubuntu:26.04

# Debian stable
DEBIAN_TRIXIE=debian:trixie

SCRIPT_DIR="$(cd "$(dirname "$0")" && echo "$(pwd -P)/")"
DOCS_DIR="$(dirname "$SCRIPT_DIR")"

usage() {
  cat >&2 << !EOF
usage:
  $0 <test-name>
where <test-name> can be:
* install-bin-26.04
* install-bin-24.04
* install-bin-trixie
* compile-release-sources-trixie
* compile-sources-trixie
* compile-sources-oracular
* install-python-26.04
* install-python-24.04
!EOF
}

set -e

if [ -z "$1" ]; then
  usage
  exit 1
fi

for test_case in "$@"; do
  case "$test_case" in
  "install-bin-26.04")
    docker run --rm -i -v "$DOCS_DIR/..":/Tezos "$UBUNTU_26_04" /Tezos/docs/scripts/install-bin-tzinit-deb.sh
    ;;
  "install-bin-24.04")
    docker run --rm -i -v "$DOCS_DIR/..":/Tezos "$UBUNTU_24_04" /Tezos/docs/scripts/install-bin-tzinit-deb.sh
    ;;
  "install-bin-trixie")
    docker run --rm -i -v "$DOCS_DIR/..":/Tezos "$DEBIAN_TRIXIE" /Tezos/docs/scripts/install-bin-tzinit-deb.sh
    ;;
  "compile-release-sources-trixie")
    docker run --rm -i -v "$DOCS_DIR/introduction":/Scripts ocaml/opam:debian-13 /Scripts/compile-sources.sh tezos/tezos latest-release
    ;;
  "compile-sources-trixie")
    docker run --rm -i -v "$DOCS_DIR/introduction":/Scripts ocaml/opam:debian-13 /Scripts/compile-sources.sh tezos/tezos master
    ;;
  "compile-sources-oracular")
    docker run --rm -i -v "$DOCS_DIR/introduction":/Scripts ocaml/opam:ubuntu-24.10 /Scripts/compile-sources.sh tezos/tezos master
    ;;
  # The install-python-* cases run [poetry install] in the working tree, as
  # root. [POETRY_VIRTUALENVS_IN_PROJECT=false] keeps Poetry from installing
  # into a [.venv] that the working tree may already have.
  "install-python-26.04")
    docker run --rm -i -e POETRY_VIRTUALENVS_IN_PROJECT=false -v "$DOCS_DIR/..":/Tezos "$UBUNTU_26_04" /Tezos/docs/developer/install-python-debian-ubuntu.sh /Tezos
    ;;
  "install-python-24.04")
    docker run --rm -i -e POETRY_VIRTUALENVS_IN_PROJECT=false -v "$DOCS_DIR/..":/Tezos "$UBUNTU_24_04" /Tezos/docs/developer/install-python-debian-ubuntu.sh /Tezos
    ;;
  *)
    echo "unknown test name: '$test_case'"
    usage
    exit 1
    ;;

  esac

  echo "test $test_case
  $?"
  echo "*******************************************************************"
done

exit 0
