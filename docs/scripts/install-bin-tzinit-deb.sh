#!/bin/sh

# Install the Octez Tzinit packages (see docs/introduction/tzinit-packages.rst)
# from https://apt.tzinit.org, and check that the installed node, baker and DAL
# node run.
#
# Usage: install-bin-tzinit-deb.sh
#
# Run as root in a fresh Debian or Ubuntu container, never directly on a
# workstation: it adds an APT repository and installs packages. To run it
# locally, use test_install_scripts.sh (make -C docs installcheck).
#
# The distribution is read from /etc/os-release. Tzinit publishes a single
# suite per distribution, trixie for Debian and noble for Ubuntu; the noble
# packages are used on every Ubuntu release.

set -eu

export DEBIAN_FRONTEND=noninteractive

. /etc/os-release

set -x

apt-get update

case "$ID" in
debian)
  apt-get install -y extrepo
  extrepo enable tzinit
  ;;
ubuntu)
  apt-get install -y gpg curl
  mkdir -p /etc/apt/keyrings
  curl -fsS https://apt.tzinit.org/keys/tzinit.asc |
    gpg --dearmor -o /etc/apt/keyrings/tzinit.gpg
  echo "deb [signed-by=/etc/apt/keyrings/tzinit.gpg] https://apt.tzinit.org/ubuntu noble main" \
    > /etc/apt/sources.list.d/tzinit-octez.list
  ;;
*)
  echo "Unsupported distribution: $ID" >&2
  exit 1
  ;;
esac

apt-get update
# Install the tested packages explicitly rather than through the
# recommendations of octez-baker.
apt-get install -y --no-install-recommends octez-baker octez-dal-node
octez-node --version
octez-baker --version
octez-dal-node --version
