#!/bin/sh

# Make the opam switch of the CI image match the lock file of the commit.
#
# Jobs use the opam switch installed in their CI image. The image was built
# from the lock file of an older commit (see [base_images_tag] in
# ci/ci_version.sh), so the switch can be behind the lock file of the commit
# under test: in the merge request that changes the lock file, and after its
# merge until [base_images_tag] is updated.
#
# This script runs [make build-deps] on the switch of the image, as
# build.Dockerfile does. When the switch already matches the lock file, opam
# finds nothing to install.
#
# Run it before [eval $(opam env)].

set -eu

src_dir="$(cd "$(dirname "$0")/../.." && pwd -P)"

# [OPAMSWITCH] makes [build-deps] reuse the switch of the image. Without it,
# [build-deps] creates a local switch and builds every dependency.
OPAMSWITCH="$(opam switch show)"
export OPAMSWITCH
make -C "$src_dir" build-deps
