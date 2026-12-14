#!/bin/sh

# Make the opam switch of the CI image match the lock file of the commit.
#
# Jobs use the opam switch installed in their CI image. The image was built
# from the lock file of an older commit (see [base_images_tag] in
# ci/ci_version.sh), so the switch can be behind the lock file of the commit
# under test: in the merge request that changes the lock file, and after its
# merge until [base_images_tag] is updated.
#
# The image records the checksum of the lock file it was built from (see
# images/ci/Dockerfile.build). This script compares it with the lock file of
# the commit:
# - same checksum: nothing to do;
# - different checksum: run [make build-deps] on the switch of the image, as
#   build.Dockerfile does;
# - no checksum in the image: run [make build-deps] too. This is the case of
#   the images built before the checksum was recorded. When the switch
#   already matches the lock file, opam finds nothing to install.
#
# Run it before [eval $(opam env)].
#
# [OCTEZ_DEPS_LOCK_CHECKSUM_FILE] overrides the location of the recorded
# checksum, for testing.

set -eu

src_dir="$(cd "$(dirname "$0")/../.." && pwd -P)"
lock_file="$src_dir/opam/virtual/octez-deps.opam.locked"
checksum_file="${OCTEZ_DEPS_LOCK_CHECKSUM_FILE:-/home/tezos/octez-deps.opam.locked.sha256}"

if [ -f "$checksum_file" ]; then
  image_checksum="$(cat "$checksum_file")"
  commit_checksum="$(sha256sum "$lock_file" | cut -d ' ' -f 1)"
  if [ "$image_checksum" = "$commit_checksum" ]; then
    echo "The opam switch of the image was installed from the lock file of this commit ($commit_checksum)."
    exit 0
  fi
  echo "The opam switch of the image was installed from another lock file:"
  echo "  image:  $image_checksum"
  echo "  commit: $commit_checksum ($lock_file)"
else
  echo "$checksum_file not found: this image does not record the lock file its opam switch was installed from."
fi

echo "Running [make build-deps] to install the dependencies of this commit."

# [OPAMSWITCH] makes [build-deps] reuse the switch of the image. Without it,
# [build-deps] creates a local switch and builds every dependency.
OPAMSWITCH="$(opam switch show)"
export OPAMSWITCH
make -C "$src_dir" build-deps
