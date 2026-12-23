#!/bin/sh

set -eu

# use opam proxy, if available
# Respect an OPAMFETCH inherited from the environment (set by the Dockerfile),
# falling back to the legacy /tmp location when run standalone.
# shellcheck disable=SC2034
OPAMFETCH="${OPAMFETCH:-/tmp/kiss-fetch.sh}"
# shellcheck disable=SC2034
KISSCACHE="http://kisscache.kisscache.svc.cluster.local"

# When running the script manually, version.sh is in: scripts/
# But in the Dockerfile, the script is copied to: ./
if [ -e scripts/version.sh ]; then
  . scripts/version.sh
else
  # shellcheck source=scripts/version.sh
  . version.sh
fi

# Download the GitHub archive of the pinned commit rather than cloning it, so
# that the download goes through kisscache like every other GitHub download of
# the image build: after the first build it is a cache hit, and the build no
# longer depends on GitHub being reachable from the runner. The archive holds
# the same files as a checkout of the commit. GitHub generates it on the fly,
# so its bytes, unlike its contents, may change: do not pin its checksum.
opam_repository_url="https://github.com/ocaml/opam-repository/archive/${opam_repository_tag}.tar.gz"
echo "Download opam repository at ${opam_repository_tag}"
if command -v kiss-fetch.sh > /dev/null 2>&1; then
  kiss-fetch.sh -o opam-repository.tar.gz "$opam_repository_url"
else
  echo "Warning: kiss-fetch.sh missing, downloading from GitHub directly"
  curl --fail --silent --show-error --location --retry 3 \
    -o opam-repository.tar.gz \
    "$opam_repository_url"
fi
mkdir opam-repository
# The archive holds a single top-level directory, opam-repository-<commit>/:
# --strip-components=1 drops it, so the files land in opam-repository/.
tar -xzf opam-repository.tar.gz -C opam-repository --strip-components=1
rm opam-repository.tar.gz
cd opam-repository
rm -rf .github .gitignore .gitattributes
# Use the content-addressed opam cache as an archive mirror. A bare copy of
# opam-repository carries no archive-mirrors, so opam fetches sources from
# their upstream URLs only. GitHub regenerates its on-the-fly archive tarballs
# (archive/refs/tags/*.tar.gz), so those bytes drift from the md5/sha512 pinned
# in opam-repository and [opam admin add-hashes] then fails verification (e.g.
# "Could not get hash for ambient-context.0.1.0"). The opam cache stores
# archives by hash, so it always returns the original, matching bytes.
echo 'archive-mirrors: "https://opam.ocaml.org/cache"' >> repo
cd ..

echo "Add package: octez-deps"
mkdir -p opam-repository/packages/octez-deps/octez-deps.dev
cp octez-deps.opam.locked opam-repository/packages/octez-deps/octez-deps.dev/opam

echo "Add package: release-tools-deps"
mkdir -p opam-repository/packages/release-tools-deps/release-tools-deps.dev
cp release-tools-deps.opam.locked opam-repository/packages/release-tools-deps/release-tools-deps.dev/opam

echo "Add packages: dream-httpaf, dream"
mkdir -p 'opam-repository/packages/dream-httpaf/dream-httpaf.1.0.0~alpha4-octez'
cp dream-httpaf.opam.locked 'opam-repository/packages/dream-httpaf/dream-httpaf.1.0.0~alpha4-octez/opam'
mkdir -p 'opam-repository/packages/dream/dream.1.0.0~alpha8-octez'
cp dream.opam.locked 'opam-repository/packages/dream/dream.1.0.0~alpha8-octez/opam'

echo "Add package: cohttp"
mkdir -p 'opam-repository/packages/cohttp/cohttp.5.3.1~octez'
cp cohttp.opam.locked 'opam-repository/packages/cohttp/cohttp.5.3.1~octez/opam'
mkdir -p 'opam-repository/packages/cohttp-lwt/cohttp-lwt.5.3.1~octez'
cp cohttp-lwt.opam.locked 'opam-repository/packages/cohttp-lwt/cohttp-lwt.5.3.1~octez/opam'
mkdir -p 'opam-repository/packages/cohttp-lwt-unix/cohttp-lwt-unix.5.3.1~octez'
cp cohttp-lwt-unix.opam.locked 'opam-repository/packages/cohttp-lwt-unix/cohttp-lwt-unix.5.3.1~octez/opam'

echo "Add package: dummy-tezos"
# This package adds some constraints to the solution found by the opam solver.
dummy_pkg=octez-dummy
dummy_opam_dir="opam-repository/packages/${dummy_pkg}/${dummy_pkg}.dev"
dummy_opam="${dummy_opam_dir}/opam"
mkdir -p "${dummy_opam_dir}"
echo 'opam-version: "2.0"' > "$dummy_opam"
echo "depends: [ \"ocaml\" { = \"$ocaml_version\" } ]" >> "$dummy_opam"
echo 'conflicts:[' >> "$dummy_opam"
grep -r "^flags: *\[ *avoid-version *\]" -l opam-repository/packages |
  LC_COLLATE=C sort -u |
  while read -r f; do
    f=$(dirname "$f")
    f=$(basename "$f")
    p=$(echo "$f" | cut -d '.' -f '1')
    v=$(echo "$f" | cut -d '.' -f '2-')
    echo "\"$p\" {= \"$v\"}" >> $dummy_opam
  done
# FIXME: https://gitlab.com/tezos/tezos/-/issues/5832
# opam unintentionally picks up a windows dependency. We add a
# conflict here to work around it.
echo '"ocamlbuild" {= "0.14.2+win" }' >> $dummy_opam
echo ']' >> "$dummy_opam"

# Display the file for debugging.
echo "Contents of $dummy_opam:"
cat "$dummy_opam"

echo "Remove all packages which are not needed by the packages we actually want."
# - octez-deps, i.e. the set of transitive dependencies of Octez
# - $dummy_pkg, our additional constraints
# - ocaml-base-compiler has to be explicitely listed for the solver
#   to not prefer the "variant" `system` of the compiler
# - odoc is used by the CI to generate the doc.
# - ledgerwallet is an optional dependency of signer-backends.unix
#   we want to have when building released binaries
# - caqti-driver-postgresq is needed by tps measurement software to
#   read tezos-indexer databases

case "$(uname -m)" in
"x86_64")
  arch="x86_64"
  ;;
"aarch64")
  arch="arm64"
  ;;
*)
  arch="unknown"
  ;;
esac

cd opam-repository

# Remove package versions that opam does not see. opam compares versions like
# Debian does, so for instance it considers [ocaml-variants.5.5.0+introcaml] and
# [ocaml-variants.5.5.0+introcaml0] to be the same version, and only loads one
# of them. [opam admin filter] does not remove the other one, which would then
# remain in the repository and make [opam list --all] in Dockerfile.build
# return a package that cannot be installed.
opam admin list --all --all-versions --short --columns=package |
  LC_COLLATE=C sort > ../visible-packages
for d in packages/*/*; do echo "${d##*/}"; done |
  LC_COLLATE=C sort |
  LC_COLLATE=C comm -23 - ../visible-packages |
  while read -r package_version; do
    echo "Remove ${package_version}, which opam does not see."
    rm -rf "packages/${package_version%%.*}/${package_version}"
  done
rm ../visible-packages

OPAMSOLVERTIMEOUT=600 opam admin filter --yes --resolve \
  "octez-deps,release-tools-deps,ocaml,ocaml-base-compiler,odoc,ledgerwallet,caqti-driver-postgresql,$dummy_pkg" \
  --environment "os=linux,arch=$arch,os-family=alpine,os-distribution=alpine"

# Clean up: remove packages that we do not actually want to install.
rm -rf packages/"$dummy_pkg" packages/octez-deps packages/release-tools-deps

# Retry mechanism for [opam admin add-hashes]
# The [opam admin add-hashes] command often hangs when fetching hashes from erratique.ch.
# To mitigate this, we implement a retry mechanism with exponential backoff.
# This approach retries the command up to 3 times with increasing delays between attempts.
# If the command fails, it waits for a specified delay before retrying.
# The delay increases exponentially to reduce the load on the server and give it time to recover.
MAX_RETRIES=3
# Initial delay, in seconds.
# Actual delays are 10, 30 and 90 seconds.
RETRY_DELAY=10

echo "Add safer hashes."
opam admin list --short | while read -r line; do
  for i in $(seq 1 $MAX_RETRIES); do
    if opam admin add-hashes sha256 sha512 -p "$line"; then
      break
    else
      echo "Failed to add hashes. Attempt $i of $MAX_RETRIES ❌"
      if [ "$i" -lt $MAX_RETRIES ]; then
        echo "Retrying in $RETRY_DELAY seconds..."
        sleep $RETRY_DELAY
        # Use exponential backoff
        RETRY_DELAY=$((RETRY_DELAY * 3))
      else
        echo "All attempts to add hashes failed. 🚨"
        exit 1
      fi
    fi
  done
done

cd ..
