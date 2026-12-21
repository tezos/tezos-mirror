#!/bin/sh

# Make the Python virtual environment of the CI image match the Python
# dependencies of the commit.
#
# Jobs use the virtual environment installed in the [test] CI image, in
# [$HOME/.venv]. The image was built from the [poetry.lock] and
# [pyproject.toml] of an older commit (see [base_images_tag] in
# ci/ci_version.sh), so the environment can be behind the files of the commit
# under test: in the merge request that changes them, and after its merge
# until [base_images_tag] is updated.
#
# The image keeps the [poetry.lock] and [pyproject.toml] it was installed from
# next to the environment (see images/ci/Dockerfile.test). This script
# compares them with the files of the commit:
# - same files: nothing to do, no network access;
# - different files: run [poetry sync] on the environment of the image, which
#   installs, upgrades and removes packages to match the files of the commit.
#   It downloads the packages it needs from PyPI.
#
# Run it before [. $HOME/.venv/bin/activate].
#
# [PYTHON_VENV_PROJECT_DIR] overrides the directory that holds the files and
# the environment of the image, for testing.

set -eu

src_dir="$(cd "$(dirname "$0")/../.." && pwd -P)"
venv_project_dir="${PYTHON_VENV_PROJECT_DIR:-$HOME}"

if cmp -s "$src_dir/poetry.lock" "$venv_project_dir/poetry.lock" &&
  cmp -s "$src_dir/pyproject.toml" "$venv_project_dir/pyproject.toml"; then
  echo "The Python environment of the image was installed from the poetry.lock and pyproject.toml of this commit."
  exit 0
fi

echo "WARNING: the Python environment of the CI image is out of date:"
for file in poetry.lock pyproject.toml; do
  if ! cmp -s "$src_dir/$file" "$venv_project_dir/$file"; then
    echo "  $file differs from $venv_project_dir/$file"
  fi
done
echo "Running [poetry sync], which downloads packages from PyPI in every job"
echo "until the CI images are rebuilt and base_images_tag (ci/ci_version.sh) is updated."

# The environment is [$venv_project_dir/.venv]: the image sets
# [virtualenvs.in-project], so poetry uses the [.venv] of the directory that
# holds [pyproject.toml].
cp "$src_dir/poetry.lock" "$src_dir/pyproject.toml" "$venv_project_dir/"
cd "$venv_project_dir"
poetry sync
