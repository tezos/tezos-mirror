#!/usr/bin/env bash

# Renders the whole release site into [_release_site], without publishing it:
# [upload_release_site.sh] publishes it.
#
# It renders every component's page at once from the built-in catalog in
# [release_site.ml], reading each component's published versions.json. It
# renders nothing that has not already been deployed: the assets and
# versions.json are deployed beforehand by the per-component
# [deploy_release_page_assets.sh] scripts, so this can be re-run at any time to
# regenerate the site without re-running a release.

set -eu

if [ -z "${S3_BUCKET:-}" ]; then
  echo "S3_BUCKET variable is not set, impossible to read the published versions.json files."
  exit 1
fi

if [ -z "${AWS_ACCESS_KEY_ID:-}" ] || [ -z "${AWS_SECRET_ACCESS_KEY:-}" ]; then
  echo "The AWS credentials are not found. Make sure AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY are set."
  exit 1
fi

dune build release_site/src/

RELEASE_SITE="_build/default/release_site/src/release_site.exe"

# Render into a fixed workspace directory so that the CI job can keep it as an
# artifact, and so that [upload_release_site.sh] can find it.
site_dir="_release_site"
rm -rf "${site_dir}"
mkdir -p "${site_dir}"

# Render every component's page from its published versions.json into [site_dir],
# mirroring the site layout (octez at the root, each other component under its
# own subdirectory). The octez tab also emits the RSS [feed.xml], driven by the
# built-in catalog.
echo "Rendering release site..."
$RELEASE_SITE \
  --bucket "${S3_BUCKET}" --url "${URL:-${S3_BUCKET}}" --path "${BUCKET_PATH:-}" \
  --output-dir "${site_dir}"

# The stylesheet is shared by every page and lives at the root of the site.
# Keep this copy last: [upload_release_site.sh] checks for style.css to know
# that the render completed.
cp "./docs/release_page/style.css" "${site_dir}/style.css"

echo "Release site rendered into ${site_dir}."
