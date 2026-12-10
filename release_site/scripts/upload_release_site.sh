#!/usr/bin/env bash

# Publishes the release site rendered by [render_release_site.sh]: uploads the
# [_release_site] directory to the bucket, and invalidates the CloudFront cache
# so that the site actually updates.

set -eu

REGION="${REGION:-eu-west-1}"

if [ -z "${S3_BUCKET:-}" ]; then
  echo "S3_BUCKET variable is not set, impossible to publish the release site."
  exit 1
fi

if [ -z "${DISTRIBUTION_ID:-}" ]; then
  echo "DISTRIBUTION_ID variable is not set, impossible to create an invalidation."
  exit 1
fi

if [ -z "${AWS_ACCESS_KEY_ID:-}" ] || [ -z "${AWS_SECRET_ACCESS_KEY:-}" ]; then
  echo "The AWS credentials are not found. Make sure AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY are set."
  exit 1
fi

S3_PATH="${S3_BUCKET}${BUCKET_PATH:-}"
site_dir="_release_site"

# [render_release_site.sh] copies style.css last, after every page is
# rendered, so its presence means that the render completed. Keep it last
# there, or replace this check with an explicit marker file.
if [ ! -f "${site_dir}/style.css" ]; then
  echo "No rendered site in ${site_dir}: run render_release_site.sh first."
  exit 1
fi

echo "Syncing rendered site to remote S3 bucket..."
if aws s3 sync "${site_dir}/" "s3://${S3_PATH}/" --exclude "*.md" --region "${REGION}" &&
  aws s3 cp "${site_dir}/style.css" "s3://${S3_PATH}/style.css" \
    --cache-control "max-age=30, must-revalidate" --region "${REGION}"; then
  echo "Deployment successful! Release site available at: ${URL:-https://${S3_BUCKET}}${BUCKET_PATH:-}"
else
  echo "Deployment failed. Please check the configuration and try again."
  exit 1
fi

# Create a CloudFront invalidation so that the site actually updates.
aws cloudfront create-invalidation --distribution-id "$DISTRIBUTION_ID" --paths "/*"
