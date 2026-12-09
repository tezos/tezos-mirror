# Packaging test keys

The Debian packages and their APT repositories are no longer built. This
directory keeps the test signing keys that `scripts/ci/repository-keys.sh` uses
on non-protected branches, in place of the production keys:

- `test_repo_private_key.key` and `test_repo_private_key_2.key`: the two
  signing subkeys of a single test primary key, base64-encoded.
- `package-signing-key.asc` and `package-signing-key-2.asc`: the matching
  public keys.

`scripts/ci/create_gitlab_package.sh` signs the release binaries and tarballs
with these keys in test pipelines.
