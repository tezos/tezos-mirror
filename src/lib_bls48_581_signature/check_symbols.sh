#!/bin/sh

# Fails if the archive $1 exports a global symbol other than the OCaml
# stubs (caml_) and the symbols of MIRACL Core, which bls48_581_prefix.h
# prefixes with bls48_581_: a generic name (HMAC, RAND_seed, ...) could
# clash with a library linked in the same binary, such as OpenSSL.

set -eu

# Defined symbols have an address (three fields); Mach-O names start with
# an underscore.
unexpected=$(nm -g "$1" |
  awk 'NF == 3 {print $3}' |
  sed 's/^_//' |
  grep -Ev '^(caml_|bls48_581_)' || true)

if [ -n "$unexpected" ]; then
  echo "Unprefixed global symbols in $1:" >&2
  echo "$unexpected" >&2
  exit 1
fi
