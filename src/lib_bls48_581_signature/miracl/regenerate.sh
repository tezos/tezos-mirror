#!/bin/sh
#
# SPDX-License-Identifier: MIT
# SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
#
# Regenerates the vendored MIRACL Core files for BLS48-581.
#
# Usage: regenerate.sh <path to a MIRACL Core checkout>
#
# The checkout should be at the commit named in ../README.md. The script
# works on a copy and leaves the checkout untouched.

set -eu

if [ $# -ne 1 ]; then
  echo "Usage: $0 <path to a MIRACL Core checkout>" >&2
  exit 1
fi

miracl=$1
here=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

echo "MIRACL Core commit: $(git -C "$miracl" rev-parse HEAD)"
cp -r "$miracl/c/." "$work/"
cd "$work"
# config64.py deletes the sources it generates once it has compiled them.
sed -i.bak 's/^        delete_file(file)$/        pass/' config64.py
# Option 39 is BLS48581.
python3 config64.py -o 39 > /dev/null

for f in \
  arch.h core.h \
  big_584_60.c big_584_60.h config_big_584_60.h \
  config_field_BLS48581.h config_curve_BLS48581.h \
  fp_BLS48581.c fp_BLS48581.h fp2_BLS48581.c fp2_BLS48581.h \
  fp4_BLS48581.c fp4_BLS48581.h fp8_BLS48581.c fp8_BLS48581.h \
  fp16_BLS48581.c fp16_BLS48581.h fp48_BLS48581.c fp48_BLS48581.h \
  ecp_BLS48581.c ecp_BLS48581.h ecp8_BLS48581.c ecp8_BLS48581.h \
  pair8_BLS48581.c pair8_BLS48581.h \
  rom_field_BLS48581.c rom_curve_BLS48581.c \
  hash.c hmac.c oct.c rand.c; do
  cp "$f" "$here/$f"
done
cp "$miracl/LICENSE.txt" "$miracl/NOTICE.txt" "$here/"
echo "Done."
