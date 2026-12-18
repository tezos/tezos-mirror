#!/usr/bin/env bash
# SPDX-License-Identifier: MIT
# SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
#
# Run with bash scripts/test_proto_manager_docs.sh from the repository root.
# The sourced functions read these variables. RST markup uses literal backticks.
# shellcheck disable=SC2034,SC2016
set -euo pipefail

# Load just the documentation steps, without running the command-line driver.
# shellcheck source=/dev/null
source <(sed -nE '/^function (alpha_rst|docs_helper_fit_changelog_title|docs_helper_adjust_protocol_source_for_copy|docs_commit_0[3459]_[a-z_]+|finalize_docs)\(\)/,/^}/p' scripts/proto_manager.sh)

commit() { :; }
commit_if_changes() { :; }
log_blue() { :; }
log_cyan() { :; }
log_green() { :; }
warning() {
  echo "$*" >&2
  exit 1
}

# Editors maintain these notes in both the template and the live changelog.
editor_notes() {
  sed -n '/^\.\. Notes for the editors/,/^Protocol Alpha$/p'
}
notes=$(editor_notes < docs/protocols/alpha.rst)
[[ -n $notes ]]
diff -u <(echo "$notes") <(alpha_rst Ushuaia2 Ushuaia 026_ushuaia2 | editor_notes)

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"
git init -q
mkdir -p docs/{protocols,introduction,v027}
# Stub only the RPC generation target of finalize_docs.
printf 'vienna/rpc.rst:\n\ttouch $@\n' > docs/Makefile
touch docs/index.rst
echo '.. _consensus_key_v027:' > docs/v027/keys.rst

command=stabilise
source_is_snapshotted=false
protocol_source=alpha
capitalized_source=Alpha
label=v027
capitalized_label=V027
full_label=vienna
new_protocol_name=027_PtVienna
new_versioned_name=027_v027
doc_label=vienna

check_title() {
  local title="Protocol $1"
  local underline
  underline=$(grep -A1 -Fx "$title" "$page" | tail -n 1)
  [[ $underline =~ ^=+$ && ${#underline} -ge ${#title} ]]
}

# A long name already needs a longer underline before finalization.
(
  new_versioned_name=027_wavestone
  label=wavestone
  capitalized_label=Wavestone
  page=docs/protocols/027_wavestone.rst
  alpha_rst Ushuaia2 Ushuaia 026_ushuaia2 > "$page"
  docs_commit_04_fix_protocols_rst
  check_title Wavestone
)

page=docs/protocols/027_v027.rst
for is_snapshot in false true; do
  alpha_rst Ushuaia2 Ushuaia 026_ushuaia2 > docs/protocols/alpha.rst
  git add docs/protocols/alpha.rst
  docs_commit_03_move_or_copy_protocols_index
  docs_commit_04_fix_protocols_rst
  check_title V027
  docs_commit_05_reset_alpha_rst
  diff -u <(alpha_rst V027 Ushuaia2 027_v027) docs/protocols/alpha.rst
  if [[ $is_snapshot == false ]]; then rm "$page"; fi
done

changes=docs/introduction/breaking_changes.rst
cat > "$changes" << 'RST'
- :ref:`old_breaking_changes`

.. _old_breaking_changes:

Old

.. _alpha_breaking_changes:

Development Protocol Alpha
--------------------------

:doc:`Full Protocol Alpha Changelog<../protocols/alpha>`

.. Keep these notes under Alpha.

.. _alpha_example:
.. _example_alpha:

Alpha uses alphabetical order. Keep V027suffix. See :ref:`consensus key <consensus_key_alpha>`,
:ref:`alpha_example`, :ref:`example_alpha` and :src:`src/proto_alpha/lib_protocol/main.ml`.

.. _next_breaking_changes:

Next
RST
cp "$changes" original
sed -i 's|protocols/alpha|protocols/other|' "$changes"
cp "$changes" malformed
if docs_commit_09_update_breaking_changes 2> error; then exit 1; fi
grep -q 'Cannot locate the Alpha' error
cmp malformed "$changes"

cp original "$changes"
source_is_snapshotted=true
docs_commit_09_update_breaking_changes
sed -n '/^\.\. _alpha_breaking_changes:/,$p' "$changes" > alpha
grep -Fq 'Alpha uses alphabetical order' alpha
cp original "$changes"
source_is_snapshotted=false
docs_commit_09_update_breaking_changes
grep -Fq 'V027 uses alphabetical order' "$changes"
grep -Fq '.. _v027_example:' "$changes"
grep -Fq ':ref:`v027_example`' "$changes"
grep -Fq 'src/proto_027_PtVienna/lib_protocol/main.ml' "$changes"
sed -n '/^\.\. _alpha_breaking_changes:/,$p' "$changes" > alpha
grep -Fq 'Keep these notes' alpha
grep -Fq '(No breaking changes yet.)' alpha
grep -Fq 'Next' alpha
if grep -Fq 'alphabetical' alpha; then exit 1; fi

cat >> "$page" << 'RST'

.. _example_v027:
.. _v027_example:

When V027 activates, see :ref:`example_v027` and :ref:`v027_example`.
:ref:`key <consensus_key_v027>` :doc:`../v027/pq_accounts`
RST
git add docs
protocol_source=v027
finalize_docs
page=docs/protocols/027_vienna.rst
check_title Vienna
grep -Fq 'When Vienna activates' "$page"
for file in "$page" "$changes"; do
  grep -Fq '.. _example_vienna:' "$file"
  grep -Fq '.. _vienna_example:' "$file"
  grep -Fq ':ref:`example_vienna`' "$file"
  grep -Fq ':ref:`vienna_example`' "$file"
done
grep -Fq '.. _consensus_key_vienna:' docs/vienna/keys.rst
grep -Fq '<consensus_key_vienna>' "$changes"
grep -Fq 'Vienna uses alphabetical order. Keep V027suffix.' "$changes"
grep -Fq '<consensus_key_vienna>' "$page"
grep -Fq '../vienna/pq_accounts' "$page"
grep -Fq './027_vienna' docs/protocols/alpha.rst
