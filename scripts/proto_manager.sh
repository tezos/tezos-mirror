#!/usr/bin/env bash

##############################################################################
#                                                                            #
# SPDX-License-Identifier: MIT                                               #
# SPDX-FileCopyrightText: 2024 Nomadic Labs <contact@nomadic-labs.com>       #
#                                                                            #
##############################################################################

set -e

## The script may create commits. Keep track of the number of commits to clean up in case of an error
commits=0
is_snapshot=false
source_hash=""
source_label=""
long_hash=""
short_hash=""
capitalized_label=""
doc_label=""

## Set to true when stabilising from an already snapshotted protocol
## (e.g. 025_PsUshuai) rather than from a development one (e.g. alpha).
## In that case the source directory name, the source label and the source
## documentation directory are three different things, see
## compute_source_names().
source_is_snapshotted=false
## Label of the source protocol, as used in OCaml identifiers and test tags
## (e.g. "alpha", "u025").
## Value of Constants_repr.version_value in the source protocol
## (e.g. "alpha_current", "u025_025").
source_version_value=""
## Documentation directory of the source protocol (e.g. "alpha", "ushuaia").
source_docs_dir=""
## Variant used by src/lib_scoru_wasm to designate the source protocol
## (e.g. "Proto_alpha", "U025").
scoru_source_variant=""

skip_copy_source=""
skip_update_protocol_tests=""
skip_update_source=""
skip_update_tezt_tests=""
skip_misc_updates=""
skip_generate_doc=""
non_interactive=""

## Log colors:
if [[ -t 1 ]]; then
  yellow="\e[33m"
  red="\e[31m"
  blue="\e[34m"
  green="\e[32m"
  cyan="\e[36m"
  magenta="\e[35m"
  blinking="\e[5m"
  reset="\e[0m"
else
  yellow=""
  red=""
  blue=""
  green=""
  cyan=""
  reset=""
  blinking=""
  magenta=""
fi

function error() {
  if [[ $# -eq 2 ]]; then
    echo -e "${red}Error: ${yellow}$1${red} $2${reset}" 1>&2
  else
    echo -e "${red}Error: $*${reset}" 1>&2
  fi
}

function warning() {
  echo -e "${yellow}Warning: $*${reset}" 1>&2
}

function log_blue() {
  echo -e "${blue}$*${reset}"
}

function log_green() {
  echo -e "${green}$*${reset}"
}

function log_cyan() {
  echo -e "${cyan}$*${reset}"
}

function log_magenta() {
  echo -e "${magenta}$*${reset}"
}

function print_and_exit() {
  if [[ $# -ne 2 ]]; then
    error "Exiting because of an error at $0"
  else
    error "Exiting because of an error at $0:$1"
  fi
  if [[ ${commits} -gt 0 ]]; then
    log_green "To clean up git commits run:"
    echo "git reset --hard HEAD~${commits}"
  fi

  log_green "To cleanup other created files after reset --hard"
  echo "rm -rf src/proto_${protocol_target} docs/${label} src/proto_${version}_${short_hash} src/proto_${version}"
  echo "exiting..."
  exit 1
}

function commit() {
  git add "${script_dir}/../"
  # if pre-commit hooks are enabled, run them
  if [[ -f .git/hooks/pre-commit ]]; then
    .git/hooks/pre-commit || true
    git add "${script_dir}/../" || true
  fi
  if [[ -z "$AUTHOR" ]]; then
    if ! git commit -m "${capitalized_label}/$1"; then
      git add "${script_dir}/../"
      if ! git commit -m "${capitalized_label}/$1"; then
        error "Failed to create commit" 1>&2
        print_and_exit 1 "${LINENO}"
      fi
    fi
  else
    if ! git commit -m "${capitalized_label}/$1" --author="${AUTHOR}"; then
      git add "${script_dir}/../"
      if ! git commit -m "${capitalized_label}/$1" --author="${AUTHOR}"; then
        error "Failed to create commit" 1>&2
        print_and_exit 1 "${LINENO}"
      fi
    fi
  fi

  echo -e "${blue}Created commit:${cyan} ${capitalized_label}/$1${reset}"
  commits=$((commits + 1))
}

function commit_if_changes() {
  if [[ $(git status --porcelain | wc -l) -gt 0 ]]; then
    commit "$1"
  fi

}

function commit_no_hooks() {
  git add "${script_dir}/../"
  # if pre-commit hooks are enabled, run them
  if [[ -z "$AUTHOR" ]]; then
    git commit -m "${capitalized_label}/$1" --no-verify
  else
    git commit -m "${capitalized_label}/$1" --no-verify --author="${AUTHOR}"
  fi
  echo -e "${blue}Created commit:${cyan} ${capitalized_label}/$1${reset}"
  commits=$((commits + 1))
}

function commit_no_hooks_if_changes() {
  if [[ $(git status --porcelain | wc -l) -gt 0 ]]; then
    commit_no_hooks "$1"
  fi
}

## Automatically clean and exit on error
trap print_and_exit ERR

function usage() {
  # colored option strings
  f="${green}-f${reset}"
  t="${green}-t${reset}"
  h="${green}-h${reset}"
  s="${green}-s${reset}"
  c="${green}-c${reset}"
  a="${green}-a${reset}"
  d="${green}-d${reset}"
  F="${green}-F${reset}"
  from="${green}--from${reset}"
  to="${green}--to${reset}"
  as="${green}--as${reset}"
  help="${green}--help${reset}"
  stabilise="${green}--stabilise${reset}"
  hash="${green}--hash${reset}"
  finalize_docs="${green}--finalize-docs${reset}"
  copy="${green}--copy${reset}"
  delete="${green}--delete${reset}"
  force_snapshot="${green}--force-snapshot${reset}"
  ## colored vars
  alpha="${red}alpha${reset}"
  rotuma_022="${red}rotuma_022${reset}"
  stockholm_023="${red}stockholm_023${reset}"
  stockholm="${magenta}stockholm${reset}"
  pt_stockholm="${red}023_PtStockh${reset}"
  t024="${red}t024${reset}"
  tallinn="${magenta}tallinn${reset}"
  ps_ushuaia="${red}025_PsUshuai${reset}"
  ushuaia="${magenta}ushuaia${reset}"
  ushuaia2_026="${red}ushuaia2_026${reset}"
  script=${blue}$0${reset}

  echo -e "
${yellow}Usage: ${blue}$0${reset} ${red}[options]${reset}
${red}Options:${reset}
  ${h} , ${help}
    Print this help message.
  ${s}, ${stabilise}
    Stabilise and snapshot a protocol in a single pass.
    Target must be in label_NNN format (e.g., rotuma_022).
  ${hash}
    Updates the hash of a protocol.
  ${finalize_docs}
    Finalize protocol documentation (rename docs folder and update all references).
  ${c}, ${copy}
    Copy a protocol.
  ${d}, ${delete} ${red}<protocol_source_dirname>${reset}
    Delete a protocol from the source code.
  ${green}-y${reset}, ${green}--non-interactive${reset}
    Accept all defaults without prompting (for CI/scripted runs).
  ${f}, ${from} ${red}<protocol_source>${reset}
    The source protocol to stabilise. Either a protocol under development
    (e.g. alpha) or an already snapshotted one (e.g. 025_PsUshuai).
  ${t}, ${to} ${red}<protocol_target>${reset}
    The target protocol (label_NNN format for stabilise).
  ${a}, ${as} ${red}<label>${reset}
    For stabilise, the documentation directory of the source protocol when it
    differs from its label, which happens once ${finalize_docs} has renamed it.

${yellow}tl;dr:${reset}
- To stabilise protocol alpha into rotuma_022 (single-pass stabilise+snapshot):
  ${script} ${stabilise} ${from} ${alpha} ${to} ${rotuma_022}
  or
  ${script} ${s} ${f} ${alpha} ${t} ${rotuma_022}

- To stabilise a new protocol out of an already snapshotted one, for instance
  to propose security fixes on top of it rather than the current alpha:
  ${script} ${stabilise} ${from} ${ps_ushuaia} ${as} ${ushuaia} ${to} ${ushuaia2_026}
  The new protocol migrates from the source protocol, which is kept.
  The changelog of alpha is kept, only the protocol it is compared with is
  updated. The tests comparing protocol numbers with the source protocol are
  listed at the end for review, as their boundary may have to be moved to the
  new protocol.

- To update the hash of a protocol:
  ${script} ${hash} ${f} ${alpha}
  or
  ${script} ${hash} ${from} ${alpha}
To update the hash of a previously snapshotted protocol:
  ${script} ${hash} ${f} ${alpha} ${F}
  or
  ${script} ${hash} ${from} ${alpha} ${force_snapshot}

- To finalize documentation (rename docs folder from code label to human-readable name):
  ${script} ${finalize_docs} ${from} ${t024} ${to} ${tallinn}

- To copy stockholm_023 known as stockholm into beta and link it in the node, client and codec:
  ${script} ${copy} ${from} ${stockholm_023} ${as} ${stockholm} ${to} ${alpha}
  or
  ${script} ${c} ${f} ${stockholm_023} ${a} ${stockholm} ${t} ${alpha}

- To delete a snapshotted protocol from the source code:
  ${script} ${delete} ${pt_stockholm} ${as} ${stockholm}
  or
  ${script} ${d} ${pt_stockholm} ${a} ${stockholm}

- To delete a protocol in stabilisation from the source code:
  ${script} ${delete} ${alpha}
  or
  ${script} ${d} ${alpha}
"
}

# Read command line arguments
while true; do
  case "$1" in
  -h | --help)
    usage
    exit 0
    ;;
  -s | --stabilise)
    command="stabilise"
    shift
    ;;
  --hash)
    command="hash"
    shift
    ;;
  --finalize-docs)
    command="finalize_docs"
    shift
    ;;
  -c | --copy)
    command="copy"
    shift
    ;;
  -d | --delete)
    command="delete"
    protocol_source="$2"
    shift 2
    ;;
  -f | --from)
    protocol_source="$2"
    # Only read hash if the protocol directory exists (not needed for finalize_docs)
    if [[ -f "src/proto_${protocol_source}/lib_protocol/TEZOS_PROTOCOL" ]]; then
      source_hash=$(grep -oP '(?<="hash": ")[^"]*' "src/proto_${protocol_source}/lib_protocol/TEZOS_PROTOCOL")
    fi
    shift 2
    ;;
  -t | --to)
    protocol_target="$2"
    shift 2
    ;;
  -a | --as)
    source_label="$2"
    shift 2
    ;;
  --)
    shift
    break
    ;;
  --force-snapshot | -F)
    is_snapshot=true
    shift
    ;;
  --skip-copy-source)
    skip_copy_source=true
    shift
    ;;
  --skip-protocol-tests)
    skip_update_protocol_tests=true
    shift
    ;;
  --skip-update-source)
    skip_update_source=true
    shift
    ;;
  --skip-update-tezt-tests)
    skip_update_tezt_tests=true
    shift
    ;;
  --skip-misc-updates)
    skip_misc_updates=true
    shift
    ;;
  --skip-generate-doc)
    skip_generate_doc=true
    shift
    ;;
  --non-interactive | -y)
    non_interactive=true
    shift
    ;;
  *)
    break
    ;;
  esac
done

if [[ -z ${command} ]]; then
  echo "No command specified" 1>&2
  usage 1>&2
  print_and_exit 1 "${LINENO}"
fi

## ensure command is known
case ${command} in
stabilise | hash | copy | delete | finalize_docs) ;;
*)
  error "Unknown command: ${command}" 1>&2
  error "Command should be one of stabilise, hash, copy, delete or finalize_docs" 1>&2
  usage 1>&2
  print_and_exit 1 "${LINENO}"
  ;;
esac

case ${command} in
delete) ;;
*)
  if [[ -z ${protocol_source} ]]; then
    error "No protocol source specified" 1>&2
    usage 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  ;;
esac

case ${command} in
stabilise | copy)
  if [[ -z ${protocol_target} ]]; then
    error "No protocol target specified" 1>&2
    usage 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  if [[ ${protocol_source} == "${protocol_target}" ]]; then
    error "Protocol source and target should be different" 1>&2
    usage 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  msg="Will ${command} protocol from 'src/proto_${protocol_source}' into  'src/proto_${protocol_target}'"
  # check if ./octez-protocol-compiler is present
  if [[ ! -f "./octez-protocol-compiler" ]]; then
    error "octez-protocol-compiler" "not found, compile it before running this script" 1>&2
    print_and_exit 1 "${LINENO}"
  fi

  ;;
*)
  msg="Will ${command} protocol from 'src/proto_${protocol_source}'"
  ;;
esac

## check if git tree is clean
if [[ $(git status --porcelain | wc -l) -gt 0 ]]; then
  error "Git tree is not clean, please commit or stash your changes" 1>&2
  print_and_exit 1 "${LINENO}"
fi

log_blue "${msg}."

# Check if the protocol source exists (not needed for finalize_docs)
if [[ ${command} != "finalize_docs" && ! -d "src/proto_${protocol_source}" ]]; then
  error "'src/proto_${protocol_source}'" "does not exist" 1>&2
  print_and_exit 1 "${LINENO}"
fi

# if stabilise command is used, protocol_target should be of the form [a-z]+_[0-9][0-9][0-9]
if [[ ${command} == "stabilise" ]]; then
  # The source is either a protocol under development (e.g. alpha) or an
  # already snapshotted one (e.g. 025_PsUshuai). The latter is used to derive a
  # new protocol from a released one, typically to propose security fixes on
  # top of it without inheriting the ongoing development made in alpha.
  if [[ ${protocol_source} =~ ^[0-9][0-9][0-9]_P[A-Za-z0-9]+$ ]]; then
    source_is_snapshotted=true
  elif [[ ${protocol_source} =~ ^[a-z]+[0-9]*$ ]]; then
    source_is_snapshotted=false
  else
    error "To ${yellow}stabilise${red}, protocol_source should be of the form [a-z]+[0-9]* (e.g. alpha) or [0-9][0-9][0-9]_P[A-Za-z0-9]+ (e.g. 025_PsUshuai)" 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  # The label may end with a digit to distinguish successive proposals derived
  # from the same protocol (e.g. ushuaia2_026).
  if ! [[ ${protocol_target} =~ ^[a-z]+[0-9]*_[0-9][0-9][0-9]$ ]]; then
    error "target must be in label_NNN format (e.g., rotuma_022)" 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  # source_label is only used to disambiguate the documentation directory of a
  # snapshotted source, see compute_source_names().
  if [[ -n ${source_label} && ${source_is_snapshotted} == false ]]; then
    warning "source_label will not be used for stabilisation"
  fi
fi

# if copy command is used, protocol_source should be of the form [0-9][0-9][0-9]_P[A-Za-z]+
if [[ ${command} == "copy" ]]; then
  if ! [[ ${protocol_source} =~ ^[0-9][0-9][0-9]_P[A-Za-z]+$ ]]; then
    error "To ${yellow}copy${red}, protocol_source should be of the form [0-9][0-9][0-9]_P[A-Za-z]+" 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  if ! [[ ${protocol_target} =~ ^[a-z]+[0-9]*$ ]]; then
    error "To ${yellow}copy${red}, protocol_target should be of the form [a-z]+[0-9]+" 1>&2
    print_and_exit 1 "${LINENO}"
  fi
  if [[ -z ${source_label} ]]; then
    error "No source label specified" 1>&2
    usage 1>&2
    print_and_exit 1 "${LINENO}"
  fi
fi

# check if ./octez-protocol-compiler is present
if [[ ! -f "./octez-protocol-compiler" ]]; then
  error "octez-protocol-compiler" "not found, compile it before running this script" 1>&2
  print_and_exit 1 "${LINENO}"
fi

rm -rf /tmp/tezos_proto_snapshot

script_dir="$(cd "$(dirname "$0")" && pwd -P)"
cd "${script_dir}"/..

function alpha_rst() {
  printf "Protocol Alpha
==============

This page documents the changes brought by protocol Alpha with respect
to %s (see :ref:\`naming_convention\`).

For changes brought by Quebec with respect to Paris, see :doc:\`../protocols/021_quebec\`.

The code can be found in directory :src:\`src/proto_alpha\` of the \`\`master\`\`
branch of Octez.

Environment Version
-------------------



Smart Rollups
-------------


Data Availability Layer
-----------------------

Adaptive Issuance
-----------------


Gas improvements
----------------

Breaking Changes
----------------

RPC Changes
-----------

Operation receipts
------------------


Errors
------


Protocol parameters
-------------------



Bug Fixes
---------

Minor Changes
-------------

Internal
--------


" "$1"
}

function sanity_check_before_script() {

  if ! [[ -d "src/proto_${protocol_source}" ]]; then
    error "'src/proto_${protocol_source}'" "does not exist" 1>&2
    print_and_exit 1 "${LINENO}"
  fi

  if [[ ${command} == "copy" ]] || [[ ${command} == "delete" ]]; then
    if ! [[ -d "docs/${source_label}" ]]; then
      error "'docs/${source_label}'" "does not exist" 1>&2
      print_and_exit 1 "${LINENO}"
    fi
  elif [[ ${command} == "stabilise" ]]; then
    if ! [[ -d "docs/${source_docs_dir}" ]]; then
      error "'docs/${source_docs_dir}'" "does not exist" 1>&2
      if [[ ${source_is_snapshotted} == true ]]; then
        error "The documentation of ${protocol_source} may have been renamed by --finalize-docs," 1>&2
        error "in which case its directory must be given with ${yellow}--as${red}." 1>&2
      fi
      print_and_exit 1 "${LINENO}"
    fi
  else
    if ! [[ -d "docs/${protocol_source}" ]]; then
      error "'docs/${protocol_source}'" "does not exist" 1>&2
      print_and_exit 1 "${LINENO}"
    fi
  fi
  case ${command} in
  stabilise | copy)
    if [[ -d "src/proto_${version}" && ! ${skip_copy_source} ]]; then
      error "'src/proto_${version}'" "already exists, you should remove it."
      print_and_exit 1 "${LINENO}"
    fi

    if [[ -d "docs/${label}" && ! ${skip_generate_doc} ]]; then
      error "'docs/${label}'" "already exists, you should remove it."
      print_and_exit 1 "${LINENO}"
    fi

    # check if bc is available
    if ! command -v bc &> /dev/null; then
      error "bc" "is missing, please install it" 1>&2
      print_and_exit 1 "${LINENO}"
    fi
    ;;
  esac
}

# Recompute the different protocol and version names
# MODE: hashed naming when is_snapshot==true or command=="stabilise"; plain naming otherwise
function recompute_names() {
  if [[ ${is_snapshot} == true ]] || [[ ${command} == "stabilise" ]]; then
    new_protocol_name="${version}_${short_hash}"
    new_tezos_protocol="${version}-${short_hash}"
    new_versioned_name="${version}_${label}"
  else
    new_protocol_name="${version}"
    new_tezos_protocol="${version}"
    new_versioned_name="${label}"
  fi
}

# Compute the names designating the source protocol.
#
# For a protocol under development, the directory name, the label used in OCaml
# identifiers and test tags, and the documentation directory all coincide
# (e.g. "alpha"). For an already snapshotted protocol they differ: the
# directory is src/proto_025_PsUshuai, the label is "u025", and the
# documentation directory may have been renamed to docs/ushuaia by
# --finalize-docs, in which case it must be given with --as.
#
# OUTPUTS (sets global variables):
#   - source_label: label used in identifiers and tags (e.g. "u025")
#   - source_version_value: Constants_repr.version_value (e.g. "u025_025")
#   - source_docs_dir: documentation directory (e.g. "ushuaia")
#   - scoru_source_variant: src/lib_scoru_wasm variant (e.g. "U025")
function compute_source_names() {
  # `--as` is optional for stabilise and only names the documentation directory
  # of the source protocol. Save it before source_label is overwritten below.
  local docs_dir_override="${source_label}"
  local constants_repr="src/proto_${protocol_source}/lib_protocol/constants_repr.ml"

  if [[ ${source_is_snapshotted} == true ]]; then
    # The label of a snapshotted protocol is the test tag it is registered
    # with, which is the only place associating a directory to a label.
    source_label=$(sed -n "s/.*Some \"${protocol_source}\" -> \[\"\([^\"]*\)\"\].*/\1/p" tezt/lib_alcotezt/alcotezt_utils.ml)
    if [[ -z ${source_label} ]]; then
      error "Cannot determine the label of ${protocol_source}" 1>&2
      error "No entry for \"${protocol_source}\" in tezt/lib_alcotezt/alcotezt_utils.ml" 1>&2
      print_and_exit 1 "${LINENO}"
    fi
    # Snapshotted protocols are designated by their capitalized label in
    # src/lib_scoru_wasm, where alpha is designated by Proto_alpha.
    scoru_source_variant=$(tr '[:lower:]' '[:upper:]' <<< "${source_label:0:1}")${source_label:1}
  else
    source_label="${protocol_source}"
    scoru_source_variant="Proto_${protocol_source}"
  fi

  source_version_value=$(sed -n 's/^let version_value = "\(.*\)"$/\1/p' "${constants_repr}")
  if [[ -z ${source_version_value} ]]; then
    error "Cannot read version_value from ${constants_repr}" 1>&2
    print_and_exit 1 "${LINENO}"
  fi

  if [[ -n ${docs_dir_override} ]]; then
    source_docs_dir="${docs_dir_override}"
  else
    source_docs_dir="${source_label}"
  fi

  log_blue "=== Source Naming ==="
  log_blue "Source directory:   src/proto_${protocol_source}"
  log_blue "Source label:       ${source_label}"
  log_blue "Source version:     ${source_version_value}"
  log_blue "Source docs:        docs/${source_docs_dir}"
}

# Compute all protocol names and paths upfront before any operations.
# This function centralizes all naming logic to make workflows predictable.
#
# INPUTS (global variables):
#   - protocol_source: source protocol name (e.g., "alpha", "024")
#   - protocol_target: target protocol label (e.g., "t024", "tallinn")
#   - version: protocol version number (e.g., "024")
#   - is_snapshot: whether to create hashed protocol
#   - short_hash: protocol hash (if known)
#
# OUTPUTS (sets global variables):
#   - capitalized_label: variant name (e.g., "Tallinn" or "T")
#   - capitalized_source: source variant name
#   - tezos_protocol_source: protocol name with dashes
#   - long_hash, short_hash: initialized if not set
#
function compute_protocol_names() {
  # Compute capitalized label
  capitalized_label=$(tr '[:lower:]' '[:upper:]' <<< "${label:0:1}")${label:1}

  if [[ ${command} == "stabilise" ]]; then
    compute_source_names
  fi

  # Compute capitalized source
  if [[ ${command} == "copy" || ${command} == "stabilise" ]]; then
    capitalized_source=$(tr '[:lower:]' '[:upper:]' <<< "${source_label:0:1}")${source_label:1}
  else
    capitalized_source=$(tr '[:lower:]' '[:upper:]' <<< "${protocol_source:0:1}")${protocol_source:1}
  fi

  # Protocol name with dashes instead of underscores
  tezos_protocol_source=$(echo "${protocol_source}" | tr '_' '-')

  # Initialize hashes if not set
  long_hash=${long_hash:-}
  short_hash=${short_hash:-}

  log_blue "=== Protocol Naming ==="
  log_blue "Label:              ${label}"
  log_blue "Capitalized label:  ${capitalized_label}"
  log_blue "Capitalized source: ${capitalized_source}"
  log_blue "Tezos protocol:     ${tezos_protocol_source}"
}

# COMMIT 1: Copy protocol source directory
#
# MODE: both stabilise and snapshot
# RENAMES: proto_${protocol_source} → proto_${version}
#   Example: proto_alpha → proto_024
#
# DESCRIPTION:
#   Copies the source protocol directory to a new directory named after
#   the protocol version. Uses git archive to only copy versioned files.
#   Removes auto-generated dune files.
#
# CREATES: 1 commit: "src: copy from ${protocol_source}"
function commit_01_copy_source() {
  if [[ $skip_copy_source ]]; then
    log_cyan "Skipping copy_source step"
    return 0
  fi

  log_blue "Copying src/proto_${protocol_source} to src/proto_${version}"

  # Use git archive to copy only versioned files
  mkdir /tmp/tezos_proto_snapshot
  git archive HEAD "src/proto_${protocol_source}/" | tar -x -C /tmp/tezos_proto_snapshot
  mv "/tmp/tezos_proto_snapshot/src/proto_${protocol_source}" "src/proto_${version}"
  rm -rf /tmp/tezos_proto_snapshot

  # Remove auto-generated dune files
  find "src/proto_${version}" -name dune \
    -exec grep -q "; This file was automatically generated, do not edit." {} \; \
    -exec rm {} \;

  commit_no_hooks "src: copy from ${protocol_source}"
}

# COMMIT 2: Set protocol version strings
#
# MODE: both stabilise and snapshot
# RENAMES: version strings in constants_repr.ml, raw_context.ml, proxy.ml
#   Example: "alpha_current" → "t_024" or "tallinn"
#
# DESCRIPTION:
#   Updates the version_value constant in multiple files to reflect the
#   new protocol name. For snapshot mode, uses exact match. For stabilise,
#   uses pattern match to handle suffixes like "alpha_current".
#
# CREATES: 1 commit: "src: set current version"
function commit_02_set_version() {
  log_blue "Setting current version in raw_context and proxy"

  local pattern

  if [[ ${is_snapshot} == true ]]; then
    # Exact match for snapshot
    pattern="s/let version_value = \"${protocol_source}\"/let version_value = \"${protocol_target}\"/"
  elif [[ ${command} == "stabilise" ]]; then
    # The version value of the source is not derivable from its directory name
    # (alpha -> alpha_current, 025_PsUshuai -> u025_025), it is read from the
    # source protocol itself by compute_source_names().
    pattern="s/let version_value = \"${source_version_value}\"/let version_value = \"${protocol_target}\"/"
  else
    # Pattern match for copy (handles alpha_current, etc.)
    pattern="s/let version_value = \"${protocol_source}.*\"/let version_value = \"${protocol_target}\"/"
  fi

  sed -i.old.old -e "${pattern}" \
    "src/proto_${version}/lib_protocol/constants_repr.ml" \
    "src/proto_${version}/lib_protocol/raw_context.ml" \
    "src/proto_${version}/lib_client/proxy.ml"

  commit_no_hooks "src: set current version"
}

# COMMIT 3: Adapt protocol predecessors
#
# MODE: both stabilise and snapshot
# RENAMES: predecessor variants in raw_context.ml, init_storage.ml
#   Example: Alpha → T024 or T
#
# DESCRIPTION:
#   Updates the previous_protocol variant and migration logic to reference
#   the new protocol. Replaces capitalized_source with capitalized_label.
#
# CREATES: 1 commit: "src: adapt ${capitalized_label} predecessors"
function commit_03_adapt_predecessors() {
  log_blue "Adapting ${capitalized_label} predecessors"

  cd "src/proto_${version}/lib_protocol"

  # Update predecessor check in raw_context.ml
  local replace_line="else if Compare.String.(s = \"${label}\") then return (${capitalized_label}, ctxt)"
  sed -i.old -e "s/.*return (${capitalized_source}, ctxt).*/${replace_line}/" raw_context.ml

  # Replace all occurrences of old variant with new
  sed -e "s/${capitalized_source}/${capitalized_label}/g" -i.old raw_context.ml
  sed -e "s/${capitalized_source}/${capitalized_label}/g" -i.old raw_context.mli
  sed -e "s/${capitalized_source}/${capitalized_label}/g" -i.old init_storage.ml

  ocamlformat -i raw_context.ml raw_context.mli init_storage.ml

  cd ../../..

  commit_no_hooks "src: adapt ${capitalized_label} predecessors"
}

# COMMIT 4: Compute hash and rename to hashed protocol
# MODE: vanity nonce (snapshot or stabilise), hash update (both), rename (snapshot or stabilise)
# RENAMES: proto_024 → proto_024_PtXXXXXX (snapshot or stabilise)
#
# DESCRIPTION:
#   Computes the protocol hash and optionally adds vanity nonce.
#   Updates TEZOS_PROTOCOL file with the computed hash.
#   Renames directory to include hash suffix.
#
# CREATES: 2-3 commits:
#   - "src: add vanity nonce" (optional, if vanity nonce provided)
#   - "src: replace ${protocol_source} hash with ${label} hash"
#   - "src: rename proto_${version} to proto_${version}_${short_hash}"
function commit_04_compute_hash_and_rename() {
  # Vanity nonce handling (snapshot or stabilise)
  if [[ ${is_snapshot} == true ]] || [[ ${command} == "stabilise" ]]; then

    log_blue "Computing protocol hash"

    # Vanity nonce handling (interactive)
    echo "Current hash is: ${long_hash}"
    echo "If you want to change it use a third party hasher and update nonce"
    sed -i 's/Vanity nonce: .* /Vanity nonce: 0000000000000000 /' "src/proto_${version}/lib_protocol/main.ml"

    echo -e "Dumping protocol source into ${blue}proto_to_hash.txt${reset}"
    ./octez-protocol-compiler -dump-only "src/proto_${version}/lib_protocol/" > proto_to_hash.txt
    sed -i 's/Vanity nonce: 0000000000000000/Vanity nonce: TBD/' "src/proto_${version}/lib_protocol/main.ml"

    echo "For instance using the following command:"
    printf "${yellow}seq 1 8 | parallel --line-buffer ${red}<path_to_hasher> ${blue}proto_to_hash.txt ${magenta}%s${reset}\n" "$(echo "${label}" | cut -c 1-6)"
    echo "Please insert vanity nonce or press enter to continue with the current hash"
    echo -e "${yellow}${blinking}Vanity nonce: ${reset}\c"
    if [[ ${non_interactive} == true ]]; then
      nonce=""
    else
      read -r nonce
    fi

    if [[ -n ${nonce} ]]; then
      sed -i.old -e "s/Vanity nonce: TBD/Vanity nonce: ${nonce}/" "src/proto_${version}/lib_protocol/main.ml"

      long_hash=$(./octez-protocol-compiler -hash-only "src/proto_${version}/lib_protocol")
      short_hash=$(echo "${long_hash}" | head -c 8)
      log_magenta "New hash computed: ${long_hash}"
      log_magenta "Short hash: ${short_hash}"

      echo "New hash is: ${long_hash}"
      echo "Press y to continue or n to stop"
      if [[ ${non_interactive} == true ]]; then
        continue="y"
      else
        read -r continue
      fi
      if [[ ${continue} != "y" ]]; then
        print_and_exit 1 "${LINENO}"
      fi
      rm -f proto_to_hash.txt
      commit_no_hooks "src: add vanity nonce"

      # Recompute names now that we have new hash
      recompute_names
    fi
  fi

  # Update TEZOS_PROTOCOL with real hash
  cd "src/proto_${version}/lib_protocol"
  sed -i.old -e 's/"hash": "[^"]*",/"hash": "'"${long_hash}"'",/' TEZOS_PROTOCOL
  cd ../../..
  commit_no_hooks "src: replace ${protocol_source} hash with ${label} hash"

  # Rename directory to include hash (snapshot or stabilise)
  if [[ ${is_snapshot} == true ]] || [[ ${command} == "stabilise" ]]; then
    log_blue "Renaming src/proto_${version} to src/proto_${new_protocol_name}"

    if [[ -d "src/proto_${new_protocol_name}" ]]; then
      error "'src/proto_${new_protocol_name}' already exists, you should remove it"
      print_and_exit 1 "${LINENO}"
    fi

    git mv "src/proto_${version}" "src/proto_${new_protocol_name}"
    commit_no_hooks "src: rename proto_${version} to proto_${new_protocol_name}"
  fi
}

# COMMIT 5: Rename binary files
#
# MODE: both
# RENAMES: main_*_${protocol_source}.ml{,i} → main_*_${new_protocol_name}.ml{,i}
#
# DESCRIPTION:
#   Renames all main_*.ml and main_*.mli files in the protocol directory
#   to use the new protocol name instead of the source protocol name.
#   This affects binary entry point files.
#
# CREATES: 1 commit: "src: rename binaries main_*.ml{,i} files"
function commit_05_rename_binaries() {
  cd "src/proto_${new_protocol_name}"
  # rename main_*.ml{,i} files of the binaries
  find . -name main_\*_"${protocol_source}".ml -or -name main_\*_"${protocol_source}".mli | while read -r file; do
    new_file=${file//_"${protocol_source}"/_"${new_protocol_name}"}
    git mv "${file}" "${new_file}"
  done
  commit_no_hooks "src: rename binaries main_*.ml{,i} files"
}

# COMMIT 6: Update protocol references in lib_protocol
#
# MODE: both
# RENAMES: protocol_${protocol_source} → protocol_${new_protocol_name}
#          protocol-${tezos_protocol_source} → protocol-${new_tezos_protocol}
#          protocol-functor-${tezos_protocol_source} → protocol-functor-${new_tezos_protocol}
#
# DESCRIPTION:
#   Updates all protocol references in lib_protocol files using sed.
#   Replaces protocol identifiers with underscore and hyphen variants,
#   then reformats all OCaml files with ocamlformat.
#
# CREATES: 1 commit: "src: replace protocol_${protocol_source} with protocol_${new_protocol_name}"
function commit_06_update_protocol_references() {
  cd lib_protocol
  # We use `--print0` and `xargs -0` instead of just passing the result
  # of find to sed in order to support spaces in filenames.
  find . -type f -print0 | xargs -0 \
    sed -i.old -e "s/protocol_${protocol_source}/protocol_${new_protocol_name}/" \
    -e "s/protocol-${tezos_protocol_source}/protocol-${new_tezos_protocol}/" \
    -e "s/protocol-functor-${tezos-protocol-source}/protocol-functor-${new_tezos_protocol}/"
  find . -type f -name "*.ml" -exec ocamlformat -i {} \;
  find . -type f -name "*.mli" -exec ocamlformat -i {} \;
  commit_no_hooks "src: replace protocol_${protocol_source} with protocol_${new_protocol_name}"
}

# COMMIT 7: Add protocol to final_protocol_versions
#
# MODE: both (but different behavior per mode)
# MODIFIES: lib_protocol_compiler/final_protocol_versions
#
# DESCRIPTION:
#   Updates the immutable protocol versions list.
#   - snapshot mode: replaces source_hash with long_hash
#   - stabilise/copy mode: appends long_hash to the file
#   Then changes directory back to repository root.
#
# CREATES: 1 commit: "src: add protocol to final_protocol_versions"
function commit_07_update_final_protocol_versions() {
  # add this protocol to the immutable list
  if [[ ${is_snapshot} == true ]]; then
    sed -e "s/${source_hash}/${long_hash}/" -i ../../lib_protocol_compiler/final_protocol_versions
  else
    printf "%s\n" "${long_hash}" >> ../../lib_protocol_compiler/final_protocol_versions
  fi
  commit_no_hooks "src: add protocol to final_protocol_versions"
  cd ../../..
}

# COMMIT 8: Update or remove README
#
# MODE: conditional (different behavior per mode)
# MODIFIES: src/proto_${new_protocol_name}/README.md or src/proto_${label}/README.md
#
# DESCRIPTION:
#   Handles README file based on command mode:
#   - copy mode: copies alpha README and renames protocol references (2 commits)
#   - snapshot mode: removes README (1 commit)
#   - stabilise mode: renames protocol references in existing README (1 commit)
#
# CREATES: 1-2 commits depending on mode
function commit_08_update_readme() {
  if [[ ${command} == "copy" ]]; then
    cp "src/proto_alpha/README.md" "src/proto_${label}/README.md"
    commit_no_hooks "src: copy alpha/README"
    sed -i "s/alpha/${label}/g" "src/proto_${label}/README.md"
    commit_no_hooks "src: rename protocol in the README"
  elif [[ ${is_snapshot} == true ]]; then
    rm "src/proto_${new_protocol_name}/README.md"
    commit_no_hooks "src: remove README"
  else
    # The README of a protocol under development mentions its directory name,
    # the one of a snapshotted protocol does not necessarily mention anything
    # protocol specific.
    sed -i "s/${protocol_source}/${label}/g" "src/proto_${new_protocol_name}/README.md"
    commit_if_changes "src: rename protocol in the README"
  fi
}

# COMMIT 9: Link protocol in manifest
#
# MODE: conditional (different behavior per mode)
# MODIFIES: manifest/product_octez.ml
#
# DESCRIPTION:
#   Links the new protocol in manifest/product_octez.ml:
#   - snapshot mode: replaces source protocol line with versioned+hash entry
#   - copy mode: inserts new protocol entry before alpha
#   - stabilise mode: inserts new protocol entry before source protocol
#   Then formats the manifest file with ocamlformat.
#
# CREATES: 1 commit: "manifest: link protocol in the node, client and codec"
function commit_09_link_in_manifest() {
  echo -e "\e[33mLinking protocol in the node, client and codec\e[0m"
  if [[ ${is_snapshot} == true ]]; then
    sed "s/let _${protocol_source} = active .*/  let _${version}_${short_hash} = active (Name.v \"${short_hash}\" ${version})\n/" -i manifest/product_octez.ml
  elif [[ ${command} == "copy" ]]; then
    sed "/let alpha = active (Name.dev \"alpha\")/i \  let _${label} = active (Name.dev \"${label}\")\n" -i manifest/product_octez.ml
  elif [[ ${source_is_snapshotted} == true ]]; then
    # The source is already linked with Name.v, the new protocol is inserted
    # just before alpha, that is right after the source.
    sed "/let alpha = active (Name.dev \"alpha\")/i \  let _${version}_${short_hash} = active (Name.dev \"${version}_${short_hash}\")\n" -i manifest/product_octez.ml
  else
    sed "/let *${protocol_source} = active (Name.dev \"${protocol_source}\")/i \  let _${version}_${short_hash} = active (Name.dev \"${version}_${short_hash}\")\n" -i manifest/product_octez.ml
  fi
  ocamlformat -i manifest/product_octez.ml
  commit_no_hooks "manifest: link protocol in the node, client and codec"
}

# Remove auto-generated source protocol files (snapshot only)
#
# MODE: snapshot only
# REMOVES: dune files, opam files, devtools files for source protocol
#
# DESCRIPTION:
#   In snapshot mode, removes auto-generated files from the source protocol:
#   - Auto-generated dune files in src/proto_${protocol_source}
#   - All opam files matching *-${protocol_source}*.opam
#   - Devtools files: get_delegates, get_contracts, tool files
#   Does nothing in stabilise or copy modes.
#   These files are not committed here; they will be part of the manifest commit.
#
# CREATES: 0 commits (file removal only)
function remove_autogenerated_protocol_files() {
  if [[ ${is_snapshot} == true ]]; then
    # find all dune files in src/proto_${protocol_source} and remove them
    find "src/proto_${protocol_source}" -name dune -exec grep -q "; This file was automatically generated, do not edit." {} \; -exec rm {} \;
    # remove all proto_${protocol_source} related opam files
    find . -name "*-${protocol_source}*.opam" -exec rm {} \;
    # commit "src: remove proto_${protocol_source} related opam files"
    rm -f "devtools/yes_wallet/get_delegates_${protocol_source}.ml"
    rm -f "devtools/get_contracts/get_contracts_${protocol_source}.ml"
    rm -f "devtools/testnet_experiment_tools/tool_${protocol_source}.ml"
  fi
}

# COMMIT 10: Run make manifest
#
# MODE: both
# MODIFIES: manifest-generated files, devtools
#
# DESCRIPTION:
#   Runs the manifest build process which regenerates all build files
#   based on the manifest configuration. Also reformats devtools OCaml files.
#   This includes any file removals done by remove_autogenerated_protocol_files().
#
# CREATES: 1 commit: "manifest: make manifest"
function commit_10_make_manifest() {
  remove_autogenerated_protocol_files
  log_blue "Make manifest"
  make -C manifest
  find devtools -name '*.ml' -exec ocamlformat -i {} \;
  commit_no_hooks "manifest: make manifest"
}

# COMMIT 11: Remove source protocol directory (snapshot only)
#
# MODE: snapshot only
# REMOVES: src/proto_${protocol_source} directory
#
# DESCRIPTION:
#   In snapshot mode, after the manifest has been regenerated and the
#   source protocol has been unlinked, removes the entire source protocol
#   directory from the repository.
#   Does nothing in stabilise or copy modes.
#
# CREATES: 1 commit: "src: remove proto_${protocol_source}"
function commit_11_remove_source_protocol() {
  if [[ ${is_snapshot} == true ]]; then
    warning "${protocol_source} has been unlinked in the manifest,  removing it from the source code"
    rm -rf "src/proto_${protocol_source}"
    commit_no_hooks "src: remove proto_${protocol_source}"
  fi
}

# COMMIT 12: Add protocol to agnostic baker
#
# MODE: both
# MODIFIES: src/lib_agnostic_baker/parameters.ml
#
# DESCRIPTION:
#   Adds the new protocol hash to the agnostic baker parameters.ml file.
#   Inserts the long_hash before the alpha protocol placeholder.
#   Only adds if the hash is not already present (idempotent).
#
# CREATES: 0-1 commits: "src: add protocol to agnostic_baker" (if hash not already present)
function commit_12_update_agnostic_baker() {
  ## update agnostic_baker
  ## add protocol as active before alpha in parameters.ml
  if ! grep -q "${long_hash}" src/lib_agnostic_baker/parameters.ml; then
    ## look for "ProtoALphaALphaALphaALphaALphaALphaALphaALphaDdp3zK" and add "${longhash};"
    sed -i.old "/ \"ProtoALphaALphaALphaALphaALphaALphaALphaALphaDdp3zK\"/i\"${long_hash}\"; " src/lib_agnostic_baker/parameters.ml
    ocamlformat -i src/lib_agnostic_baker/parameters.ml
    commit "src: add protocol to agnostic_baker"
  fi
}

# Assert that ${version} and ${label} are already defined
function update_hashes() {
  if [[ -n "${long_hash}" && -n "${short_hash}" ]]; then
    log_cyan "Hashes already known"
    log_cyan "Long hash: ${long_hash}"
    log_cyan "Short hash: ${short_hash}"
  elif [ -e "src/proto_${version}/lib_protocol" ]; then
    log_cyan "Computing hash"
    long_hash=$(./octez-protocol-compiler -hash-only "src/proto_${version}/lib_protocol")
    short_hash=$(echo "${long_hash}" | head -c 8)
    log_magenta "Long hash computed: ${long_hash}"
    log_magenta "Short hash: ${short_hash}"
    log_cyan "Updating protocol name and version variables"
    recompute_names
  else
    log_magenta "Can't find src/proto_${version}/lib_protocol"
    exit 1
  fi
}

# COMMIT 3 BIS: Make the source protocol the predecessor of the new one
#
# MODE: stabilise from an already snapshotted protocol only
# MODIFIES: src/proto_${version}/lib_protocol/raw_context.ml/mli,
#           init_storage.ml, constants_parametric_previous_repr.*
#
# DESCRIPTION:
#   When stabilising from a protocol under development, the new protocol
#   inherits its predecessor from the source: alpha already declares the
#   previous protocol it migrates from, and commit_03 only renames alpha into
#   the new protocol.
#
#   When stabilising from an already snapshotted protocol, the new protocol
#   must instead migrate from the source itself, so the predecessor slot has to
#   be shifted by one: the predecessor inherited from the source (its own
#   predecessor) is dropped, and the source becomes the predecessor. The
#   migration code is derived from the stitching the source holds for itself,
#   which is exactly what is done to alpha in the usual flow.
#
# CREATES: 1 commit: "src: add ${capitalized_source} as ${capitalized_label} previous protocol"
function commit_03_bis_shift_predecessor() {
  if [[ ${source_is_snapshotted} != true ]]; then
    return 0
  fi

  log_blue "Making ${capitalized_source} the predecessor of ${capitalized_label}"

  # commit_03 has already renamed the source variant into the new one, so the
  # new protocol designates itself by ${capitalized_label}.
  source_commit_03_fix_alpha_raw_context_stabilise \
    "src/proto_${version}" \
    "${capitalized_label}" \
    "${capitalized_source}" \
    "${source_version_value}" \
    "src: add ${capitalized_source} as ${capitalized_label} previous protocol"
}

function copy_source() {

  commit_01_copy_source

  if [[ ${command} == "copy" ]]; then
    protocol_source_original="${protocol_source}"
    #use first part of protocol_source + source_label as new protocol_source (e.g. 023_PtStockholm + stockholm -> stockholm_023)
    protocol_source=$(echo "${protocol_source}" | cut -d'_' -f1)
    protocol_source="${source_label}_${protocol_source}"
    log_blue "protocol_source is now ${protocol_source}"
  fi

  commit_02_set_version

  commit_03_adapt_predecessors

  commit_03_bis_shift_predecessor

  if [[ ${command} == "copy" ]]; then
    sed -i 's/Vanity nonce: .* /Vanity nonce: TBD /' "src/proto_${version}/lib_protocol/main.ml"
    commit_if_changes "src: restore default vanity nonce"
  fi

  update_hashes

  commit_04_compute_hash_and_rename

  if [[ ${command} == "copy" ]]; then
    protocol_source="${protocol_source_original}"
  fi

  commit_05_rename_binaries

  commit_06_update_protocol_references

  commit_07_update_final_protocol_versions

  commit_08_update_readme

  commit_09_link_in_manifest

  commit_10_make_manifest

  commit_11_remove_source_protocol

  commit_12_update_agnostic_baker

}

# PROTOCOL_TESTS COMMIT 1: Fix test invocation headers
#
# MODE: both
# MODIFIES: test files in src/proto_${new_protocol_name}
#
# DESCRIPTION:
#   Updates test invocation header comments in test files to reference
#   the new protocol path instead of the source protocol path.
#
# CREATES: 1 commit: "tests: fix test invocation headers"
function protocol_tests_commit_01_fix_test_invocation_headers() {
  # Replace test invocation headers that mention protocol_source
  find "src/proto_${new_protocol_name}" -type f -path \*/test/\*.ml \
    -exec sed -i "s@Invocation:\(.*\)/proto_${protocol_source}/\(.*\)@Invocation:\1/proto_${new_protocol_name}/\2@" \{\} \;
  commit_no_hooks "tests: fix test invocation headers"
}

# PROTOCOL_TESTS COMMIT 2: Fix test registrations
#
# MODE: both
# MODIFIES: test files in src/proto_${new_protocol_name}
#
# DESCRIPTION:
#   Updates test registration names in all test files.
#   Replaces [${capitalized_source}] with [${capitalized_label}].
#
# CREATES: 1 commit: "tests: fix tests registrations"
function protocol_tests_commit_02_fix_test_registrations() {
  #Replace all occurences of \[capitalized_protocol_source\] with \[capitalized_label\] in src_proto_${new_protocol_name}
  find "src/proto_${new_protocol_name}" -type f -exec sed -i "s/\\[${capitalized_source}\\]/\\[${capitalized_label}\\]/g" {} \;
  commit_no_hooks "tests: fix tests registrations"
}

# PROTOCOL_TESTS COMMIT 3: Update SCORU WASM protocol migration
#
# MODE: conditional (snapshot vs stabilise/copy with nested copy/stabilise)
# MODIFIES: src/lib_scoru_wasm files (test_protocol_migration.ml, constants.ml,
#           pvm_input_kind.ml/mli, wasm_vm.ml)
#
# DESCRIPTION:
#   Updates SCORU WASM protocol migration files with complex mode-specific logic:
#   - snapshot mode: replaces source protocol with new protocol
#   - stabilise/copy mode: adds new protocol alongside existing protocols
#   Each mode updates multiple files with different sed patterns.
#
# CREATES: 1 commit: "scoru: update scoru_wasm protocol_migration"
function protocol_tests_commit_03_update_scoru_wasm_migration() {
  #update scoru_wasm protocol_migration tests
  # add proto_${label} to proto_name before Proto_alpha -> "Proto_alpha"
  if [[ ${is_snapshot} == true ]]; then
    sed -e "s/ ${capitalized_source} -> \"${capitalized_source}\"/ ${capitalized_label} -> \"${capitalized_label}\"/" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
    sed -r "s/\((V.*, V.*,) ${capitalized_source}\);/\(\1 ${capitalized_label});/" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
    ocamlformat -i src/lib_scoru_wasm/test/test_protocol_migration.ml

    sed -e "s/let proto_${protocol_source}_name = .*/let proto_${label}_name = \"${label}_${version}\"/" -i.old src/lib_scoru_wasm/constants.ml
    ocamlformat -i src/lib_scoru_wasm/constants.ml

    sed -e "s/${capitalized_source}/ ${capitalized_label}/g" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
    sed -e "s/${capitalized_source}/ ${capitalized_label}/g" -i.old src/lib_scoru_wasm/pvm_input_kind.mli
    sed -e "s/${protocol_source}/${label}/g" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
    ocamlformat -i src/lib_scoru_wasm/pvm_input_kind.ml
    ocamlformat -i src/lib_scoru_wasm/pvm_input_kind.mli

    sed -r "s/${capitalized_source} -> (V.*)/${capitalized_label} -> \1/" -i.old src/lib_scoru_wasm/wasm_vm.ml
    ocamlformat -i src/lib_scoru_wasm/wasm_vm.ml

  else
    sed "/Proto_alpha -> \"Proto_alpha\"/i \  | ${capitalized_label} -> \"${capitalized_label}\"" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
    if [[ ${command} == "copy" ]]; then
      sed -r "s/\((V.*, V.*,) ${capitalized_source}\);/ \(\1 ${capitalized_source}\); \(\1 ${capitalized_label});/" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
    else
      sed -r "s/\((V.*, V.*,) ${scoru_source_variant}\);/ \(\1 ${scoru_source_variant}\); \(\1 ${capitalized_label});/" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
    fi
    ocamlformat -i src/lib_scoru_wasm/test/test_protocol_migration.ml

    sed -r "s/(type protocol =.*)/\1 | ${capitalized_label}/" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
    sed -r "s/(type protocol =.*)/\1 | ${capitalized_label}/" -i.old src/lib_scoru_wasm/pvm_input_kind.mli
    if [[ ${command} == "copy" ]]; then
      sed "/let proto_${source_label}_name = .*/i \let proto_${label}_name = \"${label}\"" -i.old src/lib_scoru_wasm/constants.ml
      sed "/| payload when String.equal payload Constants.proto_${source_label}_name ->/i \  | payload when String.equal payload Constants.proto_${label}_name -> Some (Protocol_migration $capitalized_label)" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
      sed -r "s/(Data_encoding.\(Binary.to_string_exn string Constants.proto_${source_label}_name\))/\1 | ${capitalized_label} ->Data_encoding.(Binary.to_string_exn string Constants.proto_${label}_name)/" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
      sed -r "s/${capitalized_source} -> (V.*)/ ${capitalized_source} -> \1 | ${capitalized_label} -> \1/" -i.old src/lib_scoru_wasm/wasm_vm.ml
    else
      sed "/let proto_${source_label}_name = .*/i \let proto_${label}_name = \"${label}_${version}\"" -i.old src/lib_scoru_wasm/constants.ml
      sed "/| payload when String.equal payload Constants.proto_${source_label}_name ->/i \  | payload when String.equal payload Constants.proto_${label}_name -> Some (Protocol_migration $capitalized_label)" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
      sed -r "s/(Data_encoding.\(Binary.to_string_exn string Constants.proto_${source_label}_name\))/\1 | ${capitalized_label} ->Data_encoding.(Binary.to_string_exn string Constants.proto_${label}_name)/" -i.old src/lib_scoru_wasm/pvm_input_kind.ml
      sed -r "s/${scoru_source_variant} -> (V.*)/ ${scoru_source_variant} -> \1 | ${capitalized_label} -> \1/" -i.old src/lib_scoru_wasm/wasm_vm.ml
    fi
    ocamlformat -i src/lib_scoru_wasm/constants.ml
    ocamlformat -i src/lib_scoru_wasm/pvm_input_kind.ml
    ocamlformat -i src/lib_scoru_wasm/pvm_input_kind.mli
    ocamlformat -i src/lib_scoru_wasm/wasm_vm.ml
  fi

  commit_no_hooks "scoru: update scoru_wasm protocol_migration"
}

# PROTOCOL_TESTS COMMIT 4: Update SC rollup WASM test
#
# MODE: conditional (copy vs stabilise)
# MODIFIES: src/proto_${new_protocol_name}/lib_protocol/test/unit/test_sc_rollup_wasm.ml
#
# DESCRIPTION:
#   Updates the SC rollup WASM test file in the protocol directory.
#   - copy mode: uses source_label for constant reference
#   - stabilise mode: uses protocol_source for constant reference
#   Updates protocol names, migration constants, and WASM constants.
#
# CREATES: 1 commit: "sc_rollup: update proto_${new_protocol_name}/test/unit/test_sc_rollup_wasm"
function protocol_tests_commit_04_update_sc_rollup_test() {
  if [[ ${command} == "copy" ]]; then
    sed -e "s/Proto_${protocol_source}/${capitalized_label}/g" \
      -e "s/\(Protocol_migration ${capitalized_source}\)/(Protocol_migration ${capitalized_label})/g" \
      -e "s/Tezos_scoru_wasm.Constants.proto_${source_label}_name/Tezos_scoru_wasm.Constants.proto_${label}_name/g" \
      -i.old "src/proto_${new_protocol_name}/lib_protocol/test/unit/test_sc_rollup_wasm.ml"
  else
    sed -e "s/${scoru_source_variant}/${capitalized_label}/g" \
      -e "s/\(Protocol_migration ${capitalized_source}\)/(Protocol_migration ${capitalized_label})/g" \
      -e "s/Tezos_scoru_wasm.Constants.proto_${source_label}_name/Tezos_scoru_wasm.Constants.proto_${label}_name/g" \
      -i.old "src/proto_${new_protocol_name}/lib_protocol/test/unit/test_sc_rollup_wasm.ml"
  fi
  ocamlformat -i "src/proto_${new_protocol_name}/lib_protocol/test/unit/test_sc_rollup_wasm.ml"
  commit_no_hooks "sc_rollup: update proto_${new_protocol_name}/test/unit/test_sc_rollup_wasm"
}
function update_protocol_tests() {

  if [[ $skip_update_protocol_tests ]]; then
    echo "Skipping protocol tests update"
    return 0
  fi

  # Update protocol tests

  protocol_tests_commit_01_fix_test_invocation_headers

  protocol_tests_commit_02_fix_test_registrations

  protocol_tests_commit_03_update_scoru_wasm_migration

  protocol_tests_commit_04_update_sc_rollup_test

}

# SOURCE COMMIT 1: Update teztale archiver
#
# MODE: conditional (snapshot vs stabilise/copy)
# MODIFIES: teztale/bin_teztale_archiver/*.ml files
#
# DESCRIPTION:
#   Updates teztale archiver machine files for the new protocol.
#   - snapshot mode: renames machine file from source to new hash,
#                    updates protocol references in both files
#   - stabilise/copy mode: copies machine file and adds new module to main,
#                          updates protocol references in copied file
#   Both modes reformat files with ocamlformat.
#
# CREATES: 0-1 commits: "teztale: update teztale_archiver_main.ml" (if changes)
function source_commit_01_update_teztale() {
  log_blue "update teztale"
  #  Teztale
  source_short_hash=$(echo "${protocol_source}" | cut -d'_' -f2)
  if [[ ${is_snapshot} == true ]]; then
    git mv "teztale/bin_teztale_archiver/${source_short_hash}_machine.real.ml" "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    sed -e "s/${protocol_source}/${new_protocol_name}/g" -i.old "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    sed -e "s/${protocol_source}/${version}/g" \
      -e "s/${capitalized_source}/${short_hash}/g" -i.old "teztale/bin_teztale_archiver/teztale_archiver_main.ml"
    ocamlformat -i "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
  elif [[ ${command} == "stabilise" ]]; then
    cp "teztale/bin_teztale_archiver/${source_short_hash}_machine.real.ml" "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    git add "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    sed -e "s/${protocol_source}/${new_protocol_name}/g" -i.old "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    sed -e "/module Malpha = Alpha_machine.M/i \ module M${version} = ${short_hash}_machine.M" -i.old "teztale/bin_teztale_archiver/teztale_archiver_main.ml"
    ocamlformat -i "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
  else
    cp "teztale/bin_teztale_archiver/${source_short_hash}_machine.real.ml" "teztale/bin_teztale_archiver/${label}_machine.real.ml"
    git add "teztale/bin_teztale_archiver/${label}_machine.real.ml"
    sed -e "s/${protocol_source}/${label}/g" -i.old "teztale/bin_teztale_archiver/${label}_machine.real.ml"
    sed -e "/module Malpha = Alpha_machine.M/i \ module M${label} = ${capitalized_label}_machine.M" -i.old "teztale/bin_teztale_archiver/teztale_archiver_main.ml"
    ocamlformat -i "teztale/bin_teztale_archiver/${label}_machine.real.ml"
  fi
  ocamlformat -i "teztale/bin_teztale_archiver/teztale_archiver_main.ml"
  commit_if_changes "teztale: update teztale_archiver_main.ml"
}

# SOURCE HELPER: Update constants previous
#
# MODE: stabilise/copy only (not snapshot)
# MODIFIES: ${1}/lib_protocol/constants_parametric_previous_repr.*
#
# DESCRIPTION:
#   Copies current parametric constants to previous versions.
#   A protocol whose predecessor has just been carved out of it has the same
#   parametric constants as that predecessor, so it is correct to replace the
#   previous ones by the current ones. This holds both for alpha when the new
#   protocol is stabilised out of it, and for the new protocol itself when it
#   is stabilised out of an already snapshotted protocol.
#   Removes protocol-specific comments from .mli using perl multiline regex.
#   Does not create a commit (changes included in later commits).
#
# ARGUMENTS: $1: protocol directory (defaults to src/proto_alpha)
#
# CREATES: 0 commits (helper function only)
function source_helper_update_alpha_constants_previous() {
  local proto_dir="${1:-src/proto_alpha}"
  log_blue "update ${proto_dir} constants_parametric_previous_repr.ml"
  cp "${proto_dir}/lib_protocol/constants_parametric_repr.ml" "${proto_dir}/lib_protocol/constants_parametric_previous_repr.ml"
  cp "${proto_dir}/lib_protocol/constants_parametric_repr.mli" "${proto_dir}/lib_protocol/constants_parametric_previous_repr.mli"
  # Remove comment that is meant for constants_parametric_repr and should not be copied to constants_parametric_previous_repr.
  perl -0777 -i -pe 's/\(\*\* Protocol-specific constants\..*?\*\)//s' "${proto_dir}/lib_protocol/constants_parametric_previous_repr.mli"
  ocamlformat -i "${proto_dir}/lib_protocol/constants_parametric_previous_repr.mli"
}

# SOURCE HELPER: Fix DAL storage migration after constants_previous update
#
# DESCRIPTION:
#   After source_helper_update_alpha_constants_previous() makes
#   Constants_parametric_previous_repr identical to Constants_parametric_repr,
#   the migration code in dal_storage.ml and its test file must be updated
#   to reflect the new field set.
#   Dynamically extracts DAL field names from constants_parametric_repr.mli
#   and generates identity migration code (destructure all fields, reconstruct
#   with same fields, no hardcoded defaults).
#
# CREATES: 0 commits (helper function only)
function source_helper_fix_dal_storage_migration() {
  local proto_dir="${1:-src/proto_alpha}"
  local dal_storage="${proto_dir}/lib_protocol/dal_storage.ml"
  local dal_test="${proto_dir}/lib_protocol/test/unit/test_dal_past_parameters_storage.ml"
  local mli="${proto_dir}/lib_protocol/constants_parametric_repr.mli"

  log_blue "fix DAL storage migration after constants_previous update"

  # Extract DAL field names from type dal = { ... } in constants_parametric_repr.mli
  local dal_fields
  dal_fields=$(awk '/^type dal = \{/,/^\}/' "$mli" | sed -n 's/^[[:space:]]*\([a-z_]*\)[[:space:]]*:.*/\1/p')

  # Build the destructure pattern: "feature_enable; incentives_enable; ..."
  local field_list
  field_list=$(echo "$dal_fields" | tr '\n' ';' | sed 's/;$//' | sed 's/;/; /g')

  # === Fix dal_storage.ml ===
  # Replace the migration let-binding with an identity pass-through.
  # Write replacement to temp file to avoid shell escaping issues with perl.
  local tmp_migration="/tmp/dal_migration_replacement.txt"
  cat > "$tmp_migration" << OCAML
let previous_parameters : Constants_parametric_repr.dal =
    let Constants_parametric_previous_repr.{${field_list}} =
      previous_parameters
    in
    {${field_list}}
  in
OCAML

  perl -0777 -e '
    my $replacement = do { local $/; open my $fh, $ARGV[0]; <$fh> };
    chomp $replacement;
    my $file = do { local $/; open my $fh, $ARGV[1]; <$fh> };
    $file =~ s/let previous_parameters : Constants_parametric_repr\.dal =.*?\n  in\n/$replacement\n/s;
    open my $out, ">", $ARGV[1];
    print $out $file;
  ' "$tmp_migration" "$dal_storage"
  ocamlformat -i "$dal_storage"

  # === Fix test file ===
  if [[ -f "$dal_test" ]]; then
    # Build new record literal with test default values
    local new_record_fields=""
    for field in $dal_fields; do
      case "$field" in
      feature_enable) new_record_fields="${new_record_fields}        ${field} = true;\n" ;;
      incentives_enable) new_record_fields="${new_record_fields}        ${field} = true;\n" ;;
      dynamic_lag_enable) new_record_fields="${new_record_fields}        ${field} = false;\n" ;;
      number_of_slots) new_record_fields="${new_record_fields}        ${field} = 1;\n" ;;
      attestation_lag) new_record_fields="${new_record_fields}        ${field} = n;\n" ;;
      attestation_lags) new_record_fields="${new_record_fields}        ${field} = [n];\n" ;;
      attestation_threshold) new_record_fields="${new_record_fields}        ${field} = 1;\n" ;;
      cryptobox_parameters)
        new_record_fields="${new_record_fields}        ${field} =\n          Cryptobox.\n            {\n              redundancy_factor = 1;\n              page_size = 1;\n              slot_size = 1;\n              number_of_shards = 1;\n            };\n"
        ;;
      minimal_participation_ratio) new_record_fields="${new_record_fields}        ${field} = Q.zero;\n" ;;
      rewards_ratio) new_record_fields="${new_record_fields}        ${field} = Q.zero;\n" ;;
      traps_fraction) new_record_fields="${new_record_fields}        ${field} = Q.zero;\n" ;;
      *) new_record_fields="${new_record_fields}        ${field} = Obj.magic ();\n" ;;
      esac
    done

    # Write record and conversion replacements to temp files
    local tmp_record="/tmp/dal_test_record.txt"
    printf "Constants_parametric_previous_repr.\n      {\n%b      }" "$new_record_fields" > "$tmp_record"

    local tmp_conversion="/tmp/dal_test_conversion.txt"
    cat > "$tmp_conversion" << OCAML
let previous_parameters_to_current previous_parameters =
    let Constants_parametric_previous_repr.{${field_list}} =
      previous_parameters
    in
    Constants_parametric_repr.{${field_list}}
  in
OCAML

    perl -0777 -e '
      my $record = do { local $/; open my $fh, $ARGV[0]; <$fh> };
      my $conversion = do { local $/; open my $fh, $ARGV[1]; <$fh> };
      chomp $conversion;
      my $file = do { local $/; open my $fh, $ARGV[2]; <$fh> };
      $file =~ s/Constants_parametric_previous_repr\.\s*\{[^}]*cryptobox_parameters\s*=\s*\n\s*Cryptobox\.\s*\{[^}]*\}[^}]*\}/$record/s;
      $file =~ s/let previous_parameters_to_current previous_parameters =.*?\n  in\n/$conversion\n/s;
      open my $out, ">", $ARGV[2];
      print $out $file;
    ' "$tmp_record" "$tmp_conversion" "$dal_test"
    ocamlformat -i "$dal_test"

    rm -f "$tmp_migration" "$tmp_record" "$tmp_conversion"
  fi
}

# SOURCE HELPER: Define stitching markers
#
# MODE: both (used by snapshot/copy and stabilise)
# DEFINES: Global marker variables for protocol stitching operations
#
# DESCRIPTION:
#   Defines escaped comment markers used by perl regex operations
#   in raw_context.ml and init_storage.ml stitching.
#   These markers control where code is extracted, replaced, or removed.
#
# CREATES: 0 commits (helper function only)
#
# ARGUMENTS: $1: variant whose stitching is extracted (defaults to
#                ${capitalized_source})
function source_helper_define_stitching_markers() {
  local stitched_variant="${1:-${capitalized_source}}"
  start_source="\(\* Start of ${stitched_variant} stitching. Comment used for automatic snapshot \*\)"
  end_source="\(\* End of ${stitched_variant} stitching. Comment used for automatic snapshot \*\)"
  start_predecessor="\(\* Start of alpha predecessor stitching. Comment used for automatic snapshot \*\)"
  end_predecessor="\(\* End of alpha predecessor stitching. Comment used for automatic snapshot \*\)"
  # The type markers are named after the protocol holding them, which is alpha
  # in the usual flow and the new protocol when stabilising from a snapshotted
  # protocol.
  type_to_remove="\(\* ${stitched_variant} predecessor \*\)"

  start_remove="\(\* Start of code to remove at next automatic protocol snapshot \*\)"
  remove_comment="\(\* Please add here any code that should be removed at the next automatic protocol snapshot \*\)"
  end_remove="\(\* End of code to remove at next automatic protocol snapshot \*\)"

  start_typechecker="\(\* This line is only here to please the typechecker\,"
  end_typechecker="let\*\! c = get_previous_protocol_constants ctxt in"
}

# SOURCE COMMIT 2: Fix alpha raw_context (snapshot/copy modes)
#
# MODE: snapshot OR copy
# MODIFIES: src/proto_alpha/lib_protocol/raw_context.ml/mli, init_storage.ml
#
# DESCRIPTION:
#   Updates alpha protocol files to reference the new protocol as predecessor.
#   Uses simple sed replacements to update protocol names and references.
#
#   - copy mode: performs special protocol_source name manipulation
#                (e.g., 023_PtStockholm + stockholm -> stockholm_023)
#   - snapshot mode: straightforward replacement with version
#
#   This is the simpler path compared to stabilise mode which uses
#   complex stitching logic (see source_commit_03).
#
# CREATES: 1 commit: "alpha: add ${capitalized_label} as Alpha previous protocol"
function source_commit_02_fix_alpha_raw_context_snapshot() {
  source_helper_define_stitching_markers

  # Name of the source as it appears in alpha, and its replacement.
  local source_in_alpha="${protocol_source}"
  local label_in_alpha="${label}"

  if [[ ${command} == "copy" ]]; then
    protocol_source_original="${protocol_source}"
    #use first part of protocol_source + source_label as new protocol_source (e.g. 023_PtStockholm + stockholm -> stockholm_023)
    protocol_source=$(echo "${protocol_source}" | cut -d'_' -f1)
    protocol_source="${source_label}_${protocol_source}"
    log_blue "protocol_source is now ${protocol_source}"

    sed -i.old -e "s/s = \"${protocol_source}\"/s = \"${label}\"/g" \
      "src/proto_alpha/lib_protocol/raw_context.ml"
    protocol_source="${protocol_source_original}"
  elif [[ ${command} == "stabilise" ]]; then
    # The new protocol is a drop-in replacement of the source in alpha's
    # predecessor slot: the migration code alpha already holds for the source
    # applies as is, only the names have to be updated.
    source_in_alpha="${source_label}"
    sed -i.old -e "s/s = \"${source_version_value}\"/s = \"${protocol_target}\"/g" \
      "src/proto_alpha/lib_protocol/raw_context.ml"
  else
    sed -i.old -e "s/s = \"${protocol_source}\"/s = \"${label}_${version}\"/g" \
      "src/proto_alpha/lib_protocol/raw_context.ml"
  fi
  sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" \
    -e "s/${source_in_alpha}/${label_in_alpha}/g" "src/proto_alpha/lib_protocol/raw_context.ml"
  ocamlformat -i "src/proto_alpha/lib_protocol/raw_context.ml"
  sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" \
    -e "s/${source_in_alpha}/${label_in_alpha}/g" "src/proto_alpha/lib_protocol/raw_context.mli"
  ocamlformat -i "src/proto_alpha/lib_protocol/raw_context.mli"
  sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" \
    -e "s/${source_in_alpha}/${label_in_alpha}/g" "src/proto_alpha/lib_protocol/init_storage.ml"
  ocamlformat -i "src/proto_alpha/lib_protocol/init_storage.ml"
  commit "alpha: add ${capitalized_label} as Alpha previous protocol"
}

# SOURCE COMMIT 3: Fix alpha raw_context (stabilise mode)
#
# MODE: stabilise only
# MODIFIES: src/proto_alpha/lib_protocol/raw_context.ml/mli, init_storage.ml
#
# DESCRIPTION:
#   Updates alpha protocol files with complex stitching logic for stabilise mode.
#   This is significantly more complex than snapshot/copy mode.
#
#   ⚠️  COMPLEXITY WARNING: This function uses:
#   - Perl multiline regex replacements (-0777 flag)
#   - Complex bash string escaping
#   - Multiple sed pattern transformations
#   - Heredoc-style text processing
#   These operations are preserved exactly as-is to maintain behavior.
#
#   Process overview:
#   1. Call helper to update alpha constants (stabilise mode needs this)
#   2. Process raw_context.ml:
#      a. Extract code between source stitching markers
#      b. Patch extracted code (rename comments, update protocol names,
#         change constants module, remove typechecker code, update functions)
#      c. Escape patched code for perl regex
#      d. Replace alpha predecessor stitching section
#      e. Clear code marked for removal
#      f. Update type annotations
#      g. Update Compare.String condition
#   3. Process init_storage.ml with similar stitching (simpler variant)
#
#   Variables used (defined in parent update_source() scope):
#   - start_source, end_source: markers for source protocol stitching
#   - start_predecessor, end_predecessor: markers for alpha predecessor
#   - start_remove, end_remove: markers for code to remove
#   - type_to_remove: marker for type annotations
#   - start_typechecker, end_typechecker: typechecker placeholder markers
#
# CREATES: 1 commit: "Alpha: add ${capitalized_label} as Alpha previous protocol"
#          (Note: "Alpha" capitalized, unlike snapshot/copy mode)
#
# ARGUMENTS:
#   $1: protocol directory to update (defaults to src/proto_alpha)
#   $2: variant of $1 itself, whose stitching is reused as the new predecessor
#       stitching (defaults to ${capitalized_source})
#   $3: variant of the new predecessor to install (defaults to
#       ${capitalized_label})
#   $4: version_value the new predecessor is recognised by (defaults to
#       ${protocol_target})
#   $5: commit message (defaults to the historical alpha one)
function source_commit_03_fix_alpha_raw_context_stabilise() {
  local proto_dir="${1:-src/proto_alpha}"
  local self_variant="${2:-${capitalized_source}}"
  local predecessor_variant="${3:-${capitalized_label}}"
  local predecessor_version="${4:-${protocol_target}}"
  local commit_message="${5:-Alpha: add ${capitalized_label} as Alpha previous protocol}"

  # Call helper to update constants (needed for stabilise mode)
  source_helper_update_alpha_constants_previous "${proto_dir}"
  source_helper_fix_dal_storage_migration "${proto_dir}"

  source_helper_define_stitching_markers "${self_variant}"
  # === Process raw_context.ml ===

  # Step 1: Extract code between source stitching markers
  prepare_first_block=$(sed -n "/${start_source}/,/${end_source}/p" "${proto_dir}/lib_protocol/raw_context.ml")

  # Step 2: Patch extracted code
  # shellcheck disable=SC2001
  prepare_first_block_patched=$(sed "s/${self_variant} stitching/alpha predecessor stitching/g" <<< "${prepare_first_block}")
  # shellcheck disable=SC2001
  prepare_first_block_patched=$(sed "s/${self_variant}/${predecessor_variant}/g" <<< "${prepare_first_block_patched}")
  # shellcheck disable=SC2001
  prepare_first_block_patched=$(sed "s/let module Previous = Constants_parametric_repr in/let module Previous = Constants_parametric_previous_repr in/" <<< "${prepare_first_block_patched}")
  # Remove typechecker placeholder code using perl multiline
  prepare_first_block_patched=$(perl -0777 -pe "s/${start_typechecker}.*${end_typechecker}//s" <<< "${prepare_first_block_patched}")
  # shellcheck disable=SC2001
  prepare_first_block_patched=$(sed -e "s/let\* c = get_constants ctxt in/let*! c = get_previous_protocol_constants ctxt in/" <<< "${prepare_first_block_patched}")

  # Step 3: Escape patched code for perl regex substitution
  # This escapes special regex characters to make the text safe for perl -pe
  escaped_prepare_first_block=$(printf '%s\n' "$prepare_first_block_patched" | sed 's/[`~!@#$%^&*()-_=+{}\|;:",<.>/?]/\\&/g')

  # Step 4: Replace alpha predecessor stitching section with patched code
  perl -0777 -pe "s/${start_predecessor}.*${end_predecessor}/${escaped_prepare_first_block}/s" -i "${proto_dir}/lib_protocol/raw_context.ml"

  # Step 5: Clear code marked for removal (between start_remove/end_remove)
  perl -0777 -pe "s/${start_remove}.*${end_remove}/${start_remove}\n\n${remove_comment}\n\n${end_remove}\n/s" -i "${proto_dir}/lib_protocol/raw_context.ml"
  perl -0777 -pe "s/${start_remove}.*${end_remove}/${start_remove}\n\n${remove_comment}\n\n${end_remove}\n/s" -i "${proto_dir}/lib_protocol/init_storage.ml"

  # Step 6: Update type annotations (predecessor markers)
  perl -0777 -pe "s/${type_to_remove}[ \t]+[a-zA-Z0-9_]+[ \t]+${type_to_remove}/${type_to_remove}${predecessor_variant}${type_to_remove}/" -i "${proto_dir}/lib_protocol/raw_context.ml"
  perl -0777 -pe "s/${type_to_remove}[ \t]+[a-zA-Z0-9_]+[ \t]+${type_to_remove}/${type_to_remove}${predecessor_variant}${type_to_remove}/" -i "${proto_dir}/lib_protocol/raw_context.mli"

  # Step 7: Update Compare.String condition for protocol matching
  if [[ ${command} == "stabilise" ]]; then
    replace_string="Compare.String.(s = \"${predecessor_version}\") then return (${predecessor_variant}, ctxt)"
  else
    replace_string="Compare.String.(s = \"${label}\") then return (${predecessor_variant}, ctxt)"
  fi
  perl -0777 -pe "s/${type_to_remove}[ \t]+Compare.*${type_to_remove}/${type_to_remove}$replace_string${type_to_remove}/s" -i "${proto_dir}/lib_protocol/raw_context.ml"

  # Reformat raw_context files
  ocamlformat -i "${proto_dir}/lib_protocol/raw_context.ml"
  ocamlformat -i "${proto_dir}/lib_protocol/raw_context.mli"

  # === Process init_storage.ml (simpler variant) ===

  # Extract, patch, escape, and replace (similar to raw_context but simpler)
  prepare_first_block=$(sed -n "/${start_source}/,/${end_source}/p" "${proto_dir}/lib_protocol/init_storage.ml")
  # shellcheck disable=SC2001
  prepare_first_block_patched=$(echo "${prepare_first_block}" | sed "s/${self_variant} stitching/alpha predecessor stitching/g")
  # shellcheck disable=SC2001
  prepare_first_block_patched=$(echo "${prepare_first_block_patched}" | sed "s/${self_variant}/${predecessor_variant}/g")
  escaped_prepare_first_block=$(printf '%s\n' "$prepare_first_block_patched" | sed 's/[`~!@#$%^&*()-_=+{}\|;:",<.>/?]/\\&/g')
  perl -0777 -pe "s/${start_predecessor}.*${end_predecessor}/${escaped_prepare_first_block}/s" -i "${proto_dir}/lib_protocol/init_storage.ml"
  ocamlformat -i "${proto_dir}/lib_protocol/init_storage.ml"

  # Note: Commit message has "Alpha" capitalized (different from snapshot/copy mode)
  commit "${commit_message}"
}

function update_source() {

  if [[ $skip_update_source ]]; then
    echo "Skipping source update"
    return 0
  fi

  source_commit_01_update_teztale

  log_blue "update raw_context.ml"
  # add  "else if Compare.String.(s = "$label") then return ($capitalized_label, ctxt)" before else Lwt.return @@ storage_error (Incompatible_protocol_version s)
  #sed "/else Lwt.return @@ storage_error (Incompatible_protocol_version s)/i \  else if Compare.String.(s = \"${label}\") then return (${capitalized_label}, ctxt)" -i.old "src/proto_${protocol_source}/lib_protocol/raw_context.ml"

  log_blue "fix prepare_first_block"

  # When the new protocol has been carved out of an already snapshotted one,
  # alpha keeps the very same predecessor stitching, only renamed: the new
  # protocol replaces the source in alpha's predecessor slot. The complex
  # stitching path is only needed when the new protocol is carved out of alpha
  # itself.
  if [[ ${is_snapshot} == true ]] || [[ ${command} == "copy" ]] || [[ ${source_is_snapshotted} == true ]]; then
    source_commit_02_fix_alpha_raw_context_snapshot
  else
    source_commit_03_fix_alpha_raw_context_stabilise
  fi

}

function generate_regression_test() {
  log_blue "generate regression test"
  # shellcheck disable=SC2312
  # shellcheck disable=SC1003
  printf '
(*****************************************************************************)
(*                                                                           *)
(* SPDX-License-Identifier: MIT                                              *)
(* Copyright (c) %s Nomadic Labs <contact@nomadic-labs.com>                  *)
(*                                                                           *)
(*****************************************************************************)

(* Testing
   -------
   Component:    Protocol
   Invocation:   dune exec tezt/tests/main.exe -- --file check_proto_%s_changes.ml
   Subject:      Ensure protocol_%s has not changed
*)

let register () =
  Regression.register
    ~__FILE__
    ~title:"Check that the %s protocol has not changed"
    ~tags:[Tag.layer1; "protocol"; "%s"]
    ~uses_node:false
    ~uses_client:false
    ~uses_admin_client:false
  @@ fun _protocol ->
  (* Check that md5sum of all files in src/proto_%s is consistent *)
    let _, _ =
    Unix.open_process
      "mkdir /tmp/tezos_proto_snapshot && git archive HEAD src/proto_%s | tar -x -C /tmp/tezos_proto_snapshot"
  in
  let ic, _ =
    Unix.open_process
      "find /tmp/tezos_proto_snapshot -type f -exec md5sum {} %s; | sort -k 2 | md5sum"
  in
  let _, _ = Unix.open_process "rm -rf /tmp/tezos_proto_snapshot" in

  let output = input_line ic in
  Regression.capture output ;
  return ()' "$(date +%Y)" "${label}" "${label}" "${label}" "${label}" "${label}" "${label}" '\\' > "tezt/tests/check_proto_${label}_changes.ml"
  ocamlformat -i "tezt/tests/check_proto_${label}_changes.ml"
  git add "tezt/tests/check_proto_${label}_changes.ml"

  sed -i.old -e "s/let register_protocol_independent_tests () =/let register_protocol_independent_tests () =\n  Check_proto_${label}_changes.register ();/" tezt/tests/main.ml
  ocamlformat -i tezt/tests/main.ml
  commit "tezt: generate regression test"
}

# TEZT COMMIT 02: Adapt lib_tezos/protocol.ml and protocol.mli
#
# MODE: snapshot (replace), stabilise (add + increment), copy (add + duplicate)
# MODIFIES: tezt/lib_tezos/protocol.ml, tezt/lib_tezos/protocol.mli
#
# DESCRIPTION:
#   Updates the protocol type definition, hash mapping, number mapping,
#   tag mapping, and predecessor chain in tezt protocol files.
#   Snapshot: replaces all source references with new label.
#   Stabilise: adds new variant before Alpha, increments Alpha number.
#   Copy: adds new variant duplicating source's number.
#
# CREATES: 1 commit — "tezt: adapt lib_tezos/protocol.ml"
function tezt_commit_02_adapt_lib_tezos_protocol() {
  log_blue "Adapt tezt/lib_tezos/protocol.ml"

  # The number of the new protocol is taken from the protocol it is inserted
  # before, and the predecessor chain is rerouted through it. Both are always
  # anchored on Alpha for a stabilisation, which is the last protocol of the
  # chain, and not necessarily the source anymore.
  local chain_anchor="${capitalized_source}"
  if [[ ${command} == "stabilise" ]]; then
    chain_anchor="Alpha"
  fi

  if [[ ${is_snapshot} == true ]]; then
    sed -e "s/${capitalized_source} -> \"P[ts].*\"/${capitalized_label} -> \"${long_hash}\"/g" -i.old tezt/lib_tezos/protocol.ml
    sed -e "s/| ${capitalized_source} -> \"${protocol_source}\"//g" -i.old tezt/lib_tezos/protocol.ml
    sed -i.old -e "s/proto_${protocol_source}/proto_${new_protocol_name}/g" tezt/lib_tezos/protocol.ml
    sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" tezt/lib_tezos/protocol.ml
    sed -i.old -e "s/${protocol_source}/${label}/g" tezt/lib_tezos/protocol.ml
    sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" tezt/lib_tezos/protocol.mli
  else
    sed -i.old -e "s/type t = / type t =  ${capitalized_label} | /g" \
      -e "s/${capitalized_source} -> \"${capitalized_source}\"/${capitalized_source} -> \"${capitalized_source}\" | ${capitalized_label} -> \"${capitalized_label}\"/g" \
      -e "s/${capitalized_source} -> \"${source_label}\"/${capitalized_source} -> \"${source_label}\" | ${capitalized_label} -> \"${label}\"/g" \
      -e "s/(\"alpha\", Alpha);/(\"alpha\", Alpha); (\"${label}\", ${capitalized_label});/g" \
      tezt/lib_tezos/protocol.ml
    sed -i.old -e "s/let all = \[/let all = [ ${capitalized_label};/" tezt/lib_tezos/protocol.ml

    #source=Alpha; echo "let number = function ParisC -> 020 | Alpha -> 021" |sed -r 's/(.*) '$source' -> ([0-9][0-9][0-9])/printf "\1 Beta -> \2 | '$source' -> %03i" "$(echo \2+1 | bc)"/ge'
    # shellcheck disable=SC2086
    # shellcheck disable=SC2016
    if [[ ${command} == "copy" ]]; then
      sed -i.old -e "s/Alpha -> \"alpha\"/Alpha -> \"alpha\" | ${capitalized_label} -> \"${label}\"/g" tezt/lib_tezos/protocol.ml
      sed -r 's/(.*) '${capitalized_source}' -> ([0-9][0-9][0-9])/\1 '${capitalized_source}' -> \2 | '${capitalized_label}' -> \2/' -i.old tezt/lib_tezos/protocol.ml
    else
      sed -r 's/(.*) '${chain_anchor}' -> ([0-9][0-9][0-9])/printf "\1 '${capitalized_label}' -> \2 | '${chain_anchor}' -> %03i" "$(echo \2+1 | bc)"/ge' -i.old tezt/lib_tezos/protocol.ml
    fi
    if [[ ${command} == "stabilise" ]]; then
      sed "/| ${capitalized_source} -> \"proto_${protocol_source}\"/a | ${capitalized_label} -> \"proto_${new_protocol_name}\"\n" -i.old tezt/lib_tezos/protocol.ml
    else
      sed "/| ${capitalized_source} -> \"proto_${protocol_source}\"/a | ${capitalized_label} -> \"proto_${label}\"\n" -i.old tezt/lib_tezos/protocol.ml
    fi

    # add $(capitalized_label) -> "$long_hash" before "(* DO NOT REMOVE, AUTOMATICALLY ADD STABILISED PROTOCOL HASH HERE *)"
    sed "/\(\* DO NOT REMOVE, AUTOMATICALLY ADD STABILISED PROTOCOL HASH HERE \*\)/i \ | ${capitalized_label} -> \"${long_hash}\"" -i.old tezt/lib_tezos/protocol.ml

    # Remove erroneous encoding_prefix entry for stabilised protocol.
    # The sed above adds an entry to encoding_prefix because the pattern
    # Alpha -> "alpha" also matches there. Stabilised protocols should use
    # the default case which computes the prefix from number and hash.
    if [[ ${command} == "stabilise" ]]; then
      sed -i.old "s/ | ${capitalized_label} -> \"${label}\"//g" tezt/lib_tezos/protocol.ml
    fi

    if [[ ${command} == "copy" ]]; then
      sed -r "s/(.*) Alpha -> Some (.*)/\1 Alpha -> Some ${capitalized_label}/g" -i.old tezt/lib_tezos/protocol.ml
      sed -r "s/(.*) ${capitalized_source} -> Some (.*)/\1 ${capitalized_source} -> Some \2 | ${capitalized_label} -> Some \2/g" -i.old tezt/lib_tezos/protocol.ml
    else
      sed -r "s/(.*) ${chain_anchor} -> Some (.*)/\1 ${chain_anchor} -> Some ${capitalized_label} | ${capitalized_label} -> Some \2/g" -i.old tezt/lib_tezos/protocol.ml
    fi
    sed -i.old -e "s/type t = / type t =  ${capitalized_label} | /g" tezt/lib_tezos/protocol.mli
  fi
  ocamlformat -i tezt/lib_tezos/protocol.ml
  ocamlformat -i tezt/lib_tezos/protocol.mli
  commit "tezt: adapt lib_tezos/protocol.ml"
}

# TEZT COMMIT 01: Update alcotezt protocol tag
#
# MODE: snapshot (replace), stabilise/copy (add)
# MODIFIES: tezt/lib_alcotezt/alcotezt_utils.ml
#
# DESCRIPTION:
#   Updates the protocol tag in alcotezt utilities.
#   Snapshot: replaces the source protocol tag with the new label.
#   Stabilise/copy: appends a new protocol tag entry before the catch-all.
#
# CREATES: 1 commit — "tezt: update protocol tag in alcotezt" (snapshot)
#          or "tezt: add new protocol tag to alcotezt" (stabilise/copy)
function tezt_commit_01_update_alcotezt() {
  if [[ ${is_snapshot} == true ]]; then
    sed -i.old -e "s/| Some \"${protocol_source}\" -> \[\"${protocol_source}\"\]/| Some \"${new_protocol_name}\" -> [\"${label}\"]"/ tezt/lib_alcotezt/alcotezt_utils.ml
    commit "tezt: update protocol tag in alcotezt"
  else
    temp_file=$(mktemp)
    tac tezt/lib_alcotezt/alcotezt_utils.ml | tail -n +2 | tac > "${temp_file}"
    echo "  | Some \"${new_protocol_name}\" -> [\"${label}\"]" >> "${temp_file}"
    echo "  | Some _ -> assert false" >> "${temp_file}"
    mv "${temp_file}" tezt/lib_alcotezt/alcotezt_utils.ml
    commit "tezt: add new protocol tag to alcotezt"
  fi
}

# TEZT COMMIT 04: Fix other tests
#
# MODE: snapshot (replace), stabilise/copy (add)
# MODIFIES: tezt/tests/*.ml
#
# DESCRIPTION:
#   Updates protocol references in tezt test files.
#   Snapshot: replaces source protocol with new label.
#   Stabilise/copy: adds new label as alternative match.
#
# CREATES: 1 commit — "tezt: fix other tests"
function tezt_commit_04_fix_other_tests() {
  if [[ ${is_snapshot} == true ]]; then
    # Handle both qualified (Protocol.Alpha) and bare (| Alpha ->) variant names
    sed -e "s/Protocol.${capitalized_source}/Protocol.${capitalized_label}/g" \
      -e "s/| ${capitalized_source} ->/| ${capitalized_label} ->/g" \
      -i tezt/tests/*.ml
  else
    # Handle qualified variant names (e.g., Protocol.Alpha -> ...)
    sed -r "s/(.*) Protocol.${capitalized_source} -> (.*)/ \1 Protocol.${capitalized_source} -> \2 | Protocol.${capitalized_label} -> \2/g" -i tezt/tests/*.ml
    # Handle bare variant names in match expressions (e.g., | Alpha -> ...)
    sed -r "s/(\|) ${capitalized_source} -> (.*)/\1 ${capitalized_source} -> \2 | ${capitalized_label} -> \2/g" -i tezt/tests/*.ml
  fi
  ocamlformat -i tezt/tests/*.ml
  commit "tezt: fix other tests"
}

# TEZT COMMIT 05: Handle encoding samples
#
# MODE: snapshot (git mv), copy (cp from source_label), stabilise (cp from protocol_source)
# MODIFIES: tezt/tests/encoding_samples/ directory
#
# DESCRIPTION:
#   Moves or copies encoding sample files to the new protocol label directory.
#   Snapshot: git mv from protocol_source.
#   Copy: cp from source_label.
#   Stabilise: cp from protocol_source.
#
# CREATES: 1 commit — "tezt: move/copy encoding samples"
function tezt_commit_05_handle_encoding_samples() {
  mkdir -p "tezt/tests/encoding_samples/${label}"
  if [[ ${is_snapshot} == true ]]; then
    git mv tezt/tests/encoding_samples/"${protocol_source}"/* tezt/tests/encoding_samples/"${label}"
    commit "tezt: move ${protocol_source} encoding samples to ${label}"
  elif [[ ${command} == "copy" ]]; then
    cp -r tezt/tests/encoding_samples/"${source_label}"/* tezt/tests/encoding_samples/"${label}"
    commit "tezt: move ${source_label} encoding samples to ${label}"
  else
    # Encoding samples are stored under the protocol label, which is the
    # directory name only for a protocol under development.
    cp -r tezt/tests/encoding_samples/"${source_label}"/* tezt/tests/encoding_samples/"${label}"
    commit "tezt: copy ${source_label} encoding samples to ${label}"
  fi
}

# TEZT COMMIT 06: Handle regression files
#
# MODE: snapshot (git mv + sed), stabilise/copy (cp + sed)
# MODIFIES: tezt/tests/encoding_samples/*/*.out regression files
#
# DESCRIPTION:
#   Moves or copies regression .out files, renaming them with the new
#   protocol name and updating their content (protocol references, hashes).
#   Handles 80-char filename limit. Largest extraction block (~77 lines).
#
# CREATES: 1 commit — "tezt: move/copy regression files"
function tezt_commit_06_handle_regression_files() {
  regression_protocol_name="${capitalized_label}-"
  regression_source_name="${capitalized_source}-"
  alpha_regression="Alpha-"

  # for regression files, protocol_name should be at least 5 character long, if not add enough trailing '-' at the end
  #regression_protocol_name=${capitalized_label}
  while [[ ${#regression_protocol_name} -le 5 ]]; do
    regression_protocol_name="${regression_protocol_name}-"
  done

  #regression_source_name=${capitalized_source}
  while [[ ${#regression_source_name} -le 5 ]]; do
    regression_source_name="${regression_source_name}-"
  done

  # Regression files of the source protocol are named after it, except when the
  # source is a protocol under development, whose outputs are registered under
  # Alpha.
  regression_from_name="${alpha_regression}"
  if [[ ${is_snapshot} == true || ${source_is_snapshotted} == true ]]; then
    regression_from_name="${regression_source_name}"
  fi

  search_name="*${regression_from_name}*.out"

  # shellcheck disable=SC2312
  # shellcheck disable=SC2001
  find . -type f -name "${search_name}" | while read -r FILE; do
    if [[ ${is_snapshot} == true ]]; then
      ORIG_FILENAME=${FILE}
      NEW_FILENAME=$(echo "${FILE}" | sed "s/${regression_source_name}/${regression_protocol_name}/g")
    else
      ORIG_FILENAME=$(echo "${FILE}" | sed "s/${regression_from_name}/${regression_source_name}/g")
      NEW_FILENAME=$(echo "${FILE}" | sed "s/${regression_from_name}/${regression_protocol_name}/g")
    fi

    # Create the directory structure for the new file if it doesn't exist
    mkdir -p "$(dirname "${NEW_FILENAME}")"

    # extract filename from NEW_FILENAME wihout extension
    filename=$(basename "${NEW_FILENAME}" .out)
    # NEW_FILENAME should be less than 80 characters
    filename="${filename:0:80}"

    orig_filename=$(basename "${ORIG_FILENAME}" .out)
    orig_filename="${orig_filename:0:80}"
    orig_filename=$(dirname "${ORIG_FILENAME}")/"${orig_filename}".out
    NEW_FILENAME=$(dirname "${NEW_FILENAME}")/"${filename}".out

    if [[ ${is_snapshot} == true ]]; then
      git mv "${FILE}" "${NEW_FILENAME}"
    else
      # Preserve the file permissions
      cp -p "${FILE}" "${NEW_FILENAME}"
    fi
    #replace all occurences of protocol_source with label
    if [[ ${is_snapshot} == true ]]; then
      # Replace `proto_${protocol_source}` with `proto_${version}-${short_hash}`
      sed -i.old -E "s/proto_${protocol_source}/proto_${version}-${short_hash}/g" "${NEW_FILENAME}"

      # Replace `${protocol_source}.` with `${version}-${short_hash}.`
      sed -i.old -E "s/${protocol_source}\./${version}-${short_hash}\./g" "${NEW_FILENAME}"

      # Replace `${protocol_source}` with `${label}` unless it's in a JSON key (avoid any pattern in a string with `"` before and after and followed by `:`)
      perl -i.old -pe 's/\b$ENV{protocol_source}\b(?![^:]*":)/$ENV{label}/g' "$ENV{NEW_FILENAME}"

    elif [[ ${source_is_snapshotted} == true ]]; then
      # Error identifiers are namespaced by the dashed protocol name
      # (e.g. proto.025-PsUshuai.contract.counter_in_the_past), which the
      # replacement of proto_${protocol_source} does not cover.
      sed -i.old -e "s/proto_${protocol_source}/proto_${new_protocol_name}/g" \
        -e "s/proto\.${tezos_protocol_source}\./proto.${new_tezos_protocol}./g" \
        -e "s/${source_label}/${label}/g" "${NEW_FILENAME}"
    else
      sed -i.old -e "s/${protocol_source}/${label}/g" "${NEW_FILENAME}"
    fi
    if [[ ${command} == "copy" ]]; then
      sed -i.old -e "s/${version}-${short_hash}/${label}/g" "${NEW_FILENAME}"
    fi

    #replace all occurences of old hash with new hash
    sed -i.old -e "s/${source_hash}/${long_hash}/g" "${NEW_FILENAME}"
  done
  if [[ ${is_snapshot} == true ]]; then
    commit "tezt: move ${protocol_source} regression files"
  else
    commit "tezt: copy ${protocol_source} regression files"
  fi
}

# Name of the constant designating the baker or the accuser (depending on
# $1) of the source protocol in tezt/lib_tezos/constant.ml.
#
# Constants are named after the human readable name of the protocol, which is
# the name of its documentation directory for a protocol under development
# (alpha) but not necessarily for a snapshotted one, whose documentation
# directory is only renamed by --finalize-docs (e.g. _octez_baker_ushuaia for
# docs/u025). The constant of a snapshotted protocol is thus found by the path
# of its executable.
function source_uses_constant_name() {
  local kind="$1"
  if [[ ${source_is_snapshotted} == true ]]; then
    awk -v kind="${kind}" -v path="./octez-${1}-${protocol_source#*_}" '
$0 ~ "^let _octez_" kind "_[a-z0-9_]+ =$" { name = $2; next }
index($0, "~path:\"" path "\"") && name != "" {
  sub("^_octez_" kind "_", "", name)
  print name
  exit
}
{ name = "" }' tezt/lib_tezos/constant.ml
  else
    echo "${source_docs_dir}"
  fi
}

# TEZT COMMIT 07: Add unused baker
#
# MODE: stabilise/copy (awk insert), snapshot (awk rename)
# MODIFIES: tezt/lib_tezos/constant.ml
#
# DESCRIPTION:
#   Adds or renames the unused baker constant for the new protocol.
#   Stabilise/copy: duplicates the source baker entry with new target name.
#   Snapshot: renames the source baker entry to use the short hash.
#
# CREATES: 0-1 commits — "tezt: add unused ${protocol_target} baker" (conditional)
function tezt_commit_07_add_unused_baker() {
  # add new protocol baker
  # this can be removed once https://gitlab.com/tezos/tezos/-/issues/7763 has been tackled
  if [[ ${command} == "stabilise" ]]; then
    lowercase_shorthash=$(echo "$short_hash" | tr '[:upper:]' '[:lower:]')
    # Baker constants are named after the human readable name of the protocol.
    awk -v source="$(source_uses_constant_name baker)" -v full_label="$full_label" -v short_hash="$short_hash" -v lowercase_shorthash="$lowercase_shorthash" '
$0 ~ "let _octez_baker_" source " =" {
  orig1 = $0
  getline
  orig2 = $0
  new1 = gensub(source, full_label, "g", orig1)
  new2 = orig2
  # The tag and path of the source designate it either by name or by hash,
  # depending on whether it is under development, so they are matched on their
  # shape rather than on the source name.
  sub(/~tag:"baker_[^"]*"/, "~tag:\"baker_" lowercase_shorthash "\"", new2)
  sub(/~path:"\.\/octez-baker-[^"]*"/, "~path:\"./octez-baker-" short_hash "\"", new2)
  print new1
  print new2
  print ""
  print orig1
  print orig2
  next
}
1
' tezt/lib_tezos/constant.ml > tezt/lib_tezos/constant.ml.tmp
    mv tezt/lib_tezos/constant.ml.tmp tezt/lib_tezos/constant.ml
  elif [[ ${is_snapshot} == false ]]; then
    awk -v source="$protocol_source" -v target="$protocol_target" '
$0 ~ "let _octez_baker_" source " =" {
  orig1 = $0
  getline
  orig2 = $0
  print gensub(source, target, "g", orig1)
  print gensub(source, target, "g", orig2)
  print ""
  print orig1
  print orig2
  next
}
1
' tezt/lib_tezos/constant.ml > tezt/lib_tezos/constant.ml.tmp
    mv tezt/lib_tezos/constant.ml.tmp tezt/lib_tezos/constant.ml
  else
    lowercase_shorthash=$(echo "$short_hash" | tr '[:upper:]' '[:lower:]')
    awk -v source="$protocol_source" -v short_hash="$short_hash" -v lowercase_shorthash="$lowercase_shorthash" '
$0 ~ "let _octez_baker_" source " =" {
  print                  # line 1: unchanged
  getline                # go to line 2
  gsub("baker_" source, "baker_" lowercase_shorthash)
  gsub("./octez-baker-" source , "./octez-baker-" short_hash)
  print
  next
}
1
' tezt/lib_tezos/constant.ml > tezt/lib_tezos/constant.ml.tmp
    mv tezt/lib_tezos/constant.ml.tmp tezt/lib_tezos/constant.ml
  fi

  ocamlformat -i tezt/lib_tezos/constant.ml
  commit_if_changes "tezt: add unused ${protocol_target} baker"
}

# TEZT COMMIT 08: Add unused accuser
#
# MODE: stabilise/copy (awk insert), snapshot (awk rename)
# MODIFIES: tezt/lib_tezos/constant.ml
#
# DESCRIPTION:
#   Adds or renames the unused accuser constant for the new protocol.
#   Stabilise/copy: duplicates the source accuser entry with new target name.
#   Snapshot: renames the source accuser entry to use the short hash.
#
# CREATES: 0-1 commits — "tezt: add unused ${protocol_target} accuser" (conditional)
function tezt_commit_08_add_unused_accuser() {
  # add new protocol accuser
  # this can be removed once https://gitlab.com/tezos/tezos/-/issues/7763 has been tackled
  if [[ ${command} == "stabilise" ]]; then
    awk -v source="$(source_uses_constant_name accuser)" -v full_label="$full_label" -v short_hash="$short_hash" '
$0 ~ "let _octez_accuser_" source " =" {
  orig1 = $0
  getline
  orig2 = $0
  new1 = gensub(source, full_label, "g", orig1)
  new2 = orig2
  # See the comment in tezt_commit_07_add_unused_baker().
  sub(/~tag:"accuser_[^"]*"/, "~tag:\"accuser_" full_label "\"", new2)
  sub(/~path:"\.\/octez-accuser-[^"]*"/, "~path:\"./octez-accuser-" short_hash "\"", new2)
  print new1
  print new2
  print ""
  print orig1
  print orig2
  next
}
1
' tezt/lib_tezos/constant.ml > tezt/lib_tezos/constant.ml.tmp
    mv tezt/lib_tezos/constant.ml.tmp tezt/lib_tezos/constant.ml
  elif [[ ${is_snapshot} == false ]]; then
    awk -v source="$protocol_source" -v target="$protocol_target" '
$0 ~ "let _octez_accuser_" source " =" {
  orig1 = $0
  getline
  orig2 = $0
  print gensub(source, target, "g", orig1)
  print gensub(source, target, "g", orig2)
  print ""
  print orig1
  print orig2
  next
}
1
' tezt/lib_tezos/constant.ml > tezt/lib_tezos/constant.ml.tmp
    mv tezt/lib_tezos/constant.ml.tmp tezt/lib_tezos/constant.ml
  else
    lowercase_shorthash=$(echo "$short_hash" | tr '[:upper:]' '[:lower:]')
    awk -v source="$protocol_source" -v short_hash="$short_hash" -v lowercase_shorthash="$lowercase_shorthash" '
$0 ~ "let _octez_accuser_" source " =" {
  print                  # line 1: unchanged
  getline                # go to line 2
  gsub("baker_" source, "baker_" lowercase_shorthash)
  gsub("./octez-accuser-" source , "./octez-accuser-" short_hash)
  print
  next
}
1
' tezt/lib_tezos/constant.ml > tezt/lib_tezos/constant.ml.tmp
    mv tezt/lib_tezos/constant.ml.tmp tezt/lib_tezos/constant.ml
  fi

  ocamlformat -i tezt/lib_tezos/constant.ml
  commit_if_changes "tezt: add unused ${protocol_target} accuser"
}

# TEZT COMMIT 09: Delete unknown regression files
#
# MODE: all modes
# MODIFIES: regression output files (via dune exec)
#
# DESCRIPTION:
#   Runs the tezt test suite with --on-unknown-regression-files delete
#   to clean up regression files that no longer match any test.
#
# CREATES: 0-1 commits — "tezt: delete unknown regression files" (conditional)
function tezt_commit_09_delete_unknown_regression_files() {
  dune exec tezt/tests/main.exe -- --on-unknown-regression-files delete
  commit_if_changes "tezt: delete unknown regression files"
}

# TEZT COMMIT 10: Reset runtime dependencies regressions
#
# MODE: all modes
# MODIFIES: regression output files (via dune exec)
#
# DESCRIPTION:
#   Resets the runtime dependencies regression test output.
#
# CREATES: 1 commit — "tezt: reset runtime dependencies regressions"
function tezt_commit_10_reset_runtime_deps_regressions() {
  dune exec tezt/tests/main.exe -- --title 'meta: list runtime dependencies' --reset-regressions
  commit "tezt: reset runtime dependencies regressions"
}

# TEZT COMMIT 11: Reset weeklynet regression test
#
# MODE: stabilise/copy only (not snapshot)
# MODIFIES: tezt/tests/weeklynet_configs/last_snapshotted_protocol.json,
#           regression files (via dune exec)
#
# DESCRIPTION:
#   Copies alpha weeklynet config to last_snapshotted_protocol.json and
#   resets the weeklynet regression test. Only runs for non-snapshot modes.
#
# CREATES: 0-1 commits — "tezt: reset weeklynet regression test" (conditional)
function tezt_commit_11_reset_weeklynet_regression() {
  if [[ ${command} == "stabilise" ]]; then
    # The new protocol has the parameters of the protocol it has been carved
    # out of. When that is an already snapshotted protocol, the weeklynet
    # configuration of the last snapshotted protocol already describes them,
    # whereas alpha's may have drifted since.
    if [[ ${source_is_snapshotted} != true ]]; then
      cp tezt/tests/weeklynet_configs/alpha.json tezt/tests/weeklynet_configs/last_snapshotted_protocol.json
    fi
    dune exec tezt/tests/main.exe -- --file tezt/tests/weeklynet.ml --reset-regressions
    commit_if_changes "tezt: reset weeklynet regression test"
  elif [[ ${is_snapshot} != true ]]; then
    cp tezt/tests/weeklynet_configs/alpha.json tezt/tests/weeklynet_configs/last_snapshotted_protocol.json
    dune exec tezt/tests/main.exe -- --file tezt/tests/weeklynet.ml --reset-regressions
    commit_if_changes "tezt: reset weeklynet regression test"
  fi
}

function update_tezt_tests() {

  if [[ $skip_update_tezt_tests ]]; then
    echo "Skipping tezt tests update"
    return 0
  fi

  # ensure protocols compile and parameter files are generated
  make

  # Update tezt tests

  tezt_commit_01_update_alcotezt

  cd "${script_dir}"/..

  tezt_commit_02_adapt_lib_tezos_protocol

  # TODO: fix and reintroduce this test
  #generate_regression_test

  tezt_commit_04_fix_other_tests
  tezt_commit_05_handle_encoding_samples
  tezt_commit_06_handle_regression_files
  tezt_commit_07_add_unused_baker
  tezt_commit_08_add_unused_accuser
  tezt_commit_09_delete_unknown_regression_files
  tezt_commit_10_reset_runtime_deps_regressions
  tezt_commit_11_reset_weeklynet_regression

}

# MISC COMMIT 02: Update testnet_experiment_tools
#
# MODE: snapshot (replace), stabilise/copy (add)
# MODIFIES: devtools/testnet_experiment_tools/testnet_experiment_tools.ml
#
# DESCRIPTION:
#   Updates the testnet experiment tools with the new protocol parameters.
#   Snapshot: removes source protocol template, replaces references.
#   Stabilise/copy: adds new protocol template and match case.
#
# CREATES: 1 commit — "devtools: update testnet_experiment_tools"
function misc_commit_02_update_testnet_experiment_tools() {
  log_blue "add octez-activate-${label} command to client sandbox"

  if [[ ${is_snapshot} == true ]]; then
    sed "/let protocol_${protocol_source}_parameters_template =/,/^$/d" -i devtools/testnet_experiment_tools/testnet_experiment_tools.ml
    sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" \
      -e "s/protocol_${protocol_source}_parameters_template/(Filename.concat network_parameters_templates_dir \"proto_${version}_${short_hash}_mainnet.json\")/" \
      devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  elif [[ ${command} == "stabilise" ]]; then
    # The new protocol is always inserted right before alpha, which is the last
    # entry, and not necessarily the source anymore.
    sed "/| Tezt_tezos.Protocol.Alpha ->/i \  | Tezt_tezos.Protocol.${capitalized_label} ->\n      Some\n        (Filename.concat\n           network_parameters_templates_dir\n           \"proto_${new_protocol_name}_mainnet.json\")" -i.old devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  else
    sed "/let protocol_${protocol_source}_parameters_template =/i \ let protocol_${label}_parameters_template =\n  Filename.current_dir_name \/\/ \"src\" \/\/ \"proto_${label}\" \/\/ \"parameters\"\n  \/\/ \"mainnet_parameters.json\"" -i.old devtools/testnet_experiment_tools/testnet_experiment_tools.ml
    sed "/| Tezt_tezos.Protocol.${capitalized_source} ->/i \  | Tezt_tezos.Protocol.${capitalized_label} ->\n Some protocol_${label}_parameters_template" -i.old devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  fi
  ocamlformat -i devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  commit "devtools: update testnet_experiment_tools"
}

# MISC COMMIT 03: Update linter
#
# MODE: snapshot (remove rule), stabilise/copy (add rule)
# MODIFIES: scripts/lint.sh
#
# DESCRIPTION:
#   Snapshot: removes the special formatting exclusion for the source protocol.
#   Stabilise/copy: adds the new protocol to the formatting exclusion list.
#
# CREATES: 1 commit — "scripts: update linter to remove/add rule"
function misc_commit_03_update_linter() {
  if [[ ${is_snapshot} == true ]]; then
    # update linter to remove special rule for stabilised protocol
    sed -i.old -e "s/ -not -name \"proto_${protocol_source}\"//" scripts/lint.sh
    commit "scripts: update linter to remove special rule for ${protocol_source} protocol"
  elif [[ ${command} == "stabilise" ]]; then
    # in single-pass stabilise, the frozen protocol doesn't need a formatting exclusion
    :
  else
    # update linter to allow reformating of beta protocol
    sed -i.old -e "s/-not -name \"proto_alpha\"/-not -name \"proto_${label}\" -not -name \"proto_alpha\"/" scripts/lint.sh
    commit "scripts: update linter to allow reformating of ${label} protocol"
  fi
}

# MISC COMMIT 04: Run linting
#
# MODE: all modes
# MODIFIES: OCaml files (via scripts/lint.sh)
#
# DESCRIPTION:
#   Cleans up .old files, then runs ocamlformat update and check.
#
# CREATES: 0-1 commits — "scripts: lint" (conditional)
function misc_commit_04_run_linting() {
  find . -name '*.old' -exec rm {} \;
  scripts/lint.sh --update-ocamlformat || echo "updating ocamlformat files"
  scripts/lint.sh --check-ocamlformat || echo "linting updated ocamlformat files"
  commit_if_changes "scripts: lint"
}

# MISC COMMIT 05: Regenerate CI
#
# MODE: all modes
# MODIFIES: CI configuration files (via make -C ci)
#
# DESCRIPTION:
#   Regenerates CI configuration after all protocol changes.
#
# CREATES: 1 commit — "ci: regenerate ci"
function misc_commit_05_regenerate_ci() {
  log_blue "Update ci"
  make -C ci
  commit "ci: regenerate ci"
}

function misc_updates() {

  if [[ $skip_misc_updates ]]; then
    echo "Skipping miscellaneous updates"
    return 0
  fi

  # Misc. updates

  misc_commit_02_update_testnet_experiment_tools
  misc_commit_03_update_linter
  misc_commit_04_run_linting
  misc_commit_05_regenerate_ci

}

# =============================================================================
# DOCS COMMIT FUNCTIONS
# =============================================================================
# Extracted from generate_doc(). Each function produces exactly one commit.
# Functions are listed in execution order.
# =============================================================================

# DOCS COMMIT 01: Move or copy docs directory
#
# MODE: snapshot (git mv), stabilise/copy (archive + extract)
# MODIFIES: docs/<label>/ directory
#
# DESCRIPTION:
#   Moves or copies the protocol documentation directory.
#   Snapshot: git mv from docs/<source> to docs/<label>.
#   Stabilise/copy: archives and extracts docs/<source> to docs/<label>.
#
# CREATES: 1 commit — "docs: move from docs/<source>"
#          (snapshot) or "docs: copy from docs/<source>"
#          (stabilise/copy)
function docs_commit_01_move_or_copy_docs_dir() {
  if [[ ${command} == "copy" ]]; then
    doc_path="${source_label}"
  elif [[ ${command} == "stabilise" ]]; then
    # The documentation directory of the source may have been renamed to a
    # human readable name by --finalize-docs.
    doc_path="${source_docs_dir}"
  else
    doc_path="${protocol_source}"
  fi

  # Create docs
  if [[ ${is_snapshot} == true ]]; then
    git mv "docs/${doc_path}" "docs/${label}"
    commit "docs: move from docs/${doc_path}"
  else
    echo "Copying docs/${doc_path} to docs/${label}"
    rm -rf /tmp/tezos_proto_doc_snapshot
    mkdir /tmp/tezos_proto_doc_snapshot
    git archive HEAD "docs/${doc_path}/" | tar -x -C /tmp/tezos_proto_doc_snapshot
    mv "/tmp/tezos_proto_doc_snapshot/docs/${doc_path}" "docs/${label}"
    rm -rf /tmp/tezos_proto_doc_snapshot
    commit "docs: copy from docs/${doc_path}"
  fi
}

# DOCS COMMIT 02: Fix versioned links
#
# MODE: copy (sed on source_label refs), snapshot/stabilise (sed on
#       protocol_source refs)
# MODIFIES: docs/<label>/*.rst
#
# DESCRIPTION:
#   Fixes versioned links in labels, references, and paths within
#   the protocol documentation rst files.
#   Copy: replaces source_label-based references with new label.
#   Snapshot/stabilise: replaces protocol_source-based references.
#
# CREATES: 1 commit — "docs: fix versioned links"
function docs_commit_02_fix_versioned_links() {
  # fix versioned links (in labels, references, and paths) in docs
  echo "Fixing versioned links in docs"
  cd "docs/${label}"
  if [[ ${command} == "copy" ]]; then
    find . -name \*.rst -exec \
      sed -i.old \
      -e "s,src/proto_${protocol_source},src/proto_${new_protocol_name},g" \
      -e "s,tezos-protocol-${tezos_protocol_source}/,tezos-protocol-${new_tezos_protocol}/,g" \
      -e "s,raw_protocol_${protocol_source}/,raw_protocol_${new_protocol_name}/,g" \
      -e "s/_${source_label}:/_${label}:/g" \
      -e "s/_${source_label}>/_${label}>/g" \
      -e "s/_${source_label}\`/_${label}\`/g" \
      -e "s/-${source_label}.html/-${label}.html/g" \
      \{\} \;
  else
    # The rst labels are suffixed with the documentation directory name, which
    # differs from the source directory name when it has been renamed by
    # --finalize-docs.
    local docs_source_name="${protocol_source}"
    if [[ ${command} == "stabilise" ]]; then
      docs_source_name="${source_docs_dir}"
    fi
    find . -name \*.rst -exec \
      sed -i.old \
      -e "s,src/proto_${protocol_source},src/proto_${new_protocol_name},g" \
      -e "s,tezos-protocol-${tezos_protocol_source}/,tezos-protocol-${new_tezos_protocol}/,g" \
      -e "s,raw_protocol_${protocol_source}/,raw_protocol_${new_protocol_name}/,g" \
      -e "s/_${docs_source_name}:/_${label}:/g" \
      -e "s/_${docs_source_name}>/_${label}>/g" \
      -e "s/_${docs_source_name}\`/_${label}\`/g" \
      -e "s/-${docs_source_name}.html/-${label}.html/g" \
      \{\} \;
  fi
  commit "docs: fix versioned links"

  cd ../..
}

# DOCS HELPER: Adjust protocol_source for copy mode
#
# DESCRIPTION:
#   In copy mode, adjusts protocol_source to use source_label for
#   the protocols index operations. Saves original value for later
#   restoration.
function docs_helper_adjust_protocol_source_for_copy() {
  if [[ ${command} == "copy" ]]; then
    protocol_source_original="${protocol_source}"
    #use first part of protocol_source + source_label as new protocol_source (e.g. 023_PtStockholm + stockholm -> stockholm_023)
    protocol_source=$(echo "${protocol_source}" | cut -d'_' -f1)
    protocol_source="${protocol_source}_${source_label}"
    log_blue "protocol_source is now ${protocol_source}"
  elif [[ ${source_is_snapshotted} == true ]]; then
    # A snapshotted protocol is indexed under its version and documentation
    # name (e.g. 025_PsUshuai -> docs/protocols/025_ushuaia.rst).
    protocol_source_original="${protocol_source}"
    protocol_source=$(echo "${protocol_source}" | cut -d'_' -f1)
    protocol_source="${protocol_source}_${source_docs_dir}"
    log_blue "protocol_source is now ${protocol_source}"
  fi
}

# DOCS COMMIT 03: Move or copy protocols index
#
# MODE: snapshot (git mv), stabilise/copy (cp)
# MODIFIES: docs/protocols/<name>.rst
#
# DESCRIPTION:
#   Moves or copies the protocol index rst file.
#   Snapshot: git mv from protocol_source.rst to new_versioned_name.rst.
#   Stabilise/copy: cp from protocol_source.rst to new_versioned_name.rst.
#
# CREATES: 1 commit — "docs: move docs/protocols/..." (snapshot) or
#          "docs: copy docs/protocols/..." (stabilise/copy)
function docs_commit_03_move_or_copy_protocols_index() {
  docs_helper_adjust_protocol_source_for_copy

  # generate docs/protocols/${new_versioned_name}.rst from docs/protocols/${protocol_source}.rst
  echo "Copying docs/protocols/${protocol_source}.rst to docs/protocols/${new_versioned_name}.rst"
  if [[ ${is_snapshot} == true ]]; then
    git mv "docs/protocols/${protocol_source}.rst" "docs/protocols/${new_versioned_name}.rst"
    commit "docs: move docs/protocols/${protocol_source}.rst to docs/protocols/${new_versioned_name}.rst"
  else
    cp "docs/protocols/${protocol_source}.rst" "docs/protocols/${new_versioned_name}.rst"
    commit "docs: copy docs/protocols/${protocol_source}.rst to docs/protocols/${new_versioned_name}.rst"
  fi
}

# DOCS COMMIT 04: Fix protocols rst
#
# MODE: copy (additional sed on source_label), all modes (sed on
#       capitalized_source + label-length padding)
# MODIFIES: docs/protocols/<new_versioned_name>.rst
#
# DESCRIPTION:
#   Fixes protocol rst content: replaces protocol names, capitalizations,
#   and paths. In copy mode, also replaces source_label references and
#   restores protocol_source. Handles label-length padding for rst
#   underlines when label > 5 chars.
#
# CREATES: 0-1 commits — "docs: fix docs/protocols/<name>.rst"
#          (conditional)
function docs_commit_04_fix_protocols_rst() {
  # Name of the documentation page of the source protocol (e.g. 025_u025),
  # only set when stabilising from an already snapshotted protocol.
  local source_index_name=""
  if [[ ${command} == "copy" ]]; then
    sed -e "s/^Protocol ${capitalized_source}/Protocol ${capitalized_label}/" \
      -e "s/protocol ${capitalized_source}/protocol ${capitalized_label}/" \
      -e "s,src/proto_${protocol_source},src/proto_${new_protocol_name},g" \
      -e "s/${source_label}/${label}/g" \
      -i "docs/protocols/${new_versioned_name}.rst"
    protocol_source="${protocol_source_original}"
  elif [[ ${source_is_snapshotted} == true ]]; then
    sed -e "s/^Protocol ${capitalized_source}/Protocol ${capitalized_label}/" \
      -e "s/protocol ${capitalized_source}/protocol ${capitalized_label}/" \
      -e "s,src/proto_${protocol_source_original},src/proto_${new_protocol_name},g" \
      -e "s/${source_docs_dir}/${label}/g" \
      -i "docs/protocols/${new_versioned_name}.rst"
    source_index_name="${protocol_source}"
    protocol_source="${protocol_source_original}"
  fi
  uncapitalized_source=$(echo "${protocol_source}" | tr '[:upper:]' '[:lower:]')
  sed -e "s/^Protocol ${capitalized_source}/Protocol ${capitalized_label}/" \
    -e "s/protocol ${capitalized_source}/protocol ${capitalized_label}/" \
    -e "s,src/proto_${protocol_source},src/proto_${new_protocol_name},g" \
    -e "s/${uncapitalized_source}_breaking_changes/${full_label}_breaking_changes/g" \
    -e "s/${capitalized_source}/${capitalized_label}/g" \
    -e "s/${uncapitalized_source}/${label}/g" \
    -i "docs/protocols/${new_versioned_name}.rst"

  if [[ ${source_is_snapshotted} == true ]]; then
    # The page is a copy of the one of the source protocol, which refers to its
    # own breaking changes under a name derived from neither its directory nor
    # its label (e.g. ushuaia_breaking_changes). A protocol page has a single
    # such reference.
    sed -E -e "s/<[a-z0-9_]+_breaking_changes>/<${full_label}_breaking_changes>/g" \
      -i "docs/protocols/${new_versioned_name}.rst"
    # The introduction of the source page describes the source with respect to
    # its own predecessor. State instead that the new protocol succeeds the
    # source, and leave the differences between them to be documented. This is
    # done after the replacements above, which would otherwise rename the
    # source protocol in the new text.
    intro="Protocol ${capitalized_label} is derived from protocol ${capitalized_source} (see :doc:\`./${source_index_name}\`), which it
succeeds. The rest of this page reproduces the changes brought by ${capitalized_source}.

.. TODO: list the differences of ${capitalized_label} with respect to ${capitalized_source}.

" perl -0pi -e 's/^This page lists the changes brought by protocol .*?\(see :ref:`naming_convention`\)\.\n/$ENV{intro}/ms' \
      "docs/protocols/${new_versioned_name}.rst"
  fi

  if [[ ${#label} -gt 5 ]]; then
    # add (#label-5) '=' characters to the second line
    missing_equals='='
    for ((i = 0; i < ${#label} - 5; i++)); do
      missing_equals="${missing_equals}="
    done
    sed -i.old -e "2s/$/${missing_equals}/" "docs/protocols/${new_versioned_name}.rst"
  fi

  commit_if_changes "docs: fix docs/protocols/${new_protocol_name}.rst"
}

# DOCS COMMIT 05: Reset alpha.rst
#
# MODE: stabilise from an already snapshotted protocol (sed on the reference
#       protocol), all other modes (reset)
# MODIFIES: docs/protocols/alpha.rst
#
# DESCRIPTION:
#   Regenerates docs/protocols/alpha.rst using the alpha_rst function
#   with the new capitalized label.
#   When stabilising from an already snapshotted protocol, alpha is not the
#   source of the new protocol and keeps its changes, which now apply with
#   respect to the new protocol: only the reference protocol is updated.
#
# CREATES: 1 commit — "docs: reset docs/protocols/alpha.rst", or 0-1 commits —
#          "docs: update the reference protocol of docs/protocols/alpha.rst"
#          (conditional) when stabilising from a snapshotted protocol
function docs_commit_05_reset_alpha_rst() {
  if [[ ${source_is_snapshotted} == true ]]; then
    sed -i "s/^to ${capitalized_source} (see/to ${capitalized_label} (see/" \
      "docs/protocols/alpha.rst"
    commit_if_changes "docs: update the reference protocol of docs/protocols/alpha.rst"
  else
    alpha_rst "${capitalized_label}" > "docs/protocols/alpha.rst"
    commit "docs: reset docs/protocols/alpha.rst"
  fi
}

# DOCS COMMIT 06: Update doc index
#
# MODE: snapshot (sed replace), stabilise/copy (awk insert)
# MODIFIES: docs/index.rst
#
# DESCRIPTION:
#   Adds entries in the doc index for the snapshotted protocol.
#   Snapshot: replaces protocol_source references with new label.
#   Stabilise/copy: inserts new entries before existing alpha entries
#   using awk pattern matching.
#
# CREATES: 1 commit — "docs: add entries in the doc index"
function docs_commit_06_update_doc_index() {
  # add entries in the doc index for the snaptshotted protocol by
  # pattern-matching some existing lines and inserting variations thereof
  echo "Add entries in the doc index"
  doc_index="docs/index.rst"

  if [[ ${is_snapshot} == true ]]; then
    # we are snapshotting, simply replace all occurences of ${protocol_source} with ${label} in the index
    sed -i.old -e "s@protocols/${protocol_source}@protocols/${new_versioned_name}@g" "${doc_index}"
    sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" "${doc_index}"
    sed -i.old -e "s/${protocol_source}/${label}/g" "${doc_index}"
  else
    # The new entry is inserted before the one of alpha, which is not the
    # source when stabilising from an already snapshotted protocol.
    local index_source="${protocol_source}"
    if [[ ${source_is_snapshotted} == true ]]; then
      index_source="alpha"
    fi
    awk -v PATTERN1="Alpha Dev Protocol Reference <${index_source}/index>" \
      -v REPLACEMENT1="${capitalized_label} Protocol Reference <${label}/index>" \
      -v PATTERN2="protocols/alpha" \
      -v REPLACEMENT2="protocols/${new_versioned_name}" '{
        if ($0 ~ PATTERN1) {
            x=$0
            sub(PATTERN1,REPLACEMENT1)
            print
            print x
        } else if ($0 ~ PATTERN2) {
            x=$0
            sub(PATTERN2,REPLACEMENT2)
            print
            print x
        } else {
          print
        }
     }' < "${doc_index}" > "${doc_index}.tmp"
    mv "${doc_index}.tmp" "${doc_index}"
  fi
  commit "docs: add entries in the doc index"
}

# DOCS COMMIT 07: Update docs Makefile
#
# MODE: snapshot (sed replace), stabilise/copy (sed insert)
# MODIFIES: docs/Makefile
#
# DESCRIPTION:
#   Updates the docs Makefile with new protocol entries.
#   Snapshot: replaces protocol_source references with new label,
#   updates NAMED_PROTOS, PROTOCOLS, short hash, and rpc paths.
#   Stabilise/copy: inserts new entries for xrefscheck, PROTOCOLS,
#   long/short hashes, and rpc paths.
#
# CREATES: 1 commit — "docs: update docs Makefile"
function docs_commit_07_update_docs_makefile() {
  # update docs Makefile
  if [[ ${is_snapshot} == true ]]; then
    sed -i.old -r "s/(NAMED_PROTOS .*)/\1 ${label}/" docs/Makefile
    sed -i.old -r "s/(PROTOCOLS .*) ${protocol_source}/\1/" docs/Makefile
    sed -i.old -e "s/-l ${protocol_source}/${label}/g" docs/Makefile
    line=$(printf "%s_short%*s= %s" "${label}" $((8 - ${#label})) '' "$short_hash")
    sed -e "s/${protocol_source}_short .*/${line}/" \
      -e "s/ ${protocol_source}\/rpc\.rst//g" \
      -e "s/${protocol_source}/${label}/g" \
      -e "s/${source_hash}/${long_hash}/g" \
      -i docs/Makefile
  elif [[ ${command} == "stabilise" ]]; then
    sed -i.old -e "s/xrefscheck:/xrefscheck:\n\t\$\(CHECKXREFS\) -l ${label}/g" docs/Makefile
    sed -i.old -r "s/(NAMED_PROTOS .*)/\1 ${label}/" docs/Makefile
    line=$(printf "%s_long%*s= %s" "${label}" $((10 - ${#label})) '' "$long_hash")
    sed "/alpha_long .*/i${line}" -i docs/Makefile
    sed "/alpha_short .*/i${label}_short       = ${short_hash}" -i docs/Makefile
    sed -i.old -e "/[#>]/! s/alpha\/rpc\.rst/alpha\/rpc.rst ${label}\/rpc.rst/g" docs/Makefile
    sed -i.old -r "s/alpha\/octez-\*\.html/alpha\/octez-*.html ${label}\/octez-*.html/g" docs/Makefile
  else
    sed -i.old -e "s/xrefscheck:/xrefscheck:\n\t\$\(CHECKXREFS\) -l ${label}/g" docs/Makefile
    sed -i.old -r "s/(PROTOCOLS .*) alpha/\1 ${protocol_source} ${label}/" docs/Makefile
    line=$(printf "%s_long%*s= %s" "${label}" $((10 - ${#label})) '' "$long_hash")
    sed "/alpha_long .*/i${line}" -i docs/Makefile
    line=$(printf "%s_short%*s= %s" "${label}" $((8 - ${#label})) '' "$label")
    sed "/alpha_short .*/i${label}_short = ${label}" -i docs/Makefile
    sed -i.old -e "/[#>]/! s/alpha\/rpc\.rst/alpha\/rpc.rst ${label}\/rpc.rst/g" docs/Makefile
    sed -i.old -r "s/alpha\/octez-\*\.html/alpha\/octez-*.html ${label}\/octez-*.html/g" docs/Makefile
  fi
  commit "docs: update docs Makefile"
}

# DOCS COMMIT 08: Generate rpc.rst
#
# MODE: all modes (no mode checks)
# MODIFIES: docs/<label>/rpc.rst
#
# DESCRIPTION:
#   Generates the rpc.rst file for the new protocol by running
#   make in the docs directory.
#
# CREATES: 1 commit — "docs: generate <label>/rpc.rst"
function docs_commit_08_generate_rpc_rst() {
  rm -f "docs/${label}/rpc.rst"
  make -C docs "${label}"/rpc.rst
  commit "docs: generate ${label}/rpc.rst"
}

# DOCS COMMIT 09: Update breaking_changes.rst
#
# MODE: stabilise/copy
# MODIFIES: docs/introduction/breaking_changes.rst
#
# DESCRIPTION:
#   Adds the new protocol's breaking changes label and section to
#   docs/introduction/breaking_changes.rst. Inserts the anchor, section
#   header, and changelog link before the first existing protocol section.
#   Also adds a ref link in the table of contents near the top.
#
# CREATES: 0-1 commits — "docs: add <protocol_name> to breaking_changes.rst"
#          (conditional)
function docs_commit_09_update_breaking_changes() {
  local breaking_file="docs/introduction/breaking_changes.rst"
  if [[ ! -f "${breaking_file}" ]]; then
    return 0
  fi
  local capitalized_full_label
  capitalized_full_label=$(tr '[:lower:]' '[:upper:]' <<< "${full_label:0:1}")${full_label:1}
  # Add ref link before the first existing _breaking_changes ref in the TOC
  sed -i "0,/^- :ref:\`.*_breaking_changes\`/s//- :ref:\`${full_label}_breaking_changes\`\n&/" "${breaking_file}"
  # Add anchor and section before the first existing protocol anchor
  sed -i "0,/^\.\. _.*_breaking_changes:/s//.. _${full_label}_breaking_changes:\n\nProtocol ${capitalized_full_label}\n$(printf '%0.s-' $(seq 1 $((${#capitalized_full_label} + 9))))\n\n:doc:\`Full Protocol ${capitalized_full_label} Changelog<..\/protocols\/${new_versioned_name}>\`\n\n(No breaking changes yet.)\n\n\n&/" "${breaking_file}"
  commit_if_changes "docs: add ${full_label} to breaking_changes.rst"
}

function generate_doc() {

  if [[ $skip_generate_doc ]]; then
    echo "Skipping doc generation"
    return 0
  fi

  docs_commit_01_move_or_copy_docs_dir
  docs_commit_02_fix_versioned_links
  docs_commit_03_move_or_copy_protocols_index
  docs_commit_04_fix_protocols_rst
  docs_commit_05_reset_alpha_rst
  docs_commit_06_update_doc_index
  docs_commit_07_update_docs_makefile
  docs_commit_08_generate_rpc_rst
  docs_commit_09_update_breaking_changes

}

# REPORT: Tests comparing protocol numbers with the source protocol
#
# MODE: stabilise from an already snapshotted protocol only
# MODIFIES: nothing
#
# DESCRIPTION:
#   Lists the tezt locations comparing a protocol number with the one of the
#   source protocol, or filtering on the source protocol. They were written
#   when the successor of the source was alpha, and may have to move their
#   boundary to the new protocol depending on its content.
#
# CREATES: 0 commits
function report_source_protocol_boundaries() {
  local source_version="${protocol_source%%_*}"
  local matches
  matches=$(git grep -nE \
    "Protocol\.number [^ ]+ *(>=|<=|>|<|=|<>) *${source_version}\b|= *Protocol\.${capitalized_source}\b" \
    -- tezt ':!tezt/tests/expected' || true)
  log_magenta "=== To review: tests comparing protocol numbers with ${capitalized_source} (${source_version}) ==="
  if [[ -z ${matches} ]]; then
    echo "None found."
  else
    echo "These may need their boundary moved to ${capitalized_label} (${version}):"
    echo "${matches}"
  fi
}

# MODE: interactive variant/tag prompt runs when is_snapshot==true or command=="stabilise"
function snapshot_protocol() {
  compute_protocol_names

  if [[ ${is_snapshot} == true ]] || [[ ${command} == "stabilise" ]]; then
    # by default only propose to use one character values for variant and label
    expected_variant="${capitalized_label:0:1}"
    log_blue "Current expected variant is ${magenta}${expected_variant}${reset}"
    if [[ ${non_interactive} == true ]]; then
      new_variant="${expected_variant}"
    else
      read -r -p "Please enter the new variant or press enter to keep this one: " -e -i "${expected_variant}" new_variant
    fi
    expected_label="${label:0:1}${version}"
    echo -e "Current expected tag is ${magenta}${expected_label}${reset}"
    if [[ ${non_interactive} == true ]]; then
      new_tag="${expected_label}"
    else
      read -r -p "Please enter the new tag or press enter to keep this one: " -e -i "${expected_label}" new_tag
      # new_tag must use only lowercase digits and underscores
      while [[ ! "${new_tag}" =~ ^[a-z0-9_]+$ ]]; do
        echo "Tag must use only lowercase digits and underscores"
        read -r -p "Please enter the new tag or press enter to keep the current one: " -e -i "${previous_tag}" new_tag
      done
    fi
    capitalized_new_tag=$(tr '[:lower:]' '[:upper:]' <<< "${new_tag:0:1}")${new_tag:1}
    full_label="${label}"
    label="${new_tag}"
    capitalized_label="${capitalized_new_tag}"

    tezos_protocol_source=$(echo "${protocol_source}" | tr '_' '-')

    protocol_target="${label}_${version}"

  fi

  sanity_check_before_script

  copy_source

  update_hashes

  update_protocol_tests

  update_source

  update_tezt_tests

  misc_updates

  generate_doc

  if [[ ${source_is_snapshotted} == true ]]; then
    report_source_protocol_boundaries
  fi

}

function delete_from_build() {
  warning "SHORT_HASH = ${short_hash}"

  # remove line containing  "let _${protocol_source} = active" from manifest/product_octez.ml and following line if empty
  sed -i.old -e "/let _${protocol_source} = active/,+1d" "manifest/product_octez.ml"
  commit "manifest: remove ${protocol_source} from product_octez.ml"
  find "src/proto_${protocol_source}" -name dune -exec grep -q "; This file was automatically generated, do not edit." {} \; -exec rm {} \;
  find . -name "*-${short_hash}*.opam" -exec rm {} \;
  rm -f "devtools/yes_wallet/get_delegates_${protocol_source}.ml"
  rm -f "devtools/get_contracts/get_contracts_${protocol_source}.ml"
  rm -f "devtools/testnet_experiment_tools/tool_${protocol_source}.ml"
  make -C manifest
  commit "manifest: make manifest"
}

function remove_proto_source() {
  # remove src/proto_${protocol_source} directory
  rm -rf "src/proto_${protocol_source}"
  commit "src: remove src/proto_${protocol_source}"
}

function remove_from_tezt_tests() {
  # remove line containing  "${protocol_source} -> ${source_label}" from tezt/lib_alcotezt/alcotezt_utils.ml
  sed -i.old -e "/${protocol_source} */d" "tezt/lib_alcotezt/alcotezt_utils.ml"
  ocamlformat -i "tezt/lib_alcotezt/alcotezt_utils.ml"
  capitalized_source=$(tr '[:lower:]' '[:upper:]' <<< "${protocol_source:0:1}")${protocol_source:1}

  perl -i.old -pe "
    s/${capitalized_source} -> [0-9][0-9][0-9] \| //g;
    s/\| ${capitalized_source} -> [0-9][0-9][0-9]$//g;
    s/${capitalized_source} -> \".*\" \| //g;
    s/\| ${capitalized_source} -> \".*\"$//g;
    s/\| ${capitalized_label} -> .*\n//g;
    s/\| ${capitalized_label}//g;
    s/${capitalized_label} \|//g;
    s/; ${capitalized_label}//g;
    s/${capitalized_label}\;//g;
    s/; \(\"${source_label}\", ${capitalized_label}\)//g;
    s/\(\"${source_label}\", ${capitalized_label}\);//g;
" tezt/lib_tezos/protocol.ml
  sed -i.old \
    -e "s/| ${capitalized_label}//g" \
    -e "s/${capitalized_label} | //g" \
    tezt/lib_tezos/protocol.mli

  # if it exists a case of ${capitalized_label} -> Some ${capitalized_label} in
  # the file after the previous changes, show the +3-3 lines surrounding this to
  # the user and ask what to use instead
  if grep -q ".* -> Some ${capitalized_label}" tezt/lib_tezos/protocol.ml; then
    echo "Please replace 'Some ${capitalized_label}' in tezt/lib_tezos/protocol.ml"
    grep -C 3 ".* -> Some ${capitalized_label}" tezt/lib_tezos/protocol.ml
    # query the user for the Protocol to use instead and replace it
    if [[ ${non_interactive} == true ]]; then
      replacing_protocol="Alpha"
    else
      read -r -p "What Protocol should be used instead? " -e -i "Alpha" replacing_protocol
    fi
    #ensure the user input is capitalized
    capitalized_replacing_protocol=$(tr '[:lower:]' '[:upper:]' <<< "${replacing_protocol:0:1}")${replacing_protocol:1}
    sed -i.old -e "s/Some ${capitalized_label}/Some ${capitalized_replacing_protocol}/g" tezt/lib_tezos/protocol.ml
    #extract VALUE from: line containing 'let version_value = "VALUE"' in src/proto_${replacing_protocol}/lib_protocol/constants_repr.ml
    replacing_version_value=$(grep "let version_value = " src/proto_*"${replacing_protocol}"*/lib_protocol/constants_repr.ml | cut -d'"' -f2)
    sed -i.old \
      -e "s/\"${source_label}\"/\"${replacing_version_value}\"/g" \
      -e "s/${capitalized_label}/${capitalized_replacing_protocol}/g" \
      src/proto_alpha/lib_protocol/raw_context.ml
    sed -i.old \
      -e "s/\"${source_label}\"/\"${replacing_version_value}\"/g" \
      -e "s/${capitalized_label}/${capitalized_replacing_protocol}/g" \
      src/proto_alpha/lib_protocol/raw_context.mli
    ocamlformat -i src/proto_alpha/lib_protocol/raw_context.mli
    sed -i.old \
      -e "s/\"${source_label}\"/\"${replacing_version_value}\"/g" \
      -e "s/${capitalized_label}/${capitalized_replacing_protocol}/g" \
      src/proto_alpha/lib_protocol/init_storage.ml
    ocamlformat -i src/proto_alpha/lib_protocol/init_storage.ml
  fi

  ocamlformat -i tezt/lib_tezos/protocol.ml
  ocamlformat -i tezt/lib_tezos/protocol.mli
  commit "tezt: adapt lib_tezos/protocol.ml"

  # if Protocol.${capitalized_label} is used in tezt/tests/protocol_migration.ml, ask what to use instead (default is Alpha)
  if grep -q "Protocol.${capitalized_label}" tezt/tests/protocol_migration.ml; then
    echo "Please replace 'Protocol.${capitalized_label}' in tezt/tests/protocol_migration.ml"
    grep -C 3 "Protocol.${capitalized_label}" tezt/tests/protocol_migration.ml
    # query the user for the Protocol to use instead and replace it
    if [[ ${non_interactive} == true ]]; then
      replacing_protocol="Alpha"
    else
      read -r -p "What Protocol should be used instead? " -e -i "Alpha" replacing_protocol
    fi
    #ensure the user input is capitalized
    capitalized_replacing_protocol=$(tr '[:lower:]' '[:upper:]' <<< "${replacing_protocol:0:1}")${replacing_protocol:1}
    sed -i.old -e "s/Protocol.${capitalized_label}/Protocol.${capitalized_replacing_protocol}/g" tezt/tests/protocol_migration.ml
    ocamlformat -i tezt/tests/protocol_migration.ml
    commit_if_changes "tezt: adapt protocol_migration.ml"
  fi

  sed -i.old -e "/| Protocol.${capitalized_label} -> */d" tezt/tests/sc_rollup_migration.ml
  sed -i.old -e "/| Protocol.${capitalized_label} -> */d" tezt/tests/sc_rollup.ml
  ocamlformat -i tezt/tests/sc_rollup_migration.ml
  ocamlformat -i tezt/tests/sc_rollup.ml
  commit "test: fix other tests"

  # rm -rf tezt/tests/encoding_samples/"${source_label}"
  # commit "tezt: rm ${source_label} encoding samples"

  dune exec tezt/tests/main.exe -- --on-unknown-regression-files delete
  commit_if_changes "tezt: delete unknown regression files"

  dune exec tezt/tests/main.exe -- --title 'meta: list runtime dependencies' --reset-regressions
  commit_if_changes "tezt: reset runtime dependencies regressions"

  if [[ ${is_snapshot} != true ]]; then
    dune exec tezt/tests/main.exe -- --file tezt/tests/protocol_migration.ml --title 'Alpha: weeklynet regression test' --reset-regressions
    commit_if_changes "tezt: reset weeklynet regression test"
  fi
}

function misc_removals() {

  #if deleting a protocol in stabilisation
  if [[ ${source_label} == "${protocol_source}" ]]; then
    sed "/| Tezt_tezos.Protocol.${capitalized_label} -> */d" -i devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  else

    sed -i.old -e "/| Tezt_tezos.Protocol.${capitalized_label} ->/,+4d" devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  fi
  ocamlformat -i devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  commit "devtools: update testnet_experiment_tools"

  if [[ ${source_label} == "${protocol_source}" ]]; then
    # update linter to remove special rule for stabilised protocol
    sed -i.old -e "s/-not -name \"proto_${protocol_source}\"//" scripts/lint.sh
    commit_if_changes "scripts: update linter to remove special rule for ${protocol_source} protocol"
  fi

  find . -name '*.old' -exec rm {} \;
  scripts/lint.sh --check-ocamlformat || echo "linting updated ocamlformat files"
  commit_if_changes "scripts: lint"

  sed -i.old \
    -e "/| ${capitalized_label}$/d" \
    -e "/| payload when String.equal payload Constants.proto_${source_label}_name ->/,+1d" \
    -e "/| ${capitalized_label} ->/,+1d" \
    "src/lib_scoru_wasm/pvm_input_kind.ml"
  ocamlformat -i "src/lib_scoru_wasm/pvm_input_kind.ml"

  sed -i.old \
    -e "/| ${capitalized_label}$/d" \
    -e "/| payload when String.equal payload Constants.proto_${source_label}_name ->/,+1d" \
    -e "/| ${capitalized_label} ->/,+1d" \
    "src/lib_scoru_wasm/pvm_input_kind.mli"
  ocamlformat -i "src/lib_scoru_wasm/pvm_input_kind.mli"

  sed -i.old \
    -e "/let proto_${source_label}_name .*/d" \
    "src/lib_scoru_wasm/constants.ml"
  ocamlformat -i "src/lib_scoru_wasm/constants.ml"

  sed -i.old -e "/| ${capitalized_label} -> V.*/d" src/lib_scoru_wasm/wasm_vm.ml
  ocamlformat -i src/lib_scoru_wasm/wasm_vm.ml
  ocamlformat -i "src/lib_scoru_wasm/wasm_vm.ml"

  sed -e "/${capitalized_label} -> \"${capitalized_label}\"/d" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
  sed -e "/.*(V.*, V.*, ${capitalized_label});/d" -i.old src/lib_scoru_wasm/test/test_protocol_migration.ml
  ocamlformat -i src/lib_scoru_wasm/test/test_protocol_migration.ml

  commit "scoru: remove proto_${source_label}_name from scoru_wasm"

  sed -i.old -e "/.*${source_hash}.*/d" src/lib_protocol_compiler/final_protocol_versions
  commit "protocol_compiler: remove ${source_hash} from final_protocol_versions"

  log_blue "Update ci"
  make -C ci
  commit_if_changes "ci: regenerate ci"

}

function remove_docs() {
  rm -rf "docs/${source_label}"
  commit "docs: remove docs/${source_label}"

  if [[ ${source_label} == "${protocol_source}" ]]; then
    rm -f "docs/protocols/${source_label}.rst"
  else
    rm -f "docs/protocols/${version}_${source_label}.rst"
  fi
  commit "docs: remove docs/protocols/${source_label}.rst"

  # remove entries in the doc index
  if [[ ${source_label} == "${protocol_source}" ]]; then
    sed -i.old -e "s@protocols/${protocol_source}@@" "docs/index.rst"
  else
    sed -i.old -e "s@protocols/${version}_${source_label}@@" "docs/index.rst"
  fi
  commit "docs: remove entries in the doc index"

  # update docs Makefile
  if [[ ${source_label} == "${protocol_source}" ]]; then
    sed -i.old -e "s/(CHECKXREFS) -l ${source_label}/d" docs/Makefile
    sed -i.old -r "s/(PROTOCOLS .*) ${protocol_source}/\1/" docs/Makefile
  else
    sed -i.old -e "/(CHECKXREFS) ${source_label}/d" docs/Makefile
    sed -i.old -r "s/(PROTOCOLS .*) ${protocol_source}/\1/" docs/Makefile
  fi
  sed -i.old "/${source_label}_short .*/d" docs/Makefile
  sed -i.old "/${source_label}_long .*/d" docs/Makefile
  sed -i.old -e "s/${source_label}\/rpc\.rst//g" docs/Makefile
  sed -i.old -e "s/${source_label}\/octez-\*.html//g" docs/Makefile
  sed -i.old -e "s/${source_label}//g" docs/Makefile
  commit "docs: update docs Makefile"

  sed -i.old -e "/${capitalized_label} .*/d" docs/index.rst
  commit_if_changes "docs: remove ${capitalized_label} from docs/index.rst"
}

function delete_protocol() {
  warning "Deleting protocol ${source_label} from src/proto_${protocol_source}"

  sanity_check_before_script
  delete_from_build

  remove_proto_source

  remove_from_tezt_tests

  misc_removals

  remove_docs

  dune build tezt/tests/main.exe

  echo "Deletion done"
}

function update_files() {
  for file in "$@"; do
    log_blue "Update ${file}"
    sed -i.old \
      -e "s/${source_hash}/${long_hash}/g" \
      -e "s/${source_short_hash}/${short_hash}/g" \
      -e "s/proto_${protocol_source}/proto_${new_protocol_name}/g" \
      -e "s/${capitalized_source}/${capitalized_label}/g" \
      -e "s/${protocol_source}/${label}/g" \
      -e "s/${capitalized_previous_tag}/${capitalized_new_tag}/g" \
      -e "s/${previous_tag}/${new_tag}/g" \
      -e "s/${previous_variant}/${new_variant}/g" \
      "${file}"
    if [[ "${file}" == *.ml || "${file}" == *.mli ]]; then
      ocamlformat -i "${file}"
    fi
  done
}

function finalize_docs() {
  log_cyan "Finalizing documentation: renaming ${protocol_source} to ${doc_label}"

  # Extract version number - handle both "024" and "024_PtHash" formats
  if [[ "${protocol_source}" =~ ^[0-9][0-9][0-9]_ ]]; then
    version=$(echo "${protocol_source}" | cut -d'_' -f1)
  elif [[ "${protocol_source}" =~ ^[a-z]*[0-9][0-9][0-9]$ ]]; then
    # Extract digits from end (e.g., t024 -> 024)
    version=$(echo "${protocol_source}" | grep -o '[0-9][0-9][0-9]$')
  else
    # Assume the whole thing is the version
    version="${protocol_source}"
  fi

  # Capitalize the doc_label for display (e.g., tallinn -> Tallinn)
  capitalized_doc_label=$(tr '[:lower:]' '[:upper:]' <<< "${doc_label:0:1}")${doc_label:1}

  # Check if source docs directory exists
  if [[ ! -d "docs/${protocol_source}" ]]; then
    error "docs/${protocol_source}" "does not exist"
    print_and_exit 1 "${LINENO}"
  fi

  # Check if target docs directory already exists
  if [[ -d "docs/${doc_label}" ]]; then
    error "docs/${doc_label}" "already exists, you should remove it first"
    print_and_exit 1 "${LINENO}"
  fi

  # 1. Rename docs folder
  log_blue "Renaming docs/${protocol_source} to docs/${doc_label}"
  git mv "docs/${protocol_source}" "docs/${doc_label}"
  commit "docs: rename docs/${protocol_source} to docs/${doc_label}"

  # 2. Fix versioned links in docs
  log_blue "Fixing versioned links in docs/${doc_label}"
  cd "docs/${doc_label}"
  find . -name \*.rst -exec \
    sed -i.old \
    -e "s/_${protocol_source}:/_${doc_label}:/g" \
    -e "s/_${protocol_source}>/_${doc_label}>/g" \
    -e "s/_${protocol_source}\`/_${doc_label}\`/g" \
    -e "s/-${protocol_source}.html/-${doc_label}.html/g" \
    -e "s/protocol ${protocol_source}/protocol ${capitalized_doc_label}/g" \
    -e "s/Protocol ${protocol_source}/Protocol ${capitalized_doc_label}/g" \
    -e "s/protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/protocol ${capitalized_doc_label}/g" \
    -e "s/Protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/Protocol ${capitalized_doc_label}/g" \
    \{\} \;
  commit_if_changes "docs: fix versioned links in docs/${doc_label}"
  cd ../..

  # 3. Rename and update protocol changelog
  old_changelog="docs/protocols/${version}_${protocol_source}.rst"
  new_changelog="docs/protocols/${version}_${doc_label}.rst"

  if [[ -f "${old_changelog}" ]]; then
    log_blue "Renaming ${old_changelog} to ${new_changelog}"
    git mv "${old_changelog}" "${new_changelog}"
    commit "docs: rename ${old_changelog} to ${new_changelog}"

    log_blue "Updating ${new_changelog}"
    # Update title and references in changelog
    capitalized_protocol_source=$(tr '[:lower:]' '[:upper:]' <<< "${protocol_source:0:1}")${protocol_source:1}
    sed -i.old \
      -e "s/^Protocol ${capitalized_protocol_source}/Protocol ${capitalized_doc_label}/" \
      -e "s/^Protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/Protocol ${capitalized_doc_label}/" \
      -e "s/protocol ${protocol_source}/protocol ${capitalized_doc_label}/g" \
      -e "s/Protocol ${protocol_source}/Protocol ${capitalized_doc_label}/g" \
      -e "s/protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/protocol ${capitalized_doc_label}/g" \
      -e "s/Protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/Protocol ${capitalized_doc_label}/g" \
      -e "s@\.\./${protocol_source}/index@../${doc_label}/index@g" \
      -e "s/_${protocol_source}_/_${doc_label}_/g" \
      -e "s/<${protocol_source}_/<${doc_label}_/g" \
      "${new_changelog}"
    commit_if_changes "docs: update ${new_changelog}"
  else
    warning "${old_changelog} does not exist, skipping"
  fi

  # 4. Update docs/index.rst
  log_blue "Updating docs/index.rst"
  capitalized_protocol_source=$(tr '[:lower:]' '[:upper:]' <<< "${protocol_source:0:1}")${protocol_source:1}
  sed -i.old \
    -e "s@${capitalized_protocol_source} Protocol Reference <${protocol_source}/index>@${capitalized_doc_label} Protocol Reference <${doc_label}/index>@g" \
    -e "s@$(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]') Protocol Reference <${protocol_source}/index>@${capitalized_doc_label} Protocol Reference <${doc_label}/index>@g" \
    -e "s@protocols/${version}_${protocol_source}@protocols/${version}_${doc_label}@g" \
    docs/index.rst
  commit_if_changes "docs: update docs/index.rst"

  # 5. Update docs/introduction/breaking_changes.rst
  log_blue "Updating docs/introduction/breaking_changes.rst"
  if [[ -f "docs/introduction/breaking_changes.rst" ]]; then
    sed -i.old \
      -e "s/_${protocol_source}_/_${doc_label}_/g" \
      -e "s/<${protocol_source}_/<${doc_label}_/g" \
      -e "s/>${protocol_source}_/>${doc_label}_/g" \
      -e "s/\`${protocol_source}_/\`${doc_label}_/g" \
      -e "s/protocol ${protocol_source}/protocol ${capitalized_doc_label}/g" \
      -e "s/Protocol ${protocol_source}/Protocol ${capitalized_doc_label}/g" \
      -e "s/protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/protocol ${capitalized_doc_label}/g" \
      -e "s/Protocol $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/Protocol ${capitalized_doc_label}/g" \
      -e "s@protocols/${version}_${protocol_source}@protocols/${version}_${doc_label}@g" \
      docs/introduction/breaking_changes.rst

    # Fix title underlines in docs/introduction/breaking_changes.rst
    perl -i.old -0pe 's/^(.+)\n([=\-^]+)$/my $title = $1; my $underline = $2; my $len = length $title; my $u_len = length $underline; if ($len != $u_len) { $underline = substr($underline, 0, 1) x $len; } "$title\n$underline"/gme' docs/introduction/breaking_changes.rst

    commit_if_changes "docs: update docs/introduction/breaking_changes.rst"
  fi

  # 6. Update docs/protocols/alpha.rst
  log_blue "Updating docs/protocols/alpha.rst"
  if [[ -f "docs/protocols/alpha.rst" ]]; then
    sed -i.old \
      -e "s/to ${protocol_source}/to ${capitalized_doc_label}/g" \
      -e "s/to $(echo "${protocol_source}" | tr '[:lower:]' '[:upper:]')/to ${capitalized_doc_label}/g" \
      docs/protocols/alpha.rst
    commit_if_changes "docs: update docs/protocols/alpha.rst"
  fi

  # 7. Update docs/Makefile
  log_blue "Updating docs/Makefile"
  sed -i.old \
    -e "s/NAMED_PROTOS\(.*\) ${protocol_source}/NAMED_PROTOS\1 ${doc_label}/" \
    -e "s/-l ${protocol_source}/-l ${doc_label}/g" \
    -e "s/${protocol_source}_short/${doc_label}_short/g" \
    -e "s/${protocol_source}_long/${doc_label}_long/g" \
    -e "s/ ${protocol_source}\// ${doc_label}\//g" \
    docs/Makefile
  commit_if_changes "docs: update docs/Makefile"

  # 8. Regenerate RPC docs
  log_blue "Regenerating ${doc_label}/rpc.rst"
  rm -f "docs/${doc_label}/rpc.rst"
  make -C docs "${doc_label}"/rpc.rst
  commit_if_changes "docs: regenerate ${doc_label}/rpc.rst"

  log_green "Documentation finalized successfully!"
  log_green "Docs renamed from ${protocol_source} to ${doc_label}"
}

function hash() {

  log_cyan "Computing hash"

  source_short_hash=$(echo "${source_hash}" | head -c 8)
  previous_tag=$(grep "${protocol_source}" tezt/lib_alcotezt/alcotezt_utils.ml | sed -e 's/.*->\s*\["\([^"]*\)"\].*/\1/')
  capitalized_previous_tag=$(tr '[:lower:]' '[:upper:]' <<< "${previous_tag:0:1}")${previous_tag:1}

  previous_variant=$(grep "| .* -> \"proto_${protocol_source}\"" "tezt/lib_tezos/protocol.ml" | cut -d'|' -f2 | cut -d'-' -f1)
  previous_variant=$(echo "${previous_variant}" | tr -d ' ')
  log_blue "Current variant used in types is ${magenta}${previous_variant}${reset}"
  if [[ ${non_interactive} == true ]]; then
    new_variant="${previous_variant}"
  else
    read -r -p "Please enter the new variant or press enter to keep the current one: " -e -i "${previous_variant}" new_variant
  fi
  echo -e "Current used tag is ${magenta}${previous_tag}${reset}"
  if [[ ${non_interactive} == true ]]; then
    new_tag="${previous_tag}"
  else
    read -r -p "Please enter the new tag or press enter to keep the current one: " -e -i "${previous_tag}" new_tag
    # new_tag must use only lowercase digits and underscores
    while [[ ! "${new_tag}" =~ ^[a-z0-9_]+$ ]]; do
      echo "Tag must use only lowercase digits and underscores"
      read -r -p "Please enter the new tag or press enter to keep the current one: " -e -i "${previous_tag}" new_tag
    done
  fi
  capitalized_new_tag=$(tr '[:lower:]' '[:upper:]' <<< "${new_tag:0:1}")${new_tag:1}
  label="${new_tag}"
  capitalized_label="${capitalized_new_tag}"

  tezos_protocol_source=$(echo "${protocol_source}" | tr '_' '-')

  short_hash=$(echo "${protocol_source}" | cut -d'_' -f2)
  if [[ "${is_snapshot}" == false ]]; then
    if [[ ${source_short_hash} != "${short_hash}" ]]; then
      is_snapshot=false
    else
      is_snapshot=true
    fi
  fi
  echo "Is_snapshot = $is_snapshot"
  # set current version
  # Starting from 018 the version value moved to `constants_repr`. To be
  # able to snapshot older protocol the `raw_context` file is kept even
  # if it is not strictly needed anymore.
  echo "Setting current version in raw_context and proxy"

  if [[ ${is_snapshot} == true ]]; then
    sed -i.old.old -e "s/${previous_variant}/${new_variant}/g" \
      -e "s/${previous_tag}/${new_tag}/g" \
      "src/proto_${protocol_source}/lib_protocol/constants_repr.ml" \
      "src/proto_${protocol_source}/lib_protocol/raw_context.ml" \
      "src/proto_${protocol_source}/lib_protocol/raw_context.mli" \
      "src/proto_${protocol_source}/lib_client/proxy.ml" \
      "src/proto_${protocol_source}/lib_protocol/init_storage.ml"
  fi
  commit_no_hooks_if_changes "src: set current version"

  long_hash=$(./octez-protocol-compiler -hash-only "src/proto_${protocol_source}/lib_protocol")
  short_hash=$(echo "${long_hash}" | head -c 8)
  log_magenta "Known hash is: ${source_hash}"
  log_magenta "Computed hash is: ${long_hash}"
  if [[ ${source_hash} == "${long_hash}" ]]; then
    log_green "Hashes match"
    if [[ ${non_interactive} == true ]]; then
      vanity=false
    else
      log_blue "Press y to recompute a vanity hash or n to stop"
      read -r continue
      if [[ ${continue} != "y" ]]; then
        print_and_exit 1 "${LINENO}"
      else
        vanity=true
      fi
    fi
  else
    warning "Hashes don't match"
    if [[ ${non_interactive} == true ]]; then
      vanity=false
    else
      log_blue "Press y to compute a vanity hash or n to simply update the hash"
      read -r continue
      if [[ ${continue} != "y" ]]; then
        vanity=false
      else
        vanity=true
      fi
    fi
  fi

  if [[ ${vanity} == true ]]; then

    sed -i 's/Vanity nonce: .* /Vanity nonce: TBD /' "src/proto_${protocol_source}/lib_protocol/main.ml"
    commit_if_changes "src: restore vanity nonce"

    echo "If you want to change it use a third party hasher and update nonce"
    sed -i 's/Vanity nonce: TBD/Vanity nonce: 0000000000000000/' "src/proto_${protocol_source}/lib_protocol/main.ml"
    # wait for the user to press enter
    echo -e "Dumping protocol source into ${blue}proto_to_hash.txt"
    ./octez-protocol-compiler -dump-only "src/proto_${protocol_source}/lib_protocol/" > proto_to_hash.txt
    sed -i 's/Vanity nonce: 0000000000000000/Vanity nonce: TBD/' "src/proto_${protocol_source}/lib_protocol/main.ml"
    echo "For instance using the following command:"
    printf "${yellow}seq 1 8 | parallel --line-buffer ${red}<path_to_hasher> ${blue}proto_to_hash.txt ${magenta}%s${reset}\n" "$(echo "${label}" | cut -c 1-6)"
    echo "Please insert vanity nonce or press enter to continue with the current hash"
    echo -e "${yellow}${blinking}Vanity nonce: ${reset}\c"
    if [[ ${non_interactive} == true ]]; then
      nonce=""
    else
      read -r nonce
    fi
    # if nonce is not empty, sed     '(* Vanity nonce: TBD *)'  in proto_${version}/lib_protocol/main.ml
    if [[ -n ${nonce} ]]; then
      sed -i.old -e "s/Vanity nonce: TBD/Vanity nonce: ${nonce}/" "src/proto_${protocol_source}/lib_protocol/main.ml"

      long_hash=$(./octez-protocol-compiler -hash-only "src/proto_${protocol_source}/lib_protocol")
      short_hash=$(echo "${long_hash}" | head -c 8)
      log_magenta "Hash computed: ${long_hash}"
      log_magenta "Short hash: ${short_hash}"
      echo "New hash is: ${long_hash}"
      echo "Press y to continue or n to stop"
      if [[ ${non_interactive} == true ]]; then
        continue="y"
      else
        read -r continue
      fi
      if [[ ${continue} != "y" ]]; then
        rm -f proto_to_hash.txt
        print_and_exit 1 "${LINENO}"
      else
        echo "Continuing with the current hash"
      fi
      rm -f proto_to_hash.txt
      commit_no_hooks "src: add vanity nonce"
    fi
  fi

  # replace fake hash with real hash, this file doesn't influence the hash
  sed -i.old -e 's/"hash": "[^"]*",/"hash": "'"${long_hash}"'",/' \
    "src/proto_${protocol_source}/lib_protocol/TEZOS_PROTOCOL"
  commit_no_hooks "src: update ${protocol_source} hash"

  if [[ ${is_snapshot} == true ]]; then
    new_protocol_name="${version}_${short_hash}"
    new_tezos_protocol="${version}-${short_hash}"
    new_versioned_name="${version}_${label}"
    if [[ -d "src/proto_${new_protocol_name}" ]]; then
      error "'src/proto_${new_protocol_name}' already exists, you should remove it"
      print_and_exit 1 "${LINENO}"
    fi
    if [[ "${protocol_source}" != "${new_protocol_name}" ]]; then
      echo "Renaming src/proto_${protocol_source} to src/proto_${version}_${short_hash}"
      git mv "src/proto_${protocol_source}" "src/proto_${new_protocol_name}"
      rm -rf "src/proto_${protocol_source}"
      commit_no_hooks "src: rename proto_${protocol_source} to proto_${new_protocol_name}"
    fi
    cd "src/proto_${new_protocol_name}"
    # rename main_*.ml{,i} files of the binaries
    find . -name main_\*_"${protocol_source}".ml -or -name main_\*_"${protocol_source}".mli | while read -r file; do
      new_file=${file//_"${protocol_source}"/_"${new_protocol_name}"}
      git mv "${file}" "${new_file}"
    done
    commit_no_hooks "src: rename binaries main_*.ml{,i} files"
  else
    new_protocol_name="${version}"
    new_tezos_protocol="${version}"
    new_versioned_name="${label}"
    cd "src/proto_${new_protocol_name}"
  fi

  cd lib_protocol
  # We use `--print0` and `xargs -0` instead of just passing the result
  # of find to sed in order to support spaces in filenames.
  find . -type f -print0 | xargs -0 \
    sed -i.old -e "s/protocol_${protocol_source}/protocol_${new_protocol_name}/" \
    -e "s/protocol-${tezos_protocol_source}/protocol-${new_tezos_protocol}/" \
    -e "s/protocol-functor-${tezos-protocol-source}/protocol-functor-${new_tezos_protocol}/"
  find . -type f -name "*.ml" -exec ocamlformat -i {} \;
  find . -type f -name "*.mli" -exec ocamlformat -i {} \;
  commit_no_hooks_if_changes "src: replace protocol_${protocol_source} with protocol_${new_protocol_name}"

  cd ../../..

  sed -e "s/${source_hash}/${long_hash}/" -i src/lib_protocol_compiler/final_protocol_versions
  commit_no_hooks "src: update protocol hash into final_protocol_versions"

  sed "s/${source_short_hash}/${short_hash}/g" -i manifest/product_octez.ml
  ocamlformat -i manifest/product_octez.ml
  commit_no_hooks_if_changes "manifest: link protocol in the node, client and codec"

  # find all dune files in src/proto_${protocol_source} and remove them
  find "src/proto_${new_protocol_name}" -name dune -exec grep -q "; This file was automatically generated, do not edit." {} \; -exec rm {} \;
  # remove all proto_${protocol_source} related opam files
  find . -name "*-${source_short_hash}*.opam" -exec rm {} \;
  # commit "src: remove proto_${protocol_source} related opam files"
  rm -f "devtools/yes_wallet/get_delegates_${protocol_source}.ml"
  rm -f "devtools/get_contracts/get_contracts_${protocol_source}.ml"
  if [[ "${protocol_source}" != "${new_protocol_name}" ]]; then
    mv "devtools/testnet_experiment_tools/tool_${protocol_source}.ml" "devtools/testnet_experiment_tools/tool_${new_protocol_name}.ml"
  fi
  sed -e "s/${protocol_source}/${new_protocol_name}/g" -i.old "devtools/testnet_experiment_tools/tool_${new_protocol_name}.ml"
  log_blue "Make manifest"
  make -C manifest
  find devtools -name '*.ml' -exec ocamlformat -i {} \;
  commit_no_hooks_if_changes "manifest: make manifest"

  ## Update protocol tests
  find "src/proto_${new_protocol_name}" -type f -path \*/test/\*.ml \
    -exec sed -i -e "s@Invocation:\(.*\)/proto_${protocol_source}/\(.*\)@Invocation:\1/proto_${new_protocol_name}/\2@" \
    -e "s/${previous_variant}/${new_variant}/g" \
    -e "s/${previous_tag}/${new_tag}/g" \
    \{\} \;
  sed -i.old -e "s/${protocol_source}/${new_protocol_name}/g" \
    "src/proto_${new_protocol_name}/lib_protocol/test/README.md"
  commit_no_hooks_if_changes "tests: fix test invocation headers"
  #Replace all occurences of \[capitalized_protocol_source\] with \[capitalized_label\] in src_proto_${new_protocol_name}
  find "src/proto_${new_protocol_name}" -type f -exec sed -i "s/\\[${capitalized_source}\\]/\\[${capitalized_label}\\]/g" {} \;
  commit_no_hooks_if_changes "tests: fix tests registrations"

  for file in \
    "src/lib_scoru_wasm/pvm_input_kind.ml" \
    "src/lib_scoru_wasm/pvm_input_kind.mli" \
    "src/lib_scoru_wasm/wasm_vm.ml" \
    "src/lib_scoru_wasm/constants.ml" \
    "src/lib_scoru_wasm/test/test_protocol_migration.ml"; do
    log_blue "Update ${file}"
    sed -e "s/${capitalized_source}/${capitalized_label}/g" -i.old "${file}"
    sed -e "s/${protocol_source}/${label}/g" -i.old "${file}"
    sed -e "s/${previous_tag}/${new_tag}/g" -i.old "${file}"
    sed -e "s/${capitalized_previous_tag}/${capitalized_new_tag}/g" -i.old "${file}"
    sed -e "s/${previous_variant}/${new_variant}/g" -i.old "${file}"
    ocamlformat -i "${file}"
  done
  commit_no_hooks_if_changes "scoru: update scoru_wasm protocol_migration"

  # sed -e "s/Proto_${protocol_source}/${capitalized_label}/g" \
  #   -e "s/_${previous_tag}/${new_tag}/g" \
  #   -i.old "src/proto_${new_protocol_name}/lib_protocol/test/unit/test_sc_rollup_wasm.ml"

  #  Teztale
  if [[ ${is_snapshot} == true ]]; then
    git mv "teztale/bin_teztale_archiver/${source_short_hash}_machine.real.ml" "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    sed -e "s/${protocol_source}/${new_protocol_name}/g" -i.old "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
    sed -e "s/${source_short_hash}/${short_hash}/g" -i.old "teztale/bin_teztale_archiver/teztale_archiver_main.ml"
  fi
  ocamlformat -i "teztale/bin_teztale_archiver/teztale_archiver_main.ml"
  ocamlformat -i "teztale/bin_teztale_archiver/${short_hash}_machine.real.ml"
  commit_if_changes "teztale: update teztale_archiver_main.ml"

  for file in \
    "src/proto_alpha/lib_protocol/raw_context.ml" \
    "src/proto_alpha/lib_protocol/raw_context.mli" \
    "src/proto_alpha/lib_protocol/init_storage.ml"; do
    update_files "${file}"
  done
  commit_if_changes "Alpha: add ${capitalized_label} as Alpha previous protocol"

  sed -i.old -e "s/${protocol_source}/${new_protocol_name}/g" \
    -e "s/${previous_tag}/${new_tag}/g" \
    tezt/lib_alcotezt/alcotezt_utils.ml
  commit_if_changes "tezt: update protocol tag in alcotezt"

  sed -e "s/${capitalized_source} -> \"P[ts].*\"/${capitalized_label} -> \"${long_hash}\"/g" -i.old tezt/lib_tezos/protocol.ml
  update_files "tezt/lib_tezos/protocol.ml" "tezt/lib_tezos/protocol.mli"
  ocamlformat -i tezt/lib_tezos/protocol.ml
  ocamlformat -i tezt/lib_tezos/protocol.mli
  commit_if_changes "tezt: adapt lib_tezos/protocol.ml"

  # fix tezt/lib_tezos/constants.ml
  # replace short hash in Uses.make ~tag:"baker_<uncapitalized short hash>" ~path:"./octez-baker-<short hash>" ()
  echo "Adding new protocol baker"
  # print all used variables for debug
  echo "source_short_hash: ${source_short_hash}"
  echo "short_hash: ${short_hash}"
  echo "tezos_protocol_source: ${tezos_protocol_source}"
  echo "new_tezos_protocol: ${new_tezos_protocol}"
  sed -e "s/baker_${source_short_hash}/baker_${short_hash}/g" \
    -e "s/octez-baker-${source_short_hash}/octez-baker-${short_hash}/g" \
    -e "s/octez-baker-${tezos_protocol_source}/octez-baker-${new_tezos_protocol}/g" \
    -i tezt/lib_tezos/constant.ml
  ocamlformat -i tezt/lib_tezos/constant.ml
  commit_if_changes "tezt: replace baker in constant.ml"

  # fix tezt/lib_tezos/constants.ml
  # replace short hash in Uses.make ~tag:"accuser_<uncapitalized short hash>" ~path:"./octez-accuser-<short hash>" ()
  echo "Adding new protocol accuser"
  sed -e "s/accuser_${source_short_hash}/accuser_${short_hash}/g" \
    -e "s/octez-accuser-${source_short_hash}/octez-accuser-${short_hash}/g" \
    -e "s/octez-accuser-${tezos_protocol_source}/octez-accuser-${new_tezos_protocol}/g" \
    -i tezt/lib_tezos/constant.ml
  ocamlformat -i tezt/lib_tezos/constant.ml
  commit_if_changes "tezt: replace accuser in constant.ml"

  #fix other tests:
  sed -e "s/Protocol.${capitalized_source}/Protocol.${capitalized_label}/g" \
    -e "s/${previous_variant}/${new_variant}/g" -i tezt/tests/*.ml
  ocamlformat -i tezt/tests/*.ml
  commit_if_changes "tezt: fix other tests"

  mkdir -p "tezt/tests/encoding_samples/${new_tag}"
  if [[ "${new_tag}" != "${previous_tag}" ]]; then
    git mv "tezt/tests/encoding_samples/${previous_tag}"/* "tezt/tests/encoding_samples/${new_tag}"
    commit "tezt: move ${previous_tag} encoding samples to ${new_tag}"
  fi

  regression_protocol_name="${capitalized_label}-"
  regression_source_name="${capitalized_source}-"
  alpha_regression="Alpha-"

  while [[ ${#regression_protocol_name} -le 5 ]]; do
    regression_protocol_name="${regression_protocol_name}-"
  done
  while [[ ${#regression_source_name} -le 5 ]]; do
    regression_source_name="${regression_source_name}-"
  done

  search_name="*${regression_source_name}*.out"

  echo "search_name: ${search_name}"

  # shellcheck disable=SC2001
  find . -type f -name "${search_name}" | while read -r FILE; do
    ORIG_FILENAME=${FILE}
    echo "Processing file: ${ORIG_FILENAME}"
    NEW_FILENAME=$(echo "${FILE}" | sed "s/${regression_source_name}/${regression_protocol_name}/g")
    echo "New filename: ${NEW_FILENAME}"

    # Create the directory structure for the new file if it doesn't exist
    mkdir -p "$(dirname "${NEW_FILENAME}")"

    # extract filename from NEW_FILENAME wihout extension
    filename=$(basename "${NEW_FILENAME}" .out)
    # NEW_FILENAME should be less than 80 characters
    filename="${filename:0:80}"

    orig_filename=$(basename "${ORIG_FILENAME}" .out)
    orig_filename="${orig_filename:0:80}"
    orig_filename=$(dirname "${ORIG_FILENAME}")/"${orig_filename}".out
    NEW_FILENAME=$(dirname "${NEW_FILENAME}")/"${filename}".out

    echo "Renaming ${orig_filename} to ${NEW_FILENAME}"

    if [[ "${orig_filename}" != "${NEW_FILENAME}" ]]; then
      ## if $FILE exists
      if [[ -f "${orig_filename}" ]]; then
        git mv "${orig_filename}" "${NEW_FILENAME}"
        update_files "${NEW_FILENAME}"
      else
        echo "File ${orig_filename} does not exist"
      fi
    else
      echo "File ${orig_filename} already has the correct name"
      update_files "${NEW_FILENAME}"
    fi

  done
  commit_if_changes "tezt: move ${protocol_source} regression files"

  make

  if [[ "${is_snapshot}" == true ]]; then
    dune exec tezt/tests/main.exe -- --on-unknown-regression-files delete
    commit_if_changes "tezt: delete unknown regression files"

    dune exec tezt/tests/main.exe -- --title 'meta: list runtime dependencies' --reset-regressions
    commit_if_changes "tezt: reset runtime dependencies regressions"

    # if ${capitalized_label} exist in raw_context.ml, reset weeklynet regression test
    if grep -q "${capitalized_label}" src/proto_alpha/lib_protocol/raw_context.ml; then
      log_blue "${capitalized_label} is an alpha predecessor, reset weeklynet regression test"
      dune exec tezt/tests/main.exe -- --file tezt/tests/weeklynet.ml --reset-regressions
      commit_if_changes "tezt: reset weeklynet regression test"
    fi
  fi

  update_files devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  ocamlformat -i devtools/testnet_experiment_tools/testnet_experiment_tools.ml
  commit_if_changes "devtools: update testnet_experiment_tools"

  # update linter to remove special rule for stabilised protocol
  sed -i.old -e "s/${protocol_source}/${label}/g" scripts/lint.sh
  commit_if_changes "scripts: update linter to remove special rule for ${protocol_source} protocol"

  find . -name '*.old' -exec rm {} \;
  scripts/lint.sh --check-ocamlformat || echo "linting updated ocamlformat files"
  commit_if_changes "scripts: lint"

  log_blue "Update ci"
  make -C ci
  commit_if_changes "ci: regenerate ci"

  echo "Fixing versioned links in docs"
  if [[ "${label}" != "${previous_tag}" ]]; then
    git mv "docs/${previous_tag}" "docs/${label}"
    commit "docs: move docs/${previous_tag} to docs/${label}"
  fi

  cd "docs/${label}"
  find . -name \*.rst -exec \
    sed -i.old \
    -e "s,src/proto_${protocol_source},src/proto_${new_protocol_name},g" \
    -e "s,tezos-protocol-${tezos_protocol_source}/,tezos-protocol-${new_tezos_protocol}/,g" \
    -e "s,raw_protocol_${protocol_source}/,raw_protocol_${new_protocol_name}/,g" \
    -e "s/_${previous_tag}:/_${label}:/g" \
    -e "s/_${previous_tag}>/_${label}>/g" \
    -e "s/_${previous_tag}\`/_${label}\`/g" \
    -e "s/-${previous_tag}.html/-${label}.html/g" \
    \{\} \;
  commit_if_changes "docs: fix versioned links"

  cd ../..

  cd "docs/alpha"
  find . -name \*.rst -exec \
    sed -i.old \
    -e "s/_${previous_tag}>/_${label}>/g" \
    -e "s@https://tezos.gitlab.io/${previous_tag}/@https://tezos.gitlab.io/${label}/@g" \
    \{\} \;
  commit_if_changes "alpha docs: fix versioned links"

  cd ../..

  log_blue "docs: update docs/protocols/${new_versioned_name}.rst"
  if [[ ${is_snapshot} == true ]]; then
    versioned_name="${version}_${source_label}"
    if [[ ${versioned_name} != "${new_versioned_name}" ]]; then
      git mv "docs/protocols/${versioned_name}.rst" "docs/protocols/${new_versioned_name}.rst"
      commit "docs: move docs/protocols/${protocol_source}.rst to docs/protocols/${new_versioned_name}.rst"
    fi
  fi

  log_blue "docs: update docs/protocols/${new_versioned_name}.rst"
  sed -e "s,src/proto_${protocol_source},src/proto_${new_protocol_name},g" \
    -e "s/${previous_variant}/${new_variant}/g" \
    -e "s/${capitalized_source}/${capitalized_label}/g" \
    -e "s/${protocol_source}/${label}/g" \
    -i "docs/protocols/${new_versioned_name}.rst"
  commit_if_changes "docs: fix docs/protocols/${new_versioned_name}.rst"

  log_blue "Add entries in the doc index"
  doc_index="docs/index.rst"
  sed -i.old -e "s@protocols/${protocol_source}@protocols/${new_versioned_name}@g" "${doc_index}"
  sed -i.old -e "s/${capitalized_source}/${capitalized_label}/g" "${doc_index}"
  sed -i.old -e "s/${source_label}/${label}/g" "${doc_index}"
  commit_if_changes "docs: add entries in the doc index"

  sed -e "s/${previous_tag}/${new_tag}/g" \
    -e "s/${source_hash}/${long_hash}/g" \
    -e "s/${source_short_hash}/${short_hash}/g" \
    -i docs/Makefile
  commit "docs: update docs Makefile"

  rm -f "docs/${label}/rpc.rst"
  make -C docs "${label}"/rpc.rst
  commit_if_changes "docs: generate ${label}/rpc.rst"

  make -C docs openapi || log_blue "OpenAPI files updated"
  rm -rf openapi-tmp
  commit_if_changes "docs: generate openapi"

  echo "Rehashing done"

  log_cyan "Checking potential leftovers"
  total_occurences=0
  while read -r file; do
    if grep -q -i "${previous_tag}" "${file}"; then
      occurences=$(grep -c -i "${previous_tag}" "${file}")
      total_occurences=$((total_occurences + occurences))
      warning "${file} contains ${occurences} occurences of ${previous_tag}"
    fi
  done <<< "$(git ls-files)"
  warning "Total occurences of ${previous_tag}: ${total_occurences}"
  log_blue "Please review the leftovers and update them manually if needed"

}

#run command
case ${command} in
stabilise)
  label=$(echo "${protocol_target}" | cut -d'_' -f1)
  version=$(echo "${protocol_target}" | cut -d'_' -f2)
  # is_snapshot stays false → insertion semantics in all commit functions
  snapshot_protocol "${protocol_source}" "${protocol_target}"
  ;;
hash)
  short_hash=$(echo "${protocol_source}" | cut -d'_' -f2)
  version=$(echo "${protocol_source}" | cut -d'_' -f1)

  source_label=$(grep "${protocol_source}" tezt/lib_alcotezt/alcotezt_utils.ml | sed -e 's/.*->\s*\["\([^"]*\)"\].*/\1/')
  label=${source_label}
  capitalized_label=$(tr '[:lower:]' '[:upper:]' <<< "${source_label:0:1}")${source_label:1}
  capitalized_source="${capitalized_label}"
  hash
  ;;
finalize_docs)
  # protocol_source should be the current docs folder name (e.g., t024)
  # protocol_target should be the desired docs folder name (e.g., tallinn)
  if [[ -z ${protocol_source} ]]; then
    error "Missing --from argument (current docs folder name)"
    usage
    print_and_exit 1 "${LINENO}"
  fi
  if [[ -z ${protocol_target} ]]; then
    error "Missing --to argument (desired docs folder name)"
    usage
    print_and_exit 1 "${LINENO}"
  fi
  doc_label="${protocol_target}"
  finalize_docs
  ;;
copy)
  label=${protocol_target}
  version=${protocol_target}
  snapshot_protocol "${protocol_source}" "${protocol_target}"
  ;;
delete)
  echo "Source_label: ${source_label}"
  echo "Protocol_source: ${protocol_source}"
  if [[ -z ${source_label} ]]; then
    # deleting a protocol in stabilisation
    source_label=${protocol_source}
    short_hash=$(echo "${protocol_source}" | cut -d'_' -f2)
    capitalized_label=$(tr '[:lower:]' '[:upper:]' <<< "${source_label:0:1}")${source_label:1}
    delete_protocol
  else
    short_hash=$(echo "${protocol_source}" | cut -d'_' -f2)
    version=$(echo "${protocol_source}" | cut -d'_' -f1)
    capitalized_label=$(tr '[:lower:]' '[:upper:]' <<< "${source_label:0:1}")${source_label:1}
    delete_protocol
  fi
  ;;
esac

# remove files generated by sed
find . -name '*.old' -exec rm {} \;

echo "${commits} commits created"
echo "You can review them and squash them if needed"
echo "if you want to remove them you can run"
echo "git reset --hard HEAD~${commits}"
