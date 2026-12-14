#!/bin/sh

# This script wraps dune for the CI.
#
# It used to report the hit ratio of the dune cache to Datadog in scheduled
# and API-triggered pipelines, by counting the lines of
# [dune build --debug-cache=shared,workspace-local,fs]. Dune removed
# [--debug-cache] in 3.22, so the script now only calls dune.
#
# TODO: https://linear.app/tezos/issue/ENG-1231
# Restore the cache hit ratio metrics with dune 3.24, or remove this wrapper.

exec dune "$@"
