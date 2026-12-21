#!/bin/sh

set -eux

# python checks
make check-python-linting
make check-python-typecheck
