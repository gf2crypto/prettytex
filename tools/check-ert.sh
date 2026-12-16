#!/bin/sh
# Run from a clean home. Pass optional package directories as -L arguments.
set -eu
cd "$(dirname "$0")/.."
mkdir -p .checks/ert/home .checks/ert/tmp
export HOME="$PWD/.checks/ert/home" TMPDIR="$PWD/.checks/ert/tmp/"
exec emacs -Q --batch -L . -L tools -L tests "$@" \
    -l org-compat-test -l appearance-test -l workflow-test -l typography-test \
    -l hybrid-test -l singleton-test -l baseline-test -l auctex-compat-test \
    -f ert-run-tests-batch-and-exit
