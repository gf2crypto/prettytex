#!/bin/sh
# Run from a clean home. Pass optional package directories as -L arguments.
set -eu
cd "$(dirname "$0")/.."
mkdir -p .checks/ert/home .checks/ert/tmp
export HOME="$PWD/.checks/ert/home" TMPDIR="$PWD/.checks/ert/tmp/"
# Avoid masking a missing require with an already loaded adapter.
emacs -Q --batch -L . -l tests/core-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -L . -l tests/prettytex-org-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -L . -L tools -L tests "$@" -l migration-test -f ert-run-tests-batch-and-exit
exec emacs -Q --batch -L . -L tools -L tests "$@" \
    -l org-compat-test -l appearance-test -l edit-test -l workflow-test -l typography-test \
    -l hybrid-test -l singleton-test -l baseline-test -l auctex-compat-test -l structure-test -l statements-test -l table-test -l doctor-test -l gallery-test -l beamer-test -l cu-test -l build-test -l scale-test \
    -f ert-run-tests-batch-and-exit
