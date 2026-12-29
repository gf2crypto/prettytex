#!/bin/sh
# Optional personal integration check. Pass ELPA directories as -L arguments.
set -eu
cd "$(dirname "$0")/.."
config=${PRETTYTEX_EMACS_DIR:-"$HOME/.emacs.d"}
mkdir -p .checks/input/home .checks/input/tmp
export HOME="$PWD/.checks/input/home" TMPDIR="$PWD/.checks/input/tmp/"
export PRETTYTEX_SNIPPETS="$config/snippets"
exec emacs -Q --batch -L . -L "$config/lisp" "$@" \
    -l tests/input-test.el -f ert-run-tests-batch-and-exit
