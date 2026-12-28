#!/bin/sh
# Usage: [PRETTYTEX_PAIRED=1] sh tools/measure-scale.sh -L /path/to/auctex
# Run in a new GUI, never in the current editing session.
set -eu
cd "$(dirname "$0")/.."
timer=$(command -v gtimeout || command -v timeout) || {
    echo 'Install timeout or gtimeout before running this check.' >&2
    exit 1
}
mkdir -p .checks
run=$(mktemp -d "$PWD/.checks/scale.XXXXXX")
mkdir -p "$run/home" "$run/tmp" "$run/compiled"
export HOME="$run/home" TMPDIR="$run/tmp/" PRETTYTEX_RUN="$run"
printf 'Results: %s/scale.tsv\n' "$run"
"$timer" -k 2s 60s emacs -Q --batch -L . \
    --eval '(setq byte-compile-dest-file-function
                  (lambda (file)
                    (expand-file-name (concat "compiled/" (file-name-nondirectory file) "c")
                                      (getenv "PRETTYTEX_RUN"))))' \
    -f batch-byte-compile prettytex*.el
"$timer" -k 5s 300s emacs -Q -L "$run/compiled" -L "$PWD" "$@" -L "$PWD/tests" \
    --eval '(setq native-comp-jit-compilation nil)' -l scale-bench \
    --eval '(setq prettytex-scale-paired (equal (getenv "PRETTYTEX_PAIRED") "1"))' \
    --eval '(prettytex-scale-run-and-exit (expand-file-name "scale.tsv" (getenv "PRETTYTEX_RUN")))'
