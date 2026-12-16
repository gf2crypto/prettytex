#!/bin/sh
# Run from the checkout. Supply AUCTeX via -L, before HOME is isolated.
set -eu
cd "$(dirname "$0")/.."
timer=$(command -v gtimeout || command -v timeout)
command -v pdflatex >/dev/null
command -v pdftotext >/dev/null
mkdir -p .checks
work=$(mktemp -d "$PWD/.checks/session.XXXXXX")
mkdir "$work/tmp"
export HOME="$work" TMPDIR="$work/tmp/"
printf 'Session log: %s/migration.log\n' "$work"
status=0
"$timer" -k 5s 430s emacs -Q "$@" -L "$PWD" -L "$PWD/tools" -L "$PWD/tests" \
    --eval '(setq native-comp-jit-compilation nil)' -l migration-real \
    --eval "(run-at-time 0.3 nil #'prettytex-migration-run)" || status=$?
if test -f "$work/migration.log"; then
    cat "$work/migration.log"
else
    echo "No session log. Check Emacs startup and the supplied -L directories." >&2
    exit 1
fi
exit "$status"
