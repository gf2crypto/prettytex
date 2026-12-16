#!/bin/sh
# Compile only the synthetic examples in a separate build directory.
set -eu
cd "$(dirname "$0")/.."
mkdir -p .checks
build=$(mktemp -d "$PWD/.checks/singleton.XXXXXX")
printf 'Build directory: %s\n' "$build"
cp -R examples/singleton/. "$build/"
cd "$build"
for main in singleton article notes
do
    for pass in 1 2
    do
        pdflatex -no-shell-escape -interaction=nonstopmode -halt-on-error \
            -recorder "$main.tex" > "$main-$pass.txt" || {
            tail -40 "$main-$pass.txt"
            exit 1
        }
    done
    if grep -E 'undefined references|multiply defined|Reference .* undefined' "$main.log"
    then
        exit 1
    fi
    printf 'Built %s.pdf\n' "$main"
done
for pair in article:general notes:binary
do
    main=${pair%:*}
    branch=${pair#*:}
    for path in "preamble/$branch.tex" "chapters/$branch.tex" shared/bound.tex notation.sty
    do
        grep -F "INPUT ./$path" "$main.fls" >/dev/null || {
            printf 'Missing %s in %s.fls\n' "$path" "$main" >&2
            exit 1
        }
    done
done
