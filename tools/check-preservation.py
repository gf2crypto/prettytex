"""Compare the text, link destinations and rendered pages of synthetic builds."""

import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def run(argv, directory, seconds=60, stdout=subprocess.PIPE):
    return subprocess.run(argv, cwd=directory, check=True, timeout=seconds,
                          stdout=stdout).stdout


def compare_pair(before, after, stem, timer):
    def measure(where):
        name = f"{stem}.pdf"
        for attempt in (1, 2):
            with (where / f"{stem}-{attempt}.txt").open("wb") as log:
                run([timer, "-k", "5s", "60s", "pdflatex", "-no-shell-escape",
                     "-no-parse-first-line", "-halt-on-error", "-interaction=nonstopmode",
                     f"{stem}.tex"], where, 70, log)
        log = (where / f"{stem}.log").read_bytes()
        if any(s in log for s in (b"undefined references", b"multiply defined",
                                  b"Rerun to get cross-references right")):
            raise ValueError(f"Unresolved references: {where / name}")
        text = run(["pdftotext", "-layout", name, "-"], where)
        dest = run(["pdfinfo", "-dests", name], where)
        urls = run(["pdfinfo", "-url", name], where)
        ref = b"See section " + (b"2" if stem == "notes" else b"1")
        if ref not in text or b"https://example.org/codes" not in urls or b"section." not in dest:
            raise ValueError(f"Missing reference or link: {where / name}")
        with tempfile.TemporaryFile(dir=where) as pages:
            run(["pdftoppm", "-r", "96", "-gray", name], where, 120, pages)
            pages.seek(0)
            digest = hashlib.sha256()
            if pages.read(2) != b"P5":
                raise ValueError("Expected binary PGM pages")
            pages.seek(0)
            for block in iter(lambda: pages.read(1024 * 1024), b""):
                digest.update(block)
        return dict(text=text, destinations=dest, urls=urls, pages=digest.hexdigest())

    original, displayed = measure(before), measure(after)
    for key in original:
        if original[key] != displayed[key]:
            raise ValueError(f"{key} mismatch in {after / stem}")
    print(before.parent.name, stem, original["text"].count(b"\f"), original["pages"],
          flush=True)


def main():
    root = Path(__file__).resolve().parents[1]
    timer = shutil.which("gtimeout") or shutil.which("timeout")
    if not timer:
        raise SystemExit("Install timeout or gtimeout before running this check")
    checks = root / ".checks"
    checks.mkdir(exist_ok=True)
    work = Path(tempfile.mkdtemp(prefix="preservation-", dir=checks))
    print("Working directory", work, flush=True)
    os.environ.update(HOME=str(work), TMPDIR=str(work) + "/", PRETTYTEX_CHECK=str(work))
    compiled = work / "compiled"
    compiled.mkdir()
    sources = sorted(root.glob("prettytex*.el")) + sorted(root.glob("org-pretty-math*.el"))
    run(["emacs", "-Q", "--batch", "-L", str(root), "--eval",
         '(setq byte-compile-dest-file-function (lambda (file) '
         '(expand-file-name (concat "compiled/" (file-name-nondirectory file) "c") '
         '(getenv "PRETTYTEX_CHECK"))))',
         "-f", "batch-byte-compile", *sources], work, 60, None)
    run(["emacs", "-Q", "--batch", "-L", str(compiled), *sys.argv[1:], "-L", str(root),
         "-L", str(root / "tests"), "-l", "preservation",
         "--eval", '(prettytex-preserve (getenv "PRETTYTEX_CHECK"))'], work, 420, None)
    for size in (1000, 5000, 10000):
        before, after = (work / str(size) / part for part in ("before", "after"))
        for path in before.iterdir():
            if path.suffix in (".org", ".tex") and path.read_bytes() != (after / path.name).read_bytes():
                raise ValueError(f"Source mismatch: {path}")
        for stem in ("single", "article", "notes"):
            compare_pair(before, after, stem, timer)


if __name__ == "__main__":
    main()
