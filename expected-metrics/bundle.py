#!/usr/bin/env python3
"""Bundle the Chronicle Configuration Analyzer as static content for Posit Connect. Usage: python3 expected-metrics/bundle.py

Writes expected-metrics/dist/bundle/ (the page, with index.html at the top level) and the same files as two archives:
expected-metrics/dist/chronicle-configuration-analyzer.tar.gz and chronicle-configuration-analyzer.zip. Nothing is deployed, and no manifest.json is written: Connect generates one on upload. In this repository the page borrows the brand tokens and fonts
the usage report ships; the bundle carries its own copy, so it runs on its own.
"""

import shutil
import tarfile
import zipfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
BRAND = HERE.parent / "inst" / "apps" / "usage" / "www"
DIST = HERE / "dist"
OUT = DIST / "bundle"
NAME = "chronicle-configuration-analyzer"
PAGE = ["index.html", "chronicle.css", "chronicle.js", "chronicleModel.js", "data/chronicle-catalog.json"]
BRAND_FILES = ["posit-tokens.css", "fonts/OpenSans.ttf", "fonts/SourceCodePro.ttf"]
TOKENS_IN_REPO = 'href="../inst/apps/usage/www/posit-tokens.css"'


def copy(src, dest):
    dest.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(src, dest)


def main():
    shutil.rmtree(DIST, ignore_errors=True)
    for rel in PAGE:
        copy(HERE / rel, OUT / rel)
    for rel in BRAND_FILES:
        copy(BRAND / rel, OUT / "brand" / rel)
    page = OUT / "index.html"
    html = page.read_text(encoding="utf-8")
    if TOKENS_IN_REPO not in html:
        raise SystemExit("the link to the brand tokens was not found in index.html")
    page.write_text(html.replace(TOKENS_IN_REPO, 'href="brand/posit-tokens.css"'), encoding="utf-8")

    files = sorted(p for p in OUT.rglob("*") if p.is_file())

    archive = DIST / f"{NAME}.tar.gz"
    with tarfile.open(archive, "w:gz") as tar:
        for p in files:
            tar.add(p, arcname=p.relative_to(OUT).as_posix())
    # The same files as a zip, for uploaders that do not take a tar.gz. index.html is at the top level of both.
    with zipfile.ZipFile(DIST / f"{NAME}.zip", "w", zipfile.ZIP_DEFLATED) as z:
        for p in files:
            z.write(p, p.relative_to(OUT).as_posix())
    print(f"{len(files)} files -> {OUT.relative_to(HERE.parent)}/, {archive.relative_to(HERE.parent)} "
          f"({archive.stat().st_size // 1024} KB) and {NAME}.zip")


if __name__ == "__main__":
    main()
