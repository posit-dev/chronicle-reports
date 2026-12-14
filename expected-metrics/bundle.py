#!/usr/bin/env python3
"""Bundle the expected-metrics page as static content for Posit Connect. Usage: python3 expected-metrics/bundle.py

Writes expected-metrics/dist/bundle/ (the page with a manifest.json) and expected-metrics/dist/expected-metrics.tar.gz,
the same files as one archive. Nothing is deployed. In this repository the page borrows the brand tokens and fonts
the usage report ships; the bundle carries its own copy, so it runs on its own.
"""

import hashlib
import json
import shutil
import tarfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
BRAND = HERE.parent / "inst" / "apps" / "usage" / "www"
DIST = HERE / "dist"
OUT = DIST / "bundle"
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

    files = {p.relative_to(OUT).as_posix(): {"checksum": hashlib.md5(p.read_bytes()).hexdigest()}
             for p in sorted(OUT.rglob("*")) if p.is_file()}
    manifest = {"version": 1, "metadata": {"appmode": "static", "primary_html": "index.html"}, "files": files}
    (OUT / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")

    archive = DIST / "expected-metrics.tar.gz"
    with tarfile.open(archive, "w:gz") as tar:
        for p in sorted(OUT.rglob("*")):
            if p.is_file():
                tar.add(p, arcname=p.relative_to(OUT).as_posix())
    print(f"{len(files) + 1} files -> {OUT.relative_to(HERE.parent)}/ and {archive.relative_to(HERE.parent)} "
          f"({archive.stat().st_size // 1024} KB)")


if __name__ == "__main__":
    main()
