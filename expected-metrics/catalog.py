#!/usr/bin/env python3
"""Build data/chronicle-catalog.json: what each Chronicle release can be configured to do and what data it stores.

Reads a posit-dev/chronicle checkout at every release tag (and HEAD, as "main"), so index.html can answer "given
this product release and this configuration, what data shows up". The checkout is the sibling directory ../chronicle
of this repository, or the path in CHRONICLE_REPO. Which datasets the usage report reads comes from this repository.
stdlib only. Usage: python3 expected-metrics/catalog.py
"""

import json
import os
import re
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPORTS = os.path.dirname(HERE)  # this repository
REPO = os.environ.get("CHRONICLE_REPO") or os.path.join(os.path.dirname(REPORTS), "chronicle")
OUT = os.path.join(HERE, "data", "chronicle-catalog.json")

CONFIG = "internal/config/config.go"
WRITERS = "internal/stores/parquet/writers.go"
CURATOR = "internal/stores/parquet/curated/curator.go"
MODELS = ":(glob)internal/model/v2/*.go"
MIGRATIONS = "internal/posittelemetry/clickhouse/migrations"
BUNDLED = "internal-docs/bundled-versions.md"

PRODUCTS = {"connect": "connect", "pct": "connect", "pwb": "workbench", "workbench": "workbench",
            "ppm": "packagemanager", "package_manager": "packagemanager"}


def git(*args, check=True, repo=None):
    r = subprocess.run(["git", "-C", repo or REPO, *args], capture_output=True, text=True, check=False)
    if r.returncode != 0:
        if check:
            sys.exit(f"git {' '.join(args)} failed: {r.stderr.strip()}")
        return ""
    return r.stdout


def show(ref, path):
    return git("show", f"{ref}:{path}", check=False)


def struct(src, name):
    m = re.search(rf"type {name} struct \{{(.*?)\n\}}", src, re.S)
    return m.group(1) if m else ""


def config_flags(src):
    """Which configuration the release accepts. Chronicle exits at startup on a setting it does not know."""
    agent, server, s3, product = (struct(src, n) for n in ("agentConfig", "serverConfig", "s3StorageConfig", "productConfig"))
    top = struct(src, "Config")
    return {
        "remote_server_address": 'gcfg:"RemoteServerAddress"' in agent,
        "server_listen": 'gcfg:"Listen"' in server,
        "product_section": 'gcfg:"Product"' in top,
        "package_manager": 'gcfg:"PackageManager"' in top,
        "product_id": 'gcfg:"ProductID"' in product,
        "log_otlp_endpoint": 'gcfg:"LogOTLPEndpoint"' in product,
        "health_check": 'gcfg:"AgentHealthCheck"' in top,
        "s3_endpoint": 'gcfg:"Endpoint"' in s3,
        "s3_server_side_encryption": 'gcfg:"ServerSideEncryption"' in s3,
        "retention": 'gcfg:"HourlyRetainDays"' in src,
    }


def model_names(ref):
    """(constant name -> dataset name, Write function -> dataset name) from internal/model/v2 at ref."""
    out = git("grep", "-n", "-E", r'Name[[:space:]]*=[[:space:]]*"|^func Write|createVersionPath\(', ref, "--", MODELS, check=False)
    consts, writers, current = {}, {}, None
    for line in out.splitlines():
        text = line.split(":", 3)[-1]
        m = re.search(r'(\w+Name)\s*=\s*"([^"]+)"', text)
        if m:
            consts[m.group(1)] = m.group(2)
        m = re.match(r"func (Write\w+)\(", text)
        if m:
            current = m.group(1)
        m = re.search(r"createVersionPath\((\w+)\)", text)
        if m and current:
            writers.setdefault(current, m.group(1))
    return consts, {fn: consts.get(c) for fn, c in writers.items()}


def release(ref):
    cfg = show(ref, CONFIG)
    writers_src = show(ref, WRITERS)
    if not cfg or not writers_src:
        return None
    consts, write_fn = model_names(ref)

    events = {}
    block = re.search(r"var logEventWriters = map\[string\]\[\]logWriter\{(.*?)\n\}", writers_src, re.S)
    for name, fns in re.findall(r'"([a-z.]+)":\s*\{([^}]*)\}', block.group(1) if block else ""):
        events[name] = sorted(filter(None, (write_fn.get(f.split(".")[-1].strip()) for f in fns.split(","))))

    # v2XName = filepath.Join(model.V2, v2.XName), then the modelWriters keys
    local = dict(re.findall(r"(v2\w+Name)\s*=\s*filepath\.Join\(model\.V2, v2\.(\w+)\)", writers_src))
    block = re.search(r"var modelWriters = map\[string\]modelWriter\{(.*?)\n\}\n", writers_src, re.S)
    stored = sorted({consts[local[k]] for k in re.findall(r"^\t(v2\w+Name):", block.group(1) if block else "", re.M)
                     if local.get(k) in consts})

    curated = {}
    for name, inputs in re.findall(r'\{"([a-z_]+/[a-z_]+)",\s*\w+,\s*\[\]string\{([^}]*)\}\}', show(ref, CURATOR)):
        curated[name] = [consts.get(i.split(".")[-1].strip()) for i in inputs.split(",") if i.strip()]

    api = set(re.findall(r'"((?:connect|pct|pwb|ppm)_[a-z_]+)"',
                         git("grep", "-h", "-E", r'"(connect|pct|pwb|ppm)_[a-z_]+"', ref, "--", "internal/receivers", check=False)))
    from_logs = {d for ds in events.values() for d in ds}
    schema = telemetry(ref)
    return {
        "config": config_flags(cfg),
        # what this release's agent scrapes from the product API; Prometheus metrics and log events pass through as sent
        "api": sorted(api),
        # the ClickHouse tables and views this release of Posit Telemetry creates; None before it shipped
        "telemetry": {"tables": [t["name"] for t in schema["tables"]], "views": [v["name"] for v in schema["views"]]}
        if schema["otel_tables"] else None,
        "events": events,
        "datasets": {d: ("logs" if d in from_logs else "api" if d in api else "prometheus") for d in stored},
        "curated": curated,
    }


def product_of(name):
    return PRODUCTS.get(name.split("/")[0]) or PRODUCTS.get(name.split("_")[0]) or PRODUCTS.get(name.split(".")[0], "shared")


def leading_comment(text, pos):
    """The `--` comment block directly above pos, skipping a DROP statement in between."""
    lines = text[:pos].rstrip().split("\n")
    while lines and lines[-1].startswith("DROP "):
        lines.pop()
    out = []
    while lines and lines[-1].startswith("--") and "+goose" not in lines[-1]:
        out.append(lines.pop()[2:].strip())
    if lines and "+goose" in lines[-1]:
        return ""  # the file's header comment, not this statement's
    return " ".join(reversed(out))


def telemetry(ref="HEAD"):
    """Posit Telemetry's ClickHouse schema at ref: the last definition of each table and view wins."""
    files = sorted(f for f in git("ls-tree", "--name-only", ref, MIGRATIONS + "/", check=False).split()
                   if f.endswith(".sql") and not f.endswith(".down.sql"))
    otel, tables, views = [], {}, {}
    for f in files:
        up = show(ref, f).split("-- +goose Down")[0]
        for m in re.finditer(r"CREATE TABLE IF NOT EXISTS (\w+)", up):
            if m.group(1).startswith("otel_"):
                otel.append(m.group(1))
            else:
                tables.setdefault(m.group(1), {})["description"] = leading_comment(up, m.start())
        for m in re.finditer(r"CREATE MATERIALIZED VIEW IF NOT EXISTS \w+ TO (\w+) AS(.*?);", up, re.S):
            body = m.group(2)
            src = re.search(r"FROM (otel_\w+)", body)
            key = re.search(r"WHERE (?:EventName|LogAttributes\['event\.name'\]|MetricName) = '([^']+)'", body)
            t = tables.setdefault(m.group(1), {})
            t["from"] = src.group(1) if src else None
            t["metric" if "MetricName" in body.split("WHERE")[-1] else "event"] = key.group(1) if key else None
        for m in re.finditer(r"CREATE VIEW IF NOT EXISTS (\w+) AS(.*?);", up, re.S):
            views[m.group(1)] = {"body": m.group(2), "description": leading_comment(up, m.start())}
    names = set(tables) | set(views)
    for name, v in views.items():
        body = v.pop("body")
        v["reads"] = sorted(n for n in names if n != name and re.search(rf"\b(?:FROM|JOIN) {n}\b", body))
    return {
        "otlp_port": 4318,
        "otel_tables": sorted(set(otel)),
        "tables": [{"name": n, "product": product_of(n), **t} for n, t in sorted(tables.items())],
        "views": [{"name": n, **v} for n, v in sorted(views.items())],
    }


def bundled():
    out, product = {}, None
    for line in show("HEAD", BUNDLED).splitlines():
        m = re.match(r"## (.+)", line)
        if m:
            product = {"Connect": "connect", "Workbench": "workbench", "Package Manager": "packagemanager"}.get(m.group(1))
            continue
        m = re.match(r"\| (\d{4}\.\d{2}\.\d+) \| ([\w.]+) \| (\w+) \| ([\d-]+) \|", line)
        if m and product:
            out.setdefault(product, []).append(
                {"release": m.group(1), "chronicle": m.group(2), "commit": m.group(3), "date": m.group(4)})
    return out


def reports():
    """Which datasets the Usage (Pricing) report in this repository reads from Chronicle's Parquet files.

    The report is the `usage` app. Its data comes from R/usage_data.R and R/usage_servers.R: curated datasets through
    chronicle_data(), daily datasets through usage_open_raw(), and one heartbeats dataset per product.
    """
    src = "".join(git("show", f"HEAD:R/{f}", repo=REPORTS) for f in ("usage_data.R", "usage_servers.R"))
    curated = set(re.findall(r'chronicle_data\("([a-z_]+/[a-z_]+)"', src))
    if re.search(r'chronicle_data\(paste0\(product, "/heartbeats"\)', src):
        curated |= {f"{p}/heartbeats" for p in re.findall(r'usage_read_heartbeats\("([a-z_]+)"', src)}
    return {"usage": {
        "name": "Usage (Pricing)",
        "repo": "posit-dev/chronicle-reports",
        "commit": git("rev-parse", "--short", "HEAD", repo=REPORTS).strip(),
        "curated": sorted(curated),
        "raw": sorted(set(re.findall(r'usage_open_raw\("([a-z_]+)"', src))),
    }}


def main():
    if not os.path.isdir(os.path.join(REPO, ".git")):
        sys.exit(f"no posit-dev/chronicle checkout at {REPO}: set CHRONICLE_REPO")
    tags = [t for t in git("tag", "--sort=creatordate").split() if re.fullmatch(r"v\d+\.\d+\.\d+", t)]
    versions, datasets = [], {}
    for ref, version in [(t, t.lstrip("v")) for t in tags] + [("HEAD", "main")]:
        r = release(ref)
        if r is None:
            print(f"skipped {ref}: no config or writers", file=sys.stderr)
            continue
        date = git("log", "-1", "--format=%cs", ref).strip()
        for d, source in r["datasets"].items():
            datasets[d] = {"product": product_of(d), "source": source,
                           "event": next((e for e, ds in r["events"].items() if d in ds), None),
                           "since": datasets.get(d, {}).get("since", version)}
        versions.append({"version": version, "date": date, "config": r["config"], "api": r["api"],
                         "telemetry": r["telemetry"], "events": r["events"],
                         "datasets": sorted(r["datasets"]), "curated": r["curated"]})
    out = {
        "source": {"repo": "posit-dev/chronicle", "commit": git("rev-parse", "--short", "HEAD").strip(),
                   "generated_by": "expected-metrics/catalog.py"},
        "versions": versions,
        "datasets": dict(sorted(datasets.items())),
        "bundled": bundled(),
        "reports": reports(),
        "telemetry": telemetry(),
    }
    with open(OUT, "w", encoding="utf-8") as fh:
        json.dump(out, fh, indent=1)
        fh.write("\n")
    print(f"{len(versions)} versions, {len(datasets)} datasets, {len(out['telemetry']['tables'])} ClickHouse tables, "
          f"{len(out['telemetry']['views'])} views -> {os.path.relpath(OUT)}")



if __name__ == "__main__":
    main()
