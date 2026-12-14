// What a Chronicle deployment is expected to store, given the products, their releases and their Chronicle settings.
// Pure functions over data/chronicle-catalog.json, so the page and the tests share one model.
//
// The product generators below mirror what each product writes into Chronicle's configuration on its main branch:
//   Connect          posit-dev/connect          src/connect/chronicle/config.go
//   Package Manager  rstudio/package-manager    src/chronicle/config.go
//   Workbench        rstudio/rstudio-pro        src/cpp/server/ServerChronicle.cpp

export const DEPLOYMENTS = {
  bundled: {
    name: "Bundled",
    family: "v2",
    summary: "Every product host runs the agent and the server, and writes Parquet files to local or S3 storage.",
  },
  file: {
    name: "Single Server (File Based)",
    family: "v2",
    summary: "One host runs the server and writes the Parquet files. Every other host runs only the agent and sends to it.",
  },
  telemetry: {
    name: "Single Server (Telemetry)",
    family: "v3",
    summary: "Every product host runs only the agent and sends to Posit Telemetry, which stores in ClickHouse.",
  },
};

// A product's settings: `key` is the name in the product's own configuration file.
const storage = (p) => [
  { id: "s3", key: p.s3, type: "bool", default: false, label: "Store in S3" },
  { id: "s3Bucket", key: p.bucket, type: "text", default: "", label: "S3 bucket", when: (s) => s.s3 },
  { id: "s3Prefix", key: p.prefix, type: "text", default: "", label: "S3 prefix", when: (s) => s.s3 },
  { id: "s3Region", key: p.region, type: "text", default: "", label: "S3 region", when: (s) => s.s3 },
];

export const PRODUCTS = {
  connect: {
    name: "Posit Connect",
    short: "Connect",
    file: "rstudio-connect.gcfg",
    section: "Connect",
    curated: "connect",
    settings: [
      { id: "environment", key: "Chronicle.Environment", type: "text", default: "", label: "Environment label" },
      { id: "local", key: "Chronicle.LocalStorageEnabled", type: "bool", default: true, label: "Store on the local file system" },
      { id: "location", key: "Chronicle.LocalStorageLocation", type: "text", default: "/var/lib/posit-chronicle/data", label: "Storage location", when: (s) => s.local },
      { id: "access", key: "Chronicle.LocalStorageAccess", type: "choice", choices: ["", "all", "group", "owner"], default: "", label: "File access", when: (s) => s.local },
      ...storage({ s3: "Chronicle.S3StorageEnabled", bucket: "Chronicle.S3Bucket", prefix: "Chronicle.S3Prefix", region: "Chronicle.S3Region" }),
      { id: "logs", key: "OTLP log events", type: "bool", default: true, label: "Connect sends log events to Chronicle", derived: true },
    ],
  },
  workbench: {
    name: "Posit Workbench",
    short: "Workbench",
    file: "rserver.conf",
    section: "Workbench",
    curated: "workbench",
    settings: [
      { id: "environment", key: "chronicle-environment", type: "text", default: "production", label: "Environment label" },
      { id: "location", key: "chronicle-storage-location", type: "text", default: "<server-shared-storage-path>/chronicle", label: "Storage location", when: (s) => !s.s3 },
      ...storage({ s3: "chronicle-s3-enabled", bucket: "chronicle-s3-bucket", prefix: "chronicle-s3-prefix", region: "chronicle-s3-region" }),
      { id: "metrics", key: "metrics-enabled", type: "bool", default: true, label: "Prometheus metrics endpoint" },
      { id: "api", key: "workbench-api-admin-enabled", type: "bool", default: true, label: "Admin API tokens" },
      { id: "logsEndpoint", key: "otel-logs-endpoint", type: "text", default: "http://localhost:4319", label: "OTLP logs endpoint" },
    ],
  },
  packagemanager: {
    name: "Posit Package Manager",
    short: "Package Manager",
    file: "rstudio-pm.gcfg",
    section: "PackageManager",
    curated: "package_manager",
    settings: [
      { id: "environment", key: "Chronicle.Environment", type: "text", default: "", label: "Environment label" },
      { id: "location", key: "Chronicle.StorageLocation", type: "text", default: "/var/lib/posit-chronicle/data", label: "Storage location" },
      { id: "access", key: "Chronicle.StorageAccess", type: "choice", choices: ["all", "group", "owner"], default: "group", label: "File access" },
      ...storage({ s3: "Chronicle.S3Enabled", bucket: "Chronicle.S3Bucket", prefix: "Chronicle.S3Prefix", region: "Chronicle.S3Region" }),
      { id: "logsPort", key: "Chronicle.LogOTLPPort", type: "number", default: 5220, label: "OTLP log port (0 turns log events off)" },
    ],
  },
};

// Events a product only sends from a given release, whatever Chronicle it runs: storing an event needs both a
// Chronicle that knows it and a product that sends it. `since` is the first release with the event; without it, no
// release sends the event yet. Hand-checked against each product on 2026-12-14:
//   connect.heartbeat           Chronicle's docs/curated-data/index.qmd: Connect 2026.10.0 and later
//   ppm.heartbeat               rstudio/package-manager NEWS.md: under the unreleased heading; latest release 2026.11.2
//   workbench.server.heartbeat  rstudio/rstudio-pro: no code on the default branch sends it
const EVENT_PRODUCT_SINCE = {
  "connect.heartbeat": { since: "2026.10.0" },
  "ppm.heartbeat": { why: "Package Manager adds ppm.heartbeat in the release after 2026.11.2, which is not out yet." },
  "workbench.server.heartbeat": { why: "No Workbench release sends workbench.server.heartbeat yet." },
};

export const defaults = (product) =>
  Object.fromEntries(PRODUCTS[product].settings.map((s) => [s.id, s.default]));

export function defaultState(catalog) {
  const products = {};
  for (const id of Object.keys(PRODUCTS)) {
    products[id] = { selected: false, release: catalog.bundled[id]?.[0]?.release ?? "", settings: defaults(id) };
  }
  return {
    step: 1, deployment: "bundled",
    // "separate" is a standalone Chronicle server; otherwise the product whose host also runs the server.
    serverHost: "separate", serverVersion: "", telemetryVersion: "", serverAddress: "http://chronicle-host:5252", telemetryAddress: "http://telemetry-host:4318", products,
  };
}

const compare = (a, b) => {
  const [x, y] = [a, b].map((v) => v.split(".").map(Number));
  for (let i = 0; i < Math.max(x.length, y.length); i++) if ((x[i] || 0) !== (y[i] || 0)) return (x[i] || 0) - (y[i] || 0);
  return 0;
};

// Chronicle releases are listed oldest first. Calendar versions (2026.06.1) came before semver ones (1.0.0), so their
// position, not their number, says which is newer.
const age = (catalog, version) => catalog.versions.findIndex((v) => v.version === version);

/** Chronicle releases, newest first, without the unreleased main branch. */
export const releases = (catalog) => catalog.versions.filter((v) => v.version !== "main").reverse();

/**
 * The Chronicle a product host runs. A product launches the Chronicle it ships with, so the product release fixes it:
 * the pairs come from Chronicle's generated internal-docs/bundled-versions.md.
 */
export function bundledVersion(catalog, product, host) {
  const name = catalog.bundled[product]?.find((b) => b.release === host.release)?.chronicle;
  return catalog.versions.find((v) => v.version === name) ?? releases(catalog)[0];
}

const selected = (state) => Object.keys(PRODUCTS).filter((id) => state.products[id].selected);

/** Where the server runs in Single Server (File Based): a selected product's host, or "separate". */
export const serverHost = (state) => (selected(state).includes(state.serverHost) ? state.serverHost : "separate");

/**
 * The release of the single server, the one part of a deployment whose version is a free choice: a standalone
 * Chronicle server, or Posit Telemetry. A server on a product host runs that product's bundled Chronicle. Null in
 * Bundled, where every host is its own server.
 */
export function serverVersion(catalog, state) {
  const pick = (name, ok = () => true) => releases(catalog).find((v) => v.version === name && ok(v)) ?? releases(catalog).find(ok);
  if (state.deployment === "telemetry") return pick(state.telemetryVersion, (v) => v.telemetry);
  if (state.deployment !== "file") return null;
  const host = serverHost(state);
  return host === "separate" ? pick(state.serverVersion) : bundledVersion(catalog, host, state.products[host]);
}

export function role(state, product) {
  if (state.deployment === "telemetry") return "agent";
  if (state.deployment === "file" && serverHost(state) !== product) return "agent";
  return "both";
}

/** Which of the product's three sources the agent collects, and why not when it does not. */
export function sources(product, s, agent) {
  const on = { on: true };
  const noLogs = agent.config.log_otlp_endpoint ? null : { on: false, why: `Chronicle ${agent.version} has no log receiver.` };
  if (product === "connect") {
    return { prometheus: on, api: on, logs: noLogs ?? (s.logs ? on : { on: false, why: "Connect is not sending log events to Chronicle." }) };
  }
  if (product === "workbench") {
    return {
      prometheus: s.metrics ? on : { on: false, why: "metrics-enabled is off, and Workbench refuses to start Chronicle without it." },
      api: s.api ? on : { on: false, why: "workbench-api-admin-enabled is off, so Workbench writes an empty APIKey and ServerURL." },
      logs: noLogs ?? (s.logsEndpoint.trim() ? on : { on: false, why: "otel-logs-endpoint is empty, so Workbench writes no LogOTLPEndpoint." }),
    };
  }
  return {
    prometheus: { on: false, why: "Chronicle scrapes Package Manager's metrics but stores none of them.", scraped: true },
    api: { on: false, why: "Chronicle has no API receiver for Package Manager." },
    logs: noLogs ?? (Number(s.logsPort) > 0 ? on : { on: false, why: "Chronicle.LogOTLPPort is 0, so Package Manager writes no LogOTLPEndpoint." }),
  };
}

const STANDALONE_LOCATION = "/var/lib/posit-chronicle/data";

/**
 * Where a host's server writes, from the product's storage settings and what the product does with them. Chronicle
 * writes to every backend that is enabled, so a host can have two.
 *   Connect          local and S3 are separate switches
 *   Workbench        S3 replaces local storage
 *   Package Manager  local storage is always on, and S3 is added to it
 */
export function storageLocations(product, s) {
  const s3 = `s3://${s.s3Bucket.trim() || "<bucket>"}${s.s3Prefix.trim() ? `/${s.s3Prefix.trim().replace(/^\/+/, "")}` : ""}`;
  if (product === "connect") return [...(s.local ? [s.location] : []), ...(s.s3 ? [s3] : [])];
  if (product === "workbench") return [s.s3 ? s3 : s.location];
  return [s.location, ...(s.s3 ? [s3] : [])];
}

const section = (name, lines) => (lines.length ? `[${name}]\n${lines.join("\n")}\n` : `[${name}]\n`);
const s3Lines = (s, endpointOK) => [
  "Enabled = true",
  `Bucket = ${s.s3Bucket}`,
  ...(s.s3Prefix ? [`Prefix = ${s.s3Prefix}`] : []),
  ...(s.s3Region ? [`Region = ${s.s3Region}`] : []),
  ...(endpointOK && s.s3Endpoint ? [`Endpoint = ${s.s3Endpoint}`] : []),
];

/** The Chronicle configuration file the product generates. Secrets and derived addresses are placeholders. */
export function generatedConfig(product, s, version) {
  const id = version.config.product_id ? ["ProductID = <hash of the license key>"] : [];
  if (product === "connect") {
    return [
      section("LocalStorage", [`Enabled = ${s.local}`, `Location = ${s.location}`, ...(s.access ? [`Access = ${s.access}`] : [])]),
      section("S3Storage", s.s3 ? s3Lines(s, false) : ["Enabled = false"]),
      section("Agent", s.environment ? [`Environment = ${s.environment}`] : []),
      section("Logging", ["Output = /var/log/rstudio/connect-chronicle"]),
      section("Connect", [
        "MetricsURL = http://localhost:3232/metrics",
        "ServerURL = http://localhost:3939",
        ...id,
        ...(s.logs ? ["LogOTLPEndpoint = 127.0.0.1:<port>"] : []),
        "APIScrapeInterval = 20m",
        "MetricsScrapeInterval = 60s",
      ]),
    ].join("\n");
  }
  if (product === "workbench") {
    return [
      section("LocalStorage", [`Enabled = ${!s.s3}`, `Location = ${s.location}`]),
      section("Agent", [`Environment = ${s.environment}`]),
      section("Logging", ["Output = /var/log/rstudio/rstudio-server"]),
      ...(s.s3 ? [section("S3Storage", s3Lines(s, version.config.s3_endpoint))] : []),
      section("Workbench", [
        `APIKey = ${s.api ? "<admin token>" : ""}`,
        `ServerURL = ${s.api ? "http://localhost:8787" : ""}`,
        "MetricsURL = http://localhost:8989/metrics",
        ...(s.logsEndpoint.trim() ? [`LogOTLPEndpoint = ${s.logsEndpoint.trim()}`] : []),
        ...id,
      ]),
    ].join("\n");
  }
  return [
    section("Agent", s.environment ? [`Environment = ${s.environment}`] : []),
    section("LocalStorage", ["Enabled = true", `Location = ${s.location}`, `Access = ${s.access}`]),
    section("PackageManager", [
      "MetricsURL = http://localhost:2112/metrics",
      "MetricsScrapeInterval = 60s",
      ...(Number(s.logsPort) > 0 ? [`LogOTLPEndpoint = 127.0.0.1:${Number(s.logsPort)}`] : []),
      ...id,
    ]),
    section("Logging", ["Output = /var/log/rstudio/package-manager-chronicle"]),
    ...(s.s3 ? [section("S3Storage", s3Lines(s, version.config.s3_endpoint))] : []),
  ].join("\n");
}

const listenPort = (address) => `:${address.match(/:(\d+)\/?$/)?.[1] ?? "5252"}`;

/**
 * What the administrator adds in chronicle-local.gcfg to choose the deployment. No product has its own setting for
 * this yet. Releases before 1.10.0 take the earlier settings, since they exit on a setting they do not know.
 */
export function localOverride(state, product, version) {
  if (role(state, product) === "agent") {
    const address = state.deployment === "telemetry" ? state.telemetryAddress : state.serverAddress;
    return version.config.remote_server_address
      ? { text: section("Agent", [`RemoteServerAddress = ${address}`]), earlier: false }
      : { text: section("Server", ["Enabled = false", `Address = ${address}`]), earlier: true };
  }
  if (state.deployment === "file") {
    const listen = listenPort(state.serverAddress);
    return version.config.server_listen
      ? { text: section("Server", [`Listen = ${listen}`]), earlier: false }
      : { text: section("HTTP", [`Listen = ${listen}`]), earlier: true };
  }
  return null;
}

/** The configuration of a standalone Chronicle server: it stores what the product hosts send and collects nothing. */
export function standaloneServerConfig(state, version) {
  const listen = listenPort(state.serverAddress);
  return [
    version.config.server_listen ? section("Server", [`Listen = ${listen}`]) : section("HTTP", [`Listen = ${listen}`]),
    section("Agent", ["Enabled = false"]),
    section("LocalStorage", ["Enabled = true", `Location = ${STANDALONE_LOCATION}`]),
  ].join("\n");
}

function hostIssues(state, product, host, version, src) {
  const s = host.settings;
  const out = [];
  const add = (level, text) => out.push({ level, text });
  const agentOnly = role(state, product) === "agent";
  const name = PRODUCTS[product].short;

  if (product === "packagemanager" && !version.config.package_manager) {
    add("error", `Chronicle ${version.version} has no [PackageManager] section and exits at startup.`);
  }
  if (product === "connect" && !s.local && !s.s3) {
    add("error", agentOnly
      ? "Connect does not launch Chronicle until a storage backend is enabled, even though an agent-only host never uses it."
      : "Connect does not launch Chronicle until LocalStorageEnabled or S3StorageEnabled is on.");
  }
  if (product === "workbench" && !s.metrics) add("error", "Workbench refuses to start with chronicle-enabled=1 and metrics-enabled=0.");
  if (s.s3 && !s.s3Bucket.trim() && !agentOnly) add("error", "S3 storage needs a bucket; Chronicle exits at startup without one.");
  if (product === "packagemanager" && s.s3 && !agentOnly) {
    add("warn", "Package Manager keeps [LocalStorage] Enabled = true when S3 is on, unlike Workbench, which turns local storage off.");
  }
  if (product === "workbench" && !s.api) {
    add("warn", "Without admin API tokens Chronicle cannot list Workbench users, so user lists and licensed-user totals are missing.");
  }
  if (agentOnly) {
    add("info", `No server runs on the ${name} host: no server.sock, so chronicle status and chronicle restructure do not work there, and its storage settings are unused.`);
  }
  if (localOverride(state, product, version)?.earlier) {
    add("info", `Chronicle ${version.version} predates RemoteServerAddress and Listen (1.10.0), so this host uses the earlier settings.`);
  }
  if (state.deployment === "telemetry" && !version.config.product_id) {
    add("warn", `Chronicle ${version.version} has no ProductID, so several ${name} instances sending to one Posit Telemetry cannot be told apart.`);
  }
  if (!src.prometheus.on && !src.api.on && !src.logs.on && !src.prometheus.scraped) {
    add("error", "No source is configured, so the agent has nothing to collect and fails to start.");
  }
  return out;
}

/**
 * Status of each dataset a product can produce. Two releases decide it:
 *   - the agent's (fixed by the product release) decides what leaves the host. It scrapes a fixed list of API
 *     metrics; Prometheus metrics and log events pass through as the product sends them.
 *   - the server's decides what is written. `storing` is null for Posit Telemetry, which keeps everything it receives.
 */
function rawDatasets(catalog, product, host, src, agent, storing) {
  const latest = catalog.versions.at(-1);
  const bundle = `Chronicle ${agent.version}, bundled with ${PRODUCTS[product].short} ${host.release}`;
  return Object.entries(catalog.datasets)
    .filter(([name, d]) => d.product === product && (latest.datasets.includes(name) || storing?.datasets.includes(name)))
    .map(([name, d]) => {
      const base = { name, source: d.source, event: d.event, since: d.since };
      if (!src[d.source].on) return { ...base, status: "off", why: src[d.source].why };
      if (d.source === "api" && !agent.api.includes(name)) {
        return { ...base, status: "version", why: `The agent does not scrape it (${bundle}).` };
      }
      const needs = EVENT_PRODUCT_SINCE[d.event];
      if (needs && !(needs.since && compare(host.release, needs.since) >= 0)) {
        const why = needs.why ?? `${PRODUCTS[product].short} sends ${d.event} from ${needs.since}; this host runs ${host.release}.`;
        const alsoServer = storing && !storing.datasets.includes(name) ? ` The server would also need Chronicle ${d.since}; it runs ${storing.version}.` : "";
        return { ...base, status: "product", why: why + alsoServer };
      }
      if (storing && !storing.datasets.includes(name)) {
        const later = age(catalog, d.since) > age(catalog, storing.version);
        return { ...base, status: "version", why: later ? `The agent sends it, but the server stores it only from Chronicle ${d.since}; it runs ${storing.version}.` : `Chronicle ${storing.version} no longer stores it.` };
      }
      return { ...base, status: "expected" };
    });
}

function curatedDatasets(catalog, product, raw, storing) {
  const status = new Map(raw.map((d) => [d.name, d]));
  const mine = (name) => name.startsWith(`${PRODUCTS[product].curated}/`);
  const latest = catalog.versions.at(-1).curated;
  const written = Object.entries(storing.curated).filter(([name]) => mine(name)).map(([name, inputs]) => {
    const [required, ...optional] = inputs.map((i) => status.get(i) ?? { name: i, status: "version" });
    if (required.status !== "expected") return { name, inputs, status: "missing", why: `Needs ${required.name}. ${required.why ?? ""}`.trim() };
    const gaps = optional.filter((o) => o.status !== "expected");
    return gaps.length
      ? { name, inputs, status: "partial", why: `Written without ${gaps.map((g) => g.name).join(", ")}.` }
      : { name, inputs, status: "expected" };
  });
  // Datasets a later release writes, so an older server shows what it is missing.
  const later = Object.entries(latest).filter(([name]) => mine(name) && !(name in storing.curated)).map(([name, inputs]) => {
    const since = catalog.versions.find((v) => name in v.curated && age(catalog, v.version) > age(catalog, storing.version));
    const product = status.get(inputs[0])?.status === "product" ? ` ${status.get(inputs[0]).why.split(" The server would")[0]}` : "";
    return { name, inputs, status: "version", why: `Written from Chronicle ${since?.version ?? "a later release"}; the server runs ${storing.version}.${product}` };
  });
  return [...written, ...later];
}

function telemetryData(catalog, hosts, server) {
  const collected = new Map(); // event or metric name -> true when some host sends it
  let logs = false;
  let metrics = false;
  for (const h of hosts) {
    logs ||= h.sources.logs.on;
    metrics ||= h.sources.prometheus.on || h.sources.prometheus.scraped || h.sources.api.on;
    for (const d of h.candidates) {
      if (d.status === "expected") collected.set(d.event ?? d.name, true);
    }
  }
  const present = new Set(hosts.map((h) => h.product));
  const tables = catalog.telemetry.tables
    .filter((t) => present.has(t.product))
    .map((t) => {
      const key = t.event ?? t.metric;
      if (!server.telemetry.tables.includes(t.name)) return { ...t, key, status: "version", description: `Posit Telemetry ${server.version} does not create this table.` };
      return { ...t, key, status: collected.has(key) ? "expected" : "missing" };
    });
  const tableStatus = new Map(tables.map((t) => [t.name, t.status]));
  const viewStatus = new Map();
  const resolve = (name, seen = new Set()) => {
    if (tableStatus.has(name)) return tableStatus.get(name);
    if (viewStatus.has(name)) return viewStatus.get(name);
    const view = catalog.telemetry.views.find((v) => v.name === name);
    if (!view || seen.has(name) || !server.telemetry.views.includes(name)) return "missing";
    seen.add(name);
    const parts = view.reads.map((r) => resolve(r, seen));
    const have = parts.filter((p) => p === "expected" || p === "partial").length;
    const status = parts.every((p) => p === "expected") ? "expected" : have ? "partial" : "missing";
    viewStatus.set(name, status);
    return status;
  };
  const views = catalog.telemetry.views.map((v) => ({ ...v, status: resolve(v.name) })).filter((v) => v.status !== "missing");
  const raw = [
    { name: "otel_logs", status: logs ? "expected" : "missing", note: "Every log event the agents send, including ones no table reads." },
    { name: "otel_metrics_gauge, otel_metrics_sum, otel_metrics_histogram", status: metrics ? "expected" : "missing", note: "Every metric the agents send, apart from the scrape_, go_, promhttp_ and pwb_http_ families they filter out." },
  ];
  return { raw, tables, views };
}

/**
 * What the Usage (Pricing) report in posit-dev/chronicle-reports gets. It reads Chronicle's Parquet files, so each of
 * its inputs is one of the datasets above; every dataset it reads is also marked `report` in place.
 */
function usageReport(catalog, hosts, telemetry) {
  const usage = catalog.reports?.usage;
  if (!usage) return null;
  if (telemetry) return { name: usage.name, files: false, inputs: [] };
  const inputs = [];
  for (const h of hosts) {
    for (const [kind, list, names] of [["curated", h.curated, usage.curated], ["daily", h.raw, usage.raw]]) {
      for (const d of list) {
        if (!names.includes(d.name)) continue;
        d.report = usage.name;
        inputs.push({ name: d.name, kind, product: h.product, status: d.status, why: d.why });
      }
    }
  }
  return { name: usage.name, files: true, inputs, ready: inputs.filter((i) => i.status === "expected" || i.status === "partial").length };
}

/** The whole evaluation: one entry per selected product host, then where the data lands. */
export function evaluate(catalog, state) {
  const ids = selected(state);
  const where = state.deployment === "file" ? serverHost(state) : null;
  const server = serverVersion(catalog, state);

  const hosts = ids.map((product) => {
    const host = state.products[product];
    const version = bundledVersion(catalog, product, host);
    const src = sources(product, host.settings, version);
    // The release that writes datasets: this host's own in Bundled, the single server's in File Based, none in Telemetry.
    const storing = state.deployment === "telemetry" ? null : server ?? version;
    const candidates = rawDatasets(catalog, product, host, src, version, storing);
    const issues = hostIssues(state, product, host, version, src);
    const broken = issues.some((i) => i.level === "error");
    const raw = broken ? candidates.map((d) => ({ ...d, status: "off", why: "Chronicle does not start on this host." })) : candidates;
    // Where this host's data lands: its own storage when it runs a server, the single server's otherwise.
    const storage = state.deployment === "telemetry" ? []
      : role(state, product) === "both" ? storageLocations(product, host.settings)
      : where === "separate" ? [STANDALONE_LOCATION] : storageLocations(where, state.products[where].settings);
    return {
      product, version, role: role(state, product), sources: src, issues, storage,
      config: generatedConfig(product, host.settings, version),
      override: localOverride(state, product, version),
      candidates: raw,
      raw: storing ? raw : [],
      curated: storing ? curatedDatasets(catalog, product, raw, storing) : [],
      storing,
    };
  });

  const report = usageReport(catalog, hosts, state.deployment === "telemetry");

  const notes = [];
  if (state.deployment === "bundled" && ids.length > 1) {
    const trees = new Set(hosts.map((h) => h.storage.join(" + ")));
    notes.push(trees.size > 1
      ? { level: "warn", text: "The hosts write to different storage locations, so each has its own daily and curated data. Point them at one shared location to merge them into one view." }
      : { level: "info", text: "The hosts share one storage location, so their daily and curated data merge into one view. Every host needs access to it." });
  }
  if (state.deployment === "file") {
    const older = hosts.filter((h) => age(catalog, h.version.version) < age(catalog, server.version));
    const newer = hosts.filter((h) => age(catalog, h.version.version) > age(catalog, server.version));
    notes.push({ level: "info", text: `Only the ${where === "separate" ? "standalone server" : `${PRODUCTS[where].short} host`} stores data, with Chronicle ${server.version}. Its release decides which datasets are written, for every product.` });
    if (older.length) notes.push({ level: "info", text: `${older.map((h) => `${PRODUCTS[h.product].short} (${h.version.version})`).join(" and ")} run${older.length > 1 ? "" : "s"} an older agent than the server. Prometheus metrics and log events pass through the agent untouched, so the server still stores them; only what the agent scrapes from the product API, and how it can be configured, follows the agent's release.` });
    if (newer.length) notes.push({ level: "warn", text: `${newer.map((h) => `${PRODUCTS[h.product].short} (${h.version.version})`).join(" and ")} run${newer.length > 1 ? "" : "s"} a newer agent than the server. The server drops what it does not know, so newer datasets are sent but not stored.` });
    notes.push({ level: "info", text: "Hosts that send to the same server need distinct host names. Nothing checks that the address is reachable: a wrong one shows up as missing data, not a failed start." });
  }
  if (state.deployment === "telemetry") {
    notes.push({ level: "info", text: `Posit Telemetry ${server.version} keeps everything the agents send in the raw tables, whatever their release. Each agent's release, fixed by its product release, only limits what it scrapes from the product API and how it can be configured.` });
    notes.push({ level: "info", text: `Posit Telemetry is installed from its own package, with ClickHouse, and listens for OTLP on port ${catalog.telemetry.otlp_port}. The agents do not queue or retry, so data sent while it is down is lost.` });
  }

  return {
    deployment: DEPLOYMENTS[state.deployment],
    hosts,
    notes,
    report,
    server: server && { version: server, where: state.deployment === "telemetry" ? "telemetry" : where,
      config: where === "separate" ? standaloneServerConfig(state, server) : null },
    telemetry: state.deployment === "telemetry" ? telemetryData(catalog, hosts, server) : null,
  };
}
