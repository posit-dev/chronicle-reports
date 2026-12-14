import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { bundledVersion, defaultState, evaluate, serverVersion } from "./chronicleModel.js";

const catalog = JSON.parse(readFileSync(new URL("./data/chronicle-catalog.json", import.meta.url)));

// Every product selected, on the release that bundles Chronicle 1.6.0.
function state(change = (s) => s) {
  const s = defaultState(catalog);
  s.products.connect.release = "2026.11.1";
  s.products.workbench.release = "2026.11.1";
  s.products.packagemanager.release = "2026.11.2";
  for (const p of Object.values(s.products)) p.selected = true;
  change(s);
  return s;
}
const host = (result, product) => result.hosts.find((h) => h.product === product);
const dataset = (list, name) => list.find((d) => d.name === name);

test("a product release fixes the Chronicle its host runs", () => {
  const s = state((x) => { x.products.connect.release = "2026.10.0"; });
  assert.equal(bundledVersion(catalog, "connect", s.products.connect).version, "1.3.0");
  assert.equal(bundledVersion(catalog, "workbench", s.products.workbench).version, "1.6.0");
});

test("bundled: every host is agent and server on its bundled Chronicle, with no override", () => {
  const r = evaluate(catalog, state());
  assert.deepEqual(r.hosts.map((h) => h.role), ["both", "both", "both"]);
  assert.ok(r.hosts.every((h) => h.override === null));
  assert.equal(r.server, null);
  assert.equal(dataset(host(r, "connect").curated, "connect/user_totals").status, "expected");
  // 1.6.0 stores no Connect heartbeat, and in Bundled nothing can change that
  assert.equal(dataset(host(r, "connect").raw, "connect_heartbeat").status, "version");
});

test("file based: a standalone server takes any release, the agents keep theirs", () => {
  const s = state((x) => { x.deployment = "file"; x.serverVersion = "1.11.2"; });
  assert.equal(serverVersion(catalog, s).version, "1.11.2");
  const r = evaluate(catalog, s);
  assert.deepEqual(r.hosts.map((h) => [h.role, h.version.version]), [["agent", "1.6.0"], ["agent", "1.6.0"], ["agent", "1.6.0"]]);
  assert.match(r.server.config, /\[Server\]\nListen = :5252/);
  // a 1.6.0 agent predates RemoteServerAddress
  assert.match(host(r, "connect").override.text, /\[Server\]\nEnabled = false\nAddress = http:\/\/chronicle-host:5252/);
});

test("file based: a newer server stores what an older agent passes through", () => {
  const r = evaluate(catalog, state((s) => { s.deployment = "file"; s.serverVersion = "1.11.2"; }));
  assert.equal(dataset(host(r, "connect").raw, "connect_heartbeat").status, "expected");
  assert.equal(dataset(host(r, "connect").curated, "connect/heartbeats").status, "expected");
  assert.equal(dataset(host(r, "connect").raw, "connect_content_published").status, "expected");
});

test("file based: an older server drops what it does not know", () => {
  const r = evaluate(catalog, state((s) => { s.deployment = "file"; s.serverVersion = "1.3.0"; }));
  assert.equal(dataset(host(r, "connect").raw, "connect_user_logins").status, "version");
  assert.ok(r.notes.some((n) => n.level === "warn" && /newer agent/.test(n.text)));
});

test("file based: a server on a product host runs that product's bundled Chronicle", () => {
  const s = state((x) => { x.deployment = "file"; x.serverHost = "workbench"; x.serverVersion = "1.11.2"; });
  assert.equal(serverVersion(catalog, s).version, "1.6.0");
  const r = evaluate(catalog, s);
  assert.equal(host(r, "workbench").role, "both");
  assert.match(host(r, "workbench").override.text, /\[HTTP\]\nListen = :5252/);
  assert.equal(r.server.config, null);
});

test("Workbench without admin API tokens loses users and the datasets built on them", () => {
  const r = evaluate(catalog, state((s) => { s.products.workbench.settings.api = false; }));
  const wb = host(r, "workbench");
  assert.equal(dataset(wb.raw, "pwb_users").status, "off");
  assert.equal(dataset(wb.curated, "workbench/user_list").status, "missing");
  assert.equal(dataset(wb.curated, "workbench/session_duration").status, "expected");
});

test("Connect with no storage backend does not start Chronicle", () => {
  const r = evaluate(catalog, state((s) => { s.deployment = "telemetry"; s.products.connect.settings.local = false; }));
  assert.ok(host(r, "connect").issues.some((i) => i.level === "error"));
  assert.equal(dataset(r.telemetry.tables, "connect_content_hits").status, "missing");
});

test("telemetry: tables follow the sources, and Package Manager only fills the raw tables", () => {
  const r = evaluate(catalog, state((s) => { s.deployment = "telemetry"; s.products.connect.settings.logs = false; }));
  assert.ok(r.server.version.telemetry);
  assert.equal(dataset(r.telemetry.tables, "connect_content_hits").status, "missing");
  assert.equal(dataset(r.telemetry.tables, "connect_contents").status, "expected");
  assert.equal(dataset(r.telemetry.tables, "workbench_sessions").status, "expected");
  assert.equal(dataset(r.telemetry.views, "monthly_active_users").status, "partial");
  assert.ok(!r.telemetry.tables.some((t) => t.product === "packagemanager"));
  assert.deepEqual(host(r, "packagemanager").curated, []);
});

test("a heartbeat needs a product release that sends it, whatever the server stores", () => {
  const r = evaluate(catalog, state((s) => { s.deployment = "file"; s.serverVersion = "1.11.2"; s.products.connect.release = "2026.09.0"; }));
  assert.equal(dataset(host(r, "connect").raw, "connect_heartbeat").status, "product");
  // no Workbench or Package Manager release sends one yet
  assert.equal(dataset(host(r, "workbench").raw, "pwb_heartbeat").status, "product");
  assert.equal(dataset(host(r, "workbench").curated, "workbench/heartbeats").status, "missing");
  assert.equal(dataset(host(r, "packagemanager").raw, "ppm_heartbeat").status, "product");
  assert.equal(dataset(host(r, "packagemanager").curated, "package_manager/heartbeats").status, "missing");
});

test("the Usage (Pricing) report's inputs follow the datasets", () => {
  // Bundled on 1.6.0: no heartbeats are stored, so the report's servers chart has no data
  const bundled = evaluate(catalog, state()).report;
  assert.equal(bundled.inputs.find((i) => i.name === "connect/heartbeats").status, "version");
  assert.equal(bundled.inputs.find((i) => i.name === "connect_contents").status, "expected");
  assert.ok(bundled.ready < bundled.inputs.length);
  // a newer standalone server stores them
  const file = evaluate(catalog, state((s) => { s.deployment = "file"; s.serverVersion = "1.11.2"; }));
  assert.equal(file.report.inputs.find((i) => i.name === "connect/heartbeats").status, "expected");
  // but Workbench itself sends no heartbeat yet, so that input stays empty on any Chronicle
  assert.equal(file.report.inputs.find((i) => i.name === "workbench/heartbeats").status, "missing");
  assert.equal(file.report.ready, file.report.inputs.length - 1);
  assert.equal(dataset(host(file, "connect").curated, "connect/heartbeats").report, "Usage (Pricing)");
  // Posit Telemetry writes no Parquet files for the report to read
  assert.equal(evaluate(catalog, state((s) => { s.deployment = "telemetry"; })).report.files, false);
});

test("where the data lands follows each product's storage settings", () => {
  const r = evaluate(catalog, state((s) => {
    s.products.connect.settings.location = "/mnt/chronicle";
    Object.assign(s.products.workbench.settings, { s3: true, s3Bucket: "team-data", s3Prefix: "chronicle" });
    Object.assign(s.products.packagemanager.settings, { s3: true, s3Bucket: "team-data" });
  }));
  assert.deepEqual(host(r, "connect").storage, ["/mnt/chronicle"]);
  assert.deepEqual(host(r, "workbench").storage, ["s3://team-data/chronicle"]); // S3 replaces local
  assert.deepEqual(host(r, "packagemanager").storage, ["/var/lib/posit-chronicle/data", "s3://team-data"]); // S3 is added
  // an agent-only host's data lands in the server host's storage, not its own
  const file = evaluate(catalog, state((s) => { s.deployment = "file"; s.serverHost = "connect"; s.products.connect.settings.location = "/mnt/chronicle"; }));
  assert.deepEqual(host(file, "workbench").storage, ["/mnt/chronicle"]);
  assert.deepEqual(evaluate(catalog, state((s) => { s.deployment = "telemetry"; })).hosts[0].storage, []);
});
