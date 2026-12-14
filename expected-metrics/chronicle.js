// The Chronicle walkthrough page: products, deployment and settings on the left, the expected data on the right.
import { DEPLOYMENTS, PRODUCTS, bundledVersion, defaultState, evaluate, releases, role, serverHost, serverVersion } from "./chronicleModel.js";

const catalog = await (await fetch("data/chronicle-catalog.json")).json();
const $ = (id) => document.getElementById(id);
const esc = (s) => String(s).replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c]);

let state = defaultState(catalog);
let tab = "connect";

// The scenario lives in the URL hash, so a link reproduces it.
function load() {
  try {
    const saved = JSON.parse(decodeURIComponent(location.hash.slice(1)));
    const fresh = defaultState(catalog);
    for (const id of Object.keys(PRODUCTS)) {
      fresh.products[id] = { ...fresh.products[id], ...saved.products?.[id], settings: { ...fresh.products[id].settings, ...saved.products?.[id]?.settings } };
    }
    state = { ...fresh, ...saved, products: fresh.products };
  } catch {
    state = defaultState(catalog);
  }
}
const save = () => history.replaceState(null, "", `#${encodeURIComponent(JSON.stringify(state))}`);

const selectedIds = () => Object.keys(PRODUCTS).filter((id) => state.products[id].selected);
const option = (value, label, current) => `<option value="${esc(value)}"${value === current ? " selected" : ""}>${esc(label)}</option>`;

// A product launches the Chronicle it ships with, so choosing the release is choosing the agent.
function renderProducts() {
  $("products").innerHTML = Object.entries(PRODUCTS).map(([id, p]) => {
    const host = state.products[id];
    const bundled = catalog.bundled[id] ?? [];
    const version = bundledVersion(catalog, id, host);
    return `<div class="card product${host.selected ? " on" : ""}">
      <label class="pick"><input type="checkbox" data-product="${id}" data-field="selected"${host.selected ? " checked" : ""}>
        <span class="name">${esc(p.name)}</span></label>
      ${host.selected ? `<div class="row">
        <label>Release<select data-product="${id}" data-field="release">${bundled.map((b) => option(b.release, b.release, host.release)).join("")}</select></label>
      </div>
      <p class="bundle">Bundles Chronicle <b>${esc(version.version)}</b><small>built ${esc(version.date)}</small></p>` : ""}
    </div>`;
  }).join("");
}

function renderDeployment() {
  const ids = selectedIds();
  let extra = "";
  const cards = Object.entries(DEPLOYMENTS).map(([id, d]) => {
    const on = state.deployment === id;
    const server = on ? serverVersion(catalog, state) : null;
    if (on && id === "file") {
      const where = serverHost(state);
      const fixed = where !== "separate";
      extra = `<div class="row">
        <label>Server runs on<select data-top="serverHost">
          ${option("separate", "Its own host", where)}${ids.map((p) => option(p, `The ${PRODUCTS[p].short} host`, where)).join("")}</select></label>
        <label>Server's Chronicle<select data-top="serverVersion"${fixed ? " disabled" : ""}>
          ${fixed ? option(server.version, `${server.version} (bundled)`, server.version) : releases(catalog).map((v) => option(v.version, v.version, server.version)).join("")}</select></label>
        <label>Address the other hosts send to<input type="text" data-top="serverAddress" value="${esc(state.serverAddress)}" spellcheck="false"></label>
      </div>
      <p class="hint">${fixed ? `A server on a product host runs the Chronicle that product bundles.` : `Only the server's release is yours to choose. Each agent stays on the Chronicle its product bundles.`}</p>`;
    }
    if (on && id === "telemetry") {
      extra = `<div class="row">
        <label>Posit Telemetry release<select data-top="telemetryVersion">${releases(catalog).filter((v) => v.telemetry).map((v) => option(v.version, v.version, server.version)).join("")}</select></label>
        <label>Posit Telemetry address<input type="text" data-top="telemetryAddress" value="${esc(state.telemetryAddress)}" spellcheck="false"></label>
      </div>
      <p class="hint">Only Posit Telemetry's release is yours to choose. Each agent stays on the Chronicle its product bundles.</p>`;
    }
    return `<div class="card deploy${on ? " on" : ""}">
      <label class="pick"><input type="radio" name="deployment" value="${id}"${on ? " checked" : ""}>
        <span class="name">${esc(d.name)}</span><span class="tag">${d.family}</span></label>
      <p class="hint">${esc(d.summary)}</p>
    </div>`;
  }).join("");
  // The chosen deployment's own questions sit below the three choices, so the choices stay the same size.
  $("deployment").innerHTML = `<div class="cards">${cards}</div>${extra ? `<div class="card on options">${extra}</div>` : ""}`;
}

function control(product, setting, value) {
  const attrs = `data-product="${product}" data-setting="${setting.id}"`;
  if (setting.type === "bool") return `<input type="checkbox" ${attrs}${value ? " checked" : ""}>`;
  if (setting.type === "choice") return `<select ${attrs}>${setting.choices.map((c) => option(c, c || "Chronicle's default", value)).join("")}</select>`;
  return `<input type="${setting.type === "number" ? "number" : "text"}" ${attrs} value="${esc(value)}" spellcheck="false">`;
}

function renderSettings() {
  const ids = selectedIds();
  if (!ids.length) {
    $("settings").innerHTML = `<p class="hint">Select a product first.</p>`;
    return;
  }
  const result = evaluate(catalog, state);
  const tabs = [...ids, ...(result.server?.config ? ["server"] : [])];
  if (!tabs.includes(tab)) tab = tabs[0];
  const tabBar = `<div class="tabs" role="tablist">${tabs.map((id) => `<button type="button" role="tab" aria-selected="${id === tab}" data-tab="${id}">${esc(id === "server" ? "Chronicle server" : PRODUCTS[id].short)}</button>`).join("")}</div>`;
  if (tab === "server") {
    $("settings").innerHTML = `${tabBar}<div class="card on">
      <p class="hint">The standalone server belongs to no product, so you write its configuration yourself. It runs Chronicle ${esc(result.server.version.version)}, stores what the product hosts send, and collects nothing.</p>
      <div id="files"></div></div>`;
    renderFiles(result);
    return;
  }
  const p = PRODUCTS[tab];
  const s = state.products[tab].settings;
  const agentOnly = role(state, tab) === "agent";
  $("settings").innerHTML = `${tabBar}
    <div class="card on">
      <p class="hint">Settings in <code>${esc(p.file)}</code>. ${agentOnly ? "This host runs only the agent, so its storage settings are not used." : ""}</p>
      <div class="split"><div class="fields">${p.settings.filter((f) => !f.when || f.when(s)).map((f) => `
        <label class="field${f.type === "bool" ? " check" : ""}">
          <span><code>${esc(f.key)}</code><small>${esc(f.label)}</small></span>${control(tab, f, s[f.id])}
        </label>`).join("")}</div>
      <div id="files"></div></div>
    </div>`;
  renderFiles(result);
}

// The two configuration files of the product whose tab is open.
function renderFiles(result = evaluate(catalog, state)) {
  if (!$("files")) return;
  if (tab === "server") {
    $("files").innerHTML = result.server?.config ? `<h3>Server configuration</h3><pre>${esc(result.server.config)}</pre>` : "";
    return;
  }
  const host = result.hosts.find((h) => h.product === tab);
  if (!host) return;
  $("files").innerHTML = `
    <h3>What ${esc(PRODUCTS[tab].short)} generates for its bundled Chronicle ${esc(host.version.version)}</h3>
    <pre>${esc(host.config)}</pre>
    <p class="hint">Addresses and secrets are placeholders. Products still write their own section name; Chronicle reads it as <code>[Product]</code>.</p>
    ${host.override ? `<h3>What you add in <code>chronicle-local.gcfg</code></h3><pre class="add">${esc(host.override.text)}</pre>
      <p class="hint">No product has its own setting for the deployment yet, so it goes in the local override file beside the generated one.</p>` : ""}`;
}

const STATUS = {
  expected: ["Collected", "yes"],
  partial: ["Partial", "part"],
  missing: ["Missing", "no"],
  off: ["Not collected", "no"],
  version: ["Needs a newer Chronicle", "no"],
  product: ["Needs a newer product", "no"],
};
const badge = (status) => `<span class="status ${STATUS[status][1]}">${STATUS[status][0]}</span>`;
const SOURCE = { prometheus: "Prometheus metrics", api: "Product API", logs: "Log events" };

function rows(list, describe) {
  return `<table><tbody>${list.map((d) => `<tr class="${STATUS[d.status][1]}">
    <th scope="row"><code>${esc(d.name)}</code>${d.report ? `<span class="used">${esc(d.report)} report</span>` : ""}</th><td>${describe(d)}</td><td>${badge(d.status)}</td></tr>`).join("")}</tbody></table>`;
}
const count = (list) => `${list.filter((d) => d.status === "expected" || d.status === "partial").length} of ${list.length}`;
const group = (title, list, describe, open = false) => (list.length ? `<details${open ? " open" : ""}>
  <summary><span>${esc(title)}</span><span class="count">${count(list)}</span></summary>${rows(list, describe)}</details>` : "");

// A line arrow drawn in the current colour, in place of an arrow character.
const ARROW = `<svg class="arrow" viewBox="0 0 24 24" width="24" height="24" aria-hidden="true" focusable="false"><path d="M4 12h15m-6-6 6 6-6 6" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/></svg>`;

// Who sends to whom, and the storage location the data ends up in, from the settings in step 3.
function topology(result) {
  const v = result.server?.version.version;
  const places = (h) => (h.storage.length ? h.storage.map((p) => `<code>${esc(p)}</code>`).join(" and ") : "nowhere, because no storage is enabled");
  const to = (h) => {
    if (state.deployment === "telemetry") return `Posit Telemetry ${esc(v)} at <code>${esc(state.telemetryAddress)}</code>, which stores in ClickHouse, database <code>telemetry</code>`;
    if (h.role === "both") return `its own Chronicle server, which writes to ${places(h)}`;
    const server = result.server.where === "separate" ? `standalone Chronicle server ${esc(v)}` : `Chronicle server ${esc(v)} on the ${esc(PRODUCTS[result.server.where].short)} host`;
    return `${server} at <code>${esc(state.serverAddress)}</code>, which writes to ${places(h)}`;
  };
  return `<ol class="flow">${result.hosts.map((h) => `<li>
    <span class="box">${esc(PRODUCTS[h.product].short)} ${esc(state.products[h.product].release)}<small>${h.role === "both" ? "agent + server" : "agent only"} · Chronicle ${esc(h.version.version)}</small></span>
    ${ARROW}<span class="to">${to(h)}</span></li>`).join("")}</ol>`;
}

function hostBlock(h) {
  const errors = h.issues.filter((i) => i.level === "error");
  const others = h.issues.filter((i) => i.level !== "error");
  const from = (d) => `${SOURCE[d.source]}${d.event ? ` · <code>${esc(d.event)}</code>` : ""}${d.why ? `<small>${esc(d.why)}</small>` : ""}`;
  const built = (d) => `from ${d.inputs.map((i) => `<code>${esc(i)}</code>`).join(", ")}${d.why ? `<small>${esc(d.why)}</small>` : ""}`;
  return `<article class="host">
    <h3>${esc(PRODUCTS[h.product].name)}</h3>
    ${errors.map((i) => `<p class="alert">${esc(i.text)}</p>`).join("")}
    <ul class="sources">${Object.entries(h.sources).map(([k, v]) => `<li class="${v.on ? "yes" : "no"}">
      <span class="status ${v.on ? "yes" : "no"}">${v.on ? "On" : "Off"}</span><b>${SOURCE[k]}</b>${v.why ? `<small>${esc(v.why)}</small>` : ""}</li>`).join("")}</ul>
    ${h.storage.length && h.raw.length ? `<p class="where">Curated datasets are under <code>${esc(h.storage[0])}/curated/v2/${esc(PRODUCTS[h.product].curated)}/</code> and daily raw datasets under <code>${esc(h.storage[0])}/daily/v2/</code>${h.storage.length > 1 ? `, and the same under <code>${esc(h.storage.slice(1).join(", "))}</code>` : ""}.</p>` : ""}
    ${group("Curated datasets, ready for reports", h.curated, built, true)}
    ${group("Raw datasets", h.raw, from)}
    ${others.length ? `<ul class="notes">${others.map((i) => `<li class="${i.level}">${esc(i.text)}</li>`).join("")}</ul>` : ""}
  </article>`;
}

// The first sentence of a schema comment; the rest is detail for someone reading the migration.
const lead = (text = "") => text.match(/^.*?[.:](?=\s|$)/)?.[0].replace(/:$/, ".") ?? text;

// What the Usage (Pricing) report can show, from the datasets it reads.
function reportBlock(r) {
  if (!r) return "";
  if (!r.files) {
    return `<article class="host report"><h3>${esc(r.name)} report</h3>
      <p>The report reads Chronicle's Parquet files, which this deployment does not write. The same pricing metrics are in the ClickHouse reporting views below.</p></article>`;
  }
  if (!r.inputs.length) return "";
  const all = r.ready === r.inputs.length;
  return `<article class="host report"><h3>${esc(r.name)} report<span class="count">${r.ready} of ${r.inputs.length} inputs</span></h3>
    <p>${all ? "Every dataset the report reads for these products is collected." : "The report runs, but the parts fed by the datasets marked below stay empty."}</p>
    ${rows(r.inputs, (i) => `${esc(PRODUCTS[i.product].short)} · ${i.kind} dataset${i.why ? `<small>${esc(i.why)}</small>` : ""}`)}</article>`;
}

function telemetryBlock(t) {
  const reads = (v) => `${esc(lead(v.description))}<small>reads ${v.reads.map((r) => `<code>${esc(r)}</code>`).join(", ")}</small>`;
  const table = (x) => `${x.event ? `log event <code>${esc(x.event)}</code>` : `metric <code>${esc(x.metric)}</code>`}${x.description ? `<small>${esc(lead(x.description))}</small>` : ""}`;
  return `<article class="host">
    <h3>ClickHouse, database <code>telemetry</code></h3>
    ${group("Reporting views", t.views, reads, true)}
    ${group("Tables filled from product data", t.tables, table, true)}
    ${group("Raw OpenTelemetry tables", t.raw, (x) => esc(x.note), true)}
  </article>`;
}

function renderResults(result = evaluate(catalog, state)) {
  if (!result.hosts.length) {
    $("results").innerHTML = `<p class="hint">Select at least one product to see what Chronicle collects.</p>`;
    return;
  }
  $("results").innerHTML = `
    <div class="summary"><p class="eyebrow">${result.deployment.family} · ${esc(result.deployment.name)}</p>${topology(result)}</div>
    <ul class="notes">${result.notes.map((n) => `<li class="${n.level}">${esc(n.text)}</li>`).join("")}</ul>
    ${reportBlock(result.report)}
    ${result.telemetry ? telemetryBlock(result.telemetry) : ""}
    ${result.hosts.map(hostBlock).join("")}`;
}

// Steps appear one at a time: each Continue button reveals the next step and then goes away. Earlier steps stay
// editable, and the steps below them follow along.
function renderSteps() {
  for (const n of [1, 2, 3, 4]) $(`step${n}`).hidden = n > state.step;
  for (const b of document.querySelectorAll("[data-next]")) {
    b.parentElement.hidden = Number(b.dataset.next) <= state.step;
    b.disabled = !selectedIds().length;
  }
  $("need-product").hidden = selectedIds().length > 0;
}

function renderAll() {
  renderProducts();
  renderDeployment();
  renderSettings();
  renderResults();
  renderSteps();
  save();
}

// Typing updates the files and the results in place, so the field keeps focus. Everything else redraws the form.
function onEdit(ev) {
  const el = ev.target;
  const typing = el.matches("input[type=text], input[type=number]");
  if (ev.type === "input" && !typing) return;
  if (ev.type === "change" && typing) return;
  const value = el.type === "checkbox" ? el.checked : el.value;
  if (el.dataset.setting) state.products[el.dataset.product].settings[el.dataset.setting] = value;
  else if (el.dataset.field) {
    state.products[el.dataset.product][el.dataset.field] = value;
  } else if (el.dataset.top) state[el.dataset.top] = value;
  else if (el.name === "deployment") state.deployment = value;
  else return;
  if (typing) {
    const result = evaluate(catalog, state);
    renderFiles(result);
    renderResults(result);
    save();
  } else renderAll();
}

document.addEventListener("input", onEdit);
document.addEventListener("change", onEdit);
document.addEventListener("click", (ev) => {
  const t = ev.target.closest("[data-tab]");
  if (t) { tab = t.dataset.tab; renderSettings(); }
  const next = ev.target.closest("[data-next]");
  if (next) {
    state.step = Number(next.dataset.next);
    renderAll();
    const section = $(`step${state.step}`);
    section.scrollIntoView({ behavior: matchMedia("(prefers-reduced-motion: reduce)").matches ? "auto" : "smooth", block: "start" });
    section.querySelector("h2").focus();
  }
});
$("reset").addEventListener("click", () => { state = defaultState(catalog); renderAll(); });

$("source").innerHTML = `Built from <code>${esc(catalog.source.repo)}</code> at <code>${esc(catalog.source.commit)}</code>: ${catalog.versions.length} Chronicle releases, ${Object.keys(catalog.datasets).length} datasets. Report inputs come from <code>posit-dev/chronicle-reports</code> at <code>${esc(catalog.reports?.usage?.commit ?? "unknown")}</code>. Bundled versions come from Chronicle's <code>internal-docs/bundled-versions.md</code>. Product settings follow each product's main branch. Nothing here reads a running instance.`;
if (location.hash.length > 1) load();
renderAll();
