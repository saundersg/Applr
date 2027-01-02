// The review page. Reads everything from /api/data and writes only through
// POST /api/decide, which checks each move before recording it.
"use strict";

const STATUS_KEY = { "Agent approved": "you", "Rejected": "rejected", "Unreviewed": "agent", "Human approved": "approved" };
const STATUS_LABEL = { you: "your turn", rejected: "sent back", agent: "agent queue", approved: "approved" };
const GROUP_ORDER = ["you", "rejected", "agent", "approved"];
const VIEW_KIND = { image: "image", text: "text diff", states: "states + live" };
const QUICK_NOTES = ["Labels clipped", "Spacing too tight", "Line doesn't match the expected behaviour",
  "Wording unclear", "Legend wrong", "Agent note doesn't match what I see"];
const PAGES = ["overview", "wording", "situations", "health", "principles", "structure"];

const arr = x => x == null ? [] : Array.isArray(x) ? x : [x];
const esc = s => String(s ?? "").replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c]);

let DATA = null, OUT = {}, CASES = {}, GUIDE = {};
const forms = {};
const ui = { view: "case", sel: null, collapsed: false, compare: "swipe", filter: "", rejecting: false, draft: "", detail: { console: true }, whyOpen: false,
  open: { you: true, rejected: true, agent: true, approved: false }, sessionTotal: null, done: 0, skipped: store.get("applr.skipped", []), error: null, busy: false };

const key = o => STATUS_KEY[o.status] || "agent";
// Every output but wording, which has its own page, in the overview's order: by
// group, then case file (most outputs first, which also leaves names wider than
// their tiles at the end of a row; ties by name), then as the file declares them.
let ORDER = [];
const ids = () => ORDER;
const groupOf = id => CASES[OUT[id].case]?.group || "No group";
function overviewOrder() {
  const shown = Object.keys(OUT).filter(id => OUT[id].inbox !== false).sort();
  const groups = [...new Set([...arr(DATA.case_groups), ...shown.map(groupOf)])];
  const size = {}, place = {};
  shown.forEach(id => size[OUT[id].case] = (size[OUT[id].case] || 0) + 1);
  arr(DATA.cases).forEach(c => Object.keys(c.outputs || {}).forEach((name, i) => place[`${c.name}/${name}`] = i));
  const last = shown.length + Object.keys(place).length;  // for an output its file no longer declares
  return shown.sort((a, b) => {
    const x = OUT[a].case, y = OUT[b].case;
    return groups.indexOf(groupOf(a)) - groups.indexOf(groupOf(b)) || size[y] - size[x]
      || shortName(x).localeCompare(shortName(y)) || x.localeCompare(y) || (place[a] ?? last) - (place[b] ?? last);
  });
}
// Skipped outputs wait at the end, in the order they were skipped.
const yourQueue = () => {
  const q = ids().filter(id => key(OUT[id]) === "you");
  return [...q.filter(id => !ui.skipped.includes(id)), ...ui.skipped.filter(id => q.includes(id))];
};
// Where to go from `id`: on down the order, then back to the top, and to skipped
// outputs only when nothing else is left.
const nextFrom = id => {
  const q = yourQueue().filter(x => x !== id), fresh = q.filter(x => !ui.skipped.includes(x));
  return fresh.find(x => ORDER.indexOf(x) > ORDER.indexOf(id)) ?? fresh[0] ?? q[0];
};
const caseOf = o => CASES[o.case] || { name: o.case };
const pill = s => `<span class="pill s-${s}">${STATUS_LABEL[s]}</span>`;

async function load() {
  const r = await fetch("/api/data", { cache: "no-store" });
  DATA = await r.json();
  OUT = {}; CASES = {};
  arr(DATA.outputs).forEach(o => OUT[o.id] = o);
  arr(DATA.cases).forEach(c => CASES[c.name] = c);
  ORDER = overviewOrder();
  if (ui.sessionTotal === null) ui.sessionTotal = yourQueue().length;
}

async function loadGuide() {
  const html = await (await fetch("/page/guide.html", { cache: "no-store" })).text();
  const doc = new DOMParser().parseFromString(html, "text/html");
  doc.querySelectorAll("template[id]").forEach(t => GUIDE[t.id] = t.innerHTML);
}

async function loadForm(id) {
  if (forms[id]) return forms[id];
  const r = await fetch("/api/form?id=" + encodeURIComponent(id), { cache: "no-store" });
  forms[id] = r.ok ? await r.json() : { error: (await r.json()).error };
  return forms[id];
}

// ---- URL: ?output=<id>, ?case=<case> or ?view=<page> ----
// Each page visited is a browser history entry holding { view, sel, depth,
// scroll }; depth counts the entries behind it that Back can return to.
function readUrl() {
  const p = new URLSearchParams(location.search);
  const view = p.get("view"), output = p.get("output"), cs = p.get("case");
  ui.sel = yourQueue()[0] || null;
  ui.view = "overview";
  if (PAGES.includes(view)) { ui.view = view; return; }
  const linked = (output && OUT[output] && output) || (cs && firstOutputOf(cs));
  if (linked) { ui.view = "case"; ui.sel = linked; }
}
function syncUrl() {
  const u = new URL(location); u.search = "";
  if (ui.view !== "case") u.searchParams.set("view", ui.view);
  else if (ui.sel) u.searchParams.set("output", ui.sel);
  const now = history.state, depth = now?.depth || 0;
  const moved = now && (now.view !== ui.view || (ui.view === "case" && now.sel !== ui.sel));
  if (moved) history.replaceState({ ...now, scroll: document.querySelector("main")?.scrollTop || 0 }, "");
  history[moved ? "pushState" : "replaceState"]({ view: ui.view, sel: ui.sel, depth: moved ? depth + 1 : depth }, "", u);
}
function go(view, sel) {
  if (sel !== undefined && sel !== ui.sel) ui.whyOpen = false;
  ui.view = view; if (sel !== undefined) ui.sel = sel;
  ui.rejecting = false; ui.draft = ""; ui.error = null;
  syncUrl(); render();
  document.querySelector("main")?.scrollTo(0, 0);
}
window.addEventListener("popstate", e => {
  if (!DATA) return;
  if (e.state) { ui.view = e.state.view; ui.sel = e.state.sel; } else readUrl();
  ui.whyOpen = false; ui.rejecting = false; ui.draft = ""; ui.error = null;
  render();
  document.querySelector("main").scrollTop = e.state?.scroll || 0;
});
const firstOutputOf = cs => ids().find(id => OUT[id].case === cs);

const wordingLeft = () => arr(DATA.wording?.sites).filter(r => r.mark !== "ok").length;

// ---- sidebar ----
function sidebar() {
  const q = yourQueue().length;
  if (ui.collapsed) return `<aside><div class="rail">
      <button title="Expand sidebar ( [ )" data-act="toggle">☰</button>
      <button title="Your queue" data-act="case" class="${ui.view === "case" ? "on" : ""}">✓${q ? `<span class="badge">${q}</span>` : ""}</button>
      <button title="Suite overview (o)" data-go="overview" class="${ui.view === "overview" ? "on" : ""}">▦</button>
      <button title="Wording" data-go="wording" class="${ui.view === "wording" ? "on" : ""}">✎</button>
      <button title="Numeric tests" data-go="situations" class="${ui.view === "situations" ? "on" : ""}">≡</button>
      <button title="Suite health" data-go="health" class="${ui.view === "health" ? "on" : ""}">♥</button>
      <button title="Guide" data-go="principles" class="rail-foot ${ui.view === "principles" || ui.view === "structure" ? "on" : ""}">?</button></div></aside>`;
  const f = ui.filter.toLowerCase();
  const shown = ids().filter(id => id.toLowerCase().includes(f) || OUT[id].type.toLowerCase().includes(f));
  const groups = GROUP_ORDER.map(g => {
    const gi = g === "you" ? yourQueue().filter(id => shown.includes(id)) : shown.filter(id => key(OUT[id]) === g);
    if (!gi.length) return "";
    const open = ui.open[g] || ui.filter;
    return `<div class="group-h" data-group="${g}"><span>${STATUS_LABEL[g]} (${gi.length})</span><span>${open ? "−" : "+"}</span></div>` +
      (open ? gi.map(id => `<div class="item ${ui.view === "case" && id === ui.sel ? "sel" : ""}" data-pick="${esc(id)}" title="${esc(id)}"><span>${esc(titleOf(OUT[id]))}</span>
        <span class="tag">${OUT[id].rejection_note ? "✎ " : ""}${esc(VIEW_KIND[OUT[id].view] || OUT[id].view)}</span></div>`).join("") : "");
  }).join("");
  const nav = (v, label, k) => `<div class="nav ${ui.view === v ? "sel" : ""}" data-go="${v}"><span>${label}</span>${k ? `<kbd>${k}</kbd>` : ""}</div>`;
  return `<aside><div class="side-top"><b>Applr review</b><button class="ghost" title="Collapse sidebar ( [ )" data-act="toggle">«</button></div>
    <div class="side-body">
      ${nav("overview", "▦ Suite overview", "o")}
      ${nav("wording", `✎ Wording${wordingLeft() ? ` <span class="pill s-you">${wordingLeft()} to tick</span>` : ""}`)}
      ${nav("situations", "≡ Numeric tests")}
      ${nav("health", "♥ Suite health")}
      <div style="margin:10px 0 0"><input type="search" id="find" placeholder="Find an output…" value="${esc(ui.filter)}"></div>
      ${groups || `<p class="muted small">No judged outputs${ui.filter ? " match" : " yet: run <code>suite.R run all</code>"}.</p>`}
      <p class="muted small" style="margin-top:16px"><kbd>j</kbd>/<kbd>k</kbd> next/prev in your queue · <kbd>a</kbd> approve · <kbd>r</kbd> send back with note · <kbd>s</kbd> swipe/side by side · <kbd>o</kbd> overview · <kbd>[</kbd> sidebar</p>
    </div>
    <div class="side-foot"><div class="nav-h">Guide</div>${nav("principles", "Principles")}${nav("structure", "Structure")}</div></aside>`;
}

// ---- case detail ----
function stateView(url, alt) {
  if (!url) return `<div class="noview">No picture in this folder. Pictures are drawn while an output is Unreviewed; to draw this one, run <code>suite.R draw &lt;case&gt;</code>.</div>`;
  return /\.html?$/i.test(url) ? `<iframe class="state-frame" src="${esc(url)}" title="${esc(alt)}"></iframe>` : `<img src="${esc(url)}" alt="${esc(alt)}">`;
}

function compareToggle() {
  return `<div class="actions"><h4 style="margin:0">Compare with last approved</h4>
    <button class="${ui.compare === "swipe" ? "on" : ""}" data-compare="swipe">Swipe</button>
    <button class="${ui.compare === "pair" ? "on" : ""}" data-compare="pair">Side by side</button><kbd>s</kbd></div>`;
}

function imageView(o) {
  const s = arr(o.states)[0] || {};
  const canCompare = s.approved_url && s.url && key(o) !== "approved" && !/\.html?$/i.test(s.url);
  if (!canCompare) {
    return `${s.approved_url || key(o) === "approved" ? "" : `<p class="muted small">No approved render to compare with yet: this output has never been Human approved.</p>`}
      <div style="max-width:900px">${stateView(s.url, s.name)}</div>`;
  }
  return compareToggle() + (ui.compare === "swipe"
    ? `<div class="swipe" data-swipe><img src="${esc(s.approved_url)}" alt="approved"><div class="newer" style="clip-path: inset(0 0 0 50%)"><img src="${esc(s.url)}" alt="new"></div>
        <div class="bar" style="left:50%"></div><span class="lbl" style="left:6px">approved</span><span class="lbl" style="right:6px">new</span></div>`
    : `<div class="pair"><div><h4>Approved</h4><img src="${esc(s.approved_url)}" alt="approved"></div><div><h4>New</h4><img src="${esc(s.url)}" alt="new"></div></div>`);
}

function statesView(o) {
  const states = arr(o.states);
  const anyApproved = states.some(s => s.approved_url) && key(o) !== "approved";
  const grid = which => `<div class="states">${states.map(s => `<div><h4>${which === "approved" ? "approved: " : "state: "}${esc(s.name)}</h4>
      ${stateView(which === "approved" ? s.approved_url : s.url, s.name)}</div>`).join("")}</div>`;
  const compare = anyApproved ? compareToggle().replace("Swipe", "New only").replace("Side by side", "With approved") : "";
  return `${compare}${grid("new")}${anyApproved && ui.compare === "pair" ? grid("approved") : ""}
    ${o.live ? `<details open><summary>Live widget: try it before approving</summary><iframe src="${esc(o.live)}" title="live widget"></iframe></details>` : ""}`;
}

function diffBlock(lines) {
  return `<div class="console">${arr(lines).map(l => {
    const c = /^\+(?!\+\+)/.test(l) ? "add" : /^-(?!--)/.test(l) ? "del" : /^@@/.test(l) ? "hunk" : "";
    return `<div class="${c}">${esc(l) || "&nbsp;"}</div>`;
  }).join("")}</div>`;
}

function formView(id, open) {
  const f = forms[id];
  if (!f) { loadForm(id).then(() => ui.view === "case" && ui.sel === id && render()); return `<p class="muted small">Loading the serialised form…</p>`; }
  if (f.error) return `<div class="error">${esc(f.error)}</div>`;
  const full = `<details ${open && !f.diff ? "open" : ""}><summary>Full serialised form (${arr(f.form).length} lines)</summary>${diffBlock(f.form)}</details>`;
  if (!f.diff) return `<p class="muted small">No approved version to diff against yet.</p>${full}`;
  const same = arr(f.diff).length === 1 && /identical/.test(f.diff[0]);
  return `${same ? `<p class="muted small">Identical to the last approved version.</p>` : `<div><h4>Changes since the last approved version</h4>${diffBlock(f.diff)}</div>`}${full}`;
}

function textView(o) { return formView(o.id, true); }

// What the case file says of this output (cases.R: case_outputs), read
// without running it: its title, purpose and the code a user would type.
const declared = o => caseOf(o).outputs?.[o.id.slice(o.case.length + 1)];
const titleOf = o => declared(o)?.title || o.id;

const codeBox = (setup, code) => `<div class="codebox">${arr(setup).map(l => `<div class="setup">${esc(l)}</div>`).join("")}${esc(code || "")}</div>`;

function whyBox(o) {
  if (!o.agent_note || key(o) === "approved") return "";
  return `<div class="changed-banner why ${ui.whyOpen ? "open" : ""}" data-act="why" title="${ui.whyOpen ? "Click to shorten" : "Click to read it all"}">
    <div class="clamp"><b>${o.new ? "Why it was made:" : "Why it changed:"}</b> ${esc(o.agent_note)}</div></div>`;
}

// What the case checks (cases.R: case_checks). Plots link to their output,
// automatic checks open to their code, and this output's own line stands out.
function checksBox(o) {
  const c = caseOf(o), all = arr(c.checks);
  if (!all.length) return "";
  const line = k => {
    if (k.kind === "test") return `<li><details><summary>${esc(k.text)}</summary><div class="console">${esc(k.code)}</div></details></li>`;
    const id = `${o.case}/${k.output}`;
    return id === o.id ? `<li class="here"><b>${esc(k.text)}</b> <span class="muted small">(this one)</span></li>`
      : `<li>${esc(k.text)} <a href="?output=${encodeURIComponent(id)}" data-pick="${esc(id)}">see it</a></li>`;
  };
  const group = (label, kind) => {
    const list = all.filter(k => k.kind === kind);
    return list.length ? `<div><h4>${label}</h4><ul>${list.map(line).join("")}</ul></div>` : "";
  };
  return `<div class="expect"><b>What this checks</b> <span class="muted">${esc(c.heading)}</span>
    <div class="checks">${group("For you to judge", "output")}${group("Checked automatically", "test")}</div></div>`;
}

function notes(o) {
  const k = key(o), by = o.who === "human" ? "you" : o.who === "agent" ? "the agent" : o.who;
  return [
    k === "rejected" && o.rejection_note ? `<div class="yournote"><b>Sent back by ${esc(by)}:</b> ${esc(o.rejection_note)}</div>` : "",
    k === "approved" ? `<div class="oknote"><b>Approved by you</b> <span class="muted small">${esc(o.when)}</span>${o.human_note ? ": " + esc(o.human_note) : ""}</div>` : ""
  ].join("");
}

// The buttons, with any refusal right above them, where the click was.
function decisionBar(o) {
  return (ui.error ? `<div class="error" role="alert">${esc(ui.error)}</div>` : "") + decisionButtons(o);
}

function decisionButtons(o) {
  const k = key(o);
  if (k === "agent") return `<p class="muted small">Waiting for an agent pass. Outputs come to you once an agent approves them.</p>`;
  if (k === "rejected") return `<div class="decide"><button class="approve" data-act="approve" ${ui.busy ? "disabled" : ""}>Approve <kbd class="on-solid">a</kbd></button></div>`;
  if (k !== "you") return "";
  if (!ui.rejecting) return `<div class="decide"><button class="approve" data-act="approve" ${ui.busy ? "disabled" : ""}>Approve <kbd class="on-solid">a</kbd></button>
      <button class="reject" data-act="reject" ${ui.busy ? "disabled" : ""}>Send back… <kbd>r</kbd></button></div>`;
  return `<div class="rejectbox"><b>Send back to the agent</b>
    <div class="muted small">A note is required. It can ask for a change to the case or to the package code, or for the output to be removed.</div>
    <div class="chips">${QUICK_NOTES.map(n => `<button data-chip="${esc(n)}">${esc(n)}</button>`).join("")}</div>
    <textarea id="note" placeholder="What's wrong, and what would right look like?">${esc(ui.draft)}</textarea>
    <div class="actions"><button class="reject solid" data-act="confirm-reject" ${ui.busy ? "disabled" : ""}>Send back <kbd class="on-solid">Ctrl+Enter</kbd></button>
      <button class="ghost" data-act="cancel-reject">Cancel <kbd>Esc</kbd></button></div></div>`;
}

// A returned-text form split back into its examples, by their [name] headers.
function textBlocks(o) {
  const f = forms[o.id];
  if (!f) { loadForm(o.id).then(() => ui.view === "case" && ui.sel === o.id && render()); return null; }
  const out = {};
  let name = null;
  arr(f.form).forEach(l => {
    const m = l.match(/^\[(.+)\]$/);
    if (m) { name = m[1]; out[name] = []; } else if (name) out[name].push(l);
  });
  Object.keys(out).forEach(k => out[k] = out[k].join("\n").replace(/\s+$/, ""));
  return out;
}

// Returned text that is a $$...$$ equation, typeset under its source, or the
// error when it isn't valid LaTeX.
function mathView(text) {
  const m = (text || "").trim().match(/^\$\$(.+)\$\$$/);
  if (!m) return "";
  const box = html => `<div class="arrow">↓ <span class="small muted">typeset</span></div>${html}`;
  if (!window.katex) return box(`<div class="noview">Can't typeset this: KaTeX didn't load. It comes with R 4.2 or later.</div>`);
  try { return box(`<div class="mathout">${katex.renderToString(m[1], { displayMode: true })}</div>`); }
  catch (e) { return box(`<div class="error small"><b>Not valid LaTeX:</b> ${esc(e.message)}</div>`); }
}

function exampleGrid(o, examples) {
  const blocks = textBlocks(o), list = Object.entries(examples);
  const setup = [...new Set(list.flatMap(([, e]) => arr(e.setup)))];
  return `${setup.length ? `<div><h4>Setup</h4>${codeBox(setup)}</div>` : ""}
    <div class="sit-grid">${list.map(([name, e], n) => `<div class="situation"><h4>${n + 1}. ${esc(name.replace(/_/g, " "))}</h4>
      ${codeBox([], e.code)}
      <div class="arrow">↓${e.reader ? ` <span class="small muted">its ${esc(e.reader.replace(/_of$/, "").replace(/_/g, " "))}</span>` : ""}</div>
      <pre class="textout">${blocks ? esc(blocks[name] ?? "(not in the form)") : "Loading…"}</pre>
      ${blocks ? mathView(blocks[name]) : ""}</div>`).join("")}</div>`;
}

const DETAILS = {
  console: ["Console output", o => o.console == null ? `<p class="muted small">Not recorded yet. Running the case records it.</p>`
    : o.console ? `<div class="console">${esc(o.console)}</div>` : `<p class="muted small">This code prints nothing.</p>`],
  code: ["Code details", o => {
    const d = declared(o), c = caseOf(o);
    if (!d) return `<p class="muted small">Couldn't find the call that declares this output in ${esc(c.file || "its case file")}.</p>`;
    return `<p class="small muted" style="margin-top:0">As the case file <span class="mono">tests/testthat/${esc(c.file)}</span> declares it:</p>
      <div class="console">${arr(d.setup).map(l => `<div class="setup">${esc(l)}</div>`).join("")}<div>${esc(d.code)}</div></div>`;
  }],
  fp: ["Fingerprint", o => `<span class="mono">${esc(o.fingerprint)}</span>${arr(o.parts).length > 1 ? ` <span class="small muted">parts: ${arr(o.parts).map(esc).join(", ")}</span>` : ""}
    <span class="small muted">· changes whenever the serialised form changes</span>`],
  form: ["Serialised form", o => forms[o.id] ? formView(o.id, false) : (loadForm(o.id).then(() => render()), `<p class="muted small">Loading…</p>`)],
  who: ["Who and when", o => `${pill(key(o))} set by <b>${esc(o.who)}</b> · ${esc(o.when)} <span class="small muted">· ${esc(o.type)}</span>`]
};

function caseView() {
  const o = OUT[ui.sel];
  const q = yourQueue();
  const total = Math.max(ui.sessionTotal, ui.done + q.length);
  const prog = total ? `<div class="small muted">Your queue: ${ui.done} of ${total} done${q.length ? "" : " ✓ nothing left for you"}</div>
    <div class="progress"><div style="width:${ui.done / total * 100}%"></div></div>` : "";
  const top = `<div class="topbar"><button data-act="back" title="Back to the last page you were on" ${history.state?.depth ? "" : "disabled"}>← Back</button>
    <div>${prog}</div>
    ${q.includes(ui.sel) ? `<button data-act="skip" title="Move this one to the end of your queue and go to the next" ${q.length > 1 && !ui.busy ? "" : "disabled"}>Skip →</button>` : ""}</div>`;
  if (!o) {
    const n = ids().length;
    return `${top}<div class="empty"><h2>${q.length ? "Pick an output" : "Nothing needs you"}</h2>
      <p class="muted">${n ? `${n} judged output${n > 1 ? "s" : ""} in the suite. Outputs reach you after an agent approves them.` : "No judged outputs yet."}</p>
      <button data-go="overview">Open the suite overview</button></div>`;
  }
  const d = declared(o), u = d?.user;
  const badge = key(o) === "approved" ? "" : o.new ? `<span class="pill badge-new">New</span>` : `<span class="pill badge-changed">Changed</span>`;
  const visual = o.view === "text" ? textView(o) : o.view === "states" ? statesView(o) : imageView(o);
  const body = u?.examples
    ? `${exampleGrid(o, u.examples)}${decisionBar(o)}`
    : `<div class="stage"><div>${visual}</div><div class="side"><h4>What the user typed</h4>
        ${u?.code ? codeBox(u.setup, u.code) : `<div class="codebox muted">The case file doesn't build this output as a user would; see Code details.</div>`}
        ${decisionBar(o)}</div></div>`;
  // Returned text is its own console output.
  const details = Object.entries(DETAILS).filter(([k]) => k !== "console" || !u?.examples);
  const chips = details.map(([k, [label]]) =>
    `<button class="${ui.detail[k] ? "on" : ""}" data-detail="${k}">${ui.detail[k] ? "▾" : "▸"} ${label}</button>`).join("");
  const panels = details.filter(([k]) => ui.detail[k]).map(([, [label, f]]) => `<div class="panel"><h4>${label}</h4>${f(o)}</div>`).join("");
  return `${top}
    <div class="title-row"><h2>${esc(titleOf(o))}</h2>${badge}${pill(key(o))}</div>
    ${d?.purpose && !d.checks ? `<p class="behaviour">${esc(d.purpose)}</p>` : ""}
    ${checksBox(o)}
    ${whyBox(o)}${notes(o)}
    ${body}
    <div class="chiprow">${chips}</div>
    ${panels}
    <div class="idline">${esc(o.id)}</div>`;
}

// ---- overview ----
// The group a case file sits in already says what kind of output it holds.
const shortName = name => name.replace(/^(look|text|widget)_/, "").replaceAll("_", " ");

function overview() {
  const byGroup = {};
  ids().forEach(id => ((byGroup[groupOf(id)] ||= {})[OUT[id].case] ||= []).push(id));
  const count = s => ids().filter(id => key(OUT[id]) === s).length;
  const f = ui.filter.toLowerCase();
  const tile = id => `<div class="tile t-${key(OUT[id])} ${f && !id.toLowerCase().includes(f) ? "dim" : ""}" aria-label="${esc(titleOf(OUT[id]))}: ${STATUS_LABEL[key(OUT[id])]}" data-pick="${esc(id)}" data-tip></div>`;
  const file = ([name, list]) => `<div class="case-file"><div class="tiles">${list.map(tile).join("")}</div>
    <span data-tip data-about="${esc(name)}" tabindex="0">${esc(shortName(name))}</span></div>`;
  const rows = Object.entries(byGroup).map(([g, files]) => `<section class="case-group"><h3>${esc(g)}</h3><div class="case-files">${Object.entries(files).map(file).join("")}</div></section>`).join("");
  return `<div class="head"><h2>Suite overview</h2><button data-act="next" ${yourQueue().length ? "" : "disabled"}>Next needing me →</button></div>
    <div class="legend small muted">${GROUP_ORDER.map(s => `<span><i class="sw t-${s}"></i>${STATUS_LABEL[s]}: ${count(s)}</span>`).join("")}</div>
    <div>${rows || `<p class="muted">No judged outputs yet.</p>`}</div>
    <p class="muted small">One tile per judged output. Tiles from one case file share a background, with the file's name below, and each row is a function the files are about. Hover a name to see its file and what the case is about. Click a tile to open it; the sidebar search dims the rest. Message wording and numeric tests have their own pages.</p>
    <div id="tip" hidden></div>`;
}

// A small look at an output's first state, or nothing when it has no view.
function preview(o) {
  const url = arr(o.states)[0]?.url;
  if (!url) return "";
  return /\.html?$/i.test(url) ? `<div class="peek"><iframe src="${esc(url)}" title=""></iframe></div>` : `<img class="peek" src="${esc(url)}" alt="">`;
}

// Shown at once, unlike a native title, and kept inside the window.
function showTip(on) {
  const tip = document.getElementById("tip"), o = OUT[on.dataset.pick], at = on.getBoundingClientRect();
  tip.innerHTML = !o ? `${esc(CASES[on.dataset.about]?.heading)}<div class="mono muted">${esc(on.dataset.about)}</div>` : `<b>${esc(titleOf(o))}</b>${titleOf(o) === o.id ? "" : `<div class="mono muted">${esc(o.id)}</div>`}${preview(o)}<div class="about small muted">${esc(declared(o)?.checks)}</div>`;
  tip.hidden = false;
  tip.style.left = 0;  // measured with room to spread out, not where it last was
  const below = at.bottom + 20,  // leaves the file name under a tile in view
    fits = below + tip.offsetHeight <= innerHeight;
  tip.style.left = `${Math.max(8, Math.min(at.left, document.documentElement.clientWidth - tip.offsetWidth - 8))}px`;
  tip.style.top = `${fits ? below : Math.max(8, at.top - tip.offsetHeight - 6)}px`;
}

// ---- suite health ----
function latestStatus() {
  const t = DATA.health?.tests, m = DATA.health?.mutation;
  const line = (label, r, summary) => r
    ? `<tr><td>${label}</td><td>${summary}</td><td class="mono">${esc(r.when)}</td><td class="mono">${esc(r.commit || "not recorded")}</td></tr>`
    : `<tr><td>${label}</td><td class="tag-warn">No run recorded yet</td><td></td><td></td></tr>`;
  return `<table><tr><th>Run</th><th>Result</th><th>When</th><th>Commit</th></tr>
    ${line("Unit tests (<code>test.R</code>)", t, t && `<span class="${t.failed ? "tag-bad" : "tag-ok"}">${t.tests - t.failed} of ${t.tests} pass</span>`)}
    ${line("Mutation check (<code>mutate.R</code>)", m, m && `<span class="${m.caught < arr(m.breaks).length ? "tag-bad" : "tag-ok"}">${m.caught} of ${arr(m.breaks).length} breaks caught</span>${mutationFreshness(m)}`)}</table>`;
}

// The check is due again only when the code its verdict rests on (stamp.R:
// suite_code_files) has changed since the run; adding cases doesn't count.
function mutationFreshness(m) {
  const now = DATA.health?.code;
  const [cls, text] = !m.code ? ["tag-warn", "Ran on unrecorded suite code: rerun to record it"]
    : m.code === now ? ["tag-ok", "Up to date with the suite's code"]
    : ["tag-bad", "Out of date: the suite's code has changed since. Rerun <code>mutate.R</code>"];
  return `<div class="small ${cls}">${text}</div>`;
}

function healthView() {
  const t = DATA.health?.tests, m = DATA.health?.mutation;
  const tests = t ? `<table><tr><th>File</th><th>Test</th><th>Expectations</th><th>Result</th></tr>
      ${arr(t.results).map(r => `<tr><td class="mono">${esc(r.file)}</td><td>${esc(r.test)}</td><td>${r.expectations}</td>
        <td class="${r.passed ? "tag-ok" : "tag-bad"}">${r.passed ? (r.skipped ? "skipped" : "pass") : "FAIL"}</td></tr>`).join("")}</table>`
    : `<p class="muted">Run <code>Rscript tests/suite/test.R</code> to record one.</p>`;
  const muts = m ? `<table><tr><th>Break</th><th>File</th><th>Caught by</th></tr>
      ${arr(m.breaks).map(b => `<tr><td>${esc(b.name)}</td><td class="mono">${esc(b.file)}</td>
        <td>${b.caught ? arr(b.caught_by).slice(0, 3).map(x => `<div class="small">${esc(x)}</div>`).join("") : `<span class="tag-bad">NOT CAUGHT</span>`}</td></tr>`).join("")}</table>`
    : `<p class="muted">Run <code>Rscript tests/suite/mutate.R</code> to record one.</p>`;
  return `<div class="head"><h2>Suite health</h2></div>
    <p class="muted">The suite's own tests, so you can trust the backend without reading them. The mutation check breaks the suite on purpose, one rule at a time, and the unit tests must catch every break.</p>
    ${latestStatus()}
    <h3>Mutation check</h3>${m ? `<p class="small muted">Every break below was applied to a copy of the suite; the unbroken copy passed ${m.tests} tests first.</p>` : ""}${muts}
    <h3>Unit tests</h3>${t ? `<p class="small muted">${t.tests} tests in ${t.seconds} s${t.skipped ? `, ${t.skipped} skipped` : ""}.</p>` : ""}${tests}`;
}

// ---- guide ----
function guideView(name) {
  const html = GUIDE[name];
  if (!html) { loadGuide().then(() => render()); return `<p class="muted">Loading…</p>`; }
  return `<div class="guide">${html.replace("<div data-latest-status></div>", latestStatus())}</div>`;
}

// ---- render + events ----
function render() {
  const app = document.getElementById("app");
  const focusFind = document.activeElement?.id === "find";
  const body = ui.view === "overview" ? overview() : ui.view === "wording" ? wordingView() : ui.view === "situations" ? situationsView() : ui.view === "health" ? healthView()
    : ui.view === "principles" || ui.view === "structure" ? guideView(ui.view) : caseView();
  const scroll = document.querySelector("main")?.scrollTop || 0;
  app.innerHTML = `<div class="shell ${ui.collapsed ? "collapsed" : ""}">${sidebar()}<main>${body}</main></div>`;
  app.querySelector("main").scrollTop = scroll;

  const find = app.querySelector("#find");
  if (find) {
    find.addEventListener("input", e => { ui.filter = e.target.value; render(); });
    find.addEventListener("keydown", e => {
      if (e.key === "Enter") { const m = ids().find(id => id.toLowerCase().includes(ui.filter.toLowerCase())); if (m) go("case", m); }
      if (e.key === "Escape") { ui.filter = ""; find.blur(); render(); }
    });
    if (focusFind) { find.focus(); find.setSelectionRange(find.value.length, find.value.length); }
  }
  const note = app.querySelector("#note");
  if (note) {
    note.addEventListener("input", e => ui.draft = e.target.value);
    note.addEventListener("keydown", e => {
      if (e.key === "Enter" && (e.ctrlKey || e.metaKey)) { e.preventDefault(); action("confirm-reject"); }
      if (e.key === "Escape") action("cancel-reject");
    });
    if (!focusFind) { note.focus(); note.setSelectionRange(note.value.length, note.value.length); }
  }
  app.querySelectorAll("[data-chip]").forEach(b => b.addEventListener("click", () => {
    ui.draft = (ui.draft ? ui.draft.replace(/\s*$/, "") + " " : "") + b.dataset.chip + ". "; render();
  }));
  app.querySelectorAll("[data-group]").forEach(h => h.addEventListener("click", () => { ui.open[h.dataset.group] = !ui.open[h.dataset.group]; render(); }));
  app.querySelectorAll("[data-pick]").forEach(d => d.addEventListener("click", e => {
    if (e.ctrlKey || e.metaKey || e.shiftKey) return;  // a link still opens in a new tab
    e.preventDefault(); go("case", d.dataset.pick);
  }));
  app.querySelectorAll("[data-tip]").forEach(t => {
    ["mouseenter", "focus"].forEach(e => t.addEventListener(e, () => showTip(t)));
    ["mouseleave", "blur"].forEach(e => t.addEventListener(e, () => { document.getElementById("tip").hidden = true; }));
  });
  app.querySelectorAll("[data-go]").forEach(d => d.addEventListener("click", e => { e.preventDefault(); go(d.dataset.go); }));
  app.querySelectorAll("[data-compare]").forEach(b => b.addEventListener("click", () => { ui.compare = b.dataset.compare; render(); }));
  app.querySelectorAll("[data-detail]").forEach(b => b.addEventListener("click", () => { ui.detail[b.dataset.detail] = !ui.detail[b.dataset.detail]; render(); }));
  if (ui.view === "wording") wordingEvents(app);
  if (ui.view === "situations") situationsEvents(app);
  app.querySelectorAll("[data-act]").forEach(b => b.addEventListener("click", () => action(b.dataset.act)));
  app.querySelectorAll("details[data-form]").forEach(d => d.addEventListener("toggle", () => {
    if (d.open && !forms[ui.sel]) { const id = ui.sel; loadForm(id).then(() => { if (ui.sel === id) { render(); app.querySelector("details[data-form]")?.setAttribute("open", ""); } }); }
  }));
  app.querySelectorAll("[data-swipe]").forEach(el => el.addEventListener("mousemove", e => {
    const r = el.getBoundingClientRect(), p = Math.max(0, Math.min(100, (e.clientX - r.left) / r.width * 100));
    el.querySelector(".newer").style.clipPath = `inset(0 0 0 ${p}%)`; el.querySelector(".bar").style.left = p + "%";
  }));
}

async function decide(decision, note) {
  const o = OUT[ui.sel];
  if (!o || ui.busy) return;
  const queued = key(o) === "you";
  if (decision === "reject" && !note.trim()) { ui.error = "Sending back needs a note for the agent."; render(); return; }
  ui.busy = true; ui.error = null; render();
  try {
    const r = await fetch("/api/decide", { method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ id: o.id, decision, note, fingerprint: o.fingerprint }) });
    const j = await r.json();
    if (!r.ok) { ui.error = j.error || "The server refused the decision."; return; }
    if (queued) ui.done++;
    ui.rejecting = false; ui.draft = "";
    delete forms[o.id];
    setSkipped(ui.skipped.filter(id => id !== o.id));
    // Only this output changed; loading everything again takes seconds.
    OUT[o.id] = j.output;
    const next = nextFrom(o.id);
    if (queued && next) ui.sel = next;  // one approved after being sent back stays open
    syncUrl();
  } catch (e) {
    ui.error = "Couldn't reach the review server: " + e.message;
  } finally {
    ui.busy = false; render();
    if (ui.error) document.querySelector(".error")?.scrollIntoView({ block: "nearest" });  // `a` works from anywhere on the page
  }
}

function setSkipped(list) { ui.skipped = list; store.set("applr.skipped", list); }

function skip() {
  const id = ui.sel, next = nextFrom(id);
  if (ui.busy || !next) return;
  setSkipped([...ui.skipped.filter(x => x !== id), id]);
  go("case", next);
}

function action(a) {
  const k = ui.view === "case" && OUT[ui.sel] && key(OUT[ui.sel]), mine = k === "you";
  if (a === "toggle") { ui.collapsed = !ui.collapsed; render(); }
  if (a === "why") { ui.whyOpen = !ui.whyOpen; render(); }
  if (a === "case") go("case", ui.sel || yourQueue()[0] || null);
  if (a === "next") { const n = yourQueue()[0]; if (n) go("case", n); }
  if (a === "back" && history.state?.depth) history.back();
  if (a === "skip" && mine) skip();
  if (a === "approve" && (mine || k === "rejected")) decide("approve", "");
  if (a === "reject" && mine) { ui.rejecting = true; render(); }
  if (a === "confirm-reject" && mine) decide("reject", ui.draft);
  if (a === "cancel-reject") { ui.rejecting = false; ui.error = null; render(); }
}

document.addEventListener("keydown", e => {
  if (!DATA || e.ctrlKey || e.metaKey || e.altKey) return;
  if (e.target.matches("input, textarea, [contenteditable]")) return;
  const q = yourQueue(), i = q.indexOf(ui.sel);
  if (e.key === "j" && q.length) go("case", q[i < 0 ? 0 : Math.min(q.length - 1, i + 1)]);
  else if (e.key === "k" && q.length) go("case", q[i < 0 ? 0 : Math.max(0, i - 1)]);
  else if (e.key === "a") action("approve");
  else if (e.key === "r") { e.preventDefault(); action("reject"); }
  else if (e.key === "s" && ui.view === "case") { ui.compare = ui.compare === "swipe" ? "pair" : "swipe"; render(); }
  else if (e.key === "o") go(ui.view === "overview" ? "case" : "overview");
  else if (e.key === "[") action("toggle");
  else if (e.key === "Escape" && ui.rejecting) action("cancel-reject");
});

(async () => {
  try {
    await Promise.all([load(), loadGuide()]);
    readUrl(); syncUrl(); render();
  } catch (e) {
    document.getElementById("app").innerHTML = `<p class="loading">Couldn't load the review state: ${esc(e.message)}. Is the review server running?</p>`;
  }
})();
