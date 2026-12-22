// su99est for VS Code: the 3 things you'll most likely do next, in the status bar.
// A port of nvim/lua/su99est: the same rules, scoring, history format and prompt.
//   rules    instant guesses from the editor state
//   history  your keys and the situation they were pressed in (no code, no file
//            names), in ~/.local/state/vscode/su99est; starts from Neovim's
//   llm      re-ranks both, only if rosePetal.su99est.llm.enabled is on. Off by
//            default: VS Code picks $OPENROUTER_API_KEY up from the login shell,
//            so having a key is not by itself a decision to send code
const vscode = require("vscode");
const fs = require("fs");
const os = require("os");
const path = require("path");
const { execFile } = require("child_process");
const { catalogue, perform, pretty } = require("./maps");
const { inserting } = require("./extras");

const STATE = process.env.XDG_STATE_HOME || path.join(os.homedir(), ".local/state");
const DIR = path.join(STATE, "vscode/su99est");
const STATS = path.join(DIR, "stats.json");
const LOG = path.join(DIR, "history.jsonl");
const NVIM_STATS = path.join(STATE, "nvim/su99est/stats.json");
const MAX = 3, MIN_SCORE = 0.2, LOG_LINES = 20000;

const conf = (name) => vscode.workspace.getConfiguration("rosePetal.su99est").get(name);
const seconds = () => Math.floor(Date.now() / 1000);
const git = (dir, ...args) => new Promise((resolve) =>
  execFile("git", ["-C", dir, ...args], { timeout: 3000 }, (err, out) => resolve(err ? "" : out)));

// ── State ─────────────────────────────────────────────────────────────
const saved = new Map(); // file → when
const hunksOf = new Map(); // file → { hunks, branch }
const symbolsOf = new WeakMap(); // document → { version, list }
let lastRun = null; // { what, action, exit, at }: set by extension.js

async function readGit(doc) {
  if (doc.uri.scheme !== "file") return;
  const dir = path.dirname(doc.fileName);
  const [diff, branch] = await Promise.all([
    git(dir, "diff", "--no-ext-diff", "--no-color", "-U0", "--", doc.fileName), git(dir, "rev-parse", "--abbrev-ref", "HEAD")]);
  const hunks = [...diff.matchAll(/^@@ -\S+ \+(\d+)(?:,(\d+))? @@/gm)].map((m) => {
    const first = Math.max(Number(m[1]), 1);
    return [first, first + Math.max(Number(m[2] ?? 1), 1) - 1];
  });
  hunksOf.set(doc.fileName, { hunks, branch: branch.trim() });
}

async function scope(doc, position, ft) {
  let entry = symbolsOf.get(doc);
  if (!entry || entry.version !== doc.version) {
    const list = await vscode.commands.executeCommand("vscode.executeDocumentSymbolProvider", doc.uri).then((r) => r || [], () => []);
    entry = { version: doc.version, list };
    if (list.length) symbolsOf.set(doc, entry); // the server may not be up yet
  }
  const FUNCTION = [vscode.SymbolKind.Function, vscode.SymbolKind.Method, vscode.SymbolKind.Constructor];
  let found = null;
  const walk = (list) => {
    for (const s of list) {
      if (!s.range?.contains(position)) continue;
      if (FUNCTION.includes(s.kind)) found = s;
      walk(s.children || []);
    }
  };
  walk(entry.list);
  if (!found) return { name: null, test: false };
  let test = ft === "python" && found.name.startsWith("test");
  if (ft === "rust") {
    // #[test], #[tokio::test]… inside the symbol's range or just above it
    for (let l = found.selectionRange.start.line; l >= 0 && !test; l--) {
      const text = doc.lineAt(l).text.trim();
      if (l < found.selectionRange.start.line && !/^(#\[|\/\/)/.test(text)) break;
      test = /^#\[.*test/.test(text);
    }
  }
  return { name: found.name, test };
}

const MARKERS = [["cargo", "Cargo.toml"], ["cmake", "CMakeLists.txt"], ["uv", "pyproject.toml"], ["make", "Makefile"], ["ninja", "build.ninja"], ["git", ".git"]];
function project(file) {
  for (const [kind, marker] of MARKERS) {
    for (let d = path.dirname(file); ; d = path.dirname(d)) {
      if (fs.existsSync(path.join(d, marker))) return [kind, d];
      if (d === path.dirname(d)) break;
    }
  }
  return ["none", path.dirname(file)];
}

async function gather(editor, language) {
  const doc = editor.document;
  const at = editor.selection.active;
  const line = doc.lineAt(at.line).text;
  const isFile = doc.uri.scheme === "file";
  const wordRange = doc.getWordRangeAtPosition(at);
  const S = vscode.DiagnosticSeverity;
  const diags = vscode.languages.getDiagnostics(doc.uri);
  const [kind, root] = isFile ? project(doc.fileName) : ["none", ""];
  const ft = doc.languageId;
  const { hunks, branch } = hunksOf.get(doc.fileName) || { hunks: [], branch: "" };
  const fn = isFile ? await scope(doc, at, ft) : { name: null, test: false };
  const since = saved.has(doc.fileName) ? seconds() - saved.get(doc.fileName) : null;
  const seen = new Set();

  const c = {
    ft, lang: language(doc), mode: editor.selection.isEmpty ? "n" : "x", base: path.basename(doc.fileName),
    path: isFile ? path.relative(root, doc.fileName) : "", project: kind, empty: doc.isUntitled && !doc.getText(),
    modified: doc.isDirty, lnum: at.line + 1, lines: doc.lineCount, word: wordRange ? doc.getText(wordRange) : "",
    errors: diags.filter((d) => d.severity === S.Error).length, warnings: diags.filter((d) => d.severity === S.Warning).length,
    since_save: since, scope: fn.name, in_test: fn.test, hunks: hunks.length, branch,
    on_hunk: hunks.some(([a, b]) => at.line + 1 >= a && at.line + 1 <= b),
    debugging: !!vscode.debug.activeDebugSession, breakpoints: vscode.debug.breakpoints.length,
    last_run: lastRun && seconds() - lastRun.at < 1800 ? { what: lastRun.what, exit: lastRun.exit, ago_s: seconds() - lastRun.at } : null,
    build_failed: !!lastRun && lastRun.exit !== 0 && ["rb", "rk", "rx"].includes(lastRun.action),
  };
  c.diag_here = diags.filter((d) => d.range.start.line <= at.line && at.line <= d.range.end.line)
    .sort((a, b) => a.severity - b.severity)
    .map((d) => ({ severity: ["error", "warn", "info", "hint"][d.severity], message: d.message.split("\n")[0].slice(0, 140), code: String(d.code?.value ?? d.code ?? "") || undefined }))
    .filter((d) => !seen.has(d.message) && seen.add(d.message)).slice(0, 3);
  c.macro = ft === "rust" && !!wordRange && line[wordRange.end.character] === "!";
  c.cargo_dep = c.base === "Cargo.toml" && /^\s*[\w-]+\s*=/.test(line);
  if (c.mode === "x") c.selection_lines = editor.selection.end.line - editor.selection.start.line + 1;
  if (isFile && conf("llm.sendCode")) {
    c.code = [];
    for (let l = Math.max(0, at.line - 3); l <= Math.min(doc.lineCount - 1, at.line + 3); l++) c.code.push((l === at.line ? "> " : "  ") + doc.lineAt(l).text.slice(0, 160));
  }
  const severe = c.diag_here[0]?.severity;
  c.tags = Object.entries({
    visual: c.mode === "x", empty_buf: c.empty, err_here: severe === "error", diag_here: severe && severe !== "error",
    errors_elsewhere: !severe && c.errors > 0, build_failed: c.build_failed, run_failed: c.last_run && c.last_run.exit !== 0,
    in_test: c.in_test, on_hunk: c.on_hunk, unsaved: c.modified, just_saved: !c.modified && since !== null && since < 60,
    debugging: c.debugging, breakpoints: c.breakpoints > 0 && !c.debugging, macro: c.macro, cargo_dep: c.cargo_dep,
  }).filter(([, on]) => on).map(([tag]) => tag);
  return c;
}

// ── Rules (rules.lua): key → [score, why]; keys not mapped here are dropped ──
function rules(c) {
  const out = {};
  const add = (key, score, why) => { if (!out[key] || out[key][0] < score) out[key] = [score, why]; };
  const L = "<Space>";
  const n = c.mode === "n";
  if (n) {
    if (c.diag_here.length) {
      add(L + "ca", 0.8, "fix it");
      add(L + (c.ft === "rust" ? "cE" : "cd"), 0.75, "diagnostic here");
    } else if (c.errors) {
      add("]d", 0.7, `${c.errors} error(s)`);
      add(L + "xx", 0.3, "list them");
    } else if (c.warnings) add("]d", 0.35, `${c.warnings} warning(s)`);
    if (c.build_failed) add(L + "rq", 0.75, "build errors");
    if (c.last_run && c.last_run.exit !== 0 && c.last_run.ago_s < 300) {
      add(L + "dR", 0.5, "last run failed");
      add(L + "rl", 0.35, "re-run");
    }
    if (c.in_test) {
      add(L + "tt", 0.85, "cursor in a test");
      add(L + (c.ft === "rust" ? "dn" : "td"), 0.35, "debug this test");
    } else if (["python", "c", "cpp", "rust"].includes(c.ft) && !c.errors) {
      const fresh = c.tags.includes("just_saved");
      add(L + "rr", fresh ? 0.6 : 0.4, fresh ? "just saved" : "no errors");
    }
    if (c.macro) add(L + "ce", 0.6, "macro call");
    else if (c.base === "Cargo.toml") {
      add(L + "rb", 0.35, "manifest");
      add(L + "ra", 0.3, "manifest");
    }
    if (!c.on_hunk && c.hunks && !c.modified) add("]c", 0.25, `${c.hunks} change(s)`);
    if (/^[A-Za-z_]\w*$/.test(c.word) && c.ft !== "plaintext") {
      add("gd", 0.3, "on a symbol");
      add("K", 0.25, "on a symbol");
      add("grr", 0.2, "on a symbol");
    }
    if (c.empty) {
      add(L + "ff", 0.6, "empty buffer");
      add(L + "fr", 0.5, "empty buffer");
      add(L + "fg", 0.35, "empty buffer");
    }
  } else {
    add(L + "ca", 0.45, "selection");
    add(L + "cf", 0.4, "selection");
  }
  if (c.debugging) {
    add(L + "do", 0.9, "debugging");
    add(L + "di", 0.7, "debugging");
    add(L + "dc", 0.6, "debugging");
  } else if (c.breakpoints && n) add(L + (c.ft === "rust" ? "dR" : "dc"), 0.5, "breakpoints set");
  if (c.on_hunk) {
    add(L + "hs", n ? 0.5 : 0.6, "on a change");
    if (n) add(L + "hp", 0.45, "on a change");
  }
  return out;
}

// ── History (history.lua) ─────────────────────────────────────────────
const blank = () => ({ freq: {}, trans: {}, bytag: {} });
let stats = blank(), delta = blank(), recent = [], pending = [];

function readStats(file) {
  try {
    const s = JSON.parse(fs.readFileSync(file, "utf8"));
    // Lua writes an empty table as [], and may leave a part out
    return Object.fromEntries(Object.keys(blank()).map((k) => [k, s[k] && !Array.isArray(s[k]) ? s[k] : {}]));
  } catch { return null; }
}
function bump(part, row, key, by = 1) {
  (part[row] ??= {})[key] = (part[row][key] || 0) + by;
}
function loadHistory() {
  stats = readStats(STATS) || readStats(NVIM_STATS) || blank();
  try {
    let lines = fs.readFileSync(LOG, "utf8").trim().split("\n");
    if (lines.length > LOG_LINES) fs.writeFileSync(LOG, (lines = lines.slice(-LOG_LINES / 2)).join("\n") + "\n");
    recent = lines.slice(-30).filter(Boolean).map((l) => JSON.parse(l));
  } catch { recent = []; }
}
// Other windows write too: add what is new here to what is on disk now.
function flush() {
  if (!pending.length) return;
  try {
    fs.mkdirSync(DIR, { recursive: true, mode: 0o700 });
    fs.appendFileSync(LOG, pending.join("\n") + "\n");
    const base = readStats(STATS) || readStats(NVIM_STATS) || blank();
    for (const part of Object.keys(delta)) for (const [row, keys] of Object.entries(delta[part])) for (const [key, by] of Object.entries(keys)) bump(base[part], row, key, by);
    fs.writeFileSync(`${STATS}.${process.pid}`, JSON.stringify(base));
    fs.renameSync(`${STATS}.${process.pid}`, STATS);
    stats = base;
    delta = blank();
    pending = [];
  } catch (err) { lastError = `history: ${err.message}`; }
}
const lastKey = () => { const r = recent.at(-1); return r && seconds() - r.t < 300 ? r.key : null; };

function record(key) {
  if (!conf("history") || !ctx) return;
  const prev = lastKey();
  const ft = ctx.ft || "_";
  for (const s of [stats, delta]) {
    bump(s.freq, ft, key);
    if (prev) bump(s.trans, prev, key);
    for (const tag of ctx.tags) bump(s.bytag, tag, key);
  }
  const entry = { t: seconds(), ft, project: ctx.project, mode: ctx.mode, key, prev, tags: ctx.tags };
  recent = [...recent.slice(-29), entry];
  pending.push(JSON.stringify(entry));
  if (pending.length >= 50) flush();
}

function share(row, key, min = 3) {
  const total = Object.values(row || {}).reduce((a, b) => a + b, 0);
  return total < min ? 0 : (row[key] || 0) / total;
}
function boost(key, c) {
  const prev = lastKey();
  const next = prev ? share(stats.trans[prev], key) : 0;
  const tag = Math.max(0, ...c.tags.map((t) => share(stats.bytag[t], key)));
  const why = next >= 0.3 ? `your habit after ${pretty(prev)}` : tag >= 0.4 ? "what you usually do here" : null;
  return [0.3 * next + 0.15 * share(stats.freq[c.ft || "_"], key, 5) + 0.25 * tag, why];
}
function habits(c) {
  const out = new Set();
  const from = (row, min) => { for (const key of Object.keys(row || {})) if (share(row, key) >= min) out.add(key); };
  const prev = lastKey();
  if (prev) from(stats.trans[prev], 0.3);
  for (const tag of c.tags) from(stats.bytag[tag], 0.4);
  return out;
}
const top = (row, n) => Object.entries(row || {}).sort((a, b) => b[1] - a[1]).slice(0, n).map(([key, count]) => ({ key, n: count }));

// ── The model (llm.lua) ───────────────────────────────────────────────
const SYSTEM = `You are su99est, a next-action predictor inside a Vim-style editor. From the
user's current editor state, their recent actions and their personal usage
history, predict the actions they are most likely to take next.

Rules:
- Choose ONLY keys listed in available_keys, copied exactly.
- This user's own history (recent_actions, usually_*) beats generic advice;
  use the editor state to decide between candidates.
- Return up to 3 items, most likely first. \`why\` is at most 6 plain words,
  specific to the situation (e.g. "error E0308 on this line").`;
const ITEM = { type: "object", properties: { key: { type: "string" }, why: { type: "string" } }, required: ["key", "why"], additionalProperties: false };
const SCHEMA = { type: "object", properties: { next: { type: "array", items: ITEM } }, required: ["next"], additionalProperties: false };
const answers = new Map();
let inflight = null, lastCall = 0, hour = { start: 0, n: 0 }, refused = null, lastError = null, latency = null, calls = 0;

const llmOff = () => !conf("llm.enabled") ? "rosePetal.su99est.llm.enabled is off" : refused || (process.env.OPENROUTER_API_KEY ? null : "no $OPENROUTER_API_KEY");
const signature = (c) => [c.ft, c.mode, c.path, c.scope, c.tags, c.diag_here[0]?.message, lastKey(), c.macro ? c.word : ""].join("|");

async function ask(c, sig) {
  const now = Date.now();
  if (llmOff() || now - lastCall < 1500) return;
  if (now - hour.start > 3600e3) hour = { start: now, n: 0 };
  if (hour.n >= 400) return void (lastError = "hourly request cap reached (400)");
  inflight?.abort();
  const mine = (inflight = new AbortController());
  lastCall = now; hour.n++; calls++;

  const offered = [...ranked, ...[...known.values()].sort((a, b) => b.key.startsWith("<Space>") - a.key.startsWith("<Space>"))];
  const keys = [...new Map(offered.map((i) => [i.key, { key: i.key, desc: i.desc }])).values()].slice(0, 80);
  const { lang, tags, empty, base, ...state } = c;
  const prev = lastKey();
  const user = {
    state: { ...state, situation: tags },
    history: {
      recent_actions: recent.slice(-12).reverse().map((r) => ({ key: r.key, ft: r.ft, ago_s: seconds() - r.t })),
      most_used_in_this_filetype: top(stats.freq[c.ft || "_"], 8), usually_after_last_action: prev ? top(stats.trans[prev], 5) : [],
      usually_in_this_situation: Object.fromEntries(tags.map((t) => [t, top(stats.bytag[t], 4)])),
    },
    local_guess: ranked.slice(0, 5).map((i) => i.key), available_keys: keys,
  };
  const timer = setTimeout(() => mine.abort(), 6000);
  try {
    const res = await fetch(conf("llm.url"), {
      method: "POST", signal: mine.signal,
      headers: { Authorization: `Bearer ${process.env.OPENROUTER_API_KEY}`, "Content-Type": "application/json", "X-OpenRouter-Title": "su99est (VS Code)" },
      body: JSON.stringify({
        model: conf("llm.model"), max_tokens: 1024, reasoning: { effort: "low" }, provider: { sort: "latency" },
        messages: [{ role: "system", content: SYSTEM }, { role: "user", content: JSON.stringify(user) }],
        response_format: { type: "json_schema", json_schema: { name: "next_actions", strict: true, schema: SCHEMA } },
      }),
    });
    const data = await res.json().catch(() => ({}));
    latency = Date.now() - now;
    if (!res.ok) {
      lastError = `HTTP ${res.status}: ${data.error?.message || ""}`;
      if ([401, 402, 403].includes(res.status)) {
        refused = lastError;
        vscode.window.showWarningMessage(`su99est: OpenRouter refused the request, so the model is off for this session. ${lastError}`);
      }
      return;
    }
    const content = data.choices?.[0]?.message?.content || "";
    const picks = JSON.parse(content.match(/\{[\s\S]*\}/)?.[0] ?? content).next.filter((p) => known.has(p.key)).slice(0, MAX);
    lastError = null;
    answers.set(sig, picks);
    if (answers.size > 64) answers.delete(answers.keys().next().value);
    if (ctx && signature(ctx) === sig) render(merge(picks));
  } catch (err) {
    if (err.name !== "AbortError") lastError = String(err.message || err);
  } finally {
    clearTimeout(timer);
    if (inflight === mine) inflight = null;
  }
}

// ── Ranking and the status bar ────────────────────────────────────────
let bar, language, actions, ctx = null, known = new Map(), ranked = [], shown = [], on = true, timer, llmTimer, run = 0;

function rank(c) {
  const found = new Map();
  for (const [key, [score, why]] of Object.entries(rules(c))) if (known.has(key)) found.set(key, { ...known.get(key), score, why });
  for (const key of habits(c)) if (known.has(key) && !found.has(key)) found.set(key, { ...known.get(key), score: 0, why: "your habit" });
  for (const item of found.values()) {
    const [more, why] = boost(item.key, c);
    item.score += more;
    if (why) item.why += ` · ${why}`;
  }
  return [...found.values()].filter((i) => i.score >= MIN_SCORE).sort((a, b) => b.score - a.score);
}
const merge = (picks) => [...new Map([...picks.map((p) => ({ ...known.get(p.key), why: p.why, llm: true })), ...ranked].reverse().map((i) => [i.key, i])).values()].reverse().slice(0, MAX);

function render(list) {
  shown = list;
  if (!list.length) return bar.hide();
  bar.text = `${list[0].llm ? "✦" : "✿"} ${pretty(list[0].key)} ${list[0].desc}` + list.slice(1).map((i) => `  ╱  ${pretty(i.key)}`).join("");
  const tip = new vscode.MarkdownString("**su99est**\n\n| | | |\n|---|---|---|\n");
  for (const i of list) tip.appendMarkdown(`| \`${pretty(i.key)}\` | ${i.llm ? "✦ " : ""}${i.desc} | ${i.why.replaceAll("|", "")} |\n`);
  bar.tooltip = tip;
  bar.show();
}

async function refresh() {
  const turn = ++run;
  const editor = vscode.window.activeTextEditor;
  if (!on || !conf("enabled") || !editor || inserting(editor)) return render([]);
  const c = await gather(editor, language);
  if (turn !== run) return; // something moved meanwhile
  ctx = c;
  known = new Map(catalogue(c.mode, c.lang, actions).map((i) => [i.key, i]));
  ranked = rank(c);
  const sig = signature(c);
  clearTimeout(llmTimer);
  if (answers.has(sig)) return render(merge(answers.get(sig)));
  render(ranked.slice(0, MAX));
  if (!llmOff()) llmTimer = setTimeout(() => ask(c, sig), 500);
}
function schedule() {
  clearTimeout(timer);
  timer = setTimeout(() => refresh().catch((err) => { lastError = String(err.stack || err); }), 150);
}

const commands = {
  su99estRun() {
    const item = shown[0];
    if (item) return perform(item); // records itself, through the map's rosePetal.did
  },
  su99estToggle() {
    on = !on;
    if (!on) { inflight?.abort(); clearTimeout(llmTimer); }
    schedule();
    vscode.window.setStatusBarMessage(`✿ su99est ${on ? "on" : "off"}`, 4000);
  },
  async su99estWhy() {
    await refresh();
    const row = (i) => `${i.llm ? "✦" : " "} ${(i.score ?? 1).toFixed(2)}  ${pretty(i.key).padEnd(6)} ${i.desc.padEnd(34)} ${i.why}`;
    const off = llmOff();
    const total = Object.values(stats.freq).flatMap(Object.values).reduce((a, b) => a + b, 0);
    const content = [
      `last action  ${pretty(lastKey() || "-")}`, `situation    ${ctx?.tags.join(", ") || "-"}`, "", "shown", ...shown.map(row), "", "local ranking", ...ranked.slice(0, 10).map(row), "",
      `model        ${conf("llm.model")}${off ? ` (off: ${off})` : ""}`, `requests     ${calls}${latency ? ` · last ${latency}ms` : ""}`,
      `last error   ${lastError || "-"}`, `history      ${conf("history") ? "on" : "off"} · ${total} actions · ${DIR}`,
    ].join("\n");
    await vscode.window.showTextDocument(await vscode.workspace.openTextDocument({ content }), { preview: true, viewColumn: vscode.ViewColumn.Beside, preserveFocus: true });
  },
  async su99estReset() {
    if ((await vscode.window.showWarningMessage("Clear su99est's VS Code history?", { modal: true }, "Clear")) !== "Clear") return;
    [stats, delta, recent, pending] = [blank(), blank(), [], []];
    fs.mkdirSync(DIR, { recursive: true });
    fs.writeFileSync(STATS, JSON.stringify(stats)); // empty, not missing: else Neovim's would be read again
    fs.rmSync(LOG, { force: true });
    schedule();
  },
};

function start(context, deps) {
  ({ language, actions } = deps);
  bar = vscode.window.createStatusBarItem("rosePetal.su99est", vscode.StatusBarAlignment.Left, -1000);
  bar.name = "su99est";
  bar.command = "rosePetal.su99estRun";
  bar.color = new vscode.ThemeColor("focusBorder");
  loadHistory();
  const reread = (doc) => doc && readGit(doc).then(schedule);
  const every = setInterval(flush, 30000);
  context.subscriptions.push(bar, { dispose: () => { clearInterval(every); clearTimeout(timer); clearTimeout(llmTimer); inflight?.abort(); flush(); } },
    vscode.window.onDidChangeTextEditorSelection(schedule), vscode.workspace.onDidChangeTextDocument(schedule),
    vscode.window.onDidChangeTextEditorOptions(schedule), vscode.languages.onDidChangeDiagnostics(schedule),
    vscode.debug.onDidChangeActiveDebugSession(schedule), vscode.debug.onDidChangeBreakpoints(schedule),
    vscode.window.onDidChangeActiveTextEditor((e) => { schedule(); reread(e?.document); }),
    vscode.window.onDidChangeWindowState((w) => { if (w.focused) reread(vscode.window.activeTextEditor?.document); else flush(); }),
    vscode.workspace.onDidSaveTextDocument((doc) => { saved.set(doc.fileName, seconds()); reread(doc); }));
  reread(vscode.window.activeTextEditor?.document);
  schedule();
}

module.exports = {
  start, record, commands, flush,
  ran: (what, action, exit) => { lastRun = { what, action, exit, at: seconds() }; schedule(); },
  peek: () => ({ shown, ctx, lastError, calls }),
};
