// What VSCodeVim's key maps can't do on their own: pick an action by language.
//   rosePetal.run <action>   <leader>r keys: runs run.sh (or a VS Code command)
//   rosePetal.byLanguage     { rust: "cmd", cpp: "cmd", default: "cmd" }
//   rosePetal.debugStart     continue a paused session, else start one
//   rosePetal.debugBuild     build with debug info, then launch it
//   rosePetal.todo <1 | -1>   next / previous TODO comment (also highlighted)
//   rosePetal.keys           searchable cheatsheet of the vim.* key maps
//   rosePetal.scaffold       write a CMakeLists.txt or a .clangd
//   rosePetal.explain        rustc --explain for the error on this line
// Elsewhere: which-key (whichkey.js), su99est.js, and in extras.js the nyan cat,
// hover on idle and cpplint.
const vscode = require("vscode");
const fs = require("fs");
const os = require("os");
const path = require("path");
const maps = require("./maps");
const whichkey = require("./whichkey");
const extras = require("./extras");
const su99est = require("./su99est");

const SCRIPT = path.join(__dirname, "run.sh");
const CACHE = path.join(process.env.XDG_CACHE_HOME || path.join(os.homedir(), ".cache"), "vscode-run");

// Actions run.sh knows, per language. ask: prompt for text; pick: choose a file.
const CC = {
  rr: "build & run", rs: "build & run this file alone", rb: "build",
  rR: { label: "build & run with args", ask: "Arguments" },
  ri: { label: "build & run with stdin file", pick: "Use as stdin" },
  rg: "cmake configure", rc: "clean", tA: "ctest",
  rl: "re-run last", rp: "pick the program to run", rf: "show build settings",
  ro: "toggle Debug / Release", rz: "toggle sanitizers", rv: "language standard",
  rn: "write a .clangd", rP: "write a CMakeLists.txt", rL: "toggle cpplint",
};
const ACTIONS = {
  python: {
    rr: "uv run", ri: "ipython", rs: "uv sync", rl: "re-run last",
    ra: { label: "uv add", ask: "uv add (package names)" },
  },
  rust: {
    rr: "cargo run", rs: "rustc this file alone", rb: "cargo build",
    rR: { label: "cargo run with args", ask: "Arguments" },
    ri: { label: "cargo run with stdin file", pick: "Use as stdin" },
    rk: "cargo check", rx: "cargo clippy", rc: "cargo clean",
    ra: { label: "cargo add", ask: "cargo add (crate names)" },
    ru: "cargo update", rF: "cargo fmt --all", rd: "cargo doc", tA: "cargo test --workspace",
    rl: "re-run last", rp: "pick the program to run", rf: "show toolchain", ro: "toggle dev / release",
  },
  cpp: CC,
  c: CC,
};

// <leader>ro / rz / rv: for this window only, like the Neovim toggles.
const mode = { release: false, sanitize: false, cpp: "c++23", c: "c17" };
let last = null;

const say = (msg) => vscode.window.setStatusBarMessage(`✿ ${msg}`, 4000);

function language(doc) {
  const name = path.basename(doc.fileName);
  if (name === "Cargo.toml") return "rust";
  if (name === "CMakeLists.txt") return "cpp";
  return doc.languageId;
}

function execute(action, label, file, args) {
  const env = { RELEASE: mode.release ? "1" : "", SANITIZE: mode.sanitize ? "1" : "", STD_CPP: mode.cpp, STD_C: mode.c };
  const folder = vscode.workspace.getWorkspaceFolder(vscode.Uri.file(file));
  const task = new vscode.Task(
    { type: "rosePetal", action }, folder || vscode.TaskScope.Workspace, label, "run",
    new vscode.ProcessExecution("/bin/bash", [SCRIPT, action, file, ...args], { cwd: path.dirname(file), env }), []
  );
  task.presentationOptions = { focus: true, clear: true, showReuseMessage: false };
  return vscode.tasks.executeTask(task);
}

async function run(action = "rr") {
  if (action === "ro" || action === "rz") {
    const key = action === "ro" ? "release" : "sanitize";
    mode[key] = !mode[key];
    return say(action === "ro" ? `build: ${mode.release ? "Release" : "Debug"}` : `sanitizers: ${mode.sanitize ? "on" : "off"}`);
  }
  if (action === "rL") return say(extras.toggleLint());
  if (action === "rn" || action === "rP") return scaffold(action);
  if (action === "rv") {
    const c = vscode.window.activeTextEditor?.document.languageId === "c";
    const std = await vscode.window.showQuickPick(c ? ["c11", "c17", "c23"] : ["c++17", "c++20", "c++23", "c++26"], { title: "Standard for single files" });
    if (std) { mode[c ? "c" : "cpp"] = std; say(`-std=${std}`); }
    return;
  }
  if (action === "rl") return last ? execute(...last) : say("nothing has run yet");

  const doc = vscode.window.activeTextEditor?.document;
  if (!doc || doc.uri.scheme !== "file") return say("open a file first");
  const lang = language(doc);
  const spec = ACTIONS[lang]?.[action];
  if (!spec) return say(`<leader>${action} does nothing in ${lang} files`);

  const args = [];
  if (spec.ask) {
    const text = await vscode.window.showInputBox({ prompt: spec.ask });
    if (!text) return;
    args.push(text);
  } else if (spec.pick) {
    const picked = await vscode.window.showOpenDialog({ openLabel: spec.pick, defaultUri: vscode.Uri.file(path.dirname(doc.fileName)) });
    if (!picked) return;
    args.push(picked[0].fsPath);
  }
  await vscode.workspace.saveAll(false);
  const job = [action, spec.label || spec, doc.fileName, args];
  if (action !== "rp" && action !== "rf") last = job;
  return execute(...job);
}

async function byLanguage(map) {
  const doc = vscode.window.activeTextEditor?.document;
  const lang = doc ? language(doc) : "default";
  const target = map[lang] ?? map.default;
  if (!target) return say(`no action for ${lang} files`);
  const [command, ...args] = [].concat(target);
  return vscode.commands.executeCommand(command, ...args);
}

function debugStart() {
  return vscode.commands.executeCommand(
    vscode.debug.activeDebugSession ? "workbench.action.debug.continue" : "workbench.action.debug.start"
  );
}

async function debugBuild() {
  const doc = vscode.window.activeTextEditor?.document;
  if (!doc || doc.uri.scheme !== "file") return say("open a file first");
  const lang = language(doc);
  if (lang === "python") return vscode.commands.executeCommand("debugpy.debugInTerminal");
  if (lang === "rust") return vscode.commands.executeCommand("rust-analyzer.debug");
  if (lang !== "cpp" && lang !== "c") return say(`no debugger set up for ${lang} files`);

  await vscode.workspace.saveAll(false);
  // run.sh writes the binary it built to this file.
  const target = path.join(CACHE, "debug-target");
  fs.rmSync(target, { force: true });
  const execution = await execute("debug", "build for debugging", doc.fileName, []);
  const code = await new Promise((resolve) => {
    const sub = vscode.tasks.onDidEndTaskProcess((e) => {
      if (e.execution !== execution) return;
      sub.dispose();
      resolve(e.exitCode);
    });
  });
  if (code !== 0 || !fs.existsSync(target)) return;
  const program = fs.readFileSync(target, "utf8").trim();
  return vscode.debug.startDebugging(vscode.workspace.getWorkspaceFolder(doc.uri), {
    type: "lldb", request: "launch", name: path.basename(program), program, cwd: path.dirname(doc.fileName),
  });
}

async function keys() {
  const items = [];
  for (const [mode, title] of [["n", "Normal"], ["x", "Visual"], ["i", "Insert"]]) {
    items.push({ label: title, kind: vscode.QuickPickItemKind.Separator });
    for (const m of maps.catalogue(mode)) items.push({ label: maps.pretty(m.key), description: m.desc, commands: m.map.commands });
  }
  const chosen = await vscode.window.showQuickPick(items, { title: "◆ Rosé Petal keys", placeHolder: "␣ is <leader>; Enter runs it", matchOnDescription: true });
  for (const c of chosen?.commands || []) {
    if (typeof c === "string" && c.startsWith(":")) continue;
    await vscode.commands.executeCommand(c.command || c, ...[].concat(c.args ?? []));
  }
}

const CLANGD = () => `# Written by VS Code's <leader>rn. Safe to edit or delete.
# A compile_commands.json takes precedence over CompileFlags below.
CompileFlags:
  Add: [-Wall, -Wextra, -Wpedantic]
---
If:
  PathMatch: ['.*\\.(cpp|cxx|cc|hpp|hxx|hh|h|ipp|tpp|inl)']
CompileFlags:
  Add: [-xc++, -std=${mode.cpp}]
---
If:
  PathMatch: ['.*\\.c']
CompileFlags:
  Add: [-std=${mode.c}]
---
Diagnostics:
  UnusedIncludes: None
  MissingIncludes: None
  ClangTidy:
    Add: [bugprone-*, performance-*, modernize-*, readability-*]
    Remove: [modernize-use-trailing-return-type, readability-identifier-length, readability-magic-numbers]
`;
const CMAKE = (name) => `cmake_minimum_required(VERSION 3.20)
project(${name} LANGUAGES CXX)

set(CMAKE_CXX_STANDARD ${mode.cpp.replace("c++", "")})
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

file(GLOB SOURCES CONFIGURE_DEPENDS *.cpp *.cc *.cxx)
add_executable(${name} \${SOURCES})
target_compile_options(${name} PRIVATE -Wall -Wextra -Wpedantic)

# enable_testing()
# add_test(NAME smoke COMMAND ${name})
`;

// <leader>rn: .clangd in the project root. <leader>rP: CMakeLists.txt next to the file.
async function scaffold(action) {
  const doc = vscode.window.activeTextEditor?.document;
  if (!doc || doc.uri.scheme !== "file" || !["c", "cpp"].includes(language(doc))) return say("open a C or C++ file first");
  const dir = path.dirname(doc.fileName);
  let file, text;
  if (action === "rP") {
    file = path.join(dir, "CMakeLists.txt");
    text = CMAKE(path.basename(dir).replace(/\W/g, "_"));
  } else {
    file = path.join(vscode.workspace.getWorkspaceFolder(doc.uri)?.uri.fsPath || dir, ".clangd");
    text = CLANGD();
  }
  if (fs.existsSync(file)) say(`${path.basename(file)} already exists: opened it`);
  else {
    fs.writeFileSync(file, text);
    const ignore = path.join(dir, ".gitignore");
    if (action === "rP" && !fs.existsSync(ignore)) fs.writeFileSync(ignore, "build/\n.cache/\ncompile_commands.json\n");
  }
  return vscode.window.showTextDocument(vscode.Uri.file(file));
}

function explain() {
  const editor = vscode.window.activeTextEditor;
  if (!editor) return;
  const line = editor.selection.active.line;
  const here = vscode.languages.getDiagnostics(editor.document.uri).filter((d) => d.range.start.line <= line && line <= d.range.end.line);
  const code = here.map((d) => String(d.code?.value ?? d.code ?? "")).find((c) => /^E\d{4}$/.test(c));
  if (code) return execute("explain", `rustc --explain ${code}`, editor.document.fileName, [code]);
  const link = here.find((d) => d.code?.target)?.code.target; // clippy lints
  return link ? vscode.env.openExternal(link) : say("no rustc error code on this line");
}

// ── TODO comments, as todo-comments.nvim: `TODO:` etc., colon included ──
const TODO = /\b(TODO|FIXME|FIX|HACK|NOTE)(?=:)/g;
const TODO_COLOUR = {
  TODO: "editorInfo.foreground", FIXME: "editorError.foreground", FIX: "editorError.foreground",
  HACK: "editorWarning.foreground", NOTE: "editorGutter.addedBackground",
};

const todos = (doc) => [...doc.getText().matchAll(TODO)].map((m) => ({ tag: m[1], at: m.index }));

function todo(step = 1) {
  const editor = vscode.window.activeTextEditor;
  if (!editor) return;
  const here = editor.document.offsetAt(editor.selection.active);
  const spots = todos(editor.document).map((t) => t.at);
  const next = step > 0 ? spots.find((at) => at > here) : spots.reverse().find((at) => at < here);
  if (next === undefined) return say("no more todo comments");
  const pos = editor.document.positionAt(next);
  editor.selection = new vscode.Selection(pos, pos);
  editor.revealRange(new vscode.Range(pos, pos), vscode.TextEditorRevealType.InCenterIfOutsideViewport);
}

function highlightTodos(context) {
  const styles = Object.entries(TODO_COLOUR).map(([tag, colour]) => [tag, vscode.window.createTextEditorDecorationType({
    backgroundColor: new vscode.ThemeColor(colour), color: new vscode.ThemeColor("editor.background"), fontWeight: "bold",
  })]);
  const paint = () => {
    for (const editor of vscode.window.visibleTextEditors) {
      const doc = editor.document;
      const found = todos(doc);
      for (const [tag, style] of styles) {
        editor.setDecorations(style, found.filter((t) => t.tag === tag)
          .map((t) => new vscode.Range(doc.positionAt(t.at), doc.positionAt(t.at + tag.length + 1))));
      }
    }
  };
  let timer;
  const soon = () => { clearTimeout(timer); timer = setTimeout(paint, 200); };
  context.subscriptions.push(...styles.map(([, style]) => style),
    vscode.window.onDidChangeVisibleTextEditors(soon), vscode.workspace.onDidChangeTextDocument(soon));
  paint();
}

exports.activate = (context) => {
  highlightTodos(context);
  extras.nyan(context);
  extras.autoHover(context);
  extras.cpplint(context);
  su99est.start(context, { language, actions: ACTIONS });
  context.subscriptions.push(vscode.tasks.onDidEndTaskProcess((e) => {
    const { type, action } = e.execution.task.definition;
    if (type === "rosePetal") su99est.ran(e.execution.task.name, action, e.exitCode ?? 1);
  }));
  const whichKey = (arg) => {
    const prefix = Array.isArray(arg) ? arg : ["<leader>"];
    const outside = !!arg?.outside || !vscode.window.activeTextEditor;
    const editor = vscode.window.activeTextEditor;
    return whichkey.show(prefix, editor?.selection.isEmpty === false ? "x" : "n", editor && language(editor.document), ACTIONS, outside);
  };
  for (const [name, fn] of Object.entries({
    run, byLanguage, debugStart, debugBuild, keys, todo, explain, scaffold, whichKey, whichKeyTab: whichkey.tab,
    did: su99est.record, toggleHover: () => say(extras.toggleHover()), ...su99est.commands,
  })) {
    context.subscriptions.push(vscode.commands.registerCommand(`rosePetal.${name}`, fn));
  }
  return { su99est: su99est.peek, hover: extras.hoverShown }; // for tests
};
exports.deactivate = su99est.flush;
