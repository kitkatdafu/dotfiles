// Small things from the Neovim config: the nyan cat, hover on idle, cpplint.
const vscode = require("vscode");
const fs = require("fs");
const os = require("os");
const path = require("path");
const { execFile } = require("child_process");

const setting = (name) => vscode.workspace.getConfiguration("rosePetal").get(name);
// VSCodeVim shows insert mode as a line cursor (see vim.cursorStylePerMode).
const inserting = (editor) => editor.options.cursorStyle === vscode.TextEditorCursorStyle.Line;

// ── nvim/lua/cute/nyan.lua: the cat walks with your position in the file ──
function nyan(context) {
  const FACES = ["(*^ｰﾟ)ﾆｬﾝ", "( ^ｰ^)ﾆｬﾝ", "ﾆｬﾝ(^ｰ^ )", "ﾆｬﾝ(ﾟｰ^*)"];
  const WIDTH = 12;
  const bar = vscode.window.createStatusBarItem("rosePetal.nyan", vscode.StatusBarAlignment.Right, 1000);
  bar.name = "Nyan cat";
  bar.color = new vscode.ThemeColor("focusBorder");
  let tick = 0;
  const draw = () => {
    const editor = vscode.window.activeTextEditor;
    if (!editor || !setting("nyan")) return bar.hide();
    const total = editor.document.lineCount;
    const at = total > 1 ? Math.floor((editor.selection.active.line / (total - 1)) * WIDTH) : 0;
    bar.text = "|".repeat(at) + FACES[tick % FACES.length] + "-".repeat(WIDTH - at);
    bar.show();
  };
  const timer = setInterval(() => {
    if (!vscode.window.state.focused) return;
    tick++;
    draw();
  }, 500);
  context.subscriptions.push(bar, { dispose: () => clearInterval(timer) },
    vscode.window.onDidChangeTextEditorSelection(draw), vscode.window.onDidChangeActiveTextEditor(draw));
  draw();
}

// ── nvim/lua/plugins/lsp.lua 4c: rest on a symbol for 3s to see its hover ──
const hover = { off: false, timer: null, shown: false };

function autoHover(context) {
  const arm = (e) => {
    clearTimeout(hover.timer);
    if (hover.shown) {
      hover.shown = false;
      vscode.commands.executeCommand("editor.action.hideHover");
    }
    const editor = e.textEditor;
    if (hover.off || !setting("autoHover") || editor !== vscode.window.activeTextEditor) return;
    hover.timer = setTimeout(() => {
      if (editor !== vscode.window.activeTextEditor || !vscode.window.state.focused) return;
      if (inserting(editor) || !editor.selection.isEmpty || !editor.document.getWordRangeAtPosition(editor.selection.active)) return;
      hover.shown = true;
      vscode.commands.executeCommand("editor.action.showHover", { focus: "noAutoFocus" });
    }, 3000);
  };
  context.subscriptions.push(vscode.window.onDidChangeTextEditorSelection(arm),
    vscode.workspace.onDidChangeTextDocument(() => clearTimeout(hover.timer)), { dispose: () => clearTimeout(hover.timer) });
}

function toggleHover() {
  hover.off = !hover.off;
  clearTimeout(hover.timer);
  return `auto-hover ${hover.off ? "off" : "on"}`;
}

// ── nvim/lua/config/cc.lua 9b: cpplint (Google style) on open and save ──
const lint = { off: false, found: null, running: new Map() };

function cpplintPath() {
  return [...(process.env.PATH || "").split(":"), path.join(os.homedir(), ".local/bin")]
    .map((dir) => path.join(dir, "cpplint")).find((p) => fs.existsSync(p));
}

function lintDocument(doc) {
  if (lint.off || !setting("cpplint") || doc.languageId !== "cpp" || doc.uri.scheme !== "file") return;
  const bin = cpplintPath();
  if (!bin) return;
  const file = doc.fileName;
  lint.running.get(file)?.kill(); // a newer save supersedes it
  const job = execFile(bin, ["--quiet", file], { cwd: path.dirname(file) }, (_err, stdout, stderr) => {
    if (lint.running.get(file) !== job) return;
    lint.running.delete(file);
    if (job.killed || lint.off) return;
    const diagnostics = [];
    for (const line of `${stderr}\n${stdout}`.split("\n")) {
      if (!line.startsWith(`${file}:`)) continue;
      const m = line.slice(file.length + 1).match(/^(\d+):\s+(.*?)\s+\[([^\]]+)\]\s+\[(\d)\]\s*$/);
      if (!m) continue;
      const row = Math.min(Math.max(Number(m[1]) - 1, 0), doc.lineCount - 1);
      // confidence 1-5: only the near-certain ones are warnings
      const d = new vscode.Diagnostic(doc.lineAt(row).range, m[2],
        Number(m[4]) >= 4 ? vscode.DiagnosticSeverity.Warning : vscode.DiagnosticSeverity.Information);
      d.source = "cpplint";
      d.code = m[3];
      diagnostics.push(d);
    }
    lint.found.set(doc.uri, diagnostics);
  });
  lint.running.set(file, job);
}

function cpplint(context) {
  lint.found = vscode.languages.createDiagnosticCollection("cpplint");
  context.subscriptions.push(lint.found, vscode.workspace.onDidOpenTextDocument(lintDocument),
    vscode.workspace.onDidSaveTextDocument(lintDocument), vscode.workspace.onDidCloseTextDocument((d) => lint.found.delete(d.uri)));
  vscode.workspace.textDocuments.forEach(lintDocument);
}

function toggleLint() {
  lint.off = !lint.off;
  if (lint.off) lint.found.clear();
  else vscode.workspace.textDocuments.forEach(lintDocument);
  return `cpplint ${lint.off ? "off" : cpplintPath() ? "on" : "isn't installed: uv tool install cpplint"}`;
}

module.exports = { nyan, autoHover, hoverShown: () => hover.shown, toggleHover, cpplint, toggleLint, inserting };
