// The vim.* key maps from settings.json, as a catalogue: what each key does in
// the current language. Shared by the cheatsheet, which-key and su99est.
const vscode = require("vscode");

const SPECIAL = { "<leader>": "<Space>", "<space>": "<Space>", "<tab>": "<Tab>" };
const SETTINGS = {
  n: ["normalModeKeyBindingsNonRecursive", "normalModeKeyBindings"],
  x: ["visualModeKeyBindingsNonRecursive", "visualModeKeyBindings"],
  i: ["insertModeKeyBindings"],
};

// "<Space>rr": the spelling Neovim's su99est uses, so histories are compatible.
const keyOf = (tokens) => tokens.map((t) => SPECIAL[t.toLowerCase()] || t).join("");
const pretty = (key) => key.replaceAll("<Space>", "␣").replaceAll("<Tab>", "⇥");

/** Maps with a `desc` that do something in `lang` (undefined: any language). */
function catalogue(mode, lang, actions) {
  const vim = vscode.workspace.getConfiguration("vim");
  const out = [];
  for (const setting of SETTINGS[mode]) {
    for (const m of vim.get(setting) || []) {
      if (!m.desc) continue;
      let desc = m.desc;
      for (const c of m.commands || []) {
        const arg = [].concat(c.args ?? [])[0];
        if (c.command === "rosePetal.run" && lang) {
          const spec = actions[lang]?.[arg];
          desc = spec ? spec.label || spec : null;
        } else if (c.command === "rosePetal.byLanguage" && lang && !(arg[lang] || arg.default)) desc = null;
      }
      if (desc) out.push({ tokens: m.before, key: keyOf(m.before), desc, map: m });
    }
  }
  return out;
}

/** Do what the map does, through VSCodeVim, so visual selections work too. */
async function perform(item, outside) {
  if (outside) { // no editor has the focus, so VSCodeVim can't
    for (const c of item.map.commands || []) {
      if (typeof c === "string" ? !c.startsWith(":") : c.command) await vscode.commands.executeCommand(c.command || c, ...[].concat(c.args ?? []));
    }
    return;
  }
  const commands = (item.map.commands || []).map((c) => (typeof c === "string" ? { command: c } : c));
  return vscode.commands.executeCommand("vim.remap", { after: item.map.after, commands });
}

module.exports = { catalogue, perform, pretty, keyOf };
