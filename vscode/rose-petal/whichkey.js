// which-key: pause after <leader> (or <leader>r, …) and the next keys are listed.
// VSCodeVim runs a map that is also a prefix only once `vim.timeout` has passed,
// so keys typed without pausing never come through here.
const vscode = require("vscode");
const { catalogue, perform, pretty, keyOf } = require("./maps");

const GROUPS = {
  "<Space>c": "code / lsp", "<Space>d": "debug", "<Space>f": "find", "<Space>h": "git hunk", "<Space>m": "markdown",
  "<Space>r": "run / build (uv · cc · cargo)", "<Space>t": "test", "<Space>w": "window",
  "<Space>x": "diagnostics", "<Space><Tab>": "tabs",
};

let current = null;

function show(prefix, mode, lang, actions, outside) {
  const all = catalogue(mode, lang, actions);
  const pick = vscode.window.createQuickPick();
  let choices = new Map();

  const fill = (tokens) => {
    prefix = tokens;
    choices = new Map();
    for (const item of all) {
      if (item.tokens.length <= prefix.length || !prefix.every((t, i) => t === item.tokens[i])) continue;
      const next = item.tokens[prefix.length];
      if (item.tokens.length === prefix.length + 1) choices.set(next, item);
      else if (!choices.has(next)) choices.set(next, null); // a group
    }
    pick.title = pretty(keyOf(prefix));
    pick.value = "";
    pick.items = [...choices].map(([token, item]) => ({
      label: pretty(keyOf([token])), token, alwaysShow: true,
      description: item ? item.desc : `+${GROUPS[keyOf([...prefix, token])] || "more"}`,
    }));
  };
  const press = (token) => {
    if (!choices.has(token)) return pick.hide();
    const item = choices.get(token);
    if (!item) return fill([...prefix, token]);
    pick.hide();
    return perform(item, outside);
  };

  pick.onDidChangeValue((v) => v && press(v === " " ? "<space>" : v[0]));
  pick.onDidAccept(() => pick.selectedItems[0] && press(pick.selectedItems[0].token));
  pick.onDidHide(() => {
    vscode.commands.executeCommand("setContext", "rosePetal.whichKey", false);
    current = null;
    pick.dispose();
  });
  current = press;
  vscode.commands.executeCommand("setContext", "rosePetal.whichKey", true);
  fill(prefix);
  pick.show();
}

module.exports = { show, tab: () => current?.("<tab>") };
