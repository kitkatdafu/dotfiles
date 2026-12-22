# vscode

VS Code set up to look and work like the Neovim config next door: the same `<leader>` keys through [VSCodeVim](https://github.com/VSCodeVim/Vim), the same language servers and formatters, and the shared Rosé Petal palette.

```
settings.json      editor, languages, terminal, and every <leader> key
keybindings.json   keys outside the editor: file tree, terminal, completion menu
extensions.txt     what `install.sh --plugins vscode` installs
clangd.yaml        clangd user config: keeps -std=c++23 off loose .c files
rose-petal/        local extension: the theme, and the Neovim features VS Code lacks
  theme.template.json   colour roles; theme/build.py fills in the palette
  whichkey.js, su99est.js, extras.js   which-key; next-action hints; nyan cat, idle hover, cpplint
  run.sh                what <leader>r does per language (uv, cargo, cmake, clang)
```

## Install

```sh
./install.sh --plugins vscode   # from the repo root; plain `vscode` skips the marketplace extensions
```

Existing `settings.json` and `keybindings.json` are kept as `*.bak-<timestamp>`. Then run **Developer: Reload Window**. After changing the palette or anything in `rose-petal/`, run `theme/build.py` and `install.sh vscode` again.

`settings.json` is a link, so whatever VS Code writes there (Remote-SSH adds host names, for example) shows up in `git diff`. Look before you commit.

## Keys

`F1` or `<leader>?` lists every key, searchable. They follow the Neovim cheatsheet: `f` find, `c` code, `r` run, `t` test, `d` debug, `h` git hunk, `w` window, `<Tab>` tabs, `x` diagnostics.

| | Python | Rust | C / C++ |
|---|---|---|---|
| `<leader>rr` | `uv run` | `cargo run`, or `rustc` for a lone file | CMake project, or compile & run the file |
| `<leader>rs` | `uv sync` | this file with `rustc` | this file alone |
| `<leader>rb` / `rl` | — / re-run | `cargo build` / re-run | build / re-run |
| `<leader>ra` | `uv add` | `cargo add` | — |
| `<leader>ro` / `rz` | — | dev ↔ release | Debug ↔ Release / sanitizers |
| `<leader>tt` | nearest test | nearest test | `ctest` |
| `<leader>dR` | debug the file | pick & debug | build & debug |

Pause after `<leader>`, or after a group such as `<leader>r`, and a which-key list shows what can follow. With no file open, and in the file tree, `Space` opens that list at once. In the terminal, search boxes and other panels it types or acts as usual.

## From the Neovim config

- **su99est** sits in the status bar: the likeliest next action, then the keys of two more. `<leader>.` does the first, `<leader>n` toggles it, and hovering shows the reasons. **su99est: Why These, and Status** in the command palette shows the scoring. It starts from Neovim's history and then keeps its own in `~/.local/state/vscode/su99est`: keys and situations, never code or file names. Only keys mapped in `settings.json` are learned.
- **su99est's model** is off here even when `$OPENROUTER_API_KEY` is set. `"rosePetal.su99est.llm.enabled": true` turns it on; requests then include the 7 lines around the cursor unless `rosePetal.su99est.llm.sendCode` is `false`.
- **oil:** `-` opens the parent directory as a buffer. Edit it, `:w` to apply. `Enter` opens an entry, `Ctrl-T` opens it in a tab, `Ctrl-L` refreshes. This is the [oil.code](https://github.com/corwinm/oil.code) extension.
- **Hover on idle:** rest on a symbol for 3 seconds; `<leader>cH` toggles it.
- **cpplint** runs on open and save when installed (`uv tool install cpplint`); `<leader>rL` toggles it.
- **Nyan cat** walks along the status bar with your position in the file.

`rosePetal.nyan`, `rosePetal.autoHover`, `rosePetal.cpplint` and `rosePetal.su99est.enabled` turn each one off for good.

## Different from Neovim

- su99est is in the status bar and the idle hover opens next to the cursor: extensions can't draw floating windows in a corner.
- No HUD start screen.
- The terminal keeps every key, so `~` opens it but closing it is <kbd>Ctrl</kbd>+<kbd>`</kbd>.
- `<leader>hs` stages the line or selection, not the whole hunk.
- `<leader>cF` saves once without formatting instead of switching format-on-save off.
- Not mapped: `<leader>ci` (inlay hints), `cy` (clangd symbol info), `mt` / `mT` (Markdown tables) and crates.nvim's keys (Dependi shows versions inline).
- GitHub Copilot follows VS Code's own settings (on), while Neovim's is opt-in.
