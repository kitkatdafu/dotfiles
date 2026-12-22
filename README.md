# dotfiles

My terminal setup in one repo: **alacritty** → **tmux** → **fish** → **neovim**, plus **VS Code** to match, all in one light pink palette, **Rosé Petal**, dressed as a cyberpunk HUD: slanted status pills, live system gauges, a boot sequence, an angular prompt and an idle digital-rain screensaver.

```
alacritty/   terminal: font, window, keys            (README inside)
tmux/        Emacs-friendly prefix C-q, HUD status bar, hint bar, screensaver
fish/        framed prompt, abbreviations, eza / bat / rg as ls / cat / grep
nvim/        Lua config: LSP, Rust, C/C++, Markdown, `cute` colorscheme, HUD start screen
vscode/      the Neovim keys and behaviour in VS Code, Rosé Petal theme extension
theme/       palette.toml (the colours) + build.py (writes them out)
install.sh   links everything into ~/.config (VS Code: its User folder)
```

## Install

```sh
git clone https://github.com/kitkatdafu/dotfiles.git ~/dotfiles
~/dotfiles/install.sh            # all five; or e.g. `install.sh tmux nvim`
~/dotfiles/install.sh -n         # dry run first, if you like
~/dotfiles/install.sh --plugins  # also install the pinned Neovim plugins and the VS Code extensions
```

`install.sh` makes `~/.config/<tool>` a symlink to `~/dotfiles/<tool>`, so edits in either place are the same file and show up in `git status`. VS Code's `settings.json` and `keybindings.json` are linked into its own User folder the same way. Anything already at `~/.config/<tool>` is moved to `~/.config/<tool>.bak-<timestamp>` first. Its machine-local files are copied into the repo, where `.gitignore` keeps them out of git:

| Tool | Local, untracked file |
|---|---|
| fish | `fish_variables`, `conf.d/local.fish` |
| nvim | `lua/config/local.lua` |
| tmux | `local.conf` |
| alacritty | `local.toml` (written for you with a Nerd Font when PragmataPro isn't installed) |

The script is safe to re-run. It also reloads a running tmux server and warns when a tool isn't installed or fish isn't your login shell.

## One palette

`theme/palette.toml` is the only place colours are defined. Each colour has a name (`bg`, `surface2`, `pink`, `hot`, `lavender`, `muted`, the 16 ANSI colours, …) that means the same thing in every tool:

```sh
theme/build.py            # regenerate after editing palette.toml
theme/build.py --preview  # swatches in the terminal
theme/build.py --check    # exit 1 if a generated file is stale
```

It writes these files (generated, but committed so installing needs no Python):

| File | Used by |
|---|---|
| `alacritty/theme.toml` | alacritty `[general] import` |
| `tmux/theme.conf`, `tmux/theme.sh` | `tmux.conf` (`$THEME_*`), the `C-q ?` popup |
| `nvim/lua/cute/palette.lua` | `:colorscheme cute`, the lualine theme |
| `fish/conf.d/00_palette.fish` | `$theme_*` in the prompt, syntax colours, fzf |
| `vscode/rose-petal/themes/…json` | the VS Code theme (roles in `theme.template.json`; re-run `install.sh vscode` after a change) |

Each tool maps the names to its own roles in its own config (`fish/conf.d/pink_theme.fish`, `nvim/lua/cute/init.lua`, `tmux/main.conf`).

## Cyberpunk HUD

The colours stay Rosé Petal (light); the look and the extras are a cyberpunk HUD. Each piece can be turned off on its own:

| Where | What | Turn off |
|---|---|---|
| alacritty | 92% opacity with background blur (macOS, KDE Wayland), wide padding, blinking block cursor | `opacity = 1.0` under `[window]` in `alacritty/local.toml` |
| tmux | slanted pills, heavy borders, live CPU / memory / network / battery gauges (`tmux/hud.sh`, terminals ≥ 150 columns) | `set -g @hud off` in `tmux/local.conf` |
| tmux | digital-rain screensaver after 5 idle minutes, `C-q Z` now (`tmux/screensaver.sh`; cmatrix if installed) | `set -g lock-after-time 0` in `tmux/local.conf` |
| fish | HUD prompt: `┏━ ┣━ ┗━` frame and slanted pills for host, folder, git, env, exit code, duration and clock | — |
| fish | "system online" boot banner with host, kernel, uptime, load and memory when a shell starts | `boot off` |
| Neovim | start screen with logo, system readouts and one-key actions; slanted statusline sections | `vim.g.cute_start = false` in `nvim/lua/config/local.lua` |

Details are in each tool's README.

## How the pieces fit

- **Colours:** alacritty's 16 ANSI colours are the palette's, so anything that uses ANSI colours (`eza`, `ls`, `git`, `bat` with `BAT_THEME=ansi`, man pages) matches without its own theme. Neovim's `:terminal` uses the same 16, and fzf takes its colours from the fish palette variables.
- **True colour and underlines:** alacritty sends `TERM=xterm-256color`. tmux marks that as RGB-capable and enables `usstyle`, so Neovim's undercurl and coloured diagnostic underlines work inside tmux.
- **Keys:** tmux's prefix is `C-q` and it has no root-table bindings, so every Ctrl/Alt key reaches fish and Neovim. `escape-time 10` keeps `Esc`/Alt instant in Neovim, and `extended-keys` lets tmux pass through keys such as Shift+Return (alacritty sends `ESC CR`).
- **Focus and clipboard:** tmux forwards focus events, so Neovim reloads files that changed outside it. Yanks go to the system clipboard (wl-copy / xsel / pbcopy), or over OSC 52 through tmux (`set-clipboard on`) when there's no clipboard tool, for example over SSH.
- **Editor:** fish sets `EDITOR=nvim`, and `alt-e` edits the command line in it.
- **Glyphs:** the slanted tmux pills, the fish prompt pills, Neovim's statusline and icons use Nerd Font glyphs, so a Nerd Font is required. Use PragmataPro with a Nerd Font fallback, or any Nerd Font (see `alacritty/local.toml`).

## Requirements

alacritty 0.14+, tmux 3.4+, fish 4.1+, Neovim 0.12+, git, and for fish eza, bat and ripgrep (`ls`, `cat`, `grep`). Optional: fzf, fd, zoxide, cmatrix (tmux screensaver; a built-in one is used without it). Python 3.11+ only to rebuild the theme. Install commands per OS are in [fish/README.md](fish/README.md#required-packages) and [nvim/README.md](nvim/README.md).
