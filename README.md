# dotfiles

My terminal setup in one repo: **alacritty** → **tmux** → **fish** → **neovim**, all in one dark pink palette, **Rosé Petal**.

```
alacritty/   terminal: font, window, keys            (README inside)
tmux/        Emacs-friendly prefix C-q, pill status bar, hint bar
fish/        framed prompt, abbreviations, eza / bat / rg as ls / cat / grep
nvim/        Lua config: LSP, Rust, C/C++, Markdown, `cute` colorscheme
theme/       palette.toml (the colours) + build.py (writes them out)
install.sh   links everything into ~/.config
```

## Install

```sh
git clone https://github.com/kitkatdafu/dotfiles.git ~/dotfiles
~/dotfiles/install.sh            # all four; or e.g. `install.sh tmux nvim`
~/dotfiles/install.sh -n         # dry run first, if you like
~/dotfiles/install.sh --plugins  # also install the Neovim plugins pinned in lazy-lock.json
```

`install.sh` makes `~/.config/<tool>` a symlink to `~/dotfiles/<tool>`, so edits in either place are the same file and show up in `git status`. Anything already at `~/.config/<tool>` is moved to `~/.config/<tool>.bak-<timestamp>` first. Its machine-local files are copied into the repo, where `.gitignore` keeps them out of git:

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

Each tool maps the names to its own roles in its own config (`fish/conf.d/pink_theme.fish`, `nvim/lua/cute/init.lua`, `tmux/main.conf`).

## How the pieces fit

- **Colours:** alacritty's 16 ANSI colours are the palette's, so anything that uses ANSI colours (`eza`, `ls`, `git`, `bat` with `BAT_THEME=ansi`, man pages) matches without its own theme. Neovim's `:terminal` uses the same 16, and fzf takes its colours from the fish palette variables.
- **True colour and underlines:** alacritty sends `TERM=xterm-256color`. tmux marks that as RGB-capable and enables `usstyle`, so Neovim's undercurl and coloured diagnostic underlines work inside tmux.
- **Keys:** tmux's prefix is `C-q` and it has no root-table bindings, so every Ctrl/Alt key reaches fish and Neovim. `escape-time 10` keeps `Esc`/Alt instant in Neovim, and `extended-keys` lets tmux pass through keys such as Shift+Return (alacritty sends `ESC CR`).
- **Focus and clipboard:** tmux forwards focus events, so Neovim reloads files that changed outside it. Yanks go to the system clipboard (wl-copy / xsel / pbcopy), or over OSC 52 through tmux (`set-clipboard on`) when there's no clipboard tool, for example over SSH.
- **Editor:** fish sets `EDITOR=nvim`, and `alt-e` edits the command line in it.
- **Glyphs:** the tmux pills, Neovim and the prompt use Nerd Font icons. Use PragmataPro with a Nerd Font fallback, or any Nerd Font (see `alacritty/local.toml`).

## Requirements

alacritty 0.14+, tmux 3.4+, fish 4.1+, Neovim 0.12+, git, and for fish eza, bat and ripgrep (`ls`, `cat`, `grep`). Optional: fzf, fd, zoxide. Python 3.11+ only to rebuild the theme. Install commands per OS are in [fish/README.md](fish/README.md#required-packages) and [nvim/README.md](nvim/README.md).
