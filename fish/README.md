# 🌸 fish

A minimal, pink [fish shell](https://fishshell.com) config in the shared Rosé Petal palette that works the same on macOS and Linux.

```
╭─ ~/.co/fish ⟩ main *? ⟩ ◆ myenv                     ⧗ 2m14s 20:18
├─ → accept │ alt-f word │ tab complete │ ctrl-r history │ alt-s sudo
╰─▶
```

## Features

- **Framed prompt**: the folder in pink, then the git branch in cyan with its status (`*` changed in yellow, `+` staged, `?` untracked, `⇡⇣` ahead/behind) and the active venv or conda/micromamba env. The `▶` turns red after a failed command.
- **Right prompt**: the exit code after a failure, how long the last command took (over 2s), `⚙` while background jobs run, and a dim clock.
- **Key-binding hints**: a dim cheatsheet line in the middle of the live prompt. It drops items to fit narrow terminals. Run `hints` to turn it off or on; the choice is remembered.
- **Transient prompt**: old prompts shrink to a single `▶`, so scrollback stays clean.
- **`user@host`** only appears over SSH or as root.
- **No special font needed**: the frame and symbols are plain Unicode.
- **Rosé Petal colours** (shared with alacritty, tmux and Neovim) for syntax highlighting, the tab-completion menu, autosuggestions and fzf.
- **Abbreviations** that expand as you type, so history shows the full command (see below).
- **Works on both systems**: Homebrew (Apple Silicon, Intel, Linuxbrew) is found on its own, and paths and tools are only used if present.

## Install

```fish
# back up any existing config first
mv ~/.config/fish ~/.config/fish.bak
./install.sh fish   # from the dotfiles repo root; links ~/.config/fish here
fish_update_completions   # build tab completions from your man pages
```

Needs fish 4.1 or newer (for the transient prompt). Use a terminal with true colour.

### Required packages

| Package | Used for |
|---|---|
| [`fish`](https://fishshell.com) ≥ 4.1 | the shell |
| [`neovim`](https://neovim.io) | `$EDITOR` / `$VISUAL` / `$SUDO_EDITOR`: git, `sudoedit`, `alt-e`, the `v` abbreviation |
| [`eza`](https://github.com/eza-community/eza) | `ls`, `ll`, `la`, `lt` (tree), with icons and git status. eza is the maintained fork of `exa`; plain `exa` also works |
| [`bat`](https://github.com/sharkdp/bat) | `cat`, with syntax highlighting (Debian/Ubuntu install it as `batcat`, which is found too) |
| [`ripgrep`](https://github.com/BurntSushi/ripgrep) | `grep` (`rg --smart-case`) |

### Optional packages

| Package | What you get |
|---|---|
| [`fzf`](https://github.com/junegunn/fzf) | `ctrl-r` fuzzy history, `ctrl-t` file picker, `alt-c` fuzzy cd |
| [`zoxide`](https://github.com/ajeetdsouza/zoxide) | `cd` jumps to frequently used folders |
| [`fd`](https://github.com/sharkdp/fd) | faster file search for fzf |

```sh
# macOS
brew install fish neovim eza bat ripgrep fzf zoxide fd
# Debian 13 / Ubuntu 24.04+  (apt's neovim is too old for ../nvim: see its README)
sudo apt install fish neovim eza bat ripgrep fzf zoxide fd-find
# Fedora  (eza isn't packaged: `cargo install eza`)
sudo dnf install fish neovim bat ripgrep fzf zoxide fd-find
# Arch
sudo pacman -S fish neovim eza bat ripgrep fzf zoxide fd
```

Anything missing is skipped: without eza/exa, bat or ripgrep, `ls`, `cat` and `grep`
are the system ones (with colour where possible).

### ls, cat and grep

`ls`, `cat` and `grep` are aliases, so they run eza, bat and ripgrep. The originals
are still there as `command ls`, `command cat` and `command grep`; use them when you
need exact POSIX behaviour, since ripgrep's flags differ from grep's (it searches
folders recursively by default, `-r` means `--replace`, `-E` means `--encoding`).
Scripts are unaffected: they run in non-interactive shells, where the aliases aren't
defined.

## Key bindings

| Key | Action |
|---|---|
| `→` / `ctrl-f` | accept the autosuggestion |
| `alt-→` / `alt-f` | accept one word of it |
| `tab` | completion menu |
| `ctrl-r` | search history |
| `alt-s` | put `sudo` in front |
| `alt-e` | edit the command in `$EDITOR` |
| `alt-h` / `F1` | man page for the current command |
| `ctrl-z` | bring the last background job back |

## Abbreviations

| Type | Expands to |
|---|---|
| `..` `...` `....` | `cd ..`, `cd ../..`, … |
| `-` | `cd -` |
| `v` | `nvim` |
| `md` | `mkdir -p` |
| `g` | `git` |
| `gs` | `git status -sb` |
| `ga` / `gaa` | `git add` / `git add -A` |
| `gc` | `git commit -m "…"` (cursor between the quotes) |
| `gca` | `git commit --amend --no-edit` |
| `gco` / `gsw` / `gb` | `git checkout` / `git switch` / `git branch` |
| `gd` / `gds` | `git diff` / `git diff --staged` |
| `gl` | `git log --oneline --graph --decorate -20` |
| `gp` / `gpl` | `git push` / `git pull --rebase` |
| `gst` | `git stash` |
| `!!` / `!$` | the last command / its last argument |

`cp`, `mv` and `rm` expand to their interactive (`-i` / `-I`) forms.

## Functions

| Command | Does |
|---|---|
| `mkcd dir` | create a folder and cd into it |
| `up [n]` | go up `n` folders |
| `extract file…` | unpack tar, zip, gz, bz2, xz, zst, 7z and rar |
| `hints [on\|off]` | show or hide the key-binding hint line |
| `copy [text]` | copy arguments or piped input to the clipboard (pbcopy, wl-copy, xclip, xsel) |

## Layout

```
config.fish               environment, PATH, tools, key bindings, abbreviations
conf.d/00_palette.fish    shared palette (generated by ../theme/build.py)
conf.d/pink_theme.fish    all highlight / pager / git colours
conf.d/rustup.fish        loads cargo's env if Rust is installed
functions/                the prompt and small helper commands
```

## Customise

Colours come from the shared Rosé Petal palette in `../theme/palette.toml`, also used by alacritty, tmux and Neovim. `theme/build.py` writes them to `conf.d/00_palette.fish` as `theme_*` variables (`theme_pink`, `theme_cyan`, `theme_muted`, …), and `conf.d/pink_theme.fish` maps them to highlight roles:

| Variable | Used for |
|---|---|
| `theme_pink` | commands, current folder, `▶` |
| `theme_magenta` | keywords, operators, redirections |
| `theme_lavender` | options, prompt frame, durations |
| `theme_cyan` | git branch, strings, hint keys |
| `theme_yellow` | unstaged git changes |
| `theme_red` | errors |
| `theme_fg` | normal text |
| `theme_muted` / `theme_overlay` | comments / autosuggestions, hints, clock |
| `theme_surface2` | selection background |

To change a colour everywhere, edit the palette, run `theme/build.py`, and open a new shell. Machine-specific settings can go in a new `conf.d/local.fish`.
