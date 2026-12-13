# ◆ fish

A [fish shell](https://fishshell.com) config styled as a cyberpunk HUD, in the shared light Rosé Petal palette, matching the tmux status bar. Works the same on macOS and Linux.

```
 ▓▒░ ROSÉ//PETAL ░▒▓  fish 4.9.3 · uplink established
 [ OK ] host ....... reid@workstation
 [ OK ] kernel ..... Linux 6.12.0 · x86_64
 [ OK ] uptime ..... 1d 1h 45m
 [ OK ] load ....... 0.58 0.51 0.51
 [ OK ] memory ..... ▰▰▱▱▱ 36%  11/30.5 GiB
 >> system online_

┏━ ◢ 󰒋 workstation ◤ ◢ ~/.co/fish ◤ ◢ ⎇ main *? ◤ ◢ ◆ myenv ◤  ◢ ⧗ 2m14s ◤◢ 20:18 ◤
┣━ → accept │ alt-f word │ tab complete │ ctrl-r history │ alt-s sudo
┗━▶
```

(`◢ ◤` stand for the Nerd Font slants that shape each pill, the same as tmux's.)

## Features

- **HUD prompt**: a heavy `┏━ ┣━ ┗━` frame with slanted pills, shaped and coloured like the tmux status bar: the hostname, then the folder in the pink "active" pill, then the git branch with its status (`*` changed, `+` staged, `?` untracked, `⇡⇣` ahead/behind) and the active venv or conda/micromamba env. The `▶` turns red after a failed command.
- **Boot banner**: each new shell opens with a short "system online" sequence: host, kernel, uptime, load and a memory gauge, typed in line by line (about 0.15 s). `boot off` turns it off for new shells, `boot on` back on, `boot` shows it now. It is skipped inside Neovim's `:terminal`.
- **Right prompt**: pills for the exit code after a failure, how long the last command took (over 2s), `⚙ n` while background jobs run, and the clock.
- **Key-binding hints**: a dim cheatsheet line in the middle of the live prompt. It drops items to fit narrow terminals. Run `hints` to turn it off or on; the choice is remembered.
- **Transient prompt**: old prompts shrink to a single `▶`, so scrollback stays clean.
- **Hostname** is always shown; over SSH it becomes a lavender `user@host` pill, and as root a hot-pink one.
- **Needs a Nerd Font** for the pill slants (the same requirement as tmux; see `../alacritty/local.toml`).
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
| `boot [on\|off]` | show the boot banner now, or turn it on/off for new shells |
| `copy [text]` | copy arguments or piped input to the clipboard (pbcopy, wl-copy, xclip, xsel) |

## Layout

```
config.fish               environment, PATH, tools, key bindings, abbreviations
conf.d/00_palette.fish    shared palette (generated by ../theme/build.py)
conf.d/pink_theme.fish    all highlight / pager / git colours
conf.d/rustup.fish        loads cargo's env if Rust is installed
functions/
  fish_prompt.fish        HUD prompt (frame + pills); fish_right_prompt.fish the right side
  __pink_pill.fish        one slanted pill, shaped like the tmux status-bar pills
  fish_greeting.fish      boot banner on start (drawn by __pink_boot.fish; `boot` toggles)
  __pink_hints.fish       the key-binding hint line (`hints` toggles)
  copy, extract, mkcd, up small helper commands
```

## Customise

Colours come from the shared Rosé Petal palette in `../theme/palette.toml`, also used by alacritty, tmux and Neovim. `theme/build.py` writes them to `conf.d/00_palette.fish` as `theme_*` variables (`theme_pink`, `theme_cyan`, `theme_muted`, …), and `conf.d/pink_theme.fish` maps them to highlight roles:

| Variable | Used for |
|---|---|
| `theme_pink` | commands, current-folder pill, `▶`, boot banner title |
| `theme_magenta` | keywords, operators, redirections |
| `theme_lavender` | options, prompt frame, SSH host pill, env pill, duration and clock text |
| `theme_hot` | root host pill, boot banner frame |
| `theme_surface2` | host, git and clock pills; selection background |
| `theme_surface` | duration and jobs pills |
| `theme_cyan` | strings, hint keys, jobs count |
| `theme_green` | boot banner `[ OK ]` |
| `theme_red` | errors, exit-code pill |
| `theme_fg` / `theme_fg_bright` | normal text / git pill text |
| `theme_muted` / `theme_overlay` | comments, boot readout labels / autosuggestions, hints |

To change a colour everywhere, edit the palette, run `theme/build.py`, and open a new shell. Machine-specific settings can go in a new `conf.d/local.fish`.
