# 🌸 fish

A minimal, pink [fish shell](https://fishshell.com) config that works the same on macOS and Linux.

```
~/.co/fish main *?  (myenv)                                  2m14s
→ accept · alt-f word · tab complete · ctrl-r history · alt-s sudo · …
❯
```

## Features

- **Two-line pink prompt**: the folder, git branch and status (`*` changed, `+` staged, `?` untracked, `⇡⇣` ahead/behind), and the active venv or conda/micromamba env. The `❯` turns red after a failed command.
- **Right prompt**: the exit code after a failure, how long the last command took (over 2s), and `⚙` while background jobs run.
- **Key-binding hints**: a dim cheatsheet line above `❯` on the live prompt. It drops items to fit narrow terminals. Run `hints` to turn it off or on; the choice is remembered.
- **Transient prompt**: old prompts shrink to a single `❯`, so scrollback stays clean.
- **`user@host`** only appears over SSH or as root.
- **Pink colours** for syntax highlighting, the tab-completion menu, autosuggestions and fzf.
- **Abbreviations** that expand as you type, so history shows the full command (see below).
- **Works on both systems**: Homebrew (Apple Silicon, Intel, Linuxbrew) is found on its own, and paths and tools are only used if present.

## Install

```fish
# back up any existing config first
mv ~/.config/fish ~/.config/fish.bak
git clone https://github.com/kitkatdafu/fish.git ~/.config/fish
fish_update_completions   # build tab completions from your man pages
```

Needs fish 4.1 or newer (for the transient prompt). Use a terminal with true colour.

### Optional tools

These are used automatically once installed:

| Tool | What you get |
|---|---|
| [`fzf`](https://github.com/junegunn/fzf) | `ctrl-r` fuzzy history, `ctrl-t` file picker, `alt-c` fuzzy cd |
| [`zoxide`](https://github.com/ajeetdsouza/zoxide) | `cd` jumps to frequently used folders |
| [`eza`](https://github.com/eza-community/eza) | nicer `ls`, `ll`, `la`, `lt` (tree) |
| [`bat`](https://github.com/sharkdp/bat) | syntax-highlighted `cat` |
| [`fd`](https://github.com/sharkdp/fd) | faster file search for fzf |

```sh
brew install fzf zoxide eza bat fd     # macOS
sudo apt install fzf zoxide eza bat fd-find   # Debian / Ubuntu
```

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
conf.d/pink_theme.fish    the colour palette and all highlight / pager / git colours
conf.d/rustup.fish        loads cargo's env if Rust is installed
functions/                the prompt and small helper commands
```

## Customise

The palette is at the top of `conf.d/pink_theme.fish`:

| Name | Hex | Used for |
|---|---|---|
| `pink_hot` | `#ff79c6` | commands, current folder |
| `pink_rose` | `#ff5fa2` | `❯`, keywords |
| `pink_soft` | `#f5a9d0` | redirections, git changes |
| `pink_blush` | `#e8d3df` | normal text |
| `pink_lilac` | `#c9a0dc` | options, git branch |
| `pink_mauve` | `#8a6a7e` | autosuggestions, comments, durations |
| `pink_red` | `#ff4d6d` | errors |
| `pink_mint` | `#a8e6cf` | strings, staged changes |

Change a hex value and open a new shell. Machine-specific settings can go in a new `conf.d/local.fish`.
