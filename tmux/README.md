# ✿ Rosé Petal — Pink Tmux Theme (Emacs-Friendly)

A TrueColor pink tmux configuration (`tmux 3.4+`) with Nerd Font rounded pills, Emacs-safe keybindings, a context-aware keybinding reminder bar, and an interactive cheatsheet popup.

## Installation

Part of the dotfiles repo: run `./install.sh tmux` from the repo root, which links `~/.config/tmux` here.

Reload an existing tmux session with:

```bash
tmux source-file ~/.config/tmux/tmux.conf
```

## Features

- **Rosé Petal Palette** (shared with alacritty, Neovim and fish): plum-black background, pink accents, hot-pink prefix highlight, blush highlights and lavender copy-mode badges. `tmux.conf` loads `theme.conf` (generated from `../theme/palette.toml` by `theme/build.py`), then `main.conf` (everything else), then an optional untracked `local.conf`.
- **Plays well with Neovim**: true colour, undercurl / coloured underlines (`usstyle`), focus events, passthrough and a 10 ms escape time.
- **Emacs-Safe Keybindings**:
  - Prefix remapped from `C-b` to `C-q` (`C-q C-q` sends literal `C-q`).
  - Zero root-table overrides on `Ctrl` or `Meta` navigation keys.
  - Native `emacs` mode inside copy mode and command prompt, with `escape-time 10` and `extended-keys on`.
- **Keybinding Reminders**:
  - **Bottom Hint Bar** (`status 2`): Dynamically shows normal shortcuts, prefix actions, or Emacs copy-mode hints. Toggle on/off with `C-q H`.
  - **Interactive Cheatsheet Popup**: Press `C-q ?` anytime for a full categorized reference.

## Keybindings Quick Reference

| Action | Keybinding |
| :--- | :--- |
| Prefix / Literal `C-q` | `C-q` / `C-q C-q` |
| Split side-by-side / top-bottom | `C-q \|` (`v`) / `C-q -` (`s`) |
| Navigate panes | `C-q C-b/f/p/n`, `C-q Arrows`, `C-q o` / `O` |
| Resize panes | `C-q M-b/f/p/n`, `C-q S-Arrows` |
| Zoom / Kill pane | `C-q z` / `C-q x` |
| New / Next / Prev / Last window | `C-q c` / `C-q n` / `C-q p` / `C-q Tab` / `C-q 1..9` |
| Emacs Copy mode / Paste | `C-q [` / `C-q ]` |
| Help popup / Toggle hint bar / Reload | `C-q ?` / `C-q H` / `C-q r` |
