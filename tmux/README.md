# ✿ Sakura Velvet — Pink Tmux Theme (Emacs-Friendly)

A TrueColor pink tmux configuration (`tmux 3.4+`) with Nerd Font rounded pills, Emacs-safe keybindings, a context-aware keybinding reminder bar, and an interactive cheatsheet popup.

## Installation

Clone directly into `~/.config/tmux` (loaded automatically by tmux 3.1+ when `~/.tmux.conf` is not present):

```bash
git clone https://github.com/kitkatdafu/tmux.git ~/.config/tmux
chmod +x ~/.config/tmux/sakura-help.sh
```

Reload an existing tmux session with:

```bash
tmux source-file ~/.config/tmux/tmux.conf
```

## Features

- **Sakura Velvet Palette**: Deep plum-velvet background (`#1e1520`), sakura pink accents (`#ff8fab`), hot rose prefix highlight (`#ff4d8d`), blush pink highlights (`#ffc2d1`), and soft orchid copy-mode badges (`#e0aaff`).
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
