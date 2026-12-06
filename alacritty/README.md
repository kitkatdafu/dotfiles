# alacritty

A minimal, dark pink [Alacritty](https://alacritty.org) config called **Rosé Petal**. One file works on both macOS and Linux.

- **Font:** PragmataPro Mono Liga, size 14 (`font.toml`; machines without it get a Nerd Font via an untracked `local.toml` written by `install.sh`)
- **Colours:** the shared Rosé Petal palette (`theme.toml`, generated from `../theme/palette.toml`, also used by tmux, Neovim and fish)
- **Window:** fully opaque, no title bar, padded

## Install

```sh
./install.sh alacritty   # from the dotfiles repo root; links ~/.config/alacritty here
```

PragmataPro Mono Liga has to be installed separately. It's a commercial font.

## Notes

- **Shell:** Alacritty starts your login shell, so no shell path is set in the config. To use fish, run `chsh -s $(which fish)`. Add fish to `/etc/shells` first if it isn't listed there.
- **macOS:** `option_as_alt = "Both"` makes Option work as Alt/Meta. Linux ignores this setting. If you want to drag the window by its top edge, change `decorations` to `"Buttonless"`.
- **Shift+Return:** sends `ESC` + `CR`, which tools like Claude Code read as a newline.
