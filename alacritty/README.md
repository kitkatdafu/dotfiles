# alacritty

A minimal, light pink [Alacritty](https://alacritty.org) config called **Rosé Petal**, with a cyberpunk HUD feel. One file works on both macOS and Linux.

- **Font:** PragmataPro Mono Liga, size 14 (`font.toml`; machines without it get a Nerd Font via an untracked `local.toml` written by `install.sh`)
- **Colours:** the shared Rosé Petal palette (`theme.toml`, generated from `../theme/palette.toml`, also used by tmux, Neovim and fish)
- **Window:** 92% opaque with background blur (blur on macOS and KDE Wayland only), no title bar, padded; blinking block cursor. For a solid window put `[window]` / `opacity = 1.0` in `local.toml`

## Install

```sh
./install.sh alacritty   # from the dotfiles repo root; links ~/.config/alacritty here
```

PragmataPro Mono Liga has to be installed separately. It's a commercial font.

## Notes

- **Shell:** Alacritty starts your login shell, so no shell path is set in the config. To use fish, run `chsh -s $(which fish)`. Add fish to `/etc/shells` first if it isn't listed there.
- **macOS:** `option_as_alt = "Both"` makes Option work as Alt/Meta. Linux ignores this setting. If you want to drag the window by its top edge, change `decorations` to `"Buttonless"`.
- **Shift+Return:** sends `ESC` + `CR`, which tools like Claude Code read as a newline.
