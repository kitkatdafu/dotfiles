# alacritty

A minimal, dark pink [Alacritty](https://alacritty.org) config called **Rosé Petal**. One file works on both macOS and Linux.

- **Font:** PragmataPro Mono Liga, size 14
- **Colours:** plum-black background, blush-pink text and cursor, pastel colours for the rest
- **Window:** fully opaque, no title bar, padded

## Install

```sh
git clone https://github.com/kitkatdafu/alacritty.git ~/.config/alacritty
```

PragmataPro Mono Liga has to be installed separately. It's a commercial font.

## Notes

- **Shell:** Alacritty starts your login shell, so no shell path is set in the config. To use fish, run `chsh -s $(which fish)`. Add fish to `/etc/shells` first if it isn't listed there.
- **macOS:** `option_as_alt = "Both"` makes Option work as Alt/Meta. Linux ignores this setting. If you want to drag the window by its top edge, change `decorations` to `"Buttonless"`.
- **Shift+Return:** sends `ESC` + `CR`, which tools like Claude Code read as a newline.
