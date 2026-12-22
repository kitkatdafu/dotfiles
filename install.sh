#!/usr/bin/env bash
# Link these dotfiles into ~/.config (or $XDG_CONFIG_HOME).
#
#   ./install.sh                 install everything
#   ./install.sh tmux nvim       install only some components
#   ./install.sh -n              dry run: show what would happen
#   ./install.sh --plugins       also install the pinned Neovim plugins and the
#                                VS Code extensions in vscode/extensions.txt
#
# Each component becomes a symlink: ~/.config/<name> -> <repo>/<name>.
# Anything already there is moved to ~/.config/<name>.bak-<timestamp>, and its
# machine-local files (fish_variables, local overrides, …) are copied back into
# the repo, where .gitignore keeps them out of git. Safe to re-run.
#
# vscode is the exception: its settings.json and keybindings.json are linked into
# VS Code's own User folder, clangd.yaml into clangd's, and the local theme
# extension is installed.
set -euo pipefail

DOTFILES=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)
CONFIG=${XDG_CONFIG_HOME:-$HOME/.config}
STAMP=$(date +%Y%m%d-%H%M%S)
ALL=(alacritty tmux nvim fish vscode)

# Per-machine files that live in a component's dir but are not in git.
local_files() {
  case $1 in
    fish) echo fish_variables conf.d/local.fish ;;
    nvim) echo lua/config/local.lua ;;
    tmux) echo local.conf ;;
    alacritty) echo local.toml ;;
  esac
}

DRY=0 PLUGINS=0 PICK=()
for arg in "$@"; do
  case $arg in
    -n | --dry-run) DRY=1 ;;
    --plugins) PLUGINS=1 ;;
    -h | --help) sed -n '2,17p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
    -*) echo "unknown option: $arg" >&2; exit 2 ;;
    *)
      [[ -d $DOTFILES/$arg ]] || { echo "unknown component: $arg (have: ${ALL[*]})" >&2; exit 2; }
      PICK+=("$arg") ;;
  esac
done
((${#PICK[@]})) || PICK=("${ALL[@]}")

if [[ -t 1 ]]; then
  pink=$'\e[38;2;255;143;189m' dim=$'\e[38;2;168;139;153m' warn=$'\e[38;2;246;214;160m' off=$'\e[0m'
else
  pink='' dim='' warn='' off=''
fi
say() { printf '%s✿%s %s\n' "$pink" "$off" "$*"; }
note() { printf '  %s%s%s\n' "$dim" "$*" "$off"; }
warn() { printf '%s!%s %s\n' "$warn" "$off" "$*"; }
run() {
  note "\$ $*"
  ((DRY)) || "$@"
}

link() {
  local name=$1 src=$DOTFILES/$1 dst=$CONFIG/$1
  if [[ -L $dst && $(cd "$dst" 2>/dev/null && pwd -P) == "$src" ]]; then
    say "$name: already linked"
    return
  fi
  say "$name: $dst -> $src"
  if [[ -e $dst || -L $dst ]]; then
    local bak=$dst.bak-$STAMP
    run mv "$dst" "$bak"
    # In a dry run nothing moved, so look for the local files in place.
    local from=$bak
    ((DRY)) && from=$dst
    for f in $(local_files "$name"); do
      if [[ -e $from/$f && ! -e $src/$f ]]; then
        run mkdir -p "$(dirname "$src/$f")"
        run cp -p "$bak/$f" "$src/$f"
      fi
    done
  fi
  run mkdir -p "$CONFIG"
  run ln -s "$src" "$dst"
}

# Alacritty's default font is PragmataPro (alacritty/font.toml). On a machine
# without it, write a local.toml that uses an installed Nerd Font instead, so
# the glyphs in the tmux status bar, nvim and the fish prompt still render.
alacritty_font() {
  local local_toml=$DOTFILES/alacritty/local.toml
  [[ -e $local_toml ]] && return
  command -v fc-list >/dev/null || return 0 # macOS without fontconfig: skip
  # One family per line (fc-list joins a font's names with commas). Read it
  # once: `fc-list | grep -q` would fail under pipefail when grep exits early.
  local families fam
  families=$(fc-list : family | tr , '\n')
  grep -qi "PragmataPro" <<<"$families" && return
  for fam in "JetBrainsMono Nerd Font Mono" "JetBrainsMono Nerd Font" \
    "FiraCode Nerd Font Mono" "Hack Nerd Font Mono" "Symbols Nerd Font Mono"; do
    if grep -qxF "$fam" <<<"$families"; then
      warn "alacritty: PragmataPro isn't installed; using \"$fam\" (alacritty/local.toml)"
      ((DRY)) && return
      cat >"$local_toml" <<EOF
# Machine-local (not in git): written by install.sh because PragmataPro
# isn't installed here. Delete this file once it is.
[font]
normal      = { family = "$fam", style = "Regular" }
bold        = { family = "$fam", style = "Bold" }
italic      = { family = "$fam", style = "Italic" }
bold_italic = { family = "$fam", style = "Bold Italic" }
EOF
      return
    fi
  done
  warn "alacritty: neither PragmataPro nor a Nerd Font is installed; icons will be missing."
  note "Install one, e.g. https://www.nerdfonts.com/font-downloads (JetBrainsMono), then re-run."
}

# ── VS Code ─────────────────────────────────────────────────────────────
vscode_cli() {
  local app
  command -v code && return
  for app in "/Applications" "$HOME/Applications"; do
    app="$app/Visual Studio Code.app/Contents/Resources/app/bin/code"
    [[ -x $app ]] && { echo "$app"; return; }
  done
  return 1
}

# VS Code installs local extensions from a .vsix, which is a zip with a manifest.
vscode_vsix() { # <output.vsix>
  local src=$DOTFILES/vscode/rose-petal tmp
  tmp=$(mktemp -d)
  mkdir -p "$tmp/extension/themes"
  cp "$src"/{package.json,run.sh,*.js} "$tmp/extension/"
  cp "$src"/themes/*.json "$tmp/extension/themes/"
  cat >"$tmp/[Content_Types].xml" <<'EOF'
<?xml version="1.0" encoding="utf-8"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension=".json" ContentType="application/json"/><Default Extension=".js" ContentType="application/javascript"/><Default Extension=".sh" ContentType="text/plain"/><Default Extension=".vsixmanifest" ContentType="text/xml"/></Types>
EOF
  cat >"$tmp/extension.vsixmanifest" <<'EOF'
<?xml version="1.0" encoding="utf-8"?>
<PackageManifest Version="2.0.0" xmlns="http://schemas.microsoft.com/developer/vsx-schema/2011">
  <Metadata><Identity Language="en-US" Id="rose-petal" Version="1.0.0" Publisher="dotfiles"/><DisplayName>Rosé Petal (dotfiles)</DisplayName></Metadata>
  <Installation><InstallationTarget Id="Microsoft.VisualStudio.Code"/></Installation>
  <Assets><Asset Type="Microsoft.VisualStudio.Code.Manifest" Path="extension/package.json" Addressable="true"/></Assets>
</PackageManifest>
EOF
  (cd "$tmp" && zip -qr "$1" .)
  rm -rf "$tmp"
}

vscode() {
  local user=$CONFIG/Code/User f src dst code tmp ext
  [[ $(uname) == Darwin ]] && user="$HOME/Library/Application Support/Code/User"
  user=${VSCODE_USER_DIR:-$user}
  if [[ ! -d $user ]] && ! vscode_cli >/dev/null; then
    note "vscode: not installed, skipped"
    return 0
  fi
  for f in settings.json keybindings.json; do
    src=$DOTFILES/vscode/$f dst=$user/$f
    if [[ -L $dst && $(readlink "$dst") == "$src" ]]; then
      say "vscode: $f already linked"
      continue
    fi
    say "vscode: $dst -> $src"
    [[ -e $dst || -L $dst ]] && run mv "$dst" "$dst.bak-$STAMP"
    run mkdir -p "$user"
    run ln -s "$src" "$dst"
  done

  src=$DOTFILES/vscode/clangd.yaml dst=$CONFIG/clangd/config.yaml
  [[ $(uname) == Darwin ]] && dst=$HOME/Library/Preferences/clangd/config.yaml
  if [[ -L $dst && $(readlink "$dst") == "$src" ]]; then
    say "vscode: clangd config already linked"
  elif [[ -e $dst || -L $dst ]]; then
    note "vscode: keeping your clangd config; vscode/clangd.yaml has the rule loose .c files need"
  else
    say "vscode: $dst -> $src"
    run mkdir -p "$(dirname "$dst")"
    run ln -s "$src" "$dst"
  fi

  if ! code=$(vscode_cli); then
    warn "vscode: no \`code\` command, so the theme extension isn't installed. Install VS Code and re-run."
    return 0
  fi
  if ((PLUGINS)); then
    say "vscode: installing the extensions in vscode/extensions.txt"
    while read -r ext _; do
      [[ -z $ext || $ext == \#* ]] && continue
      run "$code" --install-extension "$ext" </dev/null || warn "vscode: couldn't install $ext"
    done <"$DOTFILES/vscode/extensions.txt"
  fi
  say "vscode: installing the local Rosé Petal extension"
  tmp=$(mktemp -d)
  ((DRY)) || vscode_vsix "$tmp/rose-petal.vsix"
  run "$code" --install-extension "$tmp/rose-petal.vsix" --force || warn "vscode: couldn't install the theme extension"
  rm -rf "$tmp"
  note "In VS Code, run \"Developer: Reload Window\" to pick it up."
}

say "dotfiles: $DOTFILES"
((DRY)) && note "(dry run: nothing will change)"

for name in "${PICK[@]}"; do
  [[ $name == vscode ]] && { vscode; continue; }
  command -v "$name" >/dev/null || warn "$name: not installed, linking its config anyway"
  link "$name"
  [[ $name == alacritty ]] && alacritty_font
done

# ── after-install checks / reloads ──────────────────────────────────────
if command -v python3 >/dev/null && python3 -c 'import tomllib' 2>/dev/null; then
  python3 "$DOTFILES/theme/build.py" --check >/dev/null ||
    warn "theme files are stale: run theme/build.py after editing theme/palette.toml"
fi

if [[ " ${PICK[*]} " == *" tmux "* ]] && tmux info >/dev/null 2>&1; then
  say "tmux: reloading the running server"
  run tmux source-file "$CONFIG/tmux/tmux.conf"
fi

if ((PLUGINS)) && [[ " ${PICK[*]} " == *" nvim "* ]] && command -v nvim >/dev/null; then
  say "nvim: installing plugins at the versions in lazy-lock.json"
  run nvim --headless "+Lazy! restore" +qa
fi

if [[ " ${PICK[*]} " == *" fish "* ]] && command -v fish >/dev/null; then
  shell=$(getent passwd "$USER" 2>/dev/null | cut -d: -f7 || true)
  [[ -z $shell ]] && shell=$(dscl . -read "/Users/$USER" UserShell 2>/dev/null | awk '{print $2}' || true)
  [[ $shell == */fish ]] || note "fish isn't your login shell; alacritty starts it via your login shell. To switch: chsh -s $(command -v fish)"
fi

say "done. Open a new alacritty window (tmux and fish pick the theme up there too)."
