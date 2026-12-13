#!/usr/bin/env bash
# Rosé Petal — Interactive Keybinding Cheatsheet Popup for Tmux

# Colours come from the shared Rosé Petal palette (theme.sh is generated from
# ../theme/palette.toml), so this popup always matches the status bar.
# shellcheck source=theme.sh
source "$(dirname "$(readlink -f "$0" 2>/dev/null || echo "$0")")/theme.sh"

fg() { printf '\033[38;2;%d;%d;%dm' "0x${1:1:2}" "0x${1:3:2}" "0x${1:5:2}"; }
bg() { printf '\033[48;2;%d;%d;%dm' "0x${1:1:2}" "0x${1:3:2}" "0x${1:5:2}"; }

RST='\033[0m'
BOLD='\033[1m'
PINK=$(fg "$THEME_PINK")
HOT=$(fg "$THEME_HOT")
BLUSH=$(fg "$THEME_BLUSH")
PETAL=$(fg "$THEME_FG_BRIGHT")
ORCHID=$(fg "$THEME_LAVENDER")
MUTED=$(fg "$THEME_MUTED")
BG_PILL=$(bg "$THEME_SURFACE2")
BG_HEAD=$(bg "$THEME_PINK")
INK=$(fg "$THEME_BG")

key() {
  printf "${BG_PILL}${BLUSH}${BOLD} %-13s ${RST}" "$1"
}

row() {
  printf "  $(key "$1") ${PETAL}%-19s${RST}  $(key "$3") ${PETAL}%s${RST}\n" "$2" "$4"
}

section() {
  printf "\n  ${PINK}${BOLD}◆ %s${RST}\n" "$1"
  printf "  ${MUTED}────────────────────────────────────────────────────────────────────────${RST}\n"
}

printf "  ${BG_HEAD}${INK}${BOLD} ◆ ROSÉ PETAL TMUX — EMACS-FRIENDLY KEYBINDINGS ${RST}  ${MUTED}Prefix:${RST} ${HOT}${BOLD}C-q${RST}\n"
printf "  ${MUTED}Emacs keys (C-b/f/p/n, C-a/e, M-b/f, C-x, C-Space) pass through untouched.${RST}\n"

section "PREFIX & CORE"
row "C-q"            "Prefix (frees C-b)"    "C-q C-q"        "Send literal C-q"
row "C-q ?"          "Open this help popup"  "C-q H"          "Toggle bottom hint bar"
row "C-q r"          "Reload tmux config"    "C-q d"          "Detach from session"
row "C-q Z"          "Screensaver now"       "(idle 5 min)"   "Screensaver starts"

section "PANES  (Emacs directions + Arrows, repeatable)"
row "C-q | / v"      "Split side-by-side"      "C-q - / s"      "Split top / bottom"
row "C-q C-b / C-f"  "Pane left / right"       "C-q C-p / C-n"  "Pane up / down"
row "C-q Arrows"     "Select pane (arrows)"    "C-q o / O"      "Cycle next / prev pane"
row "C-q M-b/f/p/n"  "Resize pane (Emacs)"     "C-q S-Arrows"   "Resize pane (arrows)"
row "C-q z"          "Zoom / unzoom pane"      "C-q x"          "Close current pane"

section "WINDOWS & SESSIONS"
row "C-q c"          "New window (same dir)"   "C-q ,"          "Rename current window"
row "C-q n / p"      "Next / prev window"      "C-q 1..9"       "Jump to window 1..9"
row "C-q Tab"        "Toggle last window"      "C-q &"          "Close current window"
row "C-q w"          "Window & session tree"   "C-q S"          "Session switcher"

section "COPY MODE  (Emacs native keys!)"
row "C-q ["          "Enter copy mode"         "C-q ]"          "Paste copied text"
row "C-b/f/p/n"      "Move cursor"             "M-b / M-f"      "Backward / forward word"
row "C-a / C-e"      "Start / end of line"     "C-v / M-v"      "Page down / page up"
row "C-Space"        "Start selection mark"    "M-w"            "Copy selection"
row "C-s / C-r"      "Search fwd / back"     "C-g / q"        "Cancel / exit copy mode"

printf "\n  ${MUTED}All raw tmux bindings:${RST} ${ORCHID}C-q K${RST}    ${MUTED}Press ${BLUSH}${BOLD}q${MUTED}, ${BLUSH}${BOLD}Esc${MUTED}, ${BLUSH}${BOLD}C-g${MUTED}, or ${BLUSH}${BOLD}Enter${MUTED} to close.${RST}\n"

# Wait cleanly for q, Esc, C-g, Enter, or Space
while IFS= read -rsn1 ch; do
  case "$ch" in
    q|Q|$'\e'|$'\x07'|""|" ") break ;;
  esac
done
