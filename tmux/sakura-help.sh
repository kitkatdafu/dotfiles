#!/usr/bin/env bash
# Sakura Velvet — Interactive Keybinding Cheatsheet Popup for Tmux

# 24-bit TrueColor ANSI escape helpers (Sakura Velvet palette)
RST='\033[0m'
BOLD='\033[1m'
DIM='\033[2m'
PINK='\033[38;2;255;143;171m'       # #ff8fab  Sakura pink
HOT='\033[38;2;255;77;141m'         # #ff4d8d  Hot rose
BLUSH='\033[38;2;255;194;209m'      # #ffc2d1  Blush pink
PETAL='\033[38;2;255;240;245m'      # #fff0f5  Petal white
ORCHID='\033[38;2;224;170;255m'     # #e0aaff  Soft orchid
MUTED='\033[38;2;179;139;166m'      # #b38ba6  Dusty mauve
BG_PILL='\033[48;2;61;41;66m'       # #3d2942  Keycap surface
BG_HEAD='\033[48;2;255;143;171m'    # #ff8fab  Header pill bg
INK='\033[38;2;30;21;32m'           # #1e1520  Dark ink

key() {
  printf "${BG_PILL}${BLUSH}${BOLD} %-13s ${RST}" "$1"
}

row() {
  printf "  $(key "$1") ${PETAL}%-19s${RST}  $(key "$3") ${PETAL}%s${RST}\n" "$2" "$4"
}

section() {
  printf "\n  ${PINK}${BOLD}✿ %s${RST}\n" "$1"
  printf "  ${MUTED}────────────────────────────────────────────────────────────────────────${RST}\n"
}

printf "  ${BG_HEAD}${INK}${BOLD} ✿ SAKURA VELVET TMUX — EMACS-FRIENDLY KEYBINDINGS ${RST}  ${MUTED}Prefix:${RST} ${HOT}${BOLD}C-q${RST}\n"
printf "  ${MUTED}Emacs keys (C-b/f/p/n, C-a/e, M-b/f, C-x, C-Space) pass through untouched.${RST}\n"

section "PREFIX & CORE"
row "C-q"            "Prefix (frees C-b)"    "C-q C-q"        "Send literal C-q"
row "C-q ?"          "Open this help popup"  "C-q H"          "Toggle bottom hint bar"
row "C-q r"          "Reload tmux config"    "C-q d"          "Detach from session"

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
