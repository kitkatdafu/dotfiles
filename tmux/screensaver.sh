#!/usr/bin/env bash
# Rosé Petal — idle screensaver for tmux (lock-command in main.conf).
#
# Digital rain in the shared palette: bright heads, pink trails fading through
# mauve into the background. Any key returns to tmux. Uses cmatrix when it is
# installed (its magenta is the palette's ANSI magenta), unless
# TMUX_SCREENSAVER=builtin; otherwise draws the rain itself with plain bash.

if command -v cmatrix >/dev/null 2>&1 && [ "${TMUX_SCREENSAVER:-}" != builtin ]; then
  exec cmatrix -s -b -u 5 -C magenta
fi

dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
# shellcheck source=theme.sh
. "$dir/theme.sh"

fg() { # #rrggbb → truecolor foreground escape
  local h=${1#\#}
  printf '\e[38;2;%d;%d;%dm' "0x${h:0:2}" "0x${h:2:2}" "0x${h:4:2}"
}
HEAD=$(fg "$THEME_FG_BRIGHT")
NEAR=$(fg "$THEME_BLUSH")
TRAIL=$(fg "$THEME_PINK")
FADE=$(fg "$THEME_MAUVE")
DIM=$(fg "$THEME_BORDER")
BG=$(fg "$THEME_BG")
bgc=${THEME_BG#\#}
BGFILL=$(printf '\e[48;2;%d;%d;%dm' "0x${bgc:0:2}" "0x${bgc:2:2}" "0x${bgc:4:2}")

GLYPHS=(ｱ ｲ ｳ ｴ ｵ ｶ ｷ ｸ ｹ ｺ ｻ ｼ ｽ ｾ ｿ ﾀ ﾁ ﾂ ﾃ ﾄ ﾅ ﾆ ﾇ ﾈ ﾉ ﾊ ﾋ ﾌ ﾍ ﾎ ﾏ ﾐ ﾑ ﾒ ﾓ ﾔ ﾕ ﾖ ﾗ ﾘ ﾙ ﾚ ﾛ ﾜ ﾝ
  0 1 2 3 4 5 6 7 8 9 : . = + - '*' '<' '>' '|' Z)
NG=${#GLYPHS[@]}

cleanup() {
  printf '\e[0m\e[2J\e[H\e[?25h\e[?1049l'
  stty echo 2>/dev/null
}
trap cleanup EXIT
trap 'exit 0' INT TERM HUP

printf '\e[?1049h\e[?25l%s\e[2J' "$BGFILL"
stty -echo 2>/dev/null

declare -a y len speed tick
setup() {
  rows=$(tput lines 2>/dev/null || echo 24)
  cols=$(tput cols 2>/dev/null || echo 80)
  printf '%s\e[2J' "$BGFILL"
  y=() len=() speed=() tick=()
  local c
  for ((c = 0; c < cols; c += 2)); do
    y[c]=$((-(RANDOM % rows)))
    len[c]=$((6 + RANDOM % (rows / 2 + 1)))
    speed[c]=$((1 + RANDOM % 3))
    tick[c]=0
  done
}
setup
trap setup WINCH

ESC=$'\e'

while true; do
  frame=""
  for ((c = 0; c < cols; c += 2)); do
    tick[c]=$((tick[c] + 1))
    ((tick[c] < speed[c])) && continue
    tick[c]=0
    h=${y[c]}
    # head, the cell just behind it, the trail, and the erased tail
    if ((h >= 0 && h < rows)); then
      frame+="${ESC}[$((h + 1));$((c + 1))H$HEAD${GLYPHS[RANDOM % NG]}"
    fi
    if ((h - 1 >= 0 && h - 1 < rows)); then
      frame+="${ESC}[$(((h - 1) + 1));$((c + 1))H$NEAR${GLYPHS[RANDOM % NG]}"
    fi
    if ((h - 3 >= 0 && h - 3 < rows)); then
      frame+="${ESC}[$(((h - 3) + 1));$((c + 1))H$TRAIL${GLYPHS[RANDOM % NG]}"
    fi
    mid=$((h - len[c] / 2))
    if ((mid >= 0 && mid < rows)); then
      frame+="${ESC}[$((mid + 1));$((c + 1))H$FADE${GLYPHS[RANDOM % NG]}"
    fi
    late=$((h - len[c] + 2))
    if ((late >= 0 && late < rows)); then
      frame+="${ESC}[$((late + 1));$((c + 1))H$DIM${GLYPHS[RANDOM % NG]}"
    fi
    tail=$((h - len[c]))
    if ((tail >= 0 && tail < rows)); then
      frame+="${ESC}[$((tail + 1));$((c + 1))H$BG "
    fi
    y[c]=$((h + 1))
    if ((tail >= rows)); then
      y[c]=$((-(RANDOM % (rows / 2 + 1))))
      len[c]=$((6 + RANDOM % (rows / 2 + 1)))
      speed[c]=$((1 + RANDOM % 3))
    fi
  done
  printf '%s%s' "$BGFILL" "$frame"
  # any key ends it (tmux then unlocks the client)
  if read -rsn1 -t 0.05 _; then
    exit 0
  fi
done
