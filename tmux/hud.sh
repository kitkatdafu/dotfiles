#!/usr/bin/env bash
# Rosé Petal — HUD readouts for the tmux status bar (Linux + macOS).
#
#   hud.sh            CPU ▰▰▱▱▱ 23%  MEM ▰▰▰▱▱ 61%  ↓1.2M ↑40K  BAT 87%
#
# Prints a tmux format string; main.conf calls it with #(…) every
# status-interval. CPU and network are rates, so each run compares against the
# previous sample, kept in a small per-user state file. Uses only awk, ps,
# sysctl / vm_stat / netstat / pmset (macOS) or /proc + /sys (Linux).
# Colours come from theme.sh, generated from ../theme/palette.toml.

dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
# shellcheck source=theme.sh
. "$dir/theme.sh"

state="${XDG_RUNTIME_DIR:-${TMPDIR:-/tmp}}"
state="${state%/}/tmux-hud-$(id -u)"
now=$(date +%s)

prev_cpu_busy=0 prev_cpu_total=0 prev_rx=0 prev_tx=0 prev_t=0
# shellcheck disable=SC1090
[ -r "$state" ] && . "$state"

# ── raw counters ─────────────────────────────────────────────────────────
cpu_busy=0 cpu_total=0 cpu_pct=""
mem_pct="" rx=0 tx=0 bat="" charging=0

if [ "$(uname)" = Darwin ]; then
  ncpu=$(sysctl -n hw.ncpu 2>/dev/null || echo 1)
  # instantaneous: sum of per-process %CPU over the core count
  cpu_pct=$(ps -A -o %cpu= | awk -v n="$ncpu" '{s+=$1} END {p=s/n; if (p>100) p=100; printf "%d", p}')
  total=$(sysctl -n hw.memsize 2>/dev/null)
  mem_pct=$(vm_stat | awk -v total="$total" '
    /page size of/ {ps=$8}
    /Pages active/ {a=$3} /Pages wired down/ {w=$4} /occupied by compressor/ {c=$5}
    END {if (total>0) printf "%d", (a+w+c)*ps*100/total}')
  read -r rx tx < <(netstat -ibn 2>/dev/null | awk '
    $1 !~ /^lo/ && $3 ~ /^<Link/ {rx+=$7; tx+=$10} END {printf "%d %d\n", rx, tx}')
  batt=$(pmset -g batt 2>/dev/null)
  bat=$(printf '%s' "$batt" | grep -Eo '[0-9]+%' | head -1 | tr -d %)
  printf '%s' "$batt" | grep -q "AC Power" && charging=1
else
  read -r cpu_busy cpu_total < <(awk '/^cpu / {
    t=0; for (i=2; i<=NF; i++) t+=$i; idle=$5+$6; printf "%d %d\n", t-idle, t}' /proc/stat)
  if [ "$prev_cpu_total" -gt 0 ] && [ "$cpu_total" -gt "$prev_cpu_total" ]; then
    cpu_pct=$(( (cpu_busy - prev_cpu_busy) * 100 / (cpu_total - prev_cpu_total) ))
  fi
  mem_pct=$(awk '/^MemTotal:/ {t=$2} /^MemAvailable:/ {a=$2} END {if (t>0) printf "%d", (t-a)*100/t}' /proc/meminfo)
  read -r rx tx < <(awk -F'[: ]+' 'NR>2 && $2 != "lo" {rx+=$3; tx+=$11} END {printf "%d %d\n", rx, tx}' /proc/net/dev)
  for b in /sys/class/power_supply/BAT*; do
    [ -r "$b/capacity" ] || continue
    bat=$(cat "$b/capacity")
    [ "$(cat "$b/status" 2>/dev/null)" = Charging ] && charging=1
    break
  done
fi

printf 'prev_cpu_busy=%s prev_cpu_total=%s prev_rx=%s prev_tx=%s prev_t=%s\n' \
  "$cpu_busy" "$cpu_total" "$rx" "$tx" "$now" >"$state" 2>/dev/null

# ── rendering ────────────────────────────────────────────────────────────
label() { printf '#[fg=%s]%s ' "$THEME_MUTED" "$1"; }

# level colour: pink normally, yellow from 70%, hot from 90%
level() {
  if [ "$1" -ge 90 ]; then printf '%s' "$THEME_HOT"
  elif [ "$1" -ge 70 ]; then printf '%s' "$THEME_YELLOW"
  else printf '%s' "$THEME_PINK"; fi
}

# 5-cell gauge: ▰▰▰▱▱ 61%
gauge() {
  local pct=$1 col filled i out=""
  col=$(level "$pct")
  filled=$(( (pct + 10) / 20 ))
  for i in 1 2 3 4 5; do
    if [ "$i" -le "$filled" ]; then out+="▰"; else out+="▱"; fi
  done
  printf '#[fg=%s]%s#[fg=%s] %3s%%' "$col" "$out" "$THEME_FG" "$pct"
}

human() { # bytes/s → 1.2M
  awk -v b="$1" 'BEGIN {
    split("B K M G", u, " "); i=1
    while (b >= 1000 && i < 4) {b/=1024; i++}
    printf (b < 10 && i > 1) ? "%.1f%s" : "%d%s", b, u[i]}'
}

sep="#[fg=$THEME_BORDER] ╱ "
out=""
[ -n "$cpu_pct" ] && out+="$(label CPU)$(gauge "$cpu_pct")$sep"
[ -n "$mem_pct" ] && out+="$(label MEM)$(gauge "$mem_pct")$sep"
dt=$(( now - prev_t ))
if [ "$prev_t" -gt 0 ] && [ "$dt" -gt 0 ] && [ "$rx" -ge "$prev_rx" ] && [ "$tx" -ge "$prev_tx" ]; then
  out+="#[fg=$THEME_BLUSH]↓$(human $(( (rx - prev_rx) / dt ))) #[fg=$THEME_LAVENDER]↑$(human $(( (tx - prev_tx) / dt )))$sep"
fi
if [ -n "$bat" ]; then
  icon=BAT
  [ "$charging" = 1 ] && icon="BAT⚡"
  out+="$(label "$icon")#[fg=$(level $(( 100 - bat )))]${bat}%$sep"
fi
printf '%s' "${out%"$sep"}"
