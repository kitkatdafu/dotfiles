# The boot sequence itself (fish_greeting / `boot`). Linux reads /proc,
# macOS sysctl + vm_stat; a readout that can't be read is left out.
function __pink_boot
    set -l k (set_color $theme_muted)
    set -l v (set_color $theme_fg)
    set -l ok (set_color --bold $theme_green)'[ OK ]'(set_color normal)
    set -l delay 0.02

    set -l os (uname -s)
    set -l rows

    set -a rows host (whoami)'@'(prompt_hostname)
    set -a rows kernel "$os "(uname -r)" · "(uname -m)

    # uptime
    set -l up
    if test $os = Darwin
        set -l boot_s (sysctl -n kern.boottime 2>/dev/null | string match -rg 'sec = (\d+)')
        test -n "$boot_s"; and set up (math (date +%s) - $boot_s)
    else if test -r /proc/uptime
        set up (string split -f1 ' ' </proc/uptime | string split -f1 .)
    end
    if test -n "$up"
        set -l d (math --scale=0 $up / 86400)
        set -l h (math --scale=0 $up % 86400 / 3600)
        set -l m (math --scale=0 $up % 3600 / 60)
        set -l txt {$h}h {$m}m
        test $d -gt 0; and set txt {$d}d $txt
        set -a rows uptime "$txt"
    end

    # load average
    set -l load
    if test $os = Darwin
        set load (sysctl -n vm.loadavg 2>/dev/null | string trim -c '{} ' | string split -n ' ')[1..3]
    else if test -r /proc/loadavg
        set load (string split ' ' </proc/loadavg)[1..3]
    end
    test -n "$load"; and set -a rows load "$load"

    # memory in use, with a gauge
    set -l used_kb
    set -l total_kb
    if test $os = Darwin
        set -l bytes (sysctl -n hw.memsize 2>/dev/null)
        if test -n "$bytes"
            set total_kb (math --scale=0 $bytes / 1024)
            set used_kb (vm_stat | awk -v t="$bytes" '/page size of/ {ps=$8} /Pages active/ {a=$3} /Pages wired down/ {w=$4} /occupied by compressor/ {c=$5} END {printf "%d", (a+w+c)*ps/1024}')
        end
    else if test -r /proc/meminfo
        set total_kb (string match -rg '^MemTotal:\s+(\d+)' </proc/meminfo)
        set -l avail (string match -rg '^MemAvailable:\s+(\d+)' </proc/meminfo)
        test -n "$total_kb" -a -n "$avail"; and set used_kb (math $total_kb - $avail)
    end
    if test -n "$used_kb" -a -n "$total_kb"; and test "$total_kb" -gt 0
        set -l pct (math --scale=0 $used_kb x 100 / $total_kb)
        set -l filled (math --scale=0 "($pct + 10) / 20")
        set -l gauge (string repeat -n $filled ▰)(string repeat -n (math 5 - $filled) ▱)
        set -a rows memory (set_color $theme_pink)"$gauge"$v" $pct%  "(math --scale=1 $used_kb / 1048576)/(math --scale=1 $total_kb / 1048576)" GiB"
    end

    # ── draw
    echo
    set_color $theme_hot
    echo -n ' ▓▒░ '
    set_color --bold $theme_pink
    echo -n 'ROSÉ//PETAL'
    set_color normal
    set_color $theme_hot
    echo -n ' ░▒▓  '
    set_color $theme_muted
    echo "fish $version · uplink established"
    sleep $delay

    for i in (seq 1 2 (count $rows))
        set -l name $rows[$i]
        set -l dots (string repeat -n (math 11 - (string length -- $name)) .)
        set -l value $rows[(math $i + 1)]
        echo " $ok $k$name $dots$v $value"(set_color normal)
        sleep $delay
    end

    set_color $theme_lavender
    echo -n ' >> '
    set_color --bold $theme_pink
    echo 'system online_'
    set_color normal
end
