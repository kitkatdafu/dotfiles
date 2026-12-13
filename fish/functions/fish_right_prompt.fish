function fish_right_prompt
    set -l last_status $status
    contains -- --final-rendering $argv; and return

    # Slanted pills like the tmux status bar: exit code · duration · jobs · clock

    # exit code of failed command
    if test $last_status -ne 0
        __pink_pill $theme_red $theme_bg "✗ $last_status" --bold
    end

    # duration of last command, if it took > 2s
    if test -n "$CMD_DURATION"; and test $CMD_DURATION -gt 2000
        set -l secs (math --scale=0 $CMD_DURATION / 1000)
        set -l out
        if test $secs -ge 3600
            set out (math --scale=0 $secs / 3600)h(math --scale=0 $secs % 3600 / 60)m
        else if test $secs -ge 60
            set out (math --scale=0 $secs / 60)m(math $secs % 60)s
        else
            set out {$secs}s
        end
        __pink_pill $theme_surface $theme_lavender "⧗ $out"
    end

    # background jobs
    if jobs -q
        __pink_pill $theme_surface $theme_cyan "⚙ "(jobs | count)
    end

    # clock (tmux's clock pill)
    __pink_pill $theme_surface2 $theme_lavender (date +%H:%M)
end
