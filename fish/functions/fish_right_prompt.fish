function fish_right_prompt
    set -l last_status $status
    contains -- --final-rendering $argv; and return

    # exit code of failed command
    if test $last_status -ne 0
        set_color $neon_red
        echo -n "✗ $last_status "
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
        set_color $neon_violet
        echo -n "⧗ $out "
    end

    # background jobs
    if jobs -q
        set_color $neon_cyan
        echo -n '⚙ '
    end

    # clock
    set_color $neon_dim
    echo -n (date +%H:%M)
    set_color normal
end
