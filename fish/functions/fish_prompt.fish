function fish_prompt
    set -l last_status $status

    # transient prompt: previous lines collapse to a quiet ▶
    if contains -- --final-rendering $argv
        set_color $theme_overlay
        echo -n '▶ '
        set_color normal
        return
    end

    set -l frame (set_color $theme_lavender)
    set -l sep (set_color $theme_overlay)' ⟩ '
    set -l reset (set_color normal)

    echo

    # ── line 1: ╭─ [user@host ⟩] path [⟩ git] [⟩ env]
    echo -n $frame'╭─ '
    if set -q SSH_CONNECTION; or fish_is_root_user
        set_color $theme_cyan
        echo -n (whoami)
        set_color $theme_overlay
        echo -n @
        set_color $theme_lavender
        echo -n (prompt_hostname)$sep
    end

    set_color --bold $theme_pink
    echo -n (prompt_pwd)$reset

    set -l vcs (fish_git_prompt '%s' 2>/dev/null)
    test -n "$vcs"; and echo -n $sep$vcs

    set -l env
    if set -q VIRTUAL_ENV
        set env (path basename $VIRTUAL_ENV)
    else if set -q CONDA_DEFAULT_ENV; and test "$CONDA_DEFAULT_ENV" != base
        set env $CONDA_DEFAULT_ENV
    end
    if test -n "$env"
        echo -n $sep
        set_color $theme_magenta
        echo -n "◆ $env"
    end
    echo $reset

    # ── line 2: ├─ key hints (only on the live prompt; `hints` toggles)
    __pink_hints $frame'├─ '$reset 3

    # ── line 3: ╰─▶  (pink when ok, red after failure)
    echo -n $frame'╰─'
    if test $last_status -eq 0
        set_color --bold $theme_pink
    else
        set_color --bold $theme_red
    end
    echo -n '▶ '$reset
end
