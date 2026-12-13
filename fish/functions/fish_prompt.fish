function fish_prompt
    set -l last_status $status

    # transient prompt: previous lines collapse to a quiet ▶
    if contains -- --final-rendering $argv
        set_color $theme_overlay
        echo -n '▶ '
        set_color normal
        return
    end

    # HUD frame on the left, readouts as slanted pills (same shapes and
    # colours as the tmux status bar)
    set -l frame (set_color $theme_lavender)
    set -l reset (set_color normal)

    echo

    # ── line 1: ┏━ ◢ host ◤ ◢ path ◤ ◢ ⎇ git ◤ ◢ ◆ env ◤
    echo -n $frame'┏━ '$reset
    # host, always; user@host over SSH or as root (hot pill as a warning for root)
    set -l host (prompt_hostname)
    if fish_is_root_user
        __pink_pill $theme_hot $theme_bg (whoami)@$host --bold
    else if set -q SSH_CONNECTION
        __pink_pill $theme_lavender $theme_bg (whoami)@$host --bold
    else
        __pink_pill $theme_surface2 $theme_fg "󰒋 $host"
    end
    echo -n ' '

    # current folder: the "active" pill, like tmux's current window
    __pink_pill $theme_pink $theme_bg (prompt_pwd) --bold

    # git: branch + state (* changed, + staged, ? untracked, ⇡⇣ ahead/behind)
    set -l vcs (fish_git_prompt '%s' 2>/dev/null | string replace -ra '\e\[[0-9;]*m' '')
    if test -n "$vcs"
        echo -n ' '
        __pink_pill $theme_surface2 $theme_fg_bright "⎇ $vcs"
    end

    set -l env
    if set -q VIRTUAL_ENV
        set env (path basename $VIRTUAL_ENV)
    else if set -q CONDA_DEFAULT_ENV; and test "$CONDA_DEFAULT_ENV" != base
        set env $CONDA_DEFAULT_ENV
    end
    if test -n "$env"
        echo -n ' '
        __pink_pill $theme_lavender $theme_bg "◆ $env"
    end
    echo $reset

    # ── line 2: ┣━ key hints (only on the live prompt; `hints` toggles)
    __pink_hints $frame'┣━ '$reset 3

    # ── line 3: ┗━▶  (pink when ok, red after failure)
    echo -n $frame'┗━'
    if test $last_status -eq 0
        set_color --bold $theme_pink
    else
        set_color --bold $theme_red
    end
    echo -n '▶ '$reset
end
