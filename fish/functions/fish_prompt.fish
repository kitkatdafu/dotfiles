function fish_prompt
    set -l last_status $status

    # transient prompt: previous lines collapse to a quiet ❯
    if contains -- --final-rendering $argv
        set_color $pink_mauve
        echo -n '❯ '
        set_color normal
        return
    end

    # blank line between commands keeps output readable
    echo

    # user@host only over SSH, or when root
    if set -q SSH_CONNECTION; or fish_is_root_user
        set_color $pink_lilac
        echo -n (whoami)@(prompt_hostname)' '
    end

    # directory
    set_color --bold $pink_hot
    echo -n (prompt_pwd)
    set_color normal

    # git
    set -l vcs (fish_git_prompt ' %s' 2>/dev/null)
    test -n "$vcs"; and echo -n $vcs

    # python env (micromamba / conda / venv)
    set -l env
    if set -q VIRTUAL_ENV
        set env (path basename $VIRTUAL_ENV)
    else if set -q CONDA_DEFAULT_ENV; and test "$CONDA_DEFAULT_ENV" != base
        set env $CONDA_DEFAULT_ENV
    end
    if test -n "$env"
        set_color $pink_mauve
        echo -n " ($env)"
    end

    echo

    # key-binding cheatsheet (only on the live prompt; `hints` toggles it)
    __pink_hints

    # prompt char: pink when ok, red after failure
    if test $last_status -eq 0
        set_color $pink_rose
    else
        set_color $pink_red
    end
    echo -n '❯ '
    set_color normal
end
