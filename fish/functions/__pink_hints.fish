# Dim key-binding cheatsheet drawn inside the live prompt.
# Items that don't fit the terminal width are dropped from the end.
function __pink_hints
    set -q pink_show_hints; and test "$pink_show_hints" = 0; and return

    set -l items \
        '→' accept \
        alt-f word \
        tab complete \
        ctrl-r history
    if command -q fzf
        set -a items ctrl-t files alt-c jump
    end
    set -a items \
        alt-s sudo \
        alt-e editor \
        alt-h man \
        ctrl-z fg \
        hints hide

    set -l sep ' · '
    set -l width 0
    set -l max (math $COLUMNS - 2)
    for i in (seq 1 2 (count $items))
        set -l key $items[$i]
        set -l label $items[(math $i + 1)]
        set -l len (string length -V -- "$key $label")
        test $width -gt 0; and set len (math $len + 3)
        test (math $width + $len) -gt $max; and break
        if test $width -gt 0
            set_color $pink_mauve
            echo -n $sep
        end
        set_color $pink_soft
        echo -n $key
        set_color $pink_mauve
        echo -n " $label"
        set width (math $width + $len)
    end
    set_color normal
    echo
end
