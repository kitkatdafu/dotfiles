# A slanted pill, the same shape as the tmux status-bar pills:
#   __pink_pill <bg> <fg> <text> [--bold]
# (◢ text ◤ drawn with the Nerd Font slants U+E0BA / U+E0BC.)
function __pink_pill
    set -l bg $argv[1]
    set -l fg $argv[2]
    set -l text $argv[3]
    set -l bold
    contains -- --bold $argv; and set bold --bold
    set_color $bg
    echo -n 
    set_color $bold $fg -b $bg
    echo -n " $text "
    set_color normal
    set_color $bg
    echo -n 
    set_color normal
end
