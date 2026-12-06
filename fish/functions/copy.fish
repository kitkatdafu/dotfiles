function copy --description 'Copy stdin or args to the clipboard (macOS + Linux)'
    set -l input
    if isatty stdin
        set input (string join ' ' -- $argv)
    else
        set input (cat)
    end
    if command -q pbcopy
        printf '%s\n' $input | pbcopy
    else if set -q WAYLAND_DISPLAY; and command -q wl-copy
        printf '%s\n' $input | wl-copy
    else if command -q xclip
        printf '%s\n' $input | xclip -selection clipboard
    else if command -q xsel
        printf '%s\n' $input | xsel --clipboard
    else
        echo 'copy: no clipboard tool found' >&2
        return 1
    end
end
