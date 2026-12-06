function hints --description 'Toggle the key-binding hints under the prompt (hints on|off)'
    switch "$argv[1]"
        case on
            set -U pink_show_hints 1
        case off
            set -U pink_show_hints 0
        case '*'
            if test "$pink_show_hints" = 0
                set -U pink_show_hints 1
            else
                set -U pink_show_hints 0
            end
    end
    test "$pink_show_hints" = 0; and echo 'key hints off (run `hints` to show them again)'; or echo 'key hints on'
end
