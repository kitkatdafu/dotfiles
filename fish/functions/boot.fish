function boot --description 'Boot banner: show it now (boot), or turn it on/off for new shells (boot on|off)'
    switch "$argv[1]"
        case on
            set -U pink_show_boot 1
            echo 'boot banner on'
        case off
            set -U pink_show_boot 0
            echo 'boot banner off (run `boot on` to bring it back)'
        case ''
            __pink_boot
        case '*'
            echo 'usage: boot [on|off]' >&2
            return 1
    end
end
