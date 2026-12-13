# Boot banner shown when an interactive shell starts: a short "system online"
# sequence with live readouts, typed in line by line. `boot off` turns it off,
# `boot on` back on, `boot` shows it now. Skipped inside Neovim's :terminal.
function fish_greeting
    test "$pink_show_boot" = 0; and return
    set -q NVIM; and return
    __pink_boot
end
