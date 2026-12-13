# ── fish config · Rosé Petal pink & minimal · macOS + Linux ─────────────────────────
# Theme colours: conf.d/pink_theme.fish   Prompt: functions/fish_prompt.fish

# ── Environment (all shells) ─────────────────────────────────────────────
# Neovim is the editor for everything that asks: git, sudoedit, crontab -e, alt-e.
set -gx EDITOR nvim
set -gx VISUAL $EDITOR
set -gx SUDO_EDITOR $EDITOR
set -gx PAGER less
set -gx LESS -FRX
set -gx MANPAGER "less -R --use-color -Dd+m -Du+b"

# Homebrew (macOS Apple Silicon / Intel, or Linuxbrew)
for brew in /opt/homebrew/bin/brew /usr/local/bin/brew /home/linuxbrew/.linuxbrew/bin/brew
    if test -x $brew
        $brew shellenv fish | source
        break
    end
end

# Extra paths: only added when they exist
for p in ~/.local/bin ~/.cargo/bin ~/go/bin /opt/nvim /opt/nvim/bin
    test -d $p; and fish_add_path -g $p
end

# ── micromamba (kept from your previous config) ──────────────────────────
if test -x ~/.local/bin/micromamba
    set -gx MAMBA_EXE ~/.local/bin/micromamba
    set -gx MAMBA_ROOT_PREFIX ~/micromamba
    set -g MAMBA_NO_PROMPT 1   # our prompt shows the env itself
    $MAMBA_EXE shell hook --shell fish --root-prefix $MAMBA_ROOT_PREFIX | source
end

status is-interactive; or return

# ── Interactive only below ───────────────────────────────────────────────
# greeting: the boot banner (functions/fish_greeting.fish); `boot off` disables it
set -q pink_show_boot; or set -U pink_show_boot 1
set -g fish_transient_prompt 1          # collapse old prompts to a single ▶
set -g fish_prompt_pwd_dir_length 2     # ~/.co/fish
set -g fish_prompt_pwd_full_dirs 2
set -q pink_show_hints; or set -U pink_show_hints 1   # key hints on by default; `hints` toggles

# ── Key bindings ─────────────────────────────────────────────────────────
#   ctrl-f / →        accept full autosuggestion
#   alt-f  / alt-→    accept one word of the suggestion
#   ctrl-z            bring back last background job
#   alt-s             prepend sudo (built in)
#   alt-e / alt-v     edit command line in $EDITOR (built in)
#   ctrl-r            fuzzy history (fzf if installed, else fish pager)
bind ctrl-f accept-autosuggestion
bind ctrl-z 'fg 2>/dev/null; commandline -f repaint'

# ── Better tools, used only when installed ───────────────────────────────
# ls → eza (the maintained fork of exa), or exa itself; cat → bat; grep → ripgrep.
# The real tools stay reachable as `command ls`, `command cat`, `command grep`.
if command -q eza
    set -l eza_opts --group-directories-first --icons=auto
    alias ls "eza $eza_opts"
    alias ll "eza -l --git --time-style=relative $eza_opts"
    alias la "eza -la --git --time-style=relative $eza_opts"
    alias lt "eza --tree --level=2 $eza_opts"
else if command -q exa
    # exa has no --icons=auto or --time-style=relative
    set -l exa_opts --group-directories-first
    alias ls "exa $exa_opts"
    alias ll "exa -l --git $exa_opts"
    alias la "exa -la --git $exa_opts"
    alias lt "exa --tree --level=2 $exa_opts"
else
    if test (uname) = Darwin
        alias ls 'ls -G'
    else
        alias ls 'ls --color=auto --group-directories-first'
    end
    alias ll 'ls -lh'
    alias la 'ls -lAh'
end

# bat: the "ansi" theme uses the terminal's 16 colours = the shared palette
set -gx BAT_THEME ansi
command -q bat; and alias cat 'bat --paging=never --style=plain'
command -q batcat; and not command -q bat; and alias cat 'batcat --paging=never --style=plain'
# ripgrep: recursive, .gitignore-aware and smart-case. Note its flags differ from
# grep's (-r is --replace, -E is --encoding); use `command grep` for real grep.
command -q rg; and alias grep 'rg --smart-case'
command -q zoxide; and zoxide init fish --cmd cd | source

if command -q fzf
    # colours from the shared palette (conf.d/00_palette.fish)
    set -gx FZF_DEFAULT_OPTS "--height=40% --layout=reverse --border=rounded --info=inline \
--prompt='▶ ' --pointer='▸' --marker='◆' \
--color=fg:#$theme_fg,bg:-1,hl:#$theme_pink,fg+:#$theme_fg_bright,bg+:#$theme_surface2,hl+:#$theme_hot \
--color=info:#$theme_muted,prompt:#$theme_pink,pointer:#$theme_pink,marker:#$theme_lavender,spinner:#$theme_mauve,header:#$theme_lavender,border:#$theme_border,gutter:-1"
    command -q fd; and set -gx FZF_DEFAULT_COMMAND 'fd --type f --hidden --exclude .git'
    fzf --fish 2>/dev/null | source     # ctrl-r history, ctrl-t files, alt-c cd
end


# ── Abbreviations (expand as you type, so history stays readable) ────────
abbr -a -- - 'cd -'
abbr -a .. 'cd ..'
abbr -a ... 'cd ../..'
abbr -a .... 'cd ../../..'
abbr -a v nvim
abbr -a md 'mkdir -p'
abbr -a cp 'cp -iv'
abbr -a mv 'mv -iv'
abbr -a rm 'rm -I'
abbr -a df 'df -h'
abbr -a du 'du -sh'

# git
abbr -a g git
abbr -a gs 'git status -sb'
abbr -a ga 'git add'
abbr -a gaa 'git add -A'
abbr -a gc --set-cursor 'git commit -m "%"'
abbr -a gca 'git commit --amend --no-edit'
abbr -a gco 'git checkout'
abbr -a gsw 'git switch'
abbr -a gb 'git branch'
abbr -a gd 'git diff'
abbr -a gds 'git diff --staged'
abbr -a gl 'git log --oneline --graph --decorate -20'
abbr -a gp 'git push'
abbr -a gpl 'git pull --rebase'
abbr -a gst 'git stash'

# !! → previous command, !$ → its last argument (bash muscle memory)
function __last_history_item
    echo $history[1]
end
function __last_history_arg
    echo $history[1] | read -at tokens
    echo $tokens[-1]
end
abbr -a !! --position anywhere --function __last_history_item
abbr -a '!$' --position anywhere --function __last_history_arg
