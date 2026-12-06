# ── Pink theme · neon / cyberpunk ────────────────────────────────────────
# Syntax highlighting, completion pager and git prompt colours.
status is-interactive; or return

# palette: neon pink leads, cyan accents, violet structure
set -g neon_pink    ff2e97   # primary: commands, path, prompt arrow
set -g neon_magenta e14dd6   # keywords, operators
set -g neon_violet  9d6bff   # options, frame
set -g neon_cyan    00e5ff   # accent: git branch, strings
set -g neon_yellow  fcee0a   # warnings: unstaged changes
set -g neon_red     ff3864   # errors
set -g neon_text    f3e8ff   # normal text
set -g neon_dim     6e5a8a   # suggestions, comments, hints
set -g neon_bg      2b1240   # selection background

# command line
set -g fish_color_normal           $neon_text
set -g fish_color_command          $neon_pink --bold
set -g fish_color_keyword          $neon_magenta --bold
set -g fish_color_param            $neon_text
set -g fish_color_option           $neon_violet
set -g fish_color_quote            $neon_cyan
set -g fish_color_redirection      $neon_magenta
set -g fish_color_end              $neon_magenta
set -g fish_color_operator         $neon_magenta
set -g fish_color_escape           $neon_cyan --bold
set -g fish_color_comment          $neon_dim --italics
set -g fish_color_error            $neon_red --underline
set -g fish_color_autosuggestion   $neon_dim
set -g fish_color_valid_path       --underline
set -g fish_color_cwd              $neon_pink
set -g fish_color_cwd_root         $neon_red
set -g fish_color_user             $neon_cyan
set -g fish_color_host             $neon_violet
set -g fish_color_host_remote      $neon_yellow
set -g fish_color_status           $neon_red
set -g fish_color_cancel           $neon_red --reverse
set -g fish_color_search_match     --background=$neon_bg
set -g fish_color_selection        white --bold --background=$neon_bg
set -g fish_color_history_current  $neon_cyan --bold

# tab-completion pager
set -g fish_pager_color_prefix               $neon_pink --bold
set -g fish_pager_color_completion           $neon_text
set -g fish_pager_color_description          $neon_dim --italics
set -g fish_pager_color_progress             $neon_bg --background=$neon_cyan
set -g fish_pager_color_selected_background  --background=$neon_bg
set -g fish_pager_color_selected_prefix      $neon_cyan --bold
set -g fish_pager_color_selected_completion  white --bold
set -g fish_pager_color_selected_description $neon_violet

# git prompt (fish_git_prompt)
set -g __fish_git_prompt_showdirtystate 1
set -g __fish_git_prompt_showuntrackedfiles 1
set -g __fish_git_prompt_showupstream informative
set -g __fish_git_prompt_char_dirtystate '*'
set -g __fish_git_prompt_char_stagedstate '+'
set -g __fish_git_prompt_char_untrackedfiles '?'
set -g __fish_git_prompt_char_upstream_ahead '⇡'
set -g __fish_git_prompt_char_upstream_behind '⇣'
set -g __fish_git_prompt_char_upstream_equal ''
set -g __fish_git_prompt_color_branch $neon_cyan
set -g __fish_git_prompt_color_dirtystate $neon_yellow
set -g __fish_git_prompt_color_stagedstate $neon_cyan
set -g __fish_git_prompt_color_untrackedfiles $neon_dim
set -g __fish_git_prompt_color_upstream $neon_magenta
