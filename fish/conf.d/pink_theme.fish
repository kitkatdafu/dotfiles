# ── Pink theme: syntax highlighting + completion pager ───────────────────
status is-interactive; or return

# palette
set -g pink_hot     ff79c6
set -g pink_rose    ff5fa2
set -g pink_soft    f5a9d0
set -g pink_blush   e8d3df
set -g pink_lilac   c9a0dc
set -g pink_mauve   8a6a7e
set -g pink_red     ff4d6d
set -g pink_mint    a8e6cf

# command line
set -g fish_color_normal           $pink_blush
set -g fish_color_command          $pink_hot --bold
set -g fish_color_keyword          $pink_rose --bold
set -g fish_color_param            $pink_blush
set -g fish_color_option           $pink_lilac
set -g fish_color_quote            $pink_mint
set -g fish_color_redirection      $pink_soft
set -g fish_color_end              $pink_rose
set -g fish_color_operator         $pink_rose
set -g fish_color_escape           $pink_lilac
set -g fish_color_comment          $pink_mauve --italics
set -g fish_color_error            $pink_red
set -g fish_color_autosuggestion   $pink_mauve
set -g fish_color_valid_path       --underline
set -g fish_color_cwd              $pink_hot
set -g fish_color_cwd_root         $pink_red
set -g fish_color_user             $pink_soft
set -g fish_color_host             $pink_lilac
set -g fish_color_host_remote      $pink_lilac
set -g fish_color_status           $pink_red
set -g fish_color_cancel           $pink_red --reverse
set -g fish_color_search_match     --background=3a2734
set -g fish_color_selection        white --bold --background=3a2734
set -g fish_color_history_current  $pink_hot --bold

# tab-completion pager
set -g fish_pager_color_prefix               $pink_hot --bold
set -g fish_pager_color_completion           $pink_blush
set -g fish_pager_color_description          $pink_mauve --italics
set -g fish_pager_color_progress             $pink_lilac
set -g fish_pager_color_selected_background  --background=3a2734
set -g fish_pager_color_selected_prefix      $pink_hot --bold --underline
set -g fish_pager_color_selected_completion  white
set -g fish_pager_color_selected_description $pink_soft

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
set -g __fish_git_prompt_color_branch $pink_lilac
set -g __fish_git_prompt_color_dirtystate $pink_soft
set -g __fish_git_prompt_color_stagedstate $pink_mint
set -g __fish_git_prompt_color_untrackedfiles $pink_mauve
set -g __fish_git_prompt_color_upstream $pink_soft
