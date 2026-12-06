# ── Pink theme · Rosé Petal (shared palette) ────────────────────────────────────────
# Syntax highlighting, completion pager and git prompt colours.
status is-interactive; or return

# palette: theme_* variables come from conf.d/00_palette.fish, generated from
# ../theme/palette.toml (shared with alacritty, tmux and nvim). Edit there.

# command line
set -g fish_color_normal           $theme_fg
set -g fish_color_command          $theme_pink --bold
set -g fish_color_keyword          $theme_magenta --bold
set -g fish_color_param            $theme_fg
set -g fish_color_option           $theme_lavender
set -g fish_color_quote            $theme_cyan
set -g fish_color_redirection      $theme_magenta
set -g fish_color_end              $theme_magenta
set -g fish_color_operator         $theme_magenta
set -g fish_color_escape           $theme_cyan --bold
set -g fish_color_comment          $theme_muted --italics
set -g fish_color_error            $theme_red --underline
set -g fish_color_autosuggestion   $theme_overlay
set -g fish_color_valid_path       --underline
set -g fish_color_cwd              $theme_pink
set -g fish_color_cwd_root         $theme_red
set -g fish_color_user             $theme_cyan
set -g fish_color_host             $theme_lavender
set -g fish_color_host_remote      $theme_yellow
set -g fish_color_status           $theme_red
set -g fish_color_cancel           $theme_red --reverse
set -g fish_color_search_match     --background=$theme_surface2
set -g fish_color_selection        $theme_fg_bright --bold --background=$theme_surface2
set -g fish_color_history_current  $theme_cyan --bold

# tab-completion pager
set -g fish_pager_color_prefix               $theme_pink --bold
set -g fish_pager_color_completion           $theme_fg
set -g fish_pager_color_description          $theme_muted --italics
set -g fish_pager_color_progress             $theme_surface2 --background=$theme_cyan
set -g fish_pager_color_selected_background  --background=$theme_surface2
set -g fish_pager_color_selected_prefix      $theme_cyan --bold
set -g fish_pager_color_selected_completion  $theme_fg_bright --bold
set -g fish_pager_color_selected_description $theme_lavender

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
set -g __fish_git_prompt_color_branch $theme_cyan
set -g __fish_git_prompt_color_dirtystate $theme_yellow
set -g __fish_git_prompt_color_stagedstate $theme_cyan
set -g __fish_git_prompt_color_untrackedfiles $theme_overlay
set -g __fish_git_prompt_color_upstream $theme_magenta
