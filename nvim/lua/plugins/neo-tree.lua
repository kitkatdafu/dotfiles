-- Project tree — neo-tree.nvim (v3.x) as a left sidebar: the project's files
-- with git status and diagnostics marks, following the current buffer, plus
-- open buffers and git changes as tabs in its winbar (`<` / `>` switch tabs).
-- oil.nvim stays the directory-buffer handler (`-`, `nvim .`): neo-tree is told
-- not to hijack netrw, so the two never fight over a directory buffer.
return {
  "nvim-neo-tree/neo-tree.nvim",
  branch = "v3.x",
  dependencies = {
    "nvim-lua/plenary.nvim",
    "nvim-tree/nvim-web-devicons",
    "MunifTanjim/nui.nvim",
  },
  cmd = "Neotree",
  keys = {
    { "<leader>e", "<cmd>Neotree toggle reveal<cr>", desc = "File tree (toggle, reveal file)" },
    { "<leader>E", "<cmd>Neotree focus<cr>", desc = "File tree (focus)" },
  },
  ---@module "neo-tree"
  ---@type neotree.Config
  opts = {
    close_if_last_window = true, -- don't leave a lone tree behind on :q
    popup_border_style = "rounded",
    sources = { "filesystem", "buffers", "git_status" },
    -- HUD tabs across the top of the tree, slanted like the tmux / statusline pills
    source_selector = {
      winbar = true,
      separator = { left = "\u{e0ba}", right = "\u{e0bc}" },
      sources = {
        { source = "filesystem", display_name = " 󰉓 Files " },
        { source = "buffers", display_name = " 󰈚 Bufs " },
        { source = "git_status", display_name = " 󰊢 Git " },
      },
    },
    default_component_configs = {
      indent = { with_expanders = true }, -- ▸ / ▾ arrows on folders
      git_status = {
        symbols = {
          added = "+",
          modified = "~",
          deleted = "✖",
          renamed = "󰁕",
          untracked = "?",
          ignored = "◌",
          unstaged = "󰄱",
          staged = "",
          conflict = "",
        },
      },
    },
    window = {
      position = "left",
      width = 34,
      mappings = {
        ["<space>"] = "none", -- keep <leader> working inside the tree
        ["l"] = "open",
        ["h"] = "close_node",
        ["P"] = { "toggle_preview", config = { use_float = true } },
      },
    },
    filesystem = {
      follow_current_file = { enabled = true }, -- tree tracks the buffer you're in
      use_libuv_file_watcher = true, -- refresh on outside changes
      hijack_netrw_behavior = "disabled", -- oil handles directory buffers
      filtered_items = {
        visible = true, -- show hidden/ignored files, dimmed, instead of hiding them
        hide_dotfiles = false,
        hide_gitignored = true,
        never_show = { ".DS_Store", ".git" },
      },
    },
    buffers = { follow_current_file = { enabled = true } },
  },
}
