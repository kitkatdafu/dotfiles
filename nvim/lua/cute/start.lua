-- ============================================================================
-- Start screen — a HUD-style splash for `nvim` with no file arguments.
--   ASCII logo (palette gradient) · system readouts · one-key menu
-- No dashboard plugin: a scratch buffer, drawn here, wiped as soon as you open
-- something. Off with `vim.g.cute_start = false` (e.g. in config/local.lua).
-- Highlights (CuteStart*) live in lua/cute/init.lua with the rest of the theme.
-- ============================================================================
local M = {}

local uv = vim.uv or vim.loop
local ns = vim.api.nvim_create_namespace("cute_start")

local LOGO = {
  "███╗   ██╗██╗   ██╗██╗███╗   ███╗",
  "████╗  ██║██║   ██║██║████╗ ████║",
  "██╔██╗ ██║██║   ██║██║██╔████╔██║",
  "██║╚██╗██║╚██╗ ██╔╝██║██║╚██╔╝██║",
  "██║ ╚████║ ╚████╔╝ ██║██║ ╚═╝ ██║",
  "╚═╝  ╚═══╝  ╚═══╝  ╚═╝╚═╝     ╚═╝",
}
local TAGLINE = "▓▒░  ROSÉ//PETAL · NEURAL EDIT INTERFACE  ░▒▓"

-- key, label, action
local MENU = {
  { "f", "find file", "Telescope find_files" },
  { "r", "recent files", "Telescope oldfiles" },
  { "g", "grep", "Telescope live_grep" },
  { "n", "new file", "enew" },
  { "e", "explorer", "Oil" },
  { "t", "file tree", "Neotree reveal" },
  {
    "c",
    "config",
    function()
      require("telescope.builtin").find_files({ cwd = vim.fn.stdpath("config") })
    end,
  },
  { "l", "plugins", "Lazy" },
  { "q", "quit", "qa" },
}

local BOX_W = 50 -- inner width of the readout panel, in cells

local function width(s)
  return vim.fn.strdisplaywidth(s)
end

local branch_cache
local function readouts()
  local v = vim.version()
  local un = uv.os_uname()
  local user = (uv.os_get_passwd() or {}).username or vim.env.USER or "?"
  local cwd = vim.fn.fnamemodify(vim.fn.getcwd(), ":~")
  if branch_cache == nil then
    local out = vim.fn.systemlist({ "git", "-C", vim.fn.getcwd(), "branch", "--show-current" })
    branch_cache = (vim.v.shell_error == 0 and out[1] and out[1] ~= "") and out[1] or false
  end
  local mods = "—"
  local ok, lazy = pcall(require, "lazy")
  if ok then
    local s = lazy.stats()
    mods = ("%d/%d online"):format(s.loaded, s.count)
    if s.startuptime and s.startuptime > 0 then
      mods = mods .. (" · boot %.1fms"):format(s.startuptime)
    end
  end
  return {
    { "CORE", ("nvim %d.%d.%d · %s %s"):format(v.major, v.minor, v.patch, un.sysname, un.machine) },
    { "HOST", user .. "@" .. uv.os_gethostname() },
    { "NODE", cwd .. (branch_cache and ("  ⎇ " .. branch_cache) or "") },
    { "MODS", mods },
    { "TIME", os.date("%Y-%m-%d %H:%M") },
  }
end

--- Build the screen as lines + highlight spans {row, byte_start, byte_end, group}.
local function build(cols)
  local lines, spans = {}, {}
  local function center(s)
    return math.max(0, math.floor((cols - width(s)) / 2))
  end
  local function add(text, group, at)
    local pad = at or center(text)
    lines[#lines + 1] = string.rep(" ", pad) .. text
    if group then
      spans[#spans + 1] = { #lines - 1, pad, pad + #text, group }
    end
    return pad
  end

  for i, l in ipairs(LOGO) do
    add(l, "CuteStartLogo" .. i)
  end
  add("")
  add(TAGLINE, "CuteStartDim")
  add("")

  -- readout panel: ┏━[ SYSTEM ]━━━…┓ / ┃ LABEL  value ┃ / ┗━━…┛
  local title = "━[ SYSTEM ONLINE ]"
  local top = "┏" .. title .. string.rep("━", BOX_W - width(title)) .. "┓"
  local pad = add(top, "CuteStartFrame")
  local tstart = pad + #"┏━"
  spans[#spans + 1] = { #lines - 1, tstart + #"[ ", tstart + #"[ SYSTEM ONLINE", "CuteStartTitle" }
  for _, r in ipairs(readouts()) do
    local label, value = r[1], r[2]
    local body = (" %-6s %s"):format(label, value)
    if width(body) > BOX_W then
      body = vim.fn.strcharpart(body, 0, BOX_W - 1) .. "…"
    end
    body = body .. string.rep(" ", BOX_W - width(body))
    local line = "┃" .. body .. "┃"
    local p = add(line, "CuteStartFrame")
    local row = #lines - 1
    local b0 = p + #"┃"
    spans[#spans + 1] = { row, b0, b0 + 1 + #label, "CuteStartLabel" }
    spans[#spans + 1] = { row, b0 + 1 + #label, b0 + #body, "CuteStartValue" }
  end
  add("┗" .. string.rep("━", BOX_W) .. "┛", "CuteStartFrame")
  add("")

  -- menu, three per row: [f] find file
  local cells = {}
  for _, m in ipairs(MENU) do
    cells[#cells + 1] = ("[%s] %-13s"):format(m[1], m[2])
  end
  -- every menu row starts at the same column, centred as one block
  local menu_pad = center(table.concat(cells, "  ", 1, math.min(3, #cells)))
  for i = 1, #cells, 3 do
    local text = table.concat(cells, "  ", i, math.min(i + 2, #cells)):gsub("%s+$", "")
    local p = add(text, "CuteStartValue", menu_pad)
    local row, off = #lines - 1, p
    for j = i, math.min(i + 2, #cells) do
      spans[#spans + 1] = { row, off, off + 3, "CuteStartKey" }
      off = off + #cells[j] + 2
    end
  end
  return lines, spans
end

local state = {}

local function render(reveal)
  local buf, win = state.buf, state.win
  if not (buf and vim.api.nvim_buf_is_valid(buf) and win and vim.api.nvim_win_is_valid(win)) then
    return
  end
  local cols, rows = vim.api.nvim_win_get_width(win), vim.api.nvim_win_get_height(win)
  local lines, spans = build(cols)
  local top = math.max(0, math.floor((rows - #lines) / 2))
  local shown = math.min(reveal or #lines, #lines)
  local out = {}
  for _ = 1, top do
    out[#out + 1] = ""
  end
  for i = 1, shown do
    out[#out + 1] = lines[i]
  end
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, out)
  vim.bo[buf].modifiable = false
  vim.bo[buf].modified = false
  vim.api.nvim_buf_clear_namespace(buf, ns, 0, -1)
  for i, s in ipairs(spans) do
    if s[1] < shown then
      -- later spans (keys, titles) sit on top of their row's base colour
      vim.api.nvim_buf_set_extmark(buf, ns, top + s[1], s[2], { end_col = s[3], hl_group = s[4], priority = 100 + i })
    end
  end
end

local function open()
  local buf = vim.api.nvim_get_current_buf()
  local win = vim.api.nvim_get_current_win()
  state = { buf = buf, win = win }
  local bo = vim.bo[buf]
  bo.buftype = "nofile"
  bo.bufhidden = "wipe"
  bo.swapfile = false
  bo.filetype = "cutestart"
  for opt, val in pairs({
    number = false,
    relativenumber = false,
    cursorline = false,
    list = false,
    spell = false,
    signcolumn = "no",
    colorcolumn = "",
    statuscolumn = "",
    foldcolumn = "0",
    wrap = false,
    fillchars = "eob: ", -- no ~ below the screen
  }) do
    vim.wo[win][0][opt] = val -- buffer-local window option: other buffers keep theirs
  end

  for _, m in ipairs(MENU) do
    vim.keymap.set("n", m[1], function()
      if type(m[3]) == "function" then
        m[3]()
      else
        vim.cmd(m[3])
      end
    end, { buffer = buf, nowait = true, desc = "start: " .. m[2] })
  end

  -- boot sequence: the screen types itself in, a line every 18ms
  local n = 0
  local timer = uv.new_timer()
  timer:start(0, 18, vim.schedule_wrap(function()
    n = n + 1
    render(n)
    if n >= 40 or not vim.api.nvim_buf_is_valid(buf) then
      timer:stop()
      timer:close()
    end
  end))

  local group = vim.api.nvim_create_augroup("cute_start_buf", { clear = true })
  vim.api.nvim_create_autocmd({ "VimResized", "WinResized" }, {
    group = group,
    buffer = buf,
    callback = function()
      render()
    end,
  })
  vim.api.nvim_create_autocmd("User", {
    group = group,
    pattern = "LazyVimStarted", -- lazy's startup stats are final now
    once = true,
    callback = function()
      if vim.api.nvim_buf_is_valid(buf) then
        render()
      end
    end,
  })
end

function M.setup()
  if vim.g.cute_start == false then
    return
  end
  local stdin = false
  vim.api.nvim_create_autocmd("StdinReadPre", {
    once = true,
    callback = function()
      stdin = true
    end,
  })
  vim.api.nvim_create_autocmd("VimEnter", {
    once = true,
    callback = function()
      local buf = vim.api.nvim_get_current_buf()
      if
        stdin
        or vim.fn.argc() > 0
        or #vim.api.nvim_list_uis() == 0
        or vim.api.nvim_buf_get_name(buf) ~= ""
        or vim.bo[buf].modified
        or vim.api.nvim_buf_line_count(buf) > 1
        or vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] ~= ""
      then
        return
      end
      open()
    end,
  })
end

return M
