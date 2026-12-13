-- ============================================================================
-- "cute" — a light pink Neovim colorscheme on the shared Rosé Petal palette.
-- Colours come from lua/cute/palette.lua, generated from ../theme/palette.toml
-- (the same palette alacritty, tmux and fish use). Edit colours there and run
-- theme/build.py; this file only maps palette names to editor roles.
-- Light theme. `:colorscheme cute`. Lualine theme: require("cute.lualine").
-- ============================================================================
local M = {}

local c = require("cute.palette")

-- Mix colour `a` into `b` (alpha 0..1): tinted backgrounds for diffs etc.
local function blend(a, b, alpha)
  local function rgb(h)
    return tonumber(h:sub(2, 3), 16), tonumber(h:sub(4, 5), 16), tonumber(h:sub(6, 7), 16)
  end
  local ar, ag, ab = rgb(a)
  local br, bg, bb = rgb(b)
  local function mix(x, y)
    return math.floor(x * alpha + y * (1 - alpha) + 0.5)
  end
  return ("#%02x%02x%02x"):format(mix(ar, br), mix(ag, bg), mix(ab, bb))
end
M.blend = blend

-- Palette roles ---------------------------------------------------------------
M.palette = {
  -- base / chrome
  bg = c.bg,
  fg = c.fg,
  bg_dim = c.mantle, -- floats, cursorline, menus
  bg_alt = c.surface, -- sidebars, inactive tabs, statusline c
  bg_pink = c.surface2, -- active tab, widgets, statusline b, references
  pink = c.pink, -- primary accent, statusline normal
  rose = c.magenta, -- borders, insert mode, selection accent
  pink_soft = c.border, -- line numbers, subtle borders
  pink_mid = c.surface2, -- visual selection, pmenu sel
  peach = c.yellow, -- search match (bg-coloured text on it)
  salmon = c.mauve, -- find highlight
  plum = c.surface, -- tinted accents
  purple = c.lavender, -- command mode, special
  purple2 = c.mauve, -- hints, secondary chrome
  purple_dk = c.fg_bright, -- titles
  faint = c.overlay, -- unnecessary code / ghost text
  indent = c.surface, -- indent guides

  -- syntax
  comment = c.muted,
  keyword = c.lavender, -- def/class/storage/builtins/self
  control = c.magenta, -- if/for/return/import control flow
  string = c.green,
  number = c.orange,
  func = c.blue, -- functions, decorators
  type = c.cyan, -- types/classes/namespaces
  variable = c.fg, -- variables, params, attributes
  constant = c.orange, -- named constants / enum members
  tag = c.pink, -- tags, markdown headings
  attribute = c.lavender, -- html attrs, escape sequences
  regexp = c.bright_cyan,
  operator = c.blush,

  -- state
  error = c.red,
  warn = c.yellow,
  info = c.blue,
  hint = c.lavender,
  add = c.green,
  change = c.yellow,
  delete = c.red,

  -- tinted backgrounds
  diff_add = blend(c.green, c.bg, 0.18),
  diff_change = blend(c.blue, c.bg, 0.14),
  diff_delete = blend(c.red, c.bg, 0.18),
  diff_text = blend(c.blue, c.bg, 0.32),
}
M.ansi = c

function M.load()
  local p = M.palette
  if vim.g.colors_name then
    vim.cmd("hi clear")
  end
  if vim.fn.exists("syntax_on") == 1 then
    vim.cmd("syntax reset")
  end
  vim.o.termguicolors = true
  vim.o.background = "light"
  vim.g.colors_name = "cute"

  local groups = {
    -- Editor UI ------------------------------------------------------------
    Normal = { fg = p.fg, bg = p.bg },
    NormalNC = { fg = p.fg, bg = p.bg },
    NormalFloat = { fg = p.fg, bg = p.bg_dim },
    FloatBorder = { fg = p.rose, bg = p.bg_dim },
    FloatTitle = { fg = p.pink, bg = p.bg_dim, bold = true },
    ColorColumn = { bg = p.bg_alt },
    Cursor = { fg = p.bg, bg = p.pink },
    CursorLine = { bg = p.bg_dim },
    CursorColumn = { bg = p.bg_dim },
    CursorLineNr = { fg = p.pink, bold = true },
    LineNr = { fg = p.pink_soft },
    LineNrAbove = { fg = p.pink_soft },
    LineNrBelow = { fg = p.pink_soft },
    SignColumn = { bg = "NONE" },
    FoldColumn = { fg = p.pink_soft },
    Folded = { fg = p.purple2, bg = p.bg_alt },
    WinSeparator = { fg = p.pink_mid },
    VertSplit = { fg = p.pink_mid },
    NonText = { fg = p.pink_soft },
    Whitespace = { fg = p.pink_soft },
    SpecialKey = { fg = p.pink_soft },
    EndOfBuffer = { fg = p.bg_alt },
    Visual = { bg = p.pink_mid },
    VisualNOS = { bg = p.pink_mid },
    Search = { fg = p.bg, bg = p.peach },
    IncSearch = { fg = p.bg, bg = p.pink },
    CurSearch = { fg = p.bg, bg = p.pink },
    MatchParen = { bg = p.pink_mid, bold = true },
    Pmenu = { fg = p.fg, bg = p.bg_dim },
    PmenuSel = { fg = p.fg, bg = p.pink_mid, bold = true },
    PmenuSbar = { bg = p.bg_alt },
    PmenuThumb = { bg = p.rose },
    PmenuKind = { fg = p.type, bg = p.bg_dim },
    PmenuExtra = { fg = p.purple2, bg = p.bg_dim },
    WildMenu = { fg = p.fg, bg = p.pink_mid },
    StatusLine = { fg = p.fg, bg = p.bg_pink },
    StatusLineNC = { fg = p.purple2, bg = p.bg_alt },
    TabLine = { fg = p.fg, bg = p.bg_alt },
    TabLineSel = { fg = p.fg, bg = p.bg_pink, bold = true },
    TabLineFill = { bg = p.bg_alt },
    Winbar = { fg = p.purple2, bg = p.bg },
    WinbarNC = { fg = p.pink_soft, bg = p.bg },
    Title = { fg = p.pink, bold = true },
    Directory = { fg = p.type, bold = true },
    ErrorMsg = { fg = p.error },
    WarningMsg = { fg = p.warn },
    ModeMsg = { fg = p.fg, bold = true },
    MoreMsg = { fg = p.pink },
    Question = { fg = p.pink },
    Conceal = { fg = p.purple2 },
    QuickFixLine = { bg = p.pink_mid },
    CuteYank = { fg = p.bg, bg = p.peach },

    -- Syntax (legacy groups) ----------------------------------------------
    Comment = { fg = p.comment, italic = true },
    Constant = { fg = p.number },
    String = { fg = p.string },
    Character = { fg = p.keyword },
    Number = { fg = p.number },
    Float = { fg = p.number },
    Boolean = { fg = p.keyword },
    Identifier = { fg = p.variable },
    Function = { fg = p.func },
    Statement = { fg = p.control },
    Conditional = { fg = p.control },
    Repeat = { fg = p.control },
    Label = { fg = p.control },
    Operator = { fg = p.operator },
    Keyword = { fg = p.keyword },
    Exception = { fg = p.control },
    PreProc = { fg = p.keyword },
    Include = { fg = p.control },
    Define = { fg = p.keyword },
    Macro = { fg = p.keyword },
    PreCondit = { fg = p.keyword },
    Type = { fg = p.type },
    StorageClass = { fg = p.keyword },
    Structure = { fg = p.type },
    Typedef = { fg = p.type },
    Special = { fg = p.purple2 },
    SpecialChar = { fg = p.attribute },
    Tag = { fg = p.tag },
    Delimiter = { fg = p.fg },
    SpecialComment = { fg = p.purple2 },
    Debug = { fg = p.tag },
    Underlined = { fg = p.pink, underline = true },
    Error = { fg = p.error },
    Todo = { fg = p.bg, bg = p.pink, bold = true },

    -- Treesitter ----------------------------------------------------------
    ["@comment"] = { link = "Comment" },
    ["@comment.documentation"] = { fg = p.comment, italic = true },
    ["@comment.error"] = { fg = p.error },
    ["@comment.warning"] = { fg = p.warn },
    ["@comment.todo"] = { link = "Todo" },
    ["@comment.note"] = { fg = p.info, bold = true },
    ["@keyword"] = { fg = p.keyword },
    ["@keyword.function"] = { fg = p.keyword },
    ["@keyword.operator"] = { fg = p.keyword }, -- and / or / not / in / is
    ["@keyword.return"] = { fg = p.control },
    ["@keyword.conditional"] = { fg = p.control },
    ["@keyword.repeat"] = { fg = p.control },
    ["@keyword.import"] = { fg = p.control },
    ["@keyword.exception"] = { fg = p.control },
    ["@keyword.coroutine"] = { fg = p.control }, -- async / await
    ["@keyword.directive"] = { fg = p.keyword },
    ["@conditional"] = { fg = p.control },
    ["@repeat"] = { fg = p.control },
    ["@exception"] = { fg = p.control },
    ["@string"] = { fg = p.string },
    ["@string.documentation"] = { fg = p.string },
    ["@string.regexp"] = { fg = p.regexp },
    ["@string.escape"] = { fg = p.attribute },
    ["@string.special"] = { fg = p.attribute },
    ["@string.special.url"] = { fg = p.info, underline = true },
    ["@character"] = { fg = p.keyword },
    ["@character.special"] = { fg = p.attribute },
    ["@number"] = { fg = p.number },
    ["@number.float"] = { fg = p.number },
    ["@boolean"] = { fg = p.keyword },
    ["@constant"] = { fg = p.constant },
    ["@constant.builtin"] = { fg = p.keyword }, -- None / True / False
    ["@constant.macro"] = { fg = p.keyword },
    ["@function"] = { fg = p.func },
    ["@function.call"] = { fg = p.func },
    ["@function.method"] = { fg = p.func },
    ["@function.method.call"] = { fg = p.func },
    ["@function.builtin"] = { fg = p.func },
    ["@function.macro"] = { fg = p.func },
    ["@constructor"] = { fg = p.type },
    ["@variable"] = { fg = p.variable },
    ["@variable.builtin"] = { fg = p.keyword }, -- self / cls / __name__
    ["@variable.parameter"] = { fg = p.variable },
    ["@variable.parameter.builtin"] = { fg = p.variable },
    ["@variable.member"] = { fg = p.variable }, -- obj.attribute
    ["@property"] = { fg = p.variable },
    ["@field"] = { fg = p.variable },
    ["@type"] = { fg = p.type },
    ["@type.builtin"] = { fg = p.type }, -- int / str / list
    ["@type.definition"] = { fg = p.type },
    ["@type.qualifier"] = { fg = p.keyword },
    -- C / C++ (captures the c / cpp / doxygen queries use)
    ["@keyword.modifier"] = { fg = p.keyword }, -- const / static / constexpr / virtual
    ["@keyword.type"] = { fg = p.keyword }, -- struct / class / enum / union
    ["@keyword.directive.define"] = { fg = p.keyword }, -- #define
    ["@keyword.conditional.ternary"] = { fg = p.operator }, -- ? :
    ["@string.special.path"] = { fg = p.string }, -- #include <vector>
    ["@string.special.symbol"] = { fg = p.constant },
    ["@attribute"] = { fg = p.func }, -- @decorator
    ["@attribute.builtin"] = { fg = p.func },
    ["@module"] = { fg = p.type }, -- import module names
    ["@namespace"] = { fg = p.type },
    ["@operator"] = { fg = p.operator },
    ["@punctuation.delimiter"] = { fg = p.fg },
    ["@punctuation.bracket"] = { fg = p.fg },
    ["@punctuation.special"] = { fg = p.control }, -- f-string { }
    ["@tag"] = { fg = p.tag },
    ["@tag.attribute"] = { fg = p.attribute },
    ["@tag.delimiter"] = { fg = p.fg },
    ["@label"] = { fg = p.control },
    ["@markup.heading"] = { fg = p.tag, bold = true },
    ["@markup.strong"] = { bold = true },
    ["@markup.italic"] = { italic = true },
    ["@markup.strikethrough"] = { strikethrough = true },
    ["@markup.link"] = { fg = p.pink, underline = true },
    ["@markup.link.label"] = { fg = p.pink },
    ["@markup.link.url"] = { fg = p.info, underline = true },
    ["@markup.raw"] = { fg = p.string }, -- `inline code`
    ["@markup.raw.block"] = { fg = p.fg },
    ["@markup.list"] = { fg = p.info },
    ["@markup.quote"] = { fg = p.purple2, italic = true },
    ["@diff.plus"] = { fg = p.add },
    ["@diff.minus"] = { fg = p.delete },
    ["@diff.delta"] = { fg = p.change },

    -- LSP semantic tokens --------------------------------------------------
    ["@lsp.type.class"] = { fg = p.type },
    ["@lsp.type.decorator"] = { fg = p.func },
    ["@lsp.type.enum"] = { fg = p.type },
    ["@lsp.type.enumMember"] = { fg = p.constant },
    ["@lsp.type.function"] = { fg = p.func },
    ["@lsp.type.method"] = { fg = p.func },
    ["@lsp.type.interface"] = { fg = p.type },
    ["@lsp.type.namespace"] = { fg = p.type },
    ["@lsp.type.parameter"] = { fg = p.variable },
    ["@lsp.type.property"] = { fg = p.variable },
    ["@lsp.type.variable"] = { fg = p.variable },
    ["@lsp.type.type"] = { fg = p.type },
    ["@lsp.type.keyword"] = { fg = p.keyword },
    ["@lsp.type.string"] = { fg = p.string },
    ["@lsp.type.number"] = { fg = p.number },
    -- clangd's own semantic tokens
    ["@lsp.type.macro"] = { fg = p.constant },
    ["@lsp.type.concept"] = { fg = p.type },
    ["@lsp.type.typeParameter"] = { fg = p.type },
    ["@lsp.type.struct"] = { fg = p.type },
    ["@lsp.type.modifier"] = { fg = p.keyword },
    -- left empty on purpose: let treesitter keep owning punctuation + comments,
    -- which clangd would otherwise repaint through its semantic tokens.
    ["@lsp.type.bracket"] = {},
    ["@lsp.type.operator"] = {},
    ["@lsp.type.comment"] = {},
    ["@lsp.type.unknown"] = {},
    ["@lsp.typemod.variable.readonly"] = { fg = p.constant },
    ["@lsp.typemod.variable.global"] = { fg = p.variable },
    ["@lsp.typemod.function.builtin"] = { fg = p.func },

    -- Diagnostics ----------------------------------------------------------
    DiagnosticError = { fg = p.error },
    DiagnosticWarn = { fg = p.warn },
    DiagnosticInfo = { fg = p.info },
    DiagnosticHint = { fg = p.hint },
    DiagnosticOk = { fg = p.add },
    DiagnosticVirtualTextError = { fg = p.error, bg = "NONE" },
    DiagnosticVirtualTextWarn = { fg = p.warn, bg = "NONE" },
    DiagnosticVirtualTextInfo = { fg = p.info, bg = "NONE" },
    DiagnosticVirtualTextHint = { fg = p.hint, bg = "NONE" },
    DiagnosticUnderlineError = { undercurl = true, sp = p.error },
    DiagnosticUnderlineWarn = { undercurl = true, sp = p.warn },
    DiagnosticUnderlineInfo = { undercurl = true, sp = p.info },
    DiagnosticUnderlineHint = { undercurl = true, sp = p.hint },
    DiagnosticUnnecessary = { fg = p.faint },
    DiagnosticDeprecated = { strikethrough = true, sp = p.error },

    -- LSP refs / hints -----------------------------------------------------
    LspReferenceText = { bg = p.bg_pink },
    LspReferenceRead = { bg = p.bg_pink },
    LspReferenceWrite = { bg = p.bg_pink, underline = true },
    LspSignatureActiveParameter = { fg = p.pink, bold = true },
    LspInlayHint = { fg = p.purple2, bg = p.bg_alt, italic = true },
    LspCodeLens = { fg = p.purple2 },

    -- Git ------------------------------------------------------------------
    GitSignsAdd = { fg = p.add },
    GitSignsChange = { fg = p.change },
    GitSignsDelete = { fg = p.delete },
    GitSignsAddNr = { fg = p.add },
    GitSignsChangeNr = { fg = p.change },
    GitSignsDeleteNr = { fg = p.delete },
    Added = { fg = p.add },
    Changed = { fg = p.change },
    Removed = { fg = p.delete },
    DiffAdd = { bg = p.diff_add },
    DiffChange = { bg = p.diff_change },
    DiffDelete = { fg = p.delete, bg = p.diff_delete },
    DiffText = { bg = p.diff_text },

    -- Telescope ------------------------------------------------------------
    TelescopeNormal = { fg = p.fg, bg = p.bg_dim },
    TelescopeBorder = { fg = p.rose, bg = p.bg_dim },
    TelescopePromptNormal = { fg = p.fg, bg = p.bg_pink },
    TelescopePromptBorder = { fg = p.pink_mid, bg = p.bg_pink },
    TelescopePromptTitle = { fg = p.bg, bg = p.pink, bold = true },
    TelescopeResultsTitle = { fg = p.bg, bg = p.rose, bold = true },
    TelescopePreviewTitle = { fg = p.bg, bg = p.purple2, bold = true },
    TelescopeSelection = { bg = p.pink_mid, bold = true },
    TelescopeSelectionCaret = { fg = p.pink, bg = p.pink_mid },
    TelescopeMatching = { fg = p.pink, bold = true },
    TelescopePromptPrefix = { fg = p.pink },

    -- blink.cmp ------------------------------------------------------------
    BlinkCmpMenu = { fg = p.fg, bg = p.bg_dim },
    BlinkCmpMenuBorder = { fg = p.rose, bg = p.bg_dim },
    BlinkCmpMenuSelection = { bg = p.pink_mid, bold = true },
    BlinkCmpLabel = { fg = p.fg },
    BlinkCmpLabelMatch = { fg = p.pink, bold = true },
    BlinkCmpLabelDeprecated = { fg = p.faint, strikethrough = true },
    BlinkCmpLabelDetail = { fg = p.purple2 },
    BlinkCmpKind = { fg = p.type },
    BlinkCmpKindCopilot = { fg = p.pink },
    BlinkCmpDoc = { fg = p.fg, bg = p.bg_dim },
    BlinkCmpDocBorder = { fg = p.rose, bg = p.bg_dim },
    BlinkCmpSignatureHelp = { fg = p.fg, bg = p.bg_dim },
    BlinkCmpSignatureHelpActiveParameter = { fg = p.pink, bold = true },
    BlinkCmpGhostText = { fg = p.faint, italic = true },

    -- which-key ------------------------------------------------------------
    WhichKey = { fg = p.pink },
    WhichKeyGroup = { fg = p.type },
    WhichKeyDesc = { fg = p.fg },
    WhichKeySeparator = { fg = p.pink_soft },
    WhichKeyValue = { fg = p.purple2 },
    WhichKeyFloat = { bg = p.bg_dim },
    WhichKeyBorder = { fg = p.rose, bg = p.bg_dim },
    WhichKeyTitle = { fg = p.pink, bg = p.bg_dim, bold = true },

    -- indent-blankline -----------------------------------------------------
    IblIndent = { fg = p.indent },
    IblScope = { fg = p.rose },

    -- gitsigns / trouble / oil --------------------------------------------
    TroubleNormal = { fg = p.fg, bg = p.bg_dim },
    TroubleText = { fg = p.fg },
    TroubleCount = { fg = p.pink, bg = p.bg_pink, bold = true },
    OilDir = { fg = p.type, bold = true },
    OilCreate = { fg = p.add },
    OilDelete = { fg = p.delete },
    OilMove = { fg = p.change },
    OilCopy = { fg = p.info },

    -- todo-comments (links its keywords to these) --------------------------
    TodoBgTODO = { fg = p.bg, bg = p.info, bold = true },
    TodoFgTODO = { fg = p.info },
    TodoBgFIX = { fg = p.bg, bg = p.error, bold = true },
    TodoFgFIX = { fg = p.error },
    TodoBgNOTE = { fg = p.bg, bg = p.add, bold = true },
    TodoFgNOTE = { fg = p.add },

    -- neo-tree (project tree sidebar) ---------------------------------------
    NeoTreeNormal = { fg = p.fg, bg = p.bg_dim },
    NeoTreeNormalNC = { fg = p.fg, bg = p.bg_dim },
    NeoTreeEndOfBuffer = { fg = p.bg_dim, bg = p.bg_dim },
    NeoTreeWinSeparator = { fg = p.pink_mid, bg = p.bg },
    NeoTreeCursorLine = { bg = p.bg_pink, bold = true },
    NeoTreeRootName = { fg = p.pink, bold = true },
    NeoTreeDirectoryName = { fg = p.purple_dk, bold = true },
    NeoTreeDirectoryIcon = { fg = p.pink },
    NeoTreeFileName = { fg = p.fg },
    NeoTreeFileNameOpened = { fg = p.pink, bold = true },
    NeoTreeIndentMarker = { fg = p.indent },
    NeoTreeExpander = { fg = p.purple2 },
    NeoTreeDimText = { fg = p.faint },
    NeoTreeDotfile = { fg = p.comment },
    NeoTreeHiddenByName = { fg = p.faint },
    NeoTreeGitIgnored = { fg = p.faint, italic = true },
    NeoTreeGitAdded = { fg = p.add },
    NeoTreeGitStaged = { fg = p.add },
    NeoTreeGitModified = { fg = p.change },
    NeoTreeGitUnstaged = { fg = p.change },
    NeoTreeGitDeleted = { fg = p.delete },
    NeoTreeGitConflict = { fg = p.error, bold = true },
    NeoTreeGitUntracked = { fg = p.purple },
    NeoTreeGitRenamed = { fg = p.info },
    NeoTreeModified = { fg = p.change },
    NeoTreeFloatBorder = { fg = p.rose, bg = p.bg_dim },
    NeoTreeFloatTitle = { fg = p.bg, bg = p.pink, bold = true },
    NeoTreeTitleBar = { fg = p.bg, bg = p.pink, bold = true },
    -- source tabs in the winbar: slanted pills (active = pink, like tmux)
    NeoTreeTabActive = { fg = p.bg, bg = p.pink, bold = true },
    NeoTreeTabInactive = { fg = p.comment, bg = p.bg_alt },
    NeoTreeTabSeparatorActive = { fg = p.pink, bg = p.bg_dim },
    NeoTreeTabSeparatorInactive = { fg = p.bg_alt, bg = p.bg_dim },

    -- start screen (lua/cute/start.lua): logo gradient + HUD panel --------
    CuteStartLogo1 = { fg = c.hot, bold = true },
    CuteStartLogo2 = { fg = c.pink, bold = true },
    CuteStartLogo3 = { fg = c.magenta, bold = true },
    CuteStartLogo4 = { fg = c.blush, bold = true },
    CuteStartLogo5 = { fg = c.mauve, bold = true },
    CuteStartLogo6 = { fg = c.lavender, bold = true },
    CuteStartDim = { fg = p.comment },
    CuteStartFrame = { fg = c.border },
    CuteStartTitle = { fg = c.hot, bold = true },
    CuteStartLabel = { fg = c.lavender, bold = true },
    CuteStartValue = { fg = p.fg },
    CuteStartKey = { fg = c.pink, bold = true },

    -- nyan-cat statusline component ---------------------------------------
    CuteNyanBar = { fg = p.pink, bg = p.bg_alt },
    CuteNyanCat = { fg = p.purple2, bg = p.bg_alt, bold = true },

    -- DAP ------------------------------------------------------------------
    DapBreakpoint = { fg = p.delete },
    DapBreakpointCondition = { fg = p.change },
    DapLogPoint = { fg = p.info },
    DapStopped = { fg = p.add },
    DapStoppedLine = { bg = p.diff_add },
  }

  for name, spec in pairs(groups) do
    vim.api.nvim_set_hl(0, name, spec)
  end

  -- Terminal colours: the shared ANSI palette, so :terminal looks exactly
  -- like alacritty.
  local ansi = { "black", "red", "green", "yellow", "blue", "magenta", "cyan", "white" }
  for i, name in ipairs(ansi) do
    vim.g["terminal_color_" .. (i - 1)] = c[name]
    vim.g["terminal_color_" .. (i + 7)] = c["bright_" .. name]
  end
end

return M
