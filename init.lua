-- Run as: nvim --clean -u init.lua
--
-- Two things --clean does that matter here:
--  1. Strips the user site dir from 'packpath'/'runtimepath'. vim.pack still
--     clones into it, then packadd can't find it => E919. Put it back.
--  2. Sets shadafile=NONE. No marks, registers, jumplist or :oldfiles across
--     sessions. 'undodir' and 'directory' are untouched, so undo still
--     persists. stdpath() is NOT isolated: config/data/state stay real.
-- Default 'packlockfile' is stdpath('config')/nvim-pack-lock.json -- i.e. it
-- writes into ~/.config/nvim, which may belong to another config. Keep the
-- lock next to this file instead, so the only global write is plugin clones
-- under stdpath('data')/site/pack/core/opt (that path is vim.pack's alone,
-- hardcoded at runtime/lua/vim/pack.lua:311).
local here = debug.getinfo(1, "S").source:sub(2):match("(.*)/") or "."
local site = vim.fn.stdpath("data") .. "/site"
vim.opt.packpath:prepend(site)
vim.opt.runtimepath:prepend(site)
vim.go.packlockfile = here .. "/nvim-pack-lock.json"

-- plugins (vim.pack clones + packadds; every setup() below is still yours)
vim.pack.add({
  { src = "https://github.com/stevearc/oil.nvim" },
  { src = "https://github.com/nvim-tree/nvim-web-devicons" },
  { src = "https://github.com/nvim-treesitter/nvim-treesitter", version = "main" },
  { src = "https://github.com/neovim/nvim-lspconfig" },
  { src = "https://github.com/nvim-lua/plenary.nvim" },
  { src = "https://github.com/nvim-telescope/telescope.nvim" },
  { src = "https://github.com/nvim-telescope/telescope-ui-select.nvim" },
})

vim.g.mapleader = " "
vim.o.autoread = true

local opt = vim.opt

-- Mouse & Clipboard
opt.mouse = "a"                 -- Enable mouse in all modes
opt.clipboard = "unnamedplus"   -- Sync with system clipboard

-- Search
opt.incsearch = true            -- Show search matches as you type
opt.hlsearch = true             -- Highlight all search matches
opt.ignorecase = true           -- Case-insensitive searching...
opt.smartcase = true            -- ...unless search contains uppercase

-- Line Numbers & UI
opt.number = true               -- Show line numbers
opt.relativenumber = true       -- Relative line numbers for easy jumping
opt.cursorline = true           -- Highlight the current line
opt.termguicolors = true        -- Enable 24-bit RGB colors
opt.signcolumn = "yes"          -- Always show sign column (prevents layout shift)

-- Indentation & Tabs
opt.expandtab = true            -- Convert tabs to spaces
opt.shiftwidth = 2              -- Number of spaces for auto-indent
opt.tabstop = 2                 -- Number of spaces a <Tab> counts for
opt.smartindent = true          -- Auto-indent new lines

-- Safety & feel
opt.undofile = true             -- Undo survives closing the file
opt.confirm = true              -- Ask to save instead of failing on :q
opt.scrolloff = 8               -- Keep context above/below cursor
opt.splitright = true           -- New splits go right...
opt.splitbelow = true           -- ...and below
opt.inccommand = "split"        -- Live preview of :%s/a/b/
opt.path:append("**")           -- :find foo<tab> searches subdirs
opt.completeopt = "menu,menuone,noselect,fuzzy,popup"
  -- noselect: nothing preselected, so <cr> stays a newline. fuzzy: subsequence
  -- matching. popup: docs in a floating window beside the menu.

-- Status line
opt.laststatus = 3              -- Global statusline across all splits
opt.statusline = table.concat({
  " %{expand('%:p:h:h:t')}/%{expand('%:p:h:t')}/%t %m%r",
   -- parent/dir/file, [+] modified, [RO] readonly
  "%=",                 -- Right-align everything after this
  "%{&filetype} ",      -- Filetype (e.g., lua, python)
  "[%l:%c] ",           -- Line and column number
  "%p%% ",              -- Percentage through the file
})

-- colorscheme (catppuccin ships with nvim 0.13; no plugin needed)
vim.cmd.colorscheme("catppuccin")
vim.api.nvim_set_hl(0, "Normal", { bg = "none" })

-- Keymaps
local map = vim.keymap.set
map("n", "<leader>w", ":w<cr>", { silent = true })     -- Write
map("n", "<leader>q", ":q<cr>", { silent = true })     -- Quit
map("n", "U", "<c-r>", { silent = true })              -- Redo
map("n", "<esc>", "<cmd>nohlsearch<cr>")               -- Clear search highlight
map("n", "<c-d>", "<c-d>zz")                           -- Half-page jumps stay centered
map("n", "<c-u>", "<c-u>zz")
map("n", "n", "nzzzv")                                 -- So do search hits
map("n", "N", "Nzzzv")
map("x", "J", ":m '>+1<cr>gv=gv", { silent = true })   -- Drag selection down
map("x", "K", ":m '<-2<cr>gv=gv", { silent = true })   -- Drag selection up
map("x", "<", "<gv")                                   -- Keep selection after indent
map("x", ">", ">gv")
map("x", "<leader>p", [["_dP]])                        -- Paste over, keep the yank
map("n", "<leader>s", [[:%s/\<<c-r><c-w>\>//g<left><left>]]) -- Rename word in file

-- oil: the filesystem as an editable buffer. Edit the listing, :w to apply
require("oil").setup()
map("n", "-", "<cmd>Oil<cr>")                          -- Parent directory
map("n", "<leader>e", "<cmd>Oil<cr>")                  -- Old netrw muscle memory

-- treesitter (main branch): parsers install async on first run
require("nvim-treesitter").install({ "lua", "python", "c", "markdown", "bash" })

-- telescope
local telescope = require("telescope")
telescope.setup({
  extensions = { ["ui-select"] = { require("telescope.themes").get_dropdown() } },
})
telescope.load_extension("ui-select")  -- vim.ui.select, incl. code actions
local tb = require("telescope.builtin")
map("n", "<leader>f", tb.find_files)
map("n", "<leader>g", tb.live_grep)
map("n", "<leader>b", tb.buffers)

-- lsp: lspconfig ships the configs, enable starts them. Servers from $PATH.
-- 0.11+ maps grn/gra/grr/gri/gO/K by default, so only gd is left to do.
vim.lsp.enable({ "lua_ls", "pyright", "clangd" })
map("n", "gd", vim.lsp.buf.definition)

local au = vim.api.nvim_create_autocmd
au("FileType", { callback = function(ev)          -- Treesitter highlight
  pcall(vim.treesitter.start, ev.buf) end })
au("LspAttach", { callback = function(ev)         -- Completion, no plugin needed
  vim.lsp.completion.enable(true, ev.data.client_id, ev.buf, { autotrigger = true }) end })
au("TextYankPost", { callback = function()        -- Flash what was yanked
  (vim.hl or vim.highlight).on_yank() end })
au({ "FocusGained", "BufEnter" }, {               -- Makes autoread actually work
  command = "silent! checktime" })
-- No BufReadPost g`" jump: shadafile=NONE under --clean, so the last-position
-- mark is never there to jump to.
