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

-- colorscheme
vim.cmd.colorscheme("catppuccin")
vim.api.nvim_set_hl(0, "Normal", { bg = "none" })

-- Write and quit
vim.keymap.set("n", "<leader>w", ":w<cr>", { silent = true })
vim.keymap.set("n", "<leader>q", ":q<cr>", { silent = true })

-- Redo
vim.keymap.set("n", "U", "<c-r>", { silent = true })

-- Keymaps
vim.g.netrw_liststyle = 3 -- tree view
vim.g.netrw_banner = 0 -- hide the top banner
vim.g.netrw_winsize = 25 -- fix the left split width
vim.g.netrw_browse_split = 0 -- open files in the previous window
vim.g.netrw_altfile = 1 -- keep the alternate file correct

vim.keymap.set("n", "<leader>e", ":Lexplore<cr>", { silent = true })

-- status line
vim.opt.laststatus = 3 -- Global statusline across all splits
vim.opt.statusline = table.concat({
  " %{expand('%:p:h:h:t')}/%{expand('%:p:h:t')}/%t %m%r", 
   -- parent/dir/file, [+] modified, [RO] readonly
  "%=",                 -- Right-align everything after this
  "%{&filetype} ",      -- Filetype (e.g., lua, python)
  "[%l:%c] ",           -- Line and column number
  "%p%% ",              -- Percentage through the file
})

-- Safety & feel
opt.undofile = true             -- Undo survives closing the file
opt.confirm = true              -- Ask to save instead of failing on :q
opt.scrolloff = 8               -- Keep context above/below cursor
opt.splitright = true           -- New splits go right...
opt.splitbelow = true           -- ...and below
opt.inccommand = "split"        -- Live preview of :%s/a/b/
opt.path:append("**")           -- :find foo<tab> searches subdirs

local map = vim.keymap.set
map("n", "<esc>", "<cmd>nohlsearch<cr>")          -- Clear search highlight
map("n", "<c-d>", "<c-d>zz")                      -- Half-page jumps stay centered
map("n", "<c-u>", "<c-u>zz")
map("n", "n", "nzzzv")                            -- So do search hits
map("n", "N", "Nzzzv")
map("x", "J", ":m '>+1<cr>gv=gv", { silent = true })  -- Drag selection down
map("x", "K", ":m '<-2<cr>gv=gv", { silent = true })  -- Drag selection up
map("x", "<", "<gv")                              -- Keep selection after indent
map("x", ">", ">gv")
map("x", "<leader>p", [["_dP]])                   -- Paste over, keep the yank
map("n", "<leader>s", [[:%s/\<<c-r><c-w>\>//g<left><left>]]) -- Rename word in file

local au = vim.api.nvim_create_autocmd
au("TextYankPost", { callback = function()        -- Flash what was yanked
  (vim.hl or vim.highlight).on_yank() end })
au("BufReadPost", { callback = function()         -- Reopen at last position
  pcall(vim.cmd, 'normal! g`"') end })
au({ "FocusGained", "BufEnter" }, {               -- Makes autoread actually work
  command = "silent! checktime" })
