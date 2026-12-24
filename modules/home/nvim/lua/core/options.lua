vim.g.mapleader = " "

-- General
vim.o.mouse = "a"
vim.o.cursorline = true
vim.o.splitbelow = true
vim.o.splitright = true
vim.o.tabstop = 4
vim.o.shiftwidth = 4
vim.o.expandtab = true
vim.o.termguicolors = true
vim.o.showmode = false
vim.o.writebackup = false
vim.o.updatetime = 300
vim.o.shortmess = vim.o.shortmess .. "c"
vim.o.signcolumn = "yes"
vim.o.shell = "nu"

-- nvim-tree replaces netrw
vim.g.loaded_netrw = 1
vim.g.loaded_netrwPlugin = 1

-- Whitespace characters
vim.opt.listchars = {
	eol = "¬",
	tab = ">·",
	trail = "~",
	extends = ">",
	precedes = "<",
	space = ".",
}

-- Folding
vim.o.foldmethod = "expr"
vim.o.foldexpr = "v:lua.vim.treesitter.foldexpr"
vim.o.foldlevel = 99
vim.o.foldlevelstart = 99
vim.o.foldenable = true
vim.o.foldcolumn = "1"

-- Window separators
vim.opt.fillchars = {
	vert = "█",
	horiz = "▀",
	horizup = "█",
	horizdown = "█",
	vertleft = "█",
	vertright = "█",
	verthoriz = "█",
}

-- Line numbers
vim.wo.number = true
vim.wo.relativenumber = true

-- UI
vim.opt.winborder = "rounded"
require("vim._core.ui2").enable()
