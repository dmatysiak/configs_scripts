-- Bootstrap lazy.nvim
local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
if not vim.loop.fs_stat(lazypath) then
  vim.fn.system({
    "git", "clone", "--filter=blob:none",
    "https://github.com/folke/lazy.nvim.git",
    "--branch=stable",
    lazypath,
  })
end
vim.opt.rtp:prepend(lazypath)

-- Editor settings
vim.opt.number = true
vim.opt.relativenumber = true

-- Filetype detection for ATL files (syntax in syntax/atl.vim)
vim.filetype.add({ extension = { atl = "atl" } })

-- Filetype detection for Quint files (syntax in syntax/quint.vim)
vim.filetype.add({ extension = { qnt = "quint" } })

-- Clear search highlighting 
local ns = vim.api.nvim_create_namespace('toggle_hlsearch')
local function toggle_hlsearch(char)
  if vim.fn.mode() == 'n' then
    local keys = { '<CR>', 'n', 'N', '*', '#', '?', '/' }
    local new_hlsearch = vim.tbl_contains(keys, vim.fn.keytrans(char))

    if vim.opt.hlsearch:get() ~= new_hlsearch then
      vim.opt.hlsearch = new_hlsearch
    end
  end
end

vim.on_key(toggle_hlsearch, ns)

-- Focus-toggle line numbers: relative in focused normal mode, absolute otherwise
local number_toggle = vim.api.nvim_create_augroup("NumberToggle", { clear = true })
vim.api.nvim_create_autocmd({ "BufEnter", "FocusGained", "InsertLeave", "WinEnter" }, {
  group = number_toggle,
  callback = function()
    if vim.wo.number then
      vim.wo.relativenumber = true
    end
  end,
})
vim.api.nvim_create_autocmd({ "BufLeave", "FocusLost", "InsertEnter", "WinLeave" }, {
  group = number_toggle,
  callback = function()
    if vim.wo.number then
      vim.wo.relativenumber = false
    end
  end,
})

vim.opt.wildmode = "longest:full,full"
vim.opt.wildoptions = "pum"
vim.opt.clipboard = "unnamedplus"
vim.opt.shortmess:append("I")
vim.opt.expandtab = true
vim.opt.tabstop = 4
vim.opt.shiftwidth = 4
vim.opt.softtabstop = 4
vim.opt.textwidth = 90

-- Emacs-style Tab: re-indent the line with the filetype's indent rules instead of
-- inserting whitespace. Only where the filetype has indent rules (Clojure does, Haskell
-- does not); elsewhere Tab keeps its usual meaning. Ctrl-T / Ctrl-D still indent and
-- dedent by hand in insert mode. The mappings are Vimscript expressions, not Lua
-- callbacks, so that copilot.vim can wrap the insert-mode one (accept a suggestion,
-- else this).
function _G.EmacsTab(mode)
  local can_indent = vim.bo.indentexpr ~= "" or vim.bo.lisp or vim.bo.cindent
  local keys = "<Tab>"
  if can_indent then
    keys = (mode == "i" and "<Cmd>normal! ==<CR>") or (mode == "x" and "=") or "=="
  end
  return vim.api.nvim_replace_termcodes(keys, true, false, true)
end
for _, mode in ipairs({ "n", "x", "i" }) do
  vim.keymap.set(mode, "<Tab>", ("v:lua.EmacsTab('%s')"):format(mode),
    { expr = true, replace_keycodes = false, desc = "Re-indent, where the filetype can" })
end

-- Haskell Language Server (built-in LSP config)
vim.lsp.config.hls = {
  cmd = { "haskell-language-server-wrapper", "--lsp" },
  filetypes = { "haskell", "lhaskell", "cabal" },
  root_markers = { "hie.yaml", "stack.yaml", "cabal.project", "*.cabal", "package.yaml", "flake.nix" },
}
vim.lsp.enable("hls")

-- Clojure Language Server (built-in LSP config)
vim.lsp.config.clojure_lsp = {
  cmd = { "clojure-lsp" },
  filetypes = { "clojure", "edn" },
  root_markers = { "project.clj", "deps.edn", "build.boot", "shadow-cljs.edn", "bb.edn" },
}
vim.lsp.enable("clojure_lsp")

-- OCaml Language Server (built-in LSP config)
vim.lsp.config.ocamllsp = {
  cmd = { "ocamllsp" },
  filetypes = { "ocaml", "ocaml.menhir", "ocaml.interface", "ocaml.ocamllex", "reason" },
  root_markers = { "dune-project", "dune-workspace", "*.opam", ".ocamlformat" },
}
vim.lsp.enable("ocamllsp")

-- Elixir Language Server (built-in LSP config)
vim.lsp.config.elixirls = {
  cmd = { "elixir-ls" },
  filetypes = { "elixir", "eelixir", "heex", "surface" },
  root_markers = { "mix.exs", ".git" },
}
vim.lsp.enable("elixirls")

-- Erlang Language Server (built-in LSP config)
vim.lsp.config.erlangls = {
  cmd = { "erlang_ls" },
  filetypes = { "erlang" },
  root_markers = { "rebar.config", "erlang.mk", ".git" },
}
vim.lsp.enable("erlangls")

-- Gleam Language Server (built-in, ships with the gleam binary)
vim.lsp.config.gleam = {
  cmd = { "gleam", "lsp" },
  filetypes = { "gleam" },
  root_markers = { "gleam.toml", ".git" },
}
vim.lsp.enable("gleam")

-- Quint Language Server (npm: @informalsystems/quint-language-server)
vim.lsp.config.quint = {
  cmd = { "quint-language-server", "--stdio" },
  filetypes = { "quint" },
  root_markers = { ".git" },
}
vim.lsp.enable("quint")

-- ATL Language Server (jar built by the fish alias lsp_build)
vim.lsp.config.atl_lsp = {
  cmd = { "java", "-jar", vim.fn.expand("~/apps/atl-lsp.jar") },
  filetypes = { "atl" },
  root_markers = { "project.edn", ".git" },
}
vim.lsp.enable("atl_lsp")

-- Diagnostic keybindings (global, not LSP-dependent)
vim.keymap.set("n", "<leader>e", vim.diagnostic.open_float, { desc = "Show diagnostic" })
vim.keymap.set("n", "[d", vim.diagnostic.goto_prev, { desc = "Previous diagnostic" })
vim.keymap.set("n", "]d", vim.diagnostic.goto_next, { desc = "Next diagnostic" })
vim.keymap.set("n", "<leader>q", vim.diagnostic.setloclist, { desc = "Diagnostics to loclist" })

-- User command to restart LSP clients for the current buffer
vim.api.nvim_create_user_command("DmLspRestart", function()
  local clients = vim.lsp.get_clients({ bufnr = 0 })
  if #clients == 0 then
    vim.notify("No LSP clients attached to current buffer", vim.log.levels.WARN)
    return
  end

  vim.lsp.stop_client(clients)
  vim.cmd("edit")
end, {
  desc = "Restart LSP for current buffer",
})

-- LSP keybindings and code lens (attached per-buffer when a language server starts)
vim.api.nvim_create_autocmd("LspAttach", {
  callback = function(args)
    local client = vim.lsp.get_client_by_id(args.data.client_id)
    local opts = { buffer = args.buf }
    vim.keymap.set("n", "gd", vim.lsp.buf.definition, opts)
    vim.keymap.set("n", "gr", vim.lsp.buf.references, opts)
    vim.keymap.set("n", "K", vim.lsp.buf.hover, opts)
    vim.keymap.set("n", "<leader>rn", vim.lsp.buf.rename, opts)
    vim.keymap.set("n", "<leader>ca", vim.lsp.buf.code_action, opts)
    vim.keymap.set("n", "<leader>f", vim.lsp.buf.format, opts)
    vim.keymap.set("n", "<leader>cl", vim.lsp.codelens.run, opts)
    if client and client:supports_method("textDocument/codeLens") then
      vim.api.nvim_create_autocmd({ "BufEnter", "InsertLeave" }, {
        buffer = args.buf,
        callback = vim.lsp.codelens.refresh,
      })
      vim.lsp.codelens.refresh({ bufnr = args.buf })
    end
  end,
})

-- Org-mode settings
vim.api.nvim_create_autocmd("FileType", {
  pattern = "org",
  callback = function()
    vim.opt_local.conceallevel = 2
    vim.opt_local.concealcursor = "nc"
    vim.opt_local.wrap = true
    vim.opt_local.linebreak = true
    vim.b.copilot_enabled = false
  end,
})

-- Plugins
require("lazy").setup({
  -- Colorschemes
  { "miikanissi/modus-themes.nvim", lazy = true },
  { "rebelot/kanagawa.nvim", lazy = true },
  { "catppuccin/nvim", name = "catppuccin", lazy = true },
  { "folke/tokyonight.nvim", lazy = true },
  { "sainnhe/gruvbox-material", lazy = true },
  {
    "nvim-orgmode/orgmode",
    event = "VeryLazy",
    ft = { "org" },
    config = function()
      require("orgmode").setup({
        org_hide_leading_stars = true,
        org_todo_keywords = { "TODO", "INPROGRESS", "PAUSED", "INREVIEW", "BLOCKED", "|", "DONE", "WONTDO" },
      })
    end,
  },
  {
    "Olical/conjure",
    ft = { "clojure", "edn" },
  },
  {
    "julienvincent/nvim-paredit",
    ft = { "clojure", "edn", "fennel", "scheme", "lisp" },
    config = function()
      local paredit = require("nvim-paredit")
      paredit.setup({
        keys = {
          ["<localleader>w"] = {
            function() paredit.api.wrap_element_under_cursor("(", ")") end,
            "Wrap element in ( )",
          },
          ["<localleader>W"] = {
            function() paredit.api.wrap_enclosing_form_under_cursor("(", ")") end,
            "Wrap enclosing form in ( )",
          },
        },
      })
    end,
  },
  {
    "windwp/nvim-autopairs",
    event = "InsertEnter",
    config = function()
      require("nvim-autopairs").setup({})
    end,
  },
  {
    "Julian/lean.nvim",
    event = { "BufReadPre *.lean", "BufNewFile *.lean" },
    dependencies = {
      "neovim/nvim-lspconfig",
      "nvim-lua/plenary.nvim",
    },
    init = function()
      vim.g.lean_config = { mappings = true }
    end,
  },
  {
    "github/copilot.vim",
    lazy = false,
  },
  {
    "CopilotC-Nvim/CopilotChat.nvim",
    dependencies = {
      "github/copilot.vim",
      "nvim-lua/plenary.nvim",
    },
    opts = {},
    cmd = { "CopilotChat", "CopilotChatExplain", "CopilotChatFix", "CopilotChatTests" },
    keys = {
      { "<leader>cc", "<cmd>CopilotChat<cr>", desc = "Copilot Chat" },
    },
  },
  {
    "tpope/vim-fugitive",
    cmd = { "Git", "Gvdiffsplit", "Gblame" },
    keys = {
      { "<leader>gs", "<cmd>Git<cr>", desc = "Git status" },
      { "<leader>gb", "<cmd>Git blame<cr>", desc = "Git blame" },
      { "<leader>gd", "<cmd>Gvdiffsplit<cr>", desc = "Git diff" },
      { "<leader>gl", "<cmd>Git log --oneline<cr>", desc = "Git log" },
    },
  },
  {
    "lewis6991/gitsigns.nvim",
    event = { "BufReadPre", "BufNewFile" },
    opts = {
      on_attach = function(bufnr)
        local gs = require("gitsigns")
        local opts = { buffer = bufnr }
        vim.keymap.set("n", "]c", gs.next_hunk, opts)
        vim.keymap.set("n", "[c", gs.prev_hunk, opts)
        vim.keymap.set("n", "<leader>hs", gs.stage_hunk, opts)
        vim.keymap.set("n", "<leader>hr", gs.reset_hunk, opts)
        vim.keymap.set("n", "<leader>hu", gs.undo_stage_hunk, opts)
        vim.keymap.set("n", "<leader>hp", gs.preview_hunk, opts)
        vim.keymap.set("n", "<leader>hb", function() gs.blame_line({ full = true }) end, opts)
      end,
    },
  },
  {
    "lervag/vimtex",
    ft = { "tex" },
    init = function()
      vim.g.vimtex_view_method = "skim"
    end,
  },
  {
    "nvim-telescope/telescope.nvim",
    cmd = "Telescope",
    dependencies = { "nvim-lua/plenary.nvim" },
  },
  {
    "kentookura/forester.nvim",
    ft = "forester",
    dependencies = {
      "nvim-telescope/telescope.nvim",
      "nvim-treesitter/nvim-treesitter",
      "nvim-lua/plenary.nvim",
    },
    init = function()
      vim.filetype.add({ extension = { tree = "forester" } })
    end,
    config = function()
      require("forester").setup()
    end,
  },
  {
    "nvim-treesitter/nvim-treesitter",
    branch = "master",
    build = ":TSUpdate",
    config = function()
      require("nvim-treesitter.configs").setup({
        ensure_installed = { "haskell", "clojure", "ocaml", "latex", "elixir", "eex", "heex", "erlang", "gleam" },
        highlight = { enable = true, disable = { "org" } },
        indent = { enable = true },
      })
    end,
  },
  {
    "direnv/direnv.vim",
    lazy = false,
  },
})

-- Default colorscheme (change after trying others)
vim.cmd.colorscheme("tokyonight-night")

-- Make LSP hover float more visible against the dark background
vim.api.nvim_set_hl(0, "NormalFloat", { bg = "#292e42", fg = "#c0caf5" })
vim.api.nvim_set_hl(0, "FloatBorder", { bg = "#292e42", fg = "#7aa2f7" })

-- Highlight every instance of the identifier under the cursor, in the current window.
-- "Identifier" is the keyword under the cursor ('iskeyword'), matched as a whole word.
vim.api.nvim_set_hl(0, "CursorWord", { bg = "#3b4261" })
local cursor_word = vim.api.nvim_create_augroup("CursorWord", { clear = true })
local function clear_cursor_word()
  if vim.w.cursor_word_match then
    pcall(vim.fn.matchdelete, vim.w.cursor_word_match)
    vim.w.cursor_word_match = nil
  end
  vim.w.cursor_word = nil
end
vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI" }, {
  group = cursor_word,
  callback = function()
    local on_keyword = vim.fn.matchstr(vim.fn.getline("."), [[\%]] .. vim.fn.col(".") .. [[c\k]]) ~= ""
    local word = on_keyword and vim.fn.expand("<cword>") or ""
    if word == (vim.w.cursor_word or "") then
      return
    end
    clear_cursor_word()
    if word ~= "" then
      vim.w.cursor_word = word
      -- Priority -1 keeps search highlighting on top
      vim.w.cursor_word_match =
        vim.fn.matchadd("CursorWord", [[\V\<]] .. vim.fn.escape(word, [[\]]) .. [[\>]], -1)
    end
  end,
})
vim.api.nvim_create_autocmd("WinLeave", { group = cursor_word, callback = clear_cursor_word })

-- Font (Neovide/GUI only)
vim.o.guifont = "Iosevka Term Slab:h16"
