local repo = vim.fs.dirname(vim.fn.fnamemodify(debug.getinfo(1, 'S').source:sub(2), ':p'))
local project = vim.fs.joinpath(repo, '2026')

vim.lsp.config('ocamllsp', {
  cmd = { 'mise', 'exec', '--', 'opam', 'exec', '--switch=.', '--', 'ocamllsp' },
  cmd_cwd = project,
  filetypes = { 'ocaml', 'ocamlinterface', 'ocamllex', 'menhir', 'reason', 'dune' },
  root_dir = function(bufnr, on_dir)
    if vim.fs.root(bufnr, 'dune-project') == project then
      on_dir(project)
    end
  end,
})
vim.lsp.enable('ocamllsp')

-- 2026-cpp: load its project-local nvim-dap setup when opening a C++ source,
-- so day-by-day debugging works whether Neovim starts in the repo root or in
-- 2026-cpp/ (where the same file is picked up directly by 'exrc').
local cpp_project = vim.fs.normalize(vim.fs.joinpath(repo, '2026-cpp'))
local cpp_loaded = false
vim.api.nvim_create_autocmd({ 'BufReadPre', 'BufNewFile' }, {
  pattern = '*.cpp',
  callback = function(args)
    if cpp_loaded then
      return
    end
    if vim.fs.normalize(vim.fs.root(args.buf, '.year') or '') == cpp_project then
      cpp_loaded = true
      dofile(vim.fs.joinpath(cpp_project, '.nvim.lua'))
    end
  end,
})

-- 2026-elixir: same idea for the Elixir port, keyed on its mix project.
local elixir_project = vim.fs.normalize(vim.fs.joinpath(repo, '2026-elixir'))
local elixir_loaded = false
vim.api.nvim_create_autocmd({ 'BufReadPre', 'BufNewFile' }, {
  pattern = { '*.ex', '*.exs' },
  callback = function(args)
    if elixir_loaded then
      return
    end
    if vim.fs.normalize(vim.fs.root(args.buf, 'mix.exs') or '') == elixir_project then
      elixir_loaded = true
      dofile(vim.fs.joinpath(elixir_project, '.nvim.lua'))
    end
  end,
})
