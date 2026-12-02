local repo = vim.fs.dirname(debug.getinfo(1, 'S').source:sub(2))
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
