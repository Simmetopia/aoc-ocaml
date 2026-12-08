-- Project-local Neovim config for Advent of Code 2026 (Elixir).
--
-- Open Neovim with 2026-elixir/ as the working directory (and :trust this file
-- once) to get nvim-dap wired up for every day. Opening an .ex/.exs file under
-- 2026-elixir from the repo root works too: the root .nvim.lua loads this file.
--
-- Debugging uses ElixirLS's debug adapter (`mix_task`): it runs
-- `mix aoc <day> [part]` or `mix test <file>:<line>` inside the project and
-- interprets Aoc2026.* modules so breakpoints bind. Install it once with
-- `:MasonInstall elixir-ls`.
--
--   <leader>dA   debug the current day (prompts for a day outside dayN files)
--   <leader>dT   debug the test at the cursor (or the current day's test file)
--   <leader>dc   pick any launch configuration above
--   :AocDebug [day] [part]   same as <leader>dA (part defaults to both)

local project = vim.fs.dirname(vim.fn.fnamemodify(debug.getinfo(1, 'S').source:sub(2), ':p'))

local DAYS = {}
for day = 1, 12 do
  DAYS[#DAYS + 1] = tostring(day)
end

local INTERPRET = { 'Aoc2026*', 'Mix.Tasks.Aoc*' }

local function debugger_command()
  -- Mason installs a stable symlink here.
  local mason = vim.fs.joinpath(vim.fn.stdpath('data'), 'mason', 'bin', 'elixir-ls-debugger')
  if vim.fn.executable(mason) == 1 then
    return mason
  end

  local on_path = vim.fn.exepath('elixir-ls-debugger')
  if on_path ~= '' and vim.fn.executable(on_path) == 1 then
    return on_path
  end

  return nil
end

local ok_dap, dap = pcall(require, 'dap')
if not ok_dap then
  vim.notify('nvim-dap is not installed; AoC debugging is disabled',
    vim.log.levels.WARN)
  return
end

local debugger = debugger_command()
if debugger == nil then
  vim.notify(
    'AoC Elixir debugging needs ElixirLS. Install it with :MasonInstall elixir-ls',
    vim.log.levels.WARN)
  return
end

dap.adapters.mix_task = {
  type = 'executable',
  command = debugger,
  args = {},
}

-- Day N from lib/aoc2026/dayN.ex or test/aoc2026/dayN_test.exs.
local function day_from_buffer(bufnr)
  local name = vim.api.nvim_buf_get_name(bufnr or 0)
  if name == '' then
    return nil
  end

  return vim.fs.basename(name):match('^day0*(%d+)%.exs?$')
end

local function require_day(day)
  if day == nil then
    vim.notify(
      'Open lib/aoc2026/dayN.ex or test/aoc2026/dayN_test.exs, or use :AocDebug <day>',
      vim.log.levels.ERROR)
    error('No AoC day in the current buffer')
  end

  return day
end

local function aoc_config(name, task_args)
  return {
    type = 'mix_task',
    request = 'launch',
    name = name,
    task = 'aoc',
    taskArgs = task_args,
    projectDir = project,
    debugAutoInterpretAllModules = false,
    debugInterpretModulesPatterns = INTERPRET,
  }
end

local function test_config(name, task_args)
  return {
    type = 'mix_task',
    request = 'launch',
    name = name,
    task = 'test',
    taskArgs = task_args,
    projectDir = project,
    -- Load the test modules before the adapter interprets Aoc2026.* modules,
    -- otherwise ExUnit's own loading happens too late for breakpoints to bind.
    requireFiles = { 'test/test_helper.exs', 'test/**/*_test.exs' },
    debugAutoInterpretAllModules = false,
    debugInterpretModulesPatterns = INTERPRET,
  }
end

local function current_day_args(part)
  return function()
    return { require_day(day_from_buffer(0)), part }
  end
end

-- A test target is `file:line` for the current test, or the current day's
-- whole test file when the cursor is in lib/.
local function test_target()
  local path = vim.api.nvim_buf_get_name(0)

  if vim.fs.basename(path):match('_test%.exs$') then
    return ('%s:%d'):format(path, vim.fn.line('.'))
  end

  local day = day_from_buffer(0)
  if day ~= nil then
    return vim.fs.joinpath(project, 'test', 'aoc2026', ('day%s_test.exs'):format(day))
  end

  return nil
end

local function test_target_args()
  return function()
    local target = test_target()
    if target == nil then
      vim.notify('Open a dayN_test.exs or dayN.ex buffer first', vim.log.levels.ERROR)
      error('No AoC test target in the current buffer')
    end

    return { target }
  end
end

local configurations = {
  aoc_config('AoC: current day (both parts)', current_day_args('both')),
  aoc_config('AoC: current day (part 1)', current_day_args('1')),
  aoc_config('AoC: current day (part 2)', current_day_args('2')),
  test_config('AoC: test at cursor', test_target_args()),
  test_config('AoC: current day test file', test_target_args()),
}

-- Project configs first and only: the global Elixir entries use
-- ${workspaceFolder}, which is the repo root when Neovim starts there.
dap.configurations.elixir = configurations

local function run_day(day, part)
  part = part or 'both'

  if not vim.tbl_contains({ 'both', '1', '2' }, part) then
    vim.notify(('Invalid part %q; use both, 1 or 2'):format(part), vim.log.levels.ERROR)
    return
  end

  dap.run(aoc_config(('AoC: day %s (%s)'):format(day, part), { tostring(day), part }))
end

local function debug_day(day, part)
  if day ~= nil then
    run_day(day, part)
    return
  end

  vim.ui.select(DAYS, {
    prompt = 'Advent of Code day',
    format_item = function(item) return 'Day ' .. item end,
  }, function(choice)
    if choice ~= nil then
      run_day(choice, part)
    end
  end)
end

local function debug_test()
  local target = test_target()
  if target == nil then
    vim.notify('Open a dayN_test.exs or dayN.ex buffer first', vim.log.levels.ERROR)
    return
  end

  dap.run(test_config('AoC: test at cursor', { target }))
end

local function setup_buffer(buf)
  -- Set this on every project Elixir buffer so we win regardless of whether
  -- exrc ran before or after the global dap plugin config.
  dap.configurations.elixir = configurations

  vim.api.nvim_buf_create_user_command(buf, 'AocDebug', function(opts)
    local args = vim.split(opts.args, '%s+', { trimempty = true })
    debug_day(args[1] or day_from_buffer(buf), args[2])
  end, { nargs = '*', desc = 'Debug an Advent of Code day', force = true })

  vim.keymap.set('n', '<leader>dA', function()
    debug_day(day_from_buffer(buf))
  end, { buffer = buf, desc = 'AoC: debug current day' })

  vim.keymap.set('n', '<leader>dT', debug_test,
    { buffer = buf, desc = 'AoC: debug test at cursor' })
end

vim.api.nvim_create_autocmd('FileType', {
  group = vim.api.nvim_create_augroup('aoc_elixir_dap', { clear = true }),
  pattern = 'elixir',
  callback = function(args)
    if vim.fs.normalize(vim.fs.root(args.buf, 'mix.exs') or '') == vim.fs.normalize(project) then
      setup_buffer(args.buf)
    end
  end,
})

if vim.bo.filetype == 'elixir' then
  setup_buffer(0)
end
