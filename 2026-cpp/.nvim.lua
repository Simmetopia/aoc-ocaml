-- Project-local Neovim config for Advent of Code 2026 (C++).
--
-- Open Neovim with 2026-cpp/ as the working directory (and :trust this file
-- once) to get nvim-dap wired up for every day. Opening one of these C++
-- sources from the repo root works too: the root .nvim.lua loads this file.
--
-- The launch configurations build the project with CMake and then run
-- `build/aoc <day>`. Because the build is Debug (-g), breakpoints in
-- src/dayNN.cpp work directly. Pick a day from `:DapContinue` (F5), or use
-- `:AocDebug 7` / `<leader>dA` for the current buffer's day.

local this_file = debug.getinfo(1, 'S').source:sub(2)
local project = vim.fs.dirname(this_file)
local build_dir = vim.fs.joinpath(project, 'build')
local binary = vim.fs.joinpath(build_dir, 'aoc')

local function is_executable(path)
  return path ~= nil and path ~= '' and vim.fn.executable(path) == 1
end

local function codelldb_command()
  -- Mason installs a stable symlink here.
  local mason = vim.fs.joinpath(vim.fn.stdpath('data'), 'mason', 'bin', 'codelldb')
  if is_executable(mason) then
    return mason
  end

  local on_path = vim.fn.exepath('codelldb')
  if is_executable(on_path) then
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

local codelldb = codelldb_command()
if codelldb == nil then
  vim.notify(
    'AoC debugging needs CodeLLDB. Install it with :MasonInstall codelldb',
    vim.log.levels.WARN)
  return
end

dap.adapters.codelldb = {
  type = 'server',
  port = '${port}',
  executable = {
    command = codelldb,
    args = { '--port', '${port}' },
  },
}

-- Configure (once) and build before every launch. Incremental CMake builds are
-- cheap, and this means F5 always debugs the code currently on disk.
local function build_and_binary()
  local cache = vim.fs.joinpath(build_dir, 'CMakeCache.txt')
  if vim.fn.filereadable(cache) == 0 then
    local out = vim.fn.system({
      'cmake', '-S', project, '-B', build_dir,
      '-DCMAKE_BUILD_TYPE=Debug',
      '-DCMAKE_EXPORT_COMPILE_COMMANDS=ON',
    })
    if vim.v.shell_error ~= 0 then
      vim.notify('AoC CMake configure failed:\n' .. out, vim.log.levels.ERROR)
      error('AoC CMake configure failed')
    end
  end

  local out = vim.fn.system({ 'cmake', '--build', build_dir, '--parallel' })
  if vim.v.shell_error ~= 0 then
    vim.notify('AoC build failed:\n' .. out, vim.log.levels.ERROR)
    error('AoC build failed')
  end

  return binary
end

local function day_from_buffer(bufnr)
  local name = vim.api.nvim_buf_get_name(bufnr or 0)
  if name == '' then
    return nil
  end

  local day = vim.fs.basename(name):match('^day0*(%d+)%.cpp$')
  return day
end

local function make_config(day)
  return {
    name = ('AoC: day %s'):format(day),
    type = 'codelldb',
    request = 'launch',
    program = build_and_binary,
    args = { tostring(day) },
    cwd = project,
    stopOnEntry = false,
  }
end

local configurations = {}
for day = 1, 12 do
  configurations[#configurations + 1] = make_config(day)
end

configurations[#configurations + 1] = {
  name = 'AoC: day from current buffer',
  type = 'codelldb',
  request = 'launch',
  program = build_and_binary,
  args = function()
    local day = day_from_buffer(0)
    if day == nil then
      vim.notify('Open a src/dayNN.cpp buffer or use :AocDebug <day>',
        vim.log.levels.ERROR)
      error('No AoC day in the current buffer')
    end
    return { day }
  end,
  cwd = project,
  stopOnEntry = false,
}

dap.configurations.cpp = configurations
dap.configurations.c = configurations

vim.api.nvim_create_user_command('AocBuild', function()
  build_and_binary()
  vim.notify('AoC build finished', vim.log.levels.INFO)
end, { desc = 'Configure and build the AoC C++ project' })

vim.api.nvim_create_user_command('AocDebug', function(opts)
  local day = opts.args ~= '' and opts.args or day_from_buffer(0)
  if day ~= nil then
    dap.run(make_config(day))
    return
  end

  local days = {}
  for i = 1, 12 do
    days[#days + 1] = tostring(i)
  end

  vim.ui.select(days, {
    prompt = 'Advent of Code day',
    format_item = function(item) return 'Day ' .. item end,
  }, function(choice)
    if choice ~= nil then
      dap.run(make_config(choice))
    end
  end)
end, { nargs = '?', desc = 'Build and debug an Advent of Code day' })

vim.keymap.set('n', '<leader>dA', function()
  vim.cmd.AocDebug()
end, { desc = 'AoC: build and debug current day' })
