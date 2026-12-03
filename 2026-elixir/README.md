# Advent of Code 2026 in Elixir

An Elixir port of the OCaml project in `../2026` and the C++ project in
`../2026-cpp`. Same day-by-day answers, same `inputs/N.in` cache and `.session`
download flow, plus `.vscode/tasks.json` tasks that Neovim's
[overseer](https://github.com/stevearc/overseer.nvim) can run directly.

No Hex dependencies: downloads use OTP's built-in `:httpc` and `:ssl`, so
`mix test` and `mix escript.build` work offline.

## Requirements

- Elixir 1.15+ on Erlang/OTP 25+ (OTP supplies the CA certificates)

## Run

```sh
mix escript.build          # produces ./aoc
./aoc 1                    # run day 1 (downloads the input if not cached)
./aoc fetch 3              # download/refresh day 3's input without running
./aoc all                  # run every implemented day with a cached input
./aoc list                 # show which inputs are cached
./aoc clean 3              # delete day 3's cached input
```

Add `--time` for per-part timings, or `--refresh` to re-download before
running. Running a day always uses the cached or freshly downloaded puzzle
input. Days 1-3 are implemented; `all` covers the implemented days while
`list`/`fetch`/`clean` work for days 1-12.

`mix aoc ...` accepts the same arguments inside a checkout, without building
the escript:

```sh
mix aoc 1
mix aoc all --time
```

## Inputs and caching

The runner looks for `inputs/<day>.in`. If it is missing, it reads the session
cookie from `.session` and the year from `.year`, downloads
`https://adventofcode.com/<year>/day/<day>/input` with a 15 second timeout, and
writes the cache atomically. `.session` and `inputs/*.in` are Git-ignored.

Copy your cookie into `.session` (the sibling projects use the same file):

```sh
cp ../2026-cpp/.session .session
```

## Adding a day

Each `lib/aoc/days/dayNN.ex` implements the `Aoc2026.Day` behaviour:

```elixir
defmodule Aoc2026.Days.Day4 do
  @behaviour Aoc2026.Day

  def title, do: "Day 4"
  def parse(input), do: String.split(input, "\n", trim: true)
  def part1(lines), do: length(lines)
  def part2(lines), do: length(lines)
end
```

Register it in `@days` in `lib/aoc/day.ex`, then run `./aoc 4`. Puzzle
examples belong in `test/aoc2026/days/day4_test.exs`, never in the day
module: production code only ever runs against the downloaded input.

## VS Code tasks and overseer

Open `2026-elixir/` as the workspace (or run Neovim from it) and the tasks in
`.vscode/tasks.json` are available. In VS Code: **Terminal → Run Task**. In
Neovim, overseer's `vscode` provider reads the same file: `<leader>orr`
(`:OverseerRun`) lists **Run AoC Program**, **AoC: Fetch Input**,
**AoC: Run Tests**, **AoC: Test Current Day File**, **AoC: Run All Cached
Days**, **AoC: List Cached Inputs**, and **AoC: Run Current Day File**. The
day tasks wake a picker where the task uses `${input:day}`.

The tasks depend on **AoC: Build** (`mix escript.build`), so the escript is
rebuilt before every run.

## Layout

```
2026-elixir/
  mix.exs
  .year                    # 2026
  .session                 # AoC cookie (git-ignored)
  .vscode/tasks.json       # VS Code tasks, reused by overseer
  inputs/N.in              # cached puzzle inputs (git-ignored)
  lib/
    aoc/cli.ex             # escript + mix task entry point
    aoc/day.ex             # behaviour and day registry
    aoc/inputs.ex          # project root, input cache, cookie download
    aoc/days/dayNN.ex      # one module per day
    mix/tasks/aoc.ex       # `mix aoc`
  test/                    # ExUnit: puzzle examples, cache, CLI
```

## Tests

```sh
mix test
mix format --check-formatted
```
