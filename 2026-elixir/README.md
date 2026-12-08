# Advent of Code 2026 in Elixir

The Elixir sibling of `../2026` (OCaml) and `../2026-cpp`. Same puzzles, same
`inputs/<day>.in` cache and `.session` download, built around a test-first
loop: solve against the puzzle's example in a test, then run the real input.

No Hex dependencies — downloads use OTP's `:httpc`/`:ssl`. Needs Elixir 1.15+
on OTP 25+.

## The loop

Every day already has two files:

```
lib/aoc2026/day4.ex          # your solution
test/aoc2026/day4_test.exs   # the puzzle example and expected answers
```

1. Open `day4.ex` and `day4_test.exs` side by side.
2. In `day4.ex`, set `@type t` to your parsed shape, write `parse/1` from the
   raw input string, then `part1/1` and `part2/1` taking a `t`.
3. In the test, paste the example into `@example`, remove `@tag :skip` from the
   part you're on, and put the expected answer in `part1(@example) == ...`.
4. Run **AoC: Test at Cursor** on that test until it's green.
5. Run **AoC: Run Current Day** for the real answer.

```elixir
defmodule Aoc2026.Day4 do
  @behaviour Aoc2026.Day

  @type t :: [integer()]

  @impl true
  @spec parse(String.t()) :: t()
  def parse(input), do: input |> String.split("\n", trim: true) |> Enum.map(&String.to_integer/1)

  @impl true
  def part1(numbers), do: Enum.sum(numbers)

  @impl true
  def part2(numbers), do: Enum.max(numbers)
end
```

```elixir
defmodule Aoc2026.Day4Test do
  use Aoc2026.DayCase, day: Aoc2026.Day4

  @example """
  1
  2
  3
  """

  test "part 1", do: assert(part1(@example) == 6)
  test "part 2", do: assert(part2(@example) == 3)
end
```

`use Aoc2026.DayCase, day: ...` aliases the day and gives the test `part1/1`
and `part2/1`, which parse the raw input and solve that part. Test the parser
directly with `Day4.parse(...)` when it helps. Examples stay in tests; the day
module only ever runs against the real input.

## Running the real input

```sh
mix aoc 4              # both parts
mix aoc 4 1            # part 1 only
mix aoc day4_test 2    # file names work too (editor tasks pass these)
mix aoc 4 --refresh    # download the input again
```

The first run of a day downloads
`https://adventofcode.com/<.year>/day/<day>/input` with the cookie in
`.session` (15 second timeout) and caches it in `inputs/<day>.in`. Put your
cookie there once — the sibling projects use the same file:

```sh
cp ../2026-cpp/.session .session
```

`.session` and `inputs/*.in` are Git-ignored.

## Overseer / VS Code tasks

`.vscode/tasks.json` works from VS Code and from Neovim's
[overseer](https://github.com/stevearc/overseer.nvim) (`<leader>orr`). Tasks
run in `2026-elixir/` whichever directory Neovim was started in.

| Task | What it runs |
|---|---|
| **AoC: Test at Cursor** | `mix test <file>:<line>` — put the cursor on a `test` |
| **AoC: Test Current Day** | the current day's test file, from either split |
| **AoC: Run Current Day** | `mix aoc <current file> <part>` — asks both / 1 / 2 |
| **AoC: Run Day (pick)** | `mix aoc <day> <part>` — asks for the day |
| **AoC: Refresh Input (pick)** | `mix aoc <day> --refresh` |

## Debugging in Neovim (nvim-dap)

Debugging uses ElixirLS's `mix_task` debug adapter. Install it once with
`:MasonInstall elixir-ls`.

The project-local `.nvim.lua` is picked up by `exrc` when Neovim starts in
`2026-elixir/`, or by the repo-root `.nvim.lua` when you open a `.ex`/`.exs`
file under it. Trust it once with `:trust`.

| Key / command | What it debugs |
|---|---|
| `<leader>dA` / `:AocDebug [day] [part]` | current day via `mix aoc` (both parts unless you pass `1` or `2`) |
| `<leader>dT` | the test at the cursor, or the current day's test file from `lib/` |
| `<leader>dc` | pick any of the launch configurations |

Breakpoints work in both `lib/aoc2026/dayN.ex` and
`test/aoc2026/dayN_test.exs`. The adapter interprets `Aoc2026*` modules (so
test modules such as `Aoc2026.Day3Test` bind too) and preloads the test files
before `mix test` runs.

## Layout

```
lib/aoc2026/day.ex        # the Day behaviour; resolves Aoc2026.Day<N> by name
lib/aoc2026/input.ex      # inputs/<day>.in cache + .session download
lib/aoc2026/dayN.ex       # one module per day
lib/mix/tasks/aoc.ex      # mix aoc
test/support/day_case.ex  # use Aoc2026.DayCase, day: ...
test/aoc2026/dayN_test.exs
```

Run everything with `mix test`; unsolved days show up as skipped.
