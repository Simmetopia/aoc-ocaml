# 2026-elixir: test-driven day loop — design

## Intent

Advent of Code in Elixir, shaped around how the puzzles are actually solved:
open `dayN` and its test side by side in Neovim, write the type and the parser
from the raw input, paste the puzzle's example into the test with the expected
answer, run one part's test at the cursor until it is green, then run the day
on the real (downloaded, cached) input. The framework should disappear: the
files exist before the day starts, a part's test is one line, and running
either the test at the cursor or the real day is one Overseer task.

This mirrors the OCaml `2026` project: a day is `type t`, `parse`, `part1`,
`part2`; the runner downloads and caches the input; all 12 day skeletons exist
up front.

## Goals

- The solution lives in `lib/aoc2026/dayN.ex`; the example and the expected
  answers live only in `test/aoc2026/dayN_test.exs`.
- `parse/1` receives the raw input string unmodified.
- Adding a day needs no registration: write the module and it runs.
- Run the real input with `mix aoc <day> [part]`; download with `.session` and
  cache in `inputs/<day>.in` on first use; `--refresh` re-downloads.
- Overseer (via `.vscode/tasks.json`) runs: the test at the cursor, the
  current test file, the current day (from either file, both parts or one),
  and a picked day.

## Non-goals

- `fetch`, `all`, `list`, `clean`, `--time`, an escript binary. They were C++
  port features the loop never used.
- Examples or expected answers in production code.

## Anti-goals

- A macro that hides what a day module is. The day file should read as plain
  Elixir with an explicit behaviour.
- Framework code larger than the solutions it serves.

## Approaches

1. **Plain behaviour + test helper (chosen).** `@behaviour Aoc2026.Day`, the
   runner resolves `Aoc2026.Day<N>` by name, tests `use Aoc2026.DayCase` for
   `part1(input)`/`part2(input)` helpers. Explicit, small, closest to OCaml.
2. `use Aoc2026.Day` macro that registers days and generates test plumbing.
   Rejected: saves a few lines the skeletons already save, hides the contract.
3. Keep the C++-style CLI and add skeletons + helper. Rejected: keeps ~500
   lines of runner the loop does not use.

## Design

- `Aoc2026.Day` — behaviour: `parse(String.t()) :: term`,
  `part1(term) :: answer`, `part2(term) :: answer`. Plus `module(day)` and
  `solve(module, input, part)` used by the runner and tests.
- `Aoc2026.DayCase` — `use Aoc2026.DayCase, day: Aoc2026.DayN` sets up an
  ExUnit case, aliases the day, and imports `part1/1`, `part2/1` that parse
  then solve.
- `Aoc2026.Input` — project root, `inputs/<day>.in` cache, download with the
  `.session` cookie over OTP `:httpc`/`:ssl` (no Hex deps), 15 s timeout,
  atomic write.
- `mix aoc <day> [part] [--refresh]` — `<day>` accepts `4`, `day4`,
  `day4_test` (so editor tasks can pass a file name); `[part]` is `1`, `2`, or
  omitted/`both`.
- Days 1–3 keep their solutions; their tests move to `DayCase`. Days 4–12 are
  skeletons; their tests are `@tag :skip` until filled in.
- `.vscode/tasks.json`: **Test at cursor** (`mix test ${relativeFile}:${lineNumber}`),
  **Test current file**, **Run current day** (part picker: both/1/2),
  **Run day (pick)**.

## Left to the builder

Exact error wording, how the runner prints answers (`part 1: N`), and file
layout under `lib/aoc2026/`.
