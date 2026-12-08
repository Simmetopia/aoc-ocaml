# 2026-elixir Day Loop Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use
> superpowers:subagent-driven-development (recommended) or
> superpowers:executing-plans to implement this plan task-by-task. Steps use
> checkbox (`- [ ]`) syntax for tracking.

**Goal:** Reshape `2026-elixir` around the test-driven day loop: plain day
modules, a one-line-per-part test helper, `mix aoc <day> [part]` on the
cached/downloaded input, and Overseer tasks for both.

**Architecture:** `Aoc2026.Day` is a behaviour (`parse/part1/part2`) plus
`module/1` (resolve `Aoc2026.Day<N>` by name) and `solve/3`. `Aoc2026.DayCase`
(test-only) gives tests `part1(input)`/`part2(input)`. `Aoc2026.Input` owns the
`inputs/<day>.in` cache and the `.session` download. `Mix.Tasks.Aoc` is the
only entry point.

**Tech Stack:** Elixir 1.15+ / OTP 25+, ExUnit, OTP `:httpc` + `:ssl`. No Hex
deps.

**Spec:** `docs/superpowers/specs/2026-12-03-elixir-day-loop-design.md`

## Global Constraints

- All paths below are relative to `2026-elixir/`.
- No Hex dependencies; downloads use `:httpc`/`:ssl` with
  `:public_key.cacerts_get()`, 15 s timeout.
- Day modules are `Aoc2026.Day1`..`Aoc2026.Day12` in `lib/aoc2026/dayN.ex`;
  tests are `Aoc2026.DayNTest` in `test/aoc2026/dayN_test.exs`.
- No examples or expected answers in `lib/`.
- `parse/1` receives the raw input string unmodified.
- Real-input answers for days 1–3 must stay: day 1 `51261734 / 317759715`, day
  2 `3690 / 6115`, day 3 `366 / 1696`.
- `mix format --check-formatted` and `mix compile --warnings-as-errors` stay
  clean.
- Commits stage only `2026-elixir/` and `docs/superpowers/` paths (the repo has
  unrelated uncommitted work).

## Review Focus

- `mix aoc 13` / `mix aoc foo` / `mix aoc 1 3`: a clear `Mix.raise` message, no
  stack trace.
- Missing `.session` on an uncached day: message names the `.session` path and
  the missing input path.
- `.session` with a trailing newline (normal `echo` output) must work; a
  multi-line file is rejected.
- Day/test file names passed by editor tasks (`day4`, `day4_test`) resolve to
  day 4.
- A failed download leaves no partial `inputs/<day>.in` behind (atomic write
  via temp file + rename).

---

### Task 1: Day behaviour, DayCase, migrated days 1–3, skeletons 4–12

Replaces `lib/aoc/day.ex`, `lib/aoc/days/*`, `test/aoc2026/day_test.exs`,
`test/aoc2026/days/*`.

**Files:**
- Create: `lib/aoc2026/day.ex`, `lib/aoc2026/day1.ex`..`day12.ex`,
  `test/support/day_case.ex`, `test/aoc2026/day_test.exs`,
  `test/aoc2026/day1_test.exs`..`day12_test.exs`
- Modify: `mix.exs` (add `elixirc_paths(:test) -> ["lib", "test/support"]`)
- Delete: `lib/aoc/day.ex`, `lib/aoc/days/`, `test/aoc2026/days/`, old
  `test/aoc2026/day_test.exs`

**Interfaces:**
- Produces:
  - `@callback parse(String.t()) :: term()`, `@callback part1(term()) ::
    term()`, `@callback part2(term()) :: term()`
  - `Aoc2026.Day.module(pos_integer()) :: {:ok, module()} | {:error,
    String.t()}` — `{:ok, Aoc2026.DayN}` when compiled and loaded, else
    `{:error, "Day N is not implemented"}`
  - `Aoc2026.Day.solve(module(), String.t(), :both | 1 | 2) :: [{1 | 2,
    term()}]` — parses once; `:both` returns `[{1, a}, {2, b}]`
  - `use Aoc2026.DayCase, day: Mod` → `use ExUnit.Case, async: true`, `alias
    Mod`, and imported `part1(input)`, `part2(input)` (parse then solve)

- [ ] **Step 1: Write failing tests**

`test/aoc2026/day_test.exs`:
- `Day.module(1) == {:ok, Aoc2026.Day1}`; `Day.module(13) == {:error, "Day 13
  is not implemented"}`.
- `Day.solve(Aoc2026.Day2, "obbvb\n", :both) == [{1, 16}, {2, 25}]`;
  `Day.solve(Aoc2026.Day2, "obbvb\n", 2) == [{2, 25}]`.
- `parse/1` is called once for `:both` (define an inline test module that sends
  `:parsed` to `self()`; `assert_received :parsed`, `refute_received :parsed`).
- No module under `lib/` exports `example/0`: for days 1..12, `refute
  function_exported?(mod, :example, 0)`.

`test/aoc2026/day1_test.exs` (DayCase style; move the existing day 1 example
and cases verbatim):

```elixir defmodule Aoc2026.Day1Test do use Aoc2026.DayCase, day: Aoc2026.Day1

  @example """ 57 ... """

  test "part 1", do: assert(part1(@example) == 186_276) test "part 2", do:
  assert(part2(@example) == 193_050) end ```

Same for days 2 and 3, carrying over the existing extra cases (`"rr"` → 12;
`"brv"` → 11/16; empty grid; single cell; `"##\n##\n"` → 1/1;
`Day1.parse("1\n2\n\n") == [1, 2]`).

Skeleton tests for days 4–12, e.g. `test/aoc2026/day4_test.exs`:

```elixir defmodule Aoc2026.Day4Test do use Aoc2026.DayCase, day: Aoc2026.Day4

  @example """ """

  @tag :skip test "part 1", do: assert(part1(@example) == nil)

  @tag :skip test "part 2", do: assert(part2(@example) == nil) end ```

- [ ] **Step 2: Run to verify failure**

Run: `mix test test/aoc2026` Expected: compile error — `Aoc2026.DayCase` /
`Aoc2026.Day1` not available.

- [ ] **Step 3: Implement**

- `lib/aoc2026/day.ex`: behaviour + `module/1` via `Module.concat(Aoc2026,
  "Day#{n}")` and `Code.ensure_loaded?/1`; `solve/3`.
- `test/support/day_case.ex`: `defmacro __using__(day: mod)`; the imported
  helpers call `mod.part1(mod.parse(input))`.
- `lib/aoc2026/day1.ex`..`day3.ex`: move the current solutions from
  `lib/aoc/days/`, renamed to `Aoc2026.DayN`, dropping `title/0`.
- `lib/aoc2026/day4.ex`..`day12.ex` skeleton:

```elixir defmodule Aoc2026.Day4 do @behaviour Aoc2026.Day

  @type t :: String.t()

  @impl true @spec parse(String.t()) :: t() def parse(input), do: input

  @impl true def part1(_data), do: nil

  @impl true def part2(_data), do: nil end ```

- Delete the old files listed above; remove `Aoc2026.Day.all/0`, `numbers/0`,
  `get/1` users (the old CLI is deleted in Task 3; until then delete
  `lib/aoc/cli.ex` and `test/aoc2026/cli_test.exs` here so the tree compiles,
  and leave `lib/mix/tasks/aoc.ex` removed until Task 3).

- [ ] **Step 4: Run to verify pass**

Run: `mix test test/aoc2026/day_test.exs test/aoc2026/day1_test.exs
test/aoc2026/day2_test.exs test/aoc2026/day3_test.exs && mix test` Expected:
all pass; days 4–12 report 18 skipped.

- [ ] **Step 5: Commit**

```bash git add 2026-elixir docs/superpowers git commit -m "feat(2026-elixir):
day behaviour, DayCase tests, day skeletons" ```

---

### Task 2: Input cache and download

Replaces `lib/aoc/inputs.ex` and `test/aoc2026/inputs_test.exs`.

**Files:**
- Create: `lib/aoc2026/input.ex`, `test/aoc2026/input_test.exs`
- Delete: `lib/aoc/inputs.ex`, `test/aoc2026/inputs_test.exs`

**Interfaces:**
- Produces:
  - `Aoc2026.Input.path(root :: Path.t(), day) :: Path.t()` —
    `root/inputs/<day>.in`
  - `Aoc2026.Input.url(root, day) :: String.t()` — year from `root/.year`,
    default `"2026"`
  - `Aoc2026.Input.load(root, day, opts) :: String.t()` — opts `refresh:
    boolean`, `fetcher: (root, day -> String.t())` (default `&fetch/2`)
  - `Aoc2026.Input.fetch(root, day) :: String.t()` — raises
    `Aoc2026.Input.Error`
  - `Aoc2026.Input.Error` exception with `:message`

- [ ] **Step 1: Write failing tests** (temp-dir root per test, as in the
  current `inputs_test.exs`)

- `path(root, 3) == Path.join([root, "inputs", "3.in"])`
- `url(root, 2) == "https://adventofcode.com/2026/day/2/input"`; without
  `.year`, still 2026.
- Cache hit returns the file and never calls the fetcher (`fetcher = fn _, _ ->
  flunk(...) end`).
- Cache miss stores the fetched body; afterwards `File.ls!(inputs) == ["2.in"]`
  (no temp file left).
- `refresh: true` replaces the cache.
- Fetcher raising leaves no `inputs/<day>.in`.
- `fetch` without `.session` raises `Input.Error` matching `~r/\.session/` and
  the input path.
- `.session` containing `"abc\n"` passes validation (assert via a fetch that
  fails later is network-dependent — instead expose and test
  `Input.session_token!(root)`: `"abc\n"` → `"abc"`, `"abc\ndef\n"` raises
  `~r/only the session cookie/`).

- [ ] **Step 2: Run to verify failure**

Run: `mix test test/aoc2026/input_test.exs` Expected: FAIL — `Aoc2026.Input`
undefined.

- [ ] **Step 3: Implement `lib/aoc2026/input.ex`**

Port `lib/aoc/inputs.ex` minus root discovery and `cached_size/2`; add public
`session_token!(root) :: String.t()`. Temp file `inputs/.aoc-<unique>.tmp`,
renamed into place. Write only after the fetcher returns.

- [ ] **Step 4: Run to verify pass**

Run: `mix test` Expected: all pass.

- [ ] **Step 5: Commit**

```bash git add 2026-elixir git commit -m "feat(2026-elixir): input cache and
session download" ```

---

### Task 3: `mix aoc` runner, Overseer tasks, README

Replaces `lib/aoc/cli.ex`, the escript, and the old `.vscode/tasks.json`.

**Files:**
- Create: `lib/mix/tasks/aoc.ex`, `test/mix/tasks/aoc_test.exs`
- Modify: `mix.exs` (drop `escript`), `.gitignore` (drop `/aoc`),
  `.vscode/tasks.json`, `README.md`
- Delete: `lib/aoc/` (now empty), `aoc` escript binary if present

**Interfaces:**
- Consumes: `Aoc2026.Day.module/1`, `Aoc2026.Day.solve/3`,
  `Aoc2026.Input.load/3`
- Produces:
  - `Mix.Tasks.Aoc.run([String.t()]) :: :ok` — prints `part 1: <answer>` /
    `part 2: <answer>` lines
  - `Mix.Tasks.Aoc.parse_args([String.t()]) :: {:ok, day :: 1..25, part ::
    :both | 1 | 2, refresh :: boolean()} | {:error, String.t()}` — day accepts
    `4`, `day4`, `day4_test`; part accepts `1`, `2`, `both`, or absent

- [ ] **Step 1: Write failing tests**

`test/mix/tasks/aoc_test.exs` (`async: false`, `File.cd!` into a temp root with
`.year`):
- `parse_args(["4"]) == {:ok, 4, :both, false}`; `["day4_test", "2"]` → `{:ok,
  4, 2, false}`; `["day1", "--refresh"]` → `{:ok, 1, :both, true}`.
- `parse_args(["foo"])`, `["0"]`, `["26"]`, `["1", "3"]`, `[]` each return
  `{:error, msg}` with `msg =~ "Usage: mix aoc <day> [1|2]"`.
- With `inputs/2.in` = `"obbvb\n"`: `capture_io(fn -> Mix.Tasks.Aoc.run(["2"])
  end) == "part 1: 16\npart 2: 25\n"`; `run(["2", "1"])` prints only `"part 1:
  16\n"`.
- `run(["13"])` raises `Mix.Error` matching `~r/Day 13 is not implemented/`.
- `run(["4"])` with no input and no `.session` raises `Mix.Error` matching
  `~r/\.session/`.

- [ ] **Step 2: Run to verify failure**

Run: `mix test test/mix/tasks/aoc_test.exs` Expected: FAIL — `Mix.Tasks.Aoc`
undefined.

- [ ] **Step 3: Implement `lib/mix/tasks/aoc.ex`**

`OptionParser.parse(args, strict: [refresh: :boolean], aliases: [r:
:refresh])`; day via `~r/^(?:day)?(\d+)(?:_test)?$/`. `run/1` does
`Mix.Task.run("app.start")`, root `File.cwd!()`, converts `{:error, msg}` and
`Aoc2026.Input.Error` to `Mix.raise/1`. Answers printed with `IO.puts("part
#{n}: #{inspect_or_to_string}")` — `to_string` for numbers/binaries, `inspect`
otherwise (so skeleton `nil` prints `nil`).

- [ ] **Step 4: Run to verify pass**

Run: `mix test && mix format --check-formatted && mix compile --force
--warnings-as-errors` Expected: all pass, clean.

- [ ] **Step 5: Overseer tasks and README**

Rewrite `.vscode/tasks.json` with exactly these tasks (`cwd:
${workspaceFolder}`, `panel: new`):

| Label | type | command | |---|---|---| | AoC: Test at Cursor | process | `mix
test ${relativeFile}:${lineNumber}` (group test, default) | | AoC: Test Current
Day | shell | `mix test test/aoc2026/$(echo ${fileBasenameNoExtension} \| sed
's/_test$//')_test.exs` | | AoC: Run Current Day | process | `mix aoc
${fileBasenameNoExtension} ${input:part}` (group build, default) | | AoC: Run
Day (pick) | process | `mix aoc ${input:day} ${input:part}` | | AoC: Refresh
Input (pick) | process | `mix aoc ${input:day} --refresh` |

Inputs: `day` pickString Day 1..Day 12 → `"1"`..`"12"`, default `"1"`; `part`
pickString `Both`→`both`, `Part 1`→`1`, `Part 2`→`2`, default `both`.

README: rewrite around the loop (open `dayN` + `dayN_test` split → write `@type
t`/`parse` → paste example → Test at Cursor → Run Current Day), `mix aoc`
usage, `.session` setup, Overseer task list. Drop
escript/`fetch/all/list/clean/--time` sections.

- [ ] **Step 6: Verify end to end**

Run (with `inputs/1.in`..`3.in` cached): ```bash mix test mix aoc 1 && mix aoc
day2_test && mix aoc 3 2 ``` Expected: tests pass (18 skipped); answers
`51261734 / 317759715`, `3690 / 6115`, `1696`.

Overseer check: ```bash nvim --headless -u NONE --cmd 'set
rtp+=~/.local/share/nvim/site/pack/core/opt/overseer.nvim' \ -c 'lua for _,t in
ipairs(require("overseer.template.vscode").generator({dir=vim.fn.getcwd()})) do
print(t.name) end' -c 'qa!' ``` Expected: the five labels above.

- [ ] **Step 7: Commit**

```bash git add 2026-elixir git commit -m "feat(2026-elixir): mix aoc runner
and overseer tasks" ```
