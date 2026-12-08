# Advent of Code 2026 in C++

A modern C++23 port of the OCaml project in `../2026`. Same day-by-day layout,
same `inputs/N.in` cache and `.session` download flow, with CMake/CTest and
debugger launchers for Neovim (`nvim-dap`) and VS Code.

## Requirements

- A C++23 compiler (GCC 13+, Clang 17+)
- CMake 3.21+
- libcurl development headers
- Optional: CodeLLDB for Neovim debugging (`:MasonInstall codelldb`)
- Optional: `gdb` for VS Code debugging

## Build

```sh
cmake -S . -B build -DCMAKE_BUILD_TYPE=Debug
cmake --build build --parallel
```

`build/` also gets `compile_commands.json` for clangd (see `.clangd`).

## Run

```sh
./build/aoc 1              # run day 1 (downloads the input if not cached)
./build/aoc fetch 3        # download/refresh day 3's input without running
./build/aoc test           # verify every embedded example
./build/aoc test 1         # verify one day's example
./build/aoc all            # run every day that has a cached input
./build/aoc list           # show which inputs are cached
./build/aoc clean 3        # delete day 3's cached input
```

Add `--time` for per-part timings, or `--refresh` to re-download before running.

## Inputs and caching

The runner looks for `inputs/<day>.in`. If it is missing, it reads the session
cookie from `.session` and the year from `.year`, downloads
`https://adventofcode.com/<year>/day/<day>/input` with a 15 second timeout, and
writes the cache atomically. `.session` and `inputs/*.in` are git-ignored.

Copy your cookie into `.session`:

```sh
printf '%s' 'YOUR_SESSION_COOKIE' > .session
```

## Adding a day

Each `src/dayNN.cpp` defines a `DayNN` class in `aoc::solutions` with static
`Part1()` / `Part2()` methods returning `long`. Pull the puzzle data through
`InputLoader::LoadInput(day)` (raw text) or `InputLoader::LoadInputLines(day)`
(lines), then register the day:

```cpp
namespace aoc::solutions {

class Day4 {
 public:
  static long Part1() {
    for (const std::string& line : InputLoader::LoadInputLines(4)) {
      // ...
    }
    return 0;
  }

  static long Part2() { return 0; }
};

}  // namespace aoc::solutions

const aoc::Day aoc::day04{
    "Day 4",
    aoc::solutions::Day4::Part1,
    aoc::solutions::Day4::Part2,
    "example input",
    "expected part 1",
    "expected part 2",
};
```

`aoc test` installs `example_input` as the loader override, runs both parts, and
compares the results. Leave the expected values empty to skip a day. This is
why `Part1()`/`Part2()` take no arguments: production runs load from the cache,
tests load the embedded example.

## Debugging in Neovim (nvim-dap)

Open Neovim with `2026-cpp/` as the working directory (or open one of its
`src/dayNN.cpp` buffers from the repo root), run `:trust` on `.nvim.lua` once,
and restart. It registers CodeLLDB and adds one launch config per day:

- `F5` / `:DapContinue` → pick `AoC: day N`
- `:AocDebug 7` → build and debug day 7
- `<leader>dA` → build and debug the day of the current `src/dayNN.cpp` buffer
- `:AocBuild` → configure and build without launching

Every launch runs an incremental CMake build first, then starts
`build/aoc <day>` under the Debug build, so breakpoints in `src/dayNN.cpp` just
work.

## Debugging in VS Code

Open `2026-cpp/` as the workspace.

- Tasks: **Run AoC Program**, **AoC: Fetch Input**, **AoC: Test Day**,
  **AoC: Test All Examples**, **AoC: Run All Cached Days**, **AoC: List Cached
  Inputs**, **AoC: Run Current Day File**. Each prompts with a day picker.
- Run and Debug: **AoC: Debug Day (pick)** or **AoC: Debug Current Day File**.

## Layout

```
2026-cpp/
  CMakeLists.txt
  .vscode/{tasks,launch,settings}.json
  .nvim.lua            # project-local nvim-dap setup
  .year                # 2026
  .session             # AoC cookie (git-ignored)
  inputs/N.in          # cached puzzle inputs (git-ignored)
  src/
    day.hpp            # Day interface + dayNN declarations
    dayNN.cpp          # one file per day
    fetch.{hpp,cpp}    # cookie download + atomic input cache
    input_loader.{hpp,cpp}  # InputLoader::LoadInput / LoadInputLines
    util.{hpp,cpp}     # line splitting, int parsing, trim
    main.cpp           # CLI: run, fetch, test, all, list, clean
```
