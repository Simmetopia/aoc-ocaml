# Advent of Code 2026 in OCaml

From the repository root, use [mise](https://mise.jdx.dev/) to install the
pinned opam version and create a local OCaml switch:

```sh
cd 2026
mise install
mise exec -- opam init --bare --no-setup
mise exec -- opam switch create . 5.3.0 --deps-only
mise exec -- opam exec -- dune build
```

If the local switch already exists, install or refresh its dependencies with
`mise exec -- opam install . --deps-only`. The solution library includes Base,
Core, Stdio, Re, Re2, and Str, as used in earlier years.

On macOS, opam may request GCC even if Apple's `g++` is already available.
If `g++ --version` and `pkg-config --exists openssl gmp` both succeed, you can
retry the opam command with `--assume-depexts`.

Run a day from `2026/`:

```sh
mise exec -- opam exec -- dune exec aoc -- 1
```

The runner reads `inputs/1.in` for day 1. If the file is missing, it reads
the Advent of Code `session` cookie value from `.session`, downloads the input
for the year in `.year`, and saves it. You can also place an input file there
yourself to run offline. `.session` and `inputs/*.in` are ignored by Git.

Each day has a starter in `lib/day1.ml` through `lib/day12.ml`. Set `type t`
to your parsed input type, implement `parse : string -> t`, and have `part1`
and `part2` print their answers. `Day.Make` runs both parts with freshly parsed
input for each.

Set `example` and fill in the expected output in the day's inline test, then run:

```sh
mise exec -- opam exec -- dune runtest
```

To use the **Run AoC Program** VS Code task, open `2026/` as your workspace.
