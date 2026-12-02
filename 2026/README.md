# Advent of Code 2026 in OCaml

From the repository root, use [mise](https://mise.jdx.dev/) to install opam
and create a local OCaml 5.5.2 switch. Mise keeps the opam root in
`2026/.opam-root` so it can be upgraded independently of your other projects.

```sh
cd 2026
mise install
mise exec -- opam init --bare --no-setup
mise exec -- opam switch create . 5.5.2 --deps-only
mise exec -- opam exec -- dune build
```

When upgrading from the old setup, move the old `2026/_opam` directory
aside before creating the new switch. Once the new switch exists, refresh
its dependencies with `mise exec -- opam install . --deps-only`. The
solution library includes Base, Core, Stdio, Re, Re2, and Str.

On macOS, opam may request GCC even if Apple's `g++` is already available.
If `g++ --version` and `pkg-config --exists gmp` succeed, you can retry the
opam command with `--assume-depexts`.

Run a day from `2026/`. With mise activated in your shell, the local switch
is on your `PATH`:

```sh
dune exec day 1
```

Use `mise exec -- dune exec day 1` in shells without mise activation.

The runner reads `inputs/1.in` for day 1. If the file is missing, it reads
the Advent of Code `session` cookie value from `.session` and downloads the
input over HTTPS using OCaml's Eio stack. Downloads time out after 15
seconds. You can also place an input file there yourself to run offline.
`.session` and `inputs/*.in` are ignored by Git.

Each day has a starter in `lib/day1.ml` through `lib/day12.ml`. Set `type t`
to your parsed input type, implement `parse : string -> t`, and have `part1`
and `part2` print their answers. `Day.Make` runs both parts with freshly parsed
input for each.

Set `example` and fill in the expected output in the day's inline test, then run:

```sh
mise exec -- opam exec -- dune runtest
```

To use the **Run AoC Program** VS Code task, open `2026/` as your workspace.

## Neovim

From `2026/`, run `mise run editor` to install `ocamllsp` and `ocamlformat`
in the local switch. With `exrc` enabled, open Neovim from the repo root or
`2026/`. Open the repo's `.nvim.lua`, run `:trust`, and restart Neovim. The
project config uses the switch's OCaml LSP alongside Mason's other servers.

In a 2026 OCaml buffer, use `:LspInfo` to check the connection and
`:lua vim.lsp.buf.format()` to format with `2026/.ocamlformat`. The existing
`:Format` command (`<leader>f`) can also use the LSP formatter.
