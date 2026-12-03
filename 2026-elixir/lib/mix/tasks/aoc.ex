defmodule Mix.Tasks.Aoc do
  @shortdoc "Run an Advent of Code 2026 day"
  @moduledoc """
  Runs the 2026 solutions without building the escript.

      mix aoc 1
      mix aoc fetch 3
      mix aoc test
      mix aoc all
      mix aoc list
      mix aoc clean 3

  See `Aoc2026.CLI` for options. The compiled `./aoc` escript is faster to
  start; this task is convenient inside a checkout.
  """

  use Mix.Task

  @impl true
  def run(args) do
    Mix.Task.run("app.start")

    case Aoc2026.CLI.run(args) do
      0 -> :ok
      code -> exit({:shutdown, code})
    end
  end
end
