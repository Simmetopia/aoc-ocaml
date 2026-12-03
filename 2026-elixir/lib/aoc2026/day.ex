defmodule Aoc2026.Day do
  @moduledoc """
  The contract for one puzzle day, as in the OCaml project's `Day.Impl`.

  `parse/1` gets the raw puzzle input and returns the day's `t`; each part
  answers from that parsed value. A day is the module `Aoc2026.Day<N>` in
  `lib/aoc2026/day<N>.ex`; there is nothing to register. Puzzle examples
  belong in `test/aoc2026/day<N>_test.exs`.
  """

  @type part :: 1 | 2
  @type selection :: :both | part()

  @callback parse(input :: String.t()) :: term()
  @callback part1(parsed :: term()) :: term()
  @callback part2(parsed :: term()) :: term()

  @doc "Returns `{:ok, Aoc2026.Day<N>}` when the day's module exists."
  @spec module(pos_integer()) :: {:ok, module()} | {:error, String.t()}
  def module(day) do
    module = Module.concat(Aoc2026, "Day#{day}")

    if Code.ensure_loaded?(module) and function_exported?(module, :parse, 1) do
      {:ok, module}
    else
      {:error, "Day #{day} is not implemented"}
    end
  end

  @doc "Parses `input` once and returns `[{part, answer}]` for the selection."
  @spec solve(module(), String.t(), selection()) :: [{part(), term()}]
  def solve(module, input, selection) do
    parsed = module.parse(input)

    for part <- parts(selection) do
      {part, answer(module, part, parsed)}
    end
  end

  defp parts(:both), do: [1, 2]
  defp parts(part) when part in [1, 2], do: [part]

  defp answer(module, 1, parsed), do: module.part1(parsed)
  defp answer(module, 2, parsed), do: module.part2(parsed)
end
