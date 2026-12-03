defmodule Aoc2026.DayCase do
  @moduledoc """
  Test case for a puzzle day.

      defmodule Aoc2026.Day4Test do
        use Aoc2026.DayCase, day: Aoc2026.Day4

        @example \"""
        ...
        \"""

        test "part 1", do: assert(part1(@example) == 42)
      end

  Aliases the day module and imports `part1/1` and `part2/1`, which parse
  the given raw input and solve that part.
  """

  defmacro __using__(opts) do
    day = Keyword.fetch!(opts, :day)

    quote do
      use ExUnit.Case, async: true

      alias unquote(day)

      defp part1(input), do: unquote(day).part1(unquote(day).parse(input))
      defp part2(input), do: unquote(day).part2(unquote(day).parse(input))
    end
  end
end
