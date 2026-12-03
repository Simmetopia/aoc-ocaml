defmodule Aoc2026.DayTest do
  use ExUnit.Case, async: true

  alias Aoc2026.Day

  test "registry exposes the implemented days in order" do
    assert Day.numbers() == [1, 2, 3]
  end

  test "get/1 resolves an implemented day" do
    assert Day.get(1) == {:ok, Aoc2026.Days.Day1}
    assert Day.get(3) == {:ok, Aoc2026.Days.Day3}
  end

  test "get/1 rejects an unimplemented day" do
    assert Day.get(4) == :error
  end

  test "solve/2 parses the input once and returns both parts" do
    defmodule Doubling do
      @behaviour Aoc2026.Day

      def title, do: "Doubling"
      def parse(input), do: String.to_integer(String.trim(input))
      def part1(value), do: value * 2
      def part2(value), do: value * 3
    end

    assert Day.solve(Doubling, "21\n") == %{part1: 42, part2: 63}
  end

  test "days carry no embedded examples" do
    refute {:example, 0} in Day.behaviour_info(:callbacks)

    for {_day, module} <- Day.all() do
      refute function_exported?(module, :example, 0)
    end
  end
end
