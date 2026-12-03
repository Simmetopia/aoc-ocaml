defmodule Aoc2026.DayTest do
  use ExUnit.Case, async: true

  alias Aoc2026.Day

  defmodule CountingDay do
    @behaviour Aoc2026.Day

    @impl true
    def parse(input) do
      send(self(), :parsed)
      String.to_integer(String.trim(input))
    end

    @impl true
    def part1(value), do: value * 2

    @impl true
    def part2(value), do: value * 3
  end

  test "module/1 resolves a day by name" do
    assert Day.module(1) == {:ok, Aoc2026.Day1}
    assert Day.module(12) == {:ok, Aoc2026.Day12}
  end

  test "module/1 reports a day without a module" do
    assert Day.module(13) == {:error, "Day 13 is not implemented"}
  end

  test "solve/3 runs both parts or a single part" do
    assert Day.solve(Aoc2026.Day2, "obbvb\n", :both) == [{1, 16}, {2, 25}]
    assert Day.solve(Aoc2026.Day2, "obbvb\n", 1) == [{1, 16}]
    assert Day.solve(Aoc2026.Day2, "obbvb\n", 2) == [{2, 25}]
  end

  test "solve/3 parses the input once for both parts" do
    assert Day.solve(CountingDay, "21\n", :both) == [{1, 42}, {2, 63}]
    assert_received :parsed
    refute_received :parsed
  end

  test "day modules carry no embedded examples" do
    for day <- 1..12 do
      {:ok, module} = Day.module(day)
      refute function_exported?(module, :example, 0)
    end
  end
end
