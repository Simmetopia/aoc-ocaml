defmodule Aoc2026.Days.Day1Test do
  use ExUnit.Case, async: true

  alias Aoc2026.Days.Day1

  @example """
  57
  57
  55
  57
  76
  78
  57
  45
  43
  78
  43
  76
  43
  78
  57
  45
  57
  76
  43
  43
  76
  """

  test "solves the example" do
    parsed = Day1.parse(@example)

    assert Day1.part1(parsed) == 186_276
    assert Day1.part2(parsed) == 193_050
  end

  test "multiplies the three most and three least frequent ids" do
    assert Day1.part1(Day1.parse("5\n5\n5\n5\n7\n7\n7\n9\n")) == 5 * 7 * 9
    assert Day1.part2(Day1.parse("5\n5\n5\n5\n7\n7\n7\n9\n")) == 5 * 7 * 9
  end

  test "breaks count ties by the smallest id" do
    assert Day1.part1(Day1.parse("3\n1\n2\n")) == 1 * 2 * 3
    assert Day1.part2(Day1.parse("3\n1\n2\n")) == 1 * 2 * 3
  end

  test "ignores blank trailing lines" do
    assert Day1.parse("1\n2\n\n") == [1, 2]
  end
end
