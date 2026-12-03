defmodule Aoc2026.Days.Day3Test do
  use ExUnit.Case, async: true

  alias Aoc2026.Days.Day3

  @example """
  #######
  #######
  #######
  #######
  #######
  #######
  #######
  """

  test "solves the example" do
    parsed = Day3.parse(@example)

    assert Day3.part1(parsed) == 91
    assert Day3.part2(parsed) == 196
  end

  test "an empty grid has no squares" do
    parsed = Day3.parse("")

    assert Day3.part1(parsed) == 0
    assert Day3.part2(parsed) == 0
  end

  test "a single cell has no squares" do
    parsed = Day3.parse("#\n")

    assert Day3.part1(parsed) == 0
    assert Day3.part2(parsed) == 0
  end

  test "counts the one square in a filled 2x2" do
    parsed = Day3.parse("##\n##\n")

    assert Day3.part1(parsed) == 1
    assert Day3.part2(parsed) == 1
  end
end
