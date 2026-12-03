defmodule Aoc2026.Day3Test do
  use Aoc2026.DayCase, day: Aoc2026.Day3

  @example """
  #######
  #######
  #######
  #######
  #######
  #######
  #######
  """

  test "part 1", do: assert(part1(@example) == 91)
  test "part 2", do: assert(part2(@example) == 196)

  test "an empty grid has no squares" do
    assert part1("") == 0
    assert part2("") == 0
  end

  test "a single cell has no squares" do
    assert part1("#\n") == 0
    assert part2("#\n") == 0
  end

  test "counts the one square in a filled 2x2" do
    assert part1("##\n##\n") == 1
    assert part2("##\n##\n") == 1
  end
end
