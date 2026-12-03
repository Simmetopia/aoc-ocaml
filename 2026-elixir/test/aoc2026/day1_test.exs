defmodule Aoc2026.Day1Test do
  use Aoc2026.DayCase, day: Aoc2026.Day1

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

  test "part 1", do: assert(part1(@example) == 186_276)
  test "part 2", do: assert(part2(@example) == 193_050)

  test "multiplies the three most and three least frequent ids" do
    input = "5\n5\n5\n5\n7\n7\n7\n9\n"

    assert part1(input) == 5 * 7 * 9
    assert part2(input) == 5 * 7 * 9
  end

  test "breaks count ties by the smallest id" do
    assert part1("3\n1\n2\n") == 1 * 2 * 3
    assert part2("3\n1\n2\n") == 1 * 2 * 3
  end

  test "parse ignores blank trailing lines" do
    assert Day1.parse("1\n2\n\n") == [1, 2]
  end
end
