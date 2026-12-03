defmodule Aoc2026.Day2Test do
  use Aoc2026.DayCase, day: Aoc2026.Day2

  @example """
  obbvb
  """

  test "part 1", do: assert(part1(@example) == 16)
  test "part 2", do: assert(part2(@example) == 25)

  test "a step of zero on the ring becomes a full lap" do
    # Two reds: each lap is six steps.
    assert part1("rr\n") == 12
  end

  test "part 2 sorts by the rvbgyo order before walking the ring" do
    # reordered from b,r,v to r,v,b, which costs more laps than part 1.
    assert part1("brv\n") == 11
    assert part2("brv\n") == 16
  end
end
