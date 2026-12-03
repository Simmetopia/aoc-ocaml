defmodule Aoc2026.Days.Day2Test do
  use ExUnit.Case, async: true

  alias Aoc2026.Days.Day2

  test "solves the example" do
    parsed = Day2.parse("obbvb\n")

    assert Day2.part1(parsed) == 16
    assert Day2.part2(parsed) == 25
  end

  test "a step of zero on the ring becomes a full lap" do
    # Two reds: each lap is six steps.
    assert Day2.part1(Day2.parse("rr\n")) == 12
  end

  test "part 2 sorts by the rvbgyo order before walking the ring" do
    # reordered from b,r,v to r,v,b, which costs more laps than part 1.
    assert Day2.part1(Day2.parse("brv\n")) == 11
    assert Day2.part2(Day2.parse("brv\n")) == 16
  end
end
