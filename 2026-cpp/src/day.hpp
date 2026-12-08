#pragma once

#include <string_view>

namespace aoc {

// A day is two static entry points, matching the `DayN.Part1()` /
// `DayN.Part2()` shape used by the solutions.
using PartFn = long (*)();

struct Day {
  std::string_view title;
  PartFn part1;
  PartFn part2;

  // `aoc test` installs example_input as the InputLoader override, runs both
  // parts, and compares the results with the expected values below. Leave the
  // expected values empty to skip the day.
  std::string_view example_input;
  std::string_view example_part1;
  std::string_view example_part2;
};

extern const Day day01;
extern const Day day02;
extern const Day day03;
extern const Day day04;
extern const Day day05;
extern const Day day06;
extern const Day day07;
extern const Day day08;
extern const Day day09;
extern const Day day10;
extern const Day day11;
extern const Day day12;

// Days are 1-based, like the puzzle calendar.
constexpr int kFirstDay = 1;
constexpr int kLastDay = 12;

}  // namespace aoc
