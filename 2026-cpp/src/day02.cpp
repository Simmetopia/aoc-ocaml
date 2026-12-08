#include <algorithm>
#include <cstddef>
#include <string>
#include <string_view>

#include "day.hpp"
#include "input_loader.hpp"
#include "util.hpp"

namespace aoc::solutions {

class Day2 {
 public:
  static long Part1() { return Reduction(TrimmedInput()); }

  static long Part2() {
    std::string sequence = TrimmedInput();

    std::sort(sequence.begin(), sequence.end(), [](char a, char b) {
      return IndexIn("rvbgyo", a) < IndexIn("rvbgyo", b);
    });

    return Reduction(sequence);
  }

 private:
  static std::string TrimmedInput() {
    return std::string(aoc::trim(InputLoader::LoadInput(2)));
  }

  static std::size_t IndexIn(std::string_view order, char c) {
    const std::size_t index = order.find(c);
    return index == std::string_view::npos ? order.size() : index;
  }

  static int DistanceToNext(int position, char target) {
    constexpr std::string_view kPattern = "roygbv";
    const int n = static_cast<int>(kPattern.size());
    const std::size_t found = kPattern.find(target);
    if (found == std::string_view::npos) {
      return n;
    }

    const int targetIndex = static_cast<int>(found);
    const int distance = ((targetIndex - (position % n)) % n + n) % n;
    return distance == 0 ? n : distance;
  }

  static long Reduction(std::string_view sequence) {
    int position = 0;
    long sum = 0;
    for (const char target : sequence) {
      const int distance = DistanceToNext(position, target);
      position += distance;
      sum += distance;
    }
    return sum;
  }
};

}  // namespace aoc::solutions

const aoc::Day aoc::day02{
    "Day 2",
    aoc::solutions::Day2::Part1,
    aoc::solutions::Day2::Part2,
    "obbvb",
    "16",
    "25",
};
