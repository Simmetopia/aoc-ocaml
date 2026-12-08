#include <algorithm>
#include <string>
#include <vector>

#include "day.hpp"
#include "input_loader.hpp"
#include "util.hpp"

namespace aoc::solutions {

class Day3 {
 public:
  static long Part1() { return CountAxisAlignedSquares(Parse()); }

  static long Part2() { return CountAllSquares(Parse()); }

 private:
  using Grid = std::vector<std::string>;

  struct Point {
    int row;
    int column;
  };

  static Grid Parse() {
    return aoc::split_lines(InputLoader::LoadInput(3));
  }

  static bool IsTarget(const Grid& grid, int row, int column) {
    if (row < 0 || column < 0 || row >= static_cast<int>(grid.size())) {
      return false;
    }
    return column <
               static_cast<int>(grid[static_cast<std::size_t>(row)].size()) &&
           grid[static_cast<std::size_t>(row)]
               [static_cast<std::size_t>(column)] == '#';
  }

  static long CountAxisAlignedSquares(const Grid& grid) {
    if (grid.empty()) {
      return 0;
    }

    const int rows = static_cast<int>(grid.size());
    const int columns = static_cast<int>(grid.front().size());
    long count = 0;

    for (int row = 0; row < rows; ++row) {
      for (int column = 0; column < columns; ++column) {
        if (!IsTarget(grid, row, column)) {
          continue;
        }

        const int maxSize = std::min(rows - 1 - row, columns - 1 - column);
        for (int size = 1; size <= maxSize; ++size) {
          if (IsTarget(grid, row, column + size) &&
              IsTarget(grid, row + size, column) &&
              IsTarget(grid, row + size, column + size)) {
            ++count;
          }
        }
      }
    }

    return count;
  }

  static long CountAllSquares(const Grid& grid) {
    if (grid.empty()) {
      return 0;
    }

    const int rows = static_cast<int>(grid.size());
    const int columns = static_cast<int>(grid.front().size());

    std::vector<Point> points;
    for (int row = 0; row < rows; ++row) {
      for (int column = 0; column < columns; ++column) {
        if (IsTarget(grid, row, column)) {
          points.push_back({row, column});
        }
      }
    }

    long count = 0;
    for (std::size_t i = 0; i < points.size(); ++i) {
      for (std::size_t j = i + 1; j < points.size(); ++j) {
        const Point& a = points[i];
        const Point& b = points[j];
        const int dr = b.row - a.row;
        const int dc = b.column - a.column;

        if (dr > 0 && dc >= 0 && IsTarget(grid, a.row - dc, a.column + dr) &&
            IsTarget(grid, b.row - dc, b.column + dr)) {
          ++count;
        }
      }
    }

    return count;
  }
};

}  // namespace aoc::solutions

const aoc::Day aoc::day03{
    "Day 3",
    aoc::solutions::Day3::Part1,
    aoc::solutions::Day3::Part2,
    "#######\n#######\n#######\n#######\n#######\n#######\n#######",
    "91",
    "196",
};
