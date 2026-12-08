#include <algorithm>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

#include "day.hpp"
#include "input_loader.hpp"

namespace aoc::solutions {

class Day1 {
 public:
  static long Part1() {
    std::unordered_map<std::string, int> idDict = CountIDs();

    std::pair<std::string, int> highestID = MaxByValue(idDict);
    idDict.erase(highestID.first);

    std::pair<std::string, int> highestID2 = MaxByValue(idDict);
    idDict.erase(highestID2.first);

    std::pair<std::string, int> highestID3 = MaxByValue(idDict);

    return std::stol(highestID.first) * std::stol(highestID2.first) *
           std::stol(highestID3.first);
  }

  static long Part2() {
    std::unordered_map<std::string, int> idDict = CountIDs();

    std::pair<std::string, int> lowestID = MinByValue(idDict);
    idDict.erase(lowestID.first);

    std::pair<std::string, int> lowestID2 = MinByValue(idDict);
    idDict.erase(lowestID2.first);

    std::pair<std::string, int> lowestID3 = MinByValue(idDict);

    return std::stol(lowestID.first) * std::stol(lowestID2.first) *
           std::stol(lowestID3.first);
  }

 private:
  static std::unordered_map<std::string, int> CountIDs() {
    std::unordered_map<std::string, int> idDict;

    for (const std::string& id : InputLoader::LoadInputLines(1)) {
      if (idDict.contains(id)) {
        idDict[id]++;
      } else {
        idDict.emplace(id, 1);
      }
    }

    return idDict;
  }

  static std::pair<std::string, int> MaxByValue(
      const std::unordered_map<std::string, int>& idDict) {
    const auto highest = std::max_element(
        idDict.begin(), idDict.end(),
        [](const auto& a, const auto& b) { return a.second < b.second; });
    return *highest;
  }

  static std::pair<std::string, int> MinByValue(
      const std::unordered_map<std::string, int>& idDict) {
    const auto lowest = std::min_element(
        idDict.begin(), idDict.end(),
        [](const auto& a, const auto& b) { return a.second < b.second; });
    return *lowest;
  }
};

}  // namespace aoc::solutions

const aoc::Day aoc::day01{
    "Day 1",
    aoc::solutions::Day1::Part1,
    aoc::solutions::Day1::Part2,
    "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n"
    "43\n43\n76",
    "186276",
    "193050",
};
