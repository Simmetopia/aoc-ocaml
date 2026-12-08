#pragma once

#include <string>
#include <vector>

namespace aoc {

// Central access point for puzzle data. Solutions call this instead of
// receiving the input from the runner, so every day reads the same way:
//
//   std::vector<std::string> lines = InputLoader::LoadInputLines(1);
class InputLoader {
 public:
  // Raw input for `day`, served from inputs/<day>.in or downloaded and cached
  // on first use.
  static std::string LoadInput(int day);

  // Same input split into lines, with '\r' removed.
  static std::vector<std::string> LoadInputLines(int day);

  // Test hook used by `aoc test`: while an override is installed, LoadInput
  // returns the example text instead of touching the cache.
  static void SetTestInput(std::string input);
  static void ClearTestInput();
};

}  // namespace aoc
