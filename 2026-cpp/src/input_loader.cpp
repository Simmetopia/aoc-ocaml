#include "input_loader.hpp"

#include <optional>
#include <utility>

#include "fetch.hpp"
#include "util.hpp"

namespace aoc {

namespace {

std::optional<std::string>& test_input() {
  static std::optional<std::string> input;
  return input;
}

}  // namespace

std::string InputLoader::LoadInput(int day) {
  if (test_input().has_value()) {
    return *test_input();
  }
  return load_input(find_project_root(), day);
}

std::vector<std::string> InputLoader::LoadInputLines(int day) {
  return split_lines(LoadInput(day));
}

void InputLoader::SetTestInput(std::string input) {
  test_input() = std::move(input);
}

void InputLoader::ClearTestInput() {
  test_input().reset();
}

}  // namespace aoc
