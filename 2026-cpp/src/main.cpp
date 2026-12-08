#include <chrono>
#include <charconv>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <iostream>
#include <optional>
#include <string>
#include <string_view>
#include <system_error>
#include <vector>

#include "day.hpp"
#include "fetch.hpp"
#include "input_loader.hpp"
#include "util.hpp"

namespace fs = std::filesystem;

namespace {

using aoc::Day;

const Day* find_day(int number) {
  static const Day* const days[] = {
      &aoc::day01, &aoc::day02, &aoc::day03, &aoc::day04,
      &aoc::day05, &aoc::day06, &aoc::day07, &aoc::day08,
      &aoc::day09, &aoc::day10, &aoc::day11, &aoc::day12,
  };

  if (number < aoc::kFirstDay || number > aoc::kLastDay) {
    return nullptr;
  }
  return days[number - aoc::kFirstDay];
}

std::optional<int> parse_day(std::string_view text) {
  // Accept "7", "07", and "day07" so editor tasks can pass a file stem.
  if (text.size() >= 3 && (text[0] == 'd' || text[0] == 'D') &&
      (text[1] == 'a' || text[1] == 'A') && (text[2] == 'y' || text[2] == 'Y')) {
    text.remove_prefix(3);
  }

  int value = 0;
  const auto* begin = text.data();
  const auto* end = text.data() + text.size();
  auto [ptr, ec] = std::from_chars(begin, end, value);
  if (ec != std::errc{} || ptr != end) {
    return std::nullopt;
  }
  if (value < aoc::kFirstDay || value > aoc::kLastDay) {
    return std::nullopt;
  }
  return value;
}

void print_usage(std::ostream& out) {
  out << "Advent of Code 2026 (C++)\n\n"
      << "Usage:\n"
      << "  aoc <day>           Run day 1-12 (downloads input if not cached)\n"
      << "  aoc fetch <day>     Download/refresh a day's input without running\n"
      << "  aoc test [day]      Check the embedded example output(s)\n"
      << "  aoc all             Run every day that has a cached input\n"
      << "  aoc list            Show which days have cached inputs\n"
      << "  aoc clean [day]     Delete cached input(s)\n"
      << "\n"
      << "Options:\n"
      << "  -r, --refresh       Ignore the cache and download the input again\n"
      << "  -t, --time          Print per-part timings to stderr\n"
      << "  -h, --help          Show this help\n";
}

std::string format_millis(std::chrono::steady_clock::duration elapsed) {
  const auto micros =
      std::chrono::duration_cast<std::chrono::microseconds>(elapsed).count();
  char buffer[32];
  std::snprintf(buffer, sizeof(buffer), "%.3f ms",
                static_cast<double>(micros) / 1000.0);
  return buffer;
}

// Installs an example input for InputLoader for the lifetime of a test.
class ExampleInput {
 public:
  explicit ExampleInput(std::string_view input) {
    aoc::InputLoader::SetTestInput(std::string(input));
  }

  ~ExampleInput() { aoc::InputLoader::ClearTestInput(); }

  ExampleInput(const ExampleInput&) = delete;
  ExampleInput& operator=(const ExampleInput&) = delete;
};

int run_day(const fs::path& root, int number, bool refresh, bool timing) {
  const Day* day = find_day(number);
  if (day == nullptr) {
    std::cerr << "Unknown day " << number << "\n";
    return 2;
  }

  try {
    if (refresh) {
      aoc::load_input(root, number, true);
    }

    std::cout << "== " << day->title << " ==\n";

    if (timing) {
      const auto before1 = std::chrono::steady_clock::now();
      const long part1 = day->part1();
      const auto after1 = std::chrono::steady_clock::now();
      const long part2 = day->part2();
      const auto after2 = std::chrono::steady_clock::now();

      std::cout << "part 1: " << part1 << "\n";
      std::cout << "part 2: " << part2 << "\n";
      std::cerr << "part 1 took " << format_millis(after1 - before1) << "\n";
      std::cerr << "part 2 took " << format_millis(after2 - after1) << "\n";
    } else {
      std::cout << "part 1: " << day->part1() << "\n";
      std::cout << "part 2: " << day->part2() << "\n";
    }
  } catch (const std::exception& error) {
    std::cerr << "day " << number << ": " << error.what() << "\n";
    return 1;
  }

  return 0;
}

bool has_example(const Day& day) {
  return !day.example_part1.empty() || !day.example_part2.empty();
}

int test_day(const Day& day) {
  if (!has_example(day)) {
    std::cout << day.title << ": no example yet, skipped\n";
    return 0;
  }

  ExampleInput example(day.example_input);
  const std::string actual1 = std::to_string(day.part1());
  const std::string actual2 = std::to_string(day.part2());

  const bool ok1 = aoc::trim(actual1) == aoc::trim(day.example_part1);
  const bool ok2 = aoc::trim(actual2) == aoc::trim(day.example_part2);

  std::cout << day.title << ": "
            << ((ok1 && ok2) ? "PASS" : "FAIL") << "\n";
  if (!ok1) {
    std::cout << "  part 1 expected \"" << day.example_part1
              << "\" but got \"" << actual1 << "\"\n";
  }
  if (!ok2) {
    std::cout << "  part 2 expected \"" << day.example_part2
              << "\" but got \"" << actual2 << "\"\n";
  }

  return (ok1 && ok2) ? 0 : 1;
}

int command_test(const fs::path& root, const std::vector<std::string>& args) {
  (void)root;
  if (!args.empty()) {
    const auto number = parse_day(args.front());
    if (!number) {
      std::cerr << "Invalid day: " << args.front() << " (expected 1-12)\n";
      return 2;
    }
    return test_day(*find_day(*number));
  }

  int failures = 0;
  for (int day = aoc::kFirstDay; day <= aoc::kLastDay; ++day) {
    failures += test_day(*find_day(day));
  }
  return failures == 0 ? 0 : 1;
}

int command_list(const fs::path& root) {
  std::cout << "Year " << 2026 << ", cache at " << (root / "inputs").string()
            << "\n";
  for (int day = aoc::kFirstDay; day <= aoc::kLastDay; ++day) {
    const fs::path path = aoc::input_path(root, day);
    std::error_code ec;
    const auto size = fs::file_size(path, ec);
    const bool cached = !ec && fs::exists(path);
    std::cout << "  day " << (day < 10 ? " " : "") << day << ": "
              << (cached ? "cached (" + std::to_string(size) + " bytes)"
                         : std::string("missing"))
              << "\n";
  }
  return 0;
}

int command_all(const fs::path& root, bool timing) {
  int status = 0;
  for (int day = aoc::kFirstDay; day <= aoc::kLastDay; ++day) {
    const fs::path path = aoc::input_path(root, day);
    if (!fs::exists(path)) {
      std::cerr << "day " << day << ": skipped (no cached input)\n";
      continue;
    }
    status |= run_day(root, day, false, timing);
  }
  return status;
}

int command_clean(const fs::path& root, const std::vector<std::string>& args) {
  if (args.empty()) {
    std::error_code ec;
    fs::remove_all(root / "inputs", ec);
    fs::create_directories(root / "inputs", ec);
    std::cout << "Removed all cached inputs\n";
    return 0;
  }

  const auto number = parse_day(args.front());
  if (!number) {
    std::cerr << "Invalid day: " << args.front() << " (expected 1-12)\n";
    return 2;
  }

  std::error_code ec;
  const fs::path path = aoc::input_path(root, *number);
  if (fs::remove(path, ec)) {
    std::cout << "Removed " << path.string() << "\n";
  } else {
    std::cout << "No cached input for day " << *number << "\n";
  }
  return 0;
}

void require_day_argument(const std::vector<std::string>& positional) {
  if (positional.size() < 2) {
    std::cerr << "Expected a day after '" << positional.front()
              << "' (1-12)\n";
    std::exit(2);
  }
}

}  // namespace

int main(int argc, char** argv) {
  std::vector<std::string> positional;
  bool refresh = false;
  bool timing = false;

  for (int i = 1; i < argc; ++i) {
    const std::string_view arg = argv[i];
    if (arg == "-h" || arg == "--help") {
      print_usage(std::cout);
      return 0;
    } else if (arg == "-r" || arg == "--refresh") {
      refresh = true;
    } else if (arg == "-t" || arg == "--time") {
      timing = true;
    } else if (!arg.empty() && arg.front() == '-') {
      std::cerr << "Unknown option: " << arg << "\n\n";
      print_usage(std::cerr);
      return 2;
    } else {
      positional.emplace_back(arg);
    }
  }

  if (positional.empty()) {
    print_usage(std::cerr);
    return 2;
  }

  const fs::path root = aoc::find_project_root();
  const std::string& command = positional.front();

  try {
    if (command == "test") {
      return command_test(root, {positional.begin() + 1, positional.end()});
    }
    if (command == "list") {
      return command_list(root);
    }
    if (command == "all") {
      return command_all(root, timing);
    }
    if (command == "clean") {
      return command_clean(root, {positional.begin() + 1, positional.end()});
    }
    if (command == "fetch") {
      require_day_argument(positional);
      const auto number = parse_day(positional[1]);
      if (!number) {
        std::cerr << "Invalid day: " << positional[1] << " (expected 1-12)\n";
        return 2;
      }
      aoc::load_input(root, *number, true);
      return 0;
    }

    const auto number = parse_day(command);
    if (!number) {
      std::cerr << "Invalid day: " << command << " (expected 1-12)\n\n";
      print_usage(std::cerr);
      return 2;
    }
    return run_day(root, *number, refresh, timing);
  } catch (const std::exception& error) {
    std::cerr << "error: " << error.what() << "\n";
    return 1;
  }
}
