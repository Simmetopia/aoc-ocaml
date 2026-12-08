#include "util.hpp"

#include <charconv>
#include <cctype>

namespace aoc {

namespace {

bool is_space(char c) {
  return std::isspace(static_cast<unsigned char>(c)) != 0;
}

}  // namespace

std::string_view trim(std::string_view text) {
  while (!text.empty() && is_space(text.front())) {
    text.remove_prefix(1);
  }
  while (!text.empty() && is_space(text.back())) {
    text.remove_suffix(1);
  }
  return text;
}

std::vector<std::string> split_lines(std::string_view input) {
  std::vector<std::string> lines;
  std::size_t start = 0;

  while (start <= input.size()) {
    std::size_t end = input.find('\n', start);
    if (end == std::string_view::npos) {
      end = input.size();
    }

    std::string line{input.substr(start, end - start)};
    if (!line.empty() && line.back() == '\r') {
      line.pop_back();
    }
    lines.push_back(std::move(line));

    if (end == input.size()) {
      break;
    }
    start = end + 1;
  }

  if (!lines.empty() && lines.back().empty()) {
    lines.pop_back();
  }
  return lines;
}

std::vector<long long> parse_ints(std::string_view input) {
  std::vector<long long> values;
  std::size_t i = 0;

  while (i < input.size()) {
    while (i < input.size() && is_space(input[i])) {
      ++i;
    }
    if (i == input.size()) {
      break;
    }

    long long value = 0;
    const char* begin = input.data() + i;
    const char* end = input.data() + input.size();
    auto [ptr, ec] = std::from_chars(begin, end, value);
    if (ec != std::errc{}) {
      // Not an integer. Skip the rest of this token so a malformed line does
      // not loop forever.
      while (i < input.size() && !is_space(input[i])) {
        ++i;
      }
      continue;
    }

    values.push_back(value);
    i = static_cast<std::size_t>(ptr - input.data());
  }

  return values;
}

}  // namespace aoc
