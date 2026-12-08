#pragma once

#include <string>
#include <string_view>
#include <vector>

namespace aoc {

// Strips leading/trailing ASCII whitespace (including '\r').
std::string_view trim(std::string_view text);

// Splits on '\n', drops a trailing '\r' from each line, and drops a final
// empty line caused by a trailing newline.
std::vector<std::string> split_lines(std::string_view input);

// Parses every whitespace-separated integer in the input.
std::vector<long long> parse_ints(std::string_view input);

}  // namespace aoc
