#pragma once

#include <filesystem>
#include <string>

namespace aoc {

// Walks up from the current directory until it finds `.year` or `.session`.
// This lets `aoc` work from the project root, from `build/`, or from a VS Code
// task whose cwd is the workspace folder.
std::filesystem::path find_project_root();

// `<root>/inputs/<day>.in`, matching the OCaml project's cache.
std::filesystem::path input_path(const std::filesystem::path& root, int day);

// Returns the cached input if present, otherwise downloads it and writes the
// cache atomically. With `refresh`, always downloads.
std::string load_input(const std::filesystem::path& root, int day,
                       bool refresh = false);

// Downloads the puzzle input using the `.session` cookie and the year in
// `.year`. Throws std::runtime_error on any failure.
std::string fetch_input(const std::filesystem::path& root, int day);

}  // namespace aoc
