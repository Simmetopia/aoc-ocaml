cmake_minimum_required(VERSION 3.21)

project(aoc2026 LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE Debug CACHE STRING "Build type" FORCE)
endif()

find_package(CURL REQUIRED)

add_executable(aoc
  src/main.cpp
  src/fetch.cpp
  src/input_loader.cpp
  src/util.cpp
  src/day01.cpp
  src/day02.cpp
  src/day03.cpp
  src/day04.cpp
  src/day05.cpp
  src/day06.cpp
  src/day07.cpp
  src/day08.cpp
  src/day09.cpp
  src/day10.cpp
  src/day11.cpp
  src/day12.cpp
)

target_link_libraries(aoc PRIVATE CURL::libcurl)

target_compile_options(aoc PRIVATE
  $<$<CXX_COMPILER_ID:GNU,Clang,AppleClang>:-Wall;-Wextra;-Wpedantic>
)

enable_testing()
add_test(NAME examples COMMAND aoc test)
set_tests_properties(examples PROPERTIES
  WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}"
)
