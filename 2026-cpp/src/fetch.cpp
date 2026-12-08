#include "fetch.hpp"

#include <curl/curl.h>

#include <cstdio>
#include <fstream>
#include <sstream>
#include <stdexcept>
#include <string>
#include <system_error>

#include "util.hpp"

namespace fs = std::filesystem;

namespace {

class CurlGlobal {
 public:
  CurlGlobal() {
    if (curl_global_init(CURL_GLOBAL_DEFAULT) != CURLE_OK) {
      throw std::runtime_error("Unable to initialise libcurl");
    }
  }

  ~CurlGlobal() { curl_global_cleanup(); }

  CurlGlobal(const CurlGlobal&) = delete;
  CurlGlobal& operator=(const CurlGlobal&) = delete;
};

std::string read_file(const fs::path& path) {
  std::ifstream in(path, std::ios::binary);
  if (!in) {
    throw std::runtime_error("Unable to read " + path.string());
  }
  std::ostringstream buffer;
  buffer << in.rdbuf();
  return buffer.str();
}

std::string read_trimmed(const fs::path& path, std::string fallback = {}) {
  if (!fs::exists(path)) {
    return fallback;
  }
  return std::string(aoc::trim(read_file(path)));
}

std::size_t write_callback(char* data, std::size_t size, std::size_t nmemb,
                           void* userdata) {
  const std::size_t total = size * nmemb;
  static_cast<std::string*>(userdata)->append(data, total);
  return total;
}

void write_atomic(const fs::path& path, const std::string& body) {
  std::error_code ec;
  fs::create_directories(path.parent_path(), ec);
  if (ec) {
    throw std::runtime_error("Unable to create " + path.parent_path().string() +
                             ": " + ec.message());
  }

  fs::path temporary = path;
  temporary += ".tmp";

  {
    std::ofstream out(temporary, std::ios::binary | std::ios::trunc);
    if (!out) {
      throw std::runtime_error("Unable to write " + temporary.string());
    }
    out.write(body.data(), static_cast<std::streamsize>(body.size()));
    if (!out) {
      throw std::runtime_error("Unable to write " + temporary.string());
    }
  }

  fs::rename(temporary, path, ec);
  if (ec) {
    // Some filesystems refuse to overwrite on rename; remove and retry.
    std::error_code ignored;
    fs::remove(path, ignored);
    fs::rename(temporary, path, ec);
  }
  if (ec) {
    std::error_code ignored;
    fs::remove(temporary, ignored);
    throw std::runtime_error("Unable to save " + path.string() + ": " +
                             ec.message());
  }
}

}  // namespace

namespace aoc {

fs::path find_project_root() {
  std::error_code ec;
  fs::path current = fs::current_path(ec);
  if (ec) {
    current = ".";
  }

  fs::path cursor = current;
  while (true) {
    if (fs::exists(cursor / ".year") || fs::exists(cursor / ".session")) {
      return cursor;
    }
    const fs::path parent = cursor.parent_path();
    if (parent.empty() || parent == cursor) {
      break;
    }
    cursor = parent;
  }

  return current;
}

fs::path input_path(const fs::path& root, int day) {
  return root / "inputs" / (std::to_string(day) + ".in");
}

std::string load_input(const fs::path& root, int day, bool refresh) {
  const fs::path path = input_path(root, day);

  if (!refresh && fs::exists(path)) {
    return read_file(path);
  }

  const std::string body = fetch_input(root, day);
  write_atomic(path, body);
  std::fprintf(stderr, "Saved input to %s\n", path.string().c_str());
  return body;
}

std::string fetch_input(const fs::path& root, int day) {
  const fs::path session_file = root / ".session";
  if (!fs::exists(session_file)) {
    throw std::runtime_error("No cached input and no session cookie at " +
                             session_file.string() +
                             ". Add your Advent of Code session cookie there.");
  }

  const std::string token = read_trimmed(session_file);
  if (token.empty()) {
    throw std::runtime_error(session_file.string() + " is empty");
  }
  if (token.find('\n') != std::string::npos ||
      token.find('\r') != std::string::npos) {
    throw std::runtime_error(".session must contain only the session cookie");
  }

  const std::string year = read_trimmed(root / ".year", "2026");
  const std::string url =
      "https://adventofcode.com/" + year + "/day/" + std::to_string(day) +
      "/input";

  static CurlGlobal curl_global;

  CURL* curl = curl_easy_init();
  if (curl == nullptr) {
    throw std::runtime_error("Unable to initialise curl");
  }

  std::string body;
  const std::string cookie = "Cookie: session=" + token;
  curl_slist* headers = nullptr;
  headers = curl_slist_append(headers, cookie.c_str());
  headers = curl_slist_append(
      headers, "User-Agent: advent-of-code-2026-cpp by me+aoc@fangyi.io");

  curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
  curl_easy_setopt(curl, CURLOPT_FOLLOWLOCATION, 1L);
  curl_easy_setopt(curl, CURLOPT_TIMEOUT, 15L);
  curl_easy_setopt(curl, CURLOPT_CONNECTTIMEOUT, 15L);
  curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_callback);
  curl_easy_setopt(curl, CURLOPT_WRITEDATA, &body);
  curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);

  std::fprintf(stderr, "Downloading input for %s day %d...\n", year.c_str(),
               day);

  const CURLcode result = curl_easy_perform(curl);

  long status = 0;
  curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &status);

  curl_slist_free_all(headers);
  curl_easy_cleanup(curl);

  if (result != CURLE_OK) {
    throw std::runtime_error(std::string("Unable to download input: ") +
                             curl_easy_strerror(result));
  }
  if (status != 200) {
    throw std::runtime_error("Unable to download input: HTTP " +
                             std::to_string(status));
  }
  if (body.empty()) {
    throw std::runtime_error("Downloaded input is empty");
  }

  return body;
}

}  // namespace aoc
