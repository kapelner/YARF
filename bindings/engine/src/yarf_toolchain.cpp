// Compiling, keeping and loading custom functions: see yarf_toolchain.h
#include "yarf_forest.h"
#include "yarf_toolchain.h"

#include "yarf_javascript.h"

#include <array>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <future>
#include <map>
#include <mutex>
#include <random>
#include <sstream>

// This file is the last of the engine in unity_engine.cpp, so that the macros of windows.h reach no other
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <dlfcn.h>
#include <unistd.h>
#endif

// There are no other programs to call in a browser or on a phone
#if defined(__EMSCRIPTEN__)
#define YARF_NO_COMPILER 1
#elif defined(__APPLE__)
#include <TargetConditionals.h>
#if TARGET_OS_IPHONE
#define YARF_NO_COMPILER 1
#endif
#endif

namespace yarf {

namespace fs = std::filesystem;

#ifdef _WIN32
const char* const LIBRARY_EXTENSION = ".dll";
#else
const char* const LIBRARY_EXTENSION = ".so";
#endif

std::string sha256(const std::string& text) {
  static const std::uint32_t K[64] = {
      0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be,
      0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa,
      0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85,
      0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3,
      0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f,
      0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};
  std::uint32_t h[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
  std::string bytes = text + '\x80';
  bytes.resize((bytes.size() + 8 + 63) / 64 * 64, '\0');
  const std::uint64_t bits = static_cast<std::uint64_t>(text.size()) * 8;
  for (int i = 0; i < 8; i++) {
    bytes[bytes.size() - 1 - i] = static_cast<char>(bits >> (8 * i) & 0xff);
  }
  const auto rotate = [](std::uint32_t x, int by) { return x >> by | x << (32 - by); };
  for (std::size_t block = 0; block < bytes.size(); block += 64) {
    std::uint32_t w[64];
    for (int i = 0; i < 16; i++) {
      w[i] = 0;
      for (int k = 0; k < 4; k++) {
        w[i] = w[i] << 8 | static_cast<unsigned char>(bytes[block + 4 * i + k]);
      }
    }
    for (int i = 16; i < 64; i++) {
      const std::uint32_t a = w[i - 15], b = w[i - 2];
      w[i] = w[i - 16] + (rotate(a, 7) ^ rotate(a, 18) ^ a >> 3) + w[i - 7] + (rotate(b, 17) ^ rotate(b, 19) ^ b >> 10);
    }
    std::uint32_t s[8];
    std::copy(h, h + 8, s);
    for (int i = 0; i < 64; i++) {
      const std::uint32_t t1 = s[7] + (rotate(s[4], 6) ^ rotate(s[4], 11) ^ rotate(s[4], 25)) + ((s[4] & s[5]) ^ (~s[4] & s[6])) + K[i] + w[i];
      const std::uint32_t t2 = (rotate(s[0], 2) ^ rotate(s[0], 13) ^ rotate(s[0], 22)) + ((s[0] & s[1]) ^ (s[0] & s[2]) ^ (s[1] & s[2]));
      std::copy_backward(s, s + 7, s + 8);
      s[4] += t1;
      s[0] = t1 + t2;
    }
    for (int i = 0; i < 8; i++) {
      h[i] += s[i];
    }
  }
  std::string result;
  for (const std::uint32_t word : h) {
    char digits[9];
    std::snprintf(digits, sizeof(digits), "%08x", static_cast<unsigned>(word));
    result += digits;
  }
  return result;
}

std::string quote_argument(const std::string& argument) {
#ifdef _WIN32
  return "\"" + argument + "\"";  // no path has a "
#else
  std::string result = "'";
  for (const char c : argument) {
    result += c == '\'' ? std::string("'\\''") : std::string(1, c);
  }
  return result + "'";
#endif
}

namespace {

// "" if the variable is not set
std::string environment(const char* name) {
  const char* value = std::getenv(name);
  return value == nullptr ? "" : value;
}

// "" if the file cannot be read
std::string content_of(const fs::path& file) {
  std::ifstream in(file, std::ios::binary);
  std::ostringstream content;
  content << in.rdbuf();
  return content.str();
}

std::string computer_name() {
#ifdef _WIN32
  return environment("COMPUTERNAME");
#else
  char name[256] = "";
  gethostname(name, sizeof(name) - 1);
  return name;
#endif
}

std::string random_name() {
  std::random_device device;
  char digits[17];
  std::snprintf(digits, sizeof(digits), "%08x%08x", static_cast<unsigned>(device()), static_cast<unsigned>(device()));
  return digits;
}

// The status of a command, 0 if all is well; the output goes to the file `log`
int run_command(const std::string& command, const std::string& log) {
#ifdef YARF_NO_COMPILER
  (void)command;
  (void)log;
  throw std::runtime_error("custom functions cannot be compiled on this system");
#else
  std::string all = command + " > " + quote_argument(log) + " 2>&1";
#ifdef _WIN32
  all = "\"" + all + "\"";  // cmd takes the outer quotes away
#endif
  return std::system(all.c_str());
#endif
}

typedef void (*SetHooks)(Hooks*);

// the function that every compiled file has
std::string set_hooks_source(const std::vector<CustomScript>& scripts) {
  std::string source =
      "#ifdef _WIN32\n#define YARF_EXPORT extern \"C\" __declspec(dllexport)\n#else\n"
      "#define YARF_EXPORT extern \"C\" __attribute__((visibility(\"default\")))\n#endif\n"
      "YARF_EXPORT void yarf_set_custom_functions(yarf::Hooks* hooks) {\n";
  for (const CustomScript& script : scripts) {
    source += "  hooks->" + script.hook + " = &yarf_hook_" + script.hook + ";\n";
  }
  return source + "}\n";
}

// false if there is no such file or it cannot be used. It is never unloaded, as forests may use its functions.
bool load_hooks(const fs::path& file, Hooks& hooks) {
  std::error_code none;
  if (!fs::exists(file, none)) {
    return false;
  }
#ifdef _WIN32
  const HMODULE library = LoadLibraryW(file.wstring().c_str());
  const SetHooks set =
      library == nullptr ? nullptr : reinterpret_cast<SetHooks>(reinterpret_cast<void*>(GetProcAddress(library, "yarf_set_custom_functions")));
#else
  void* library = dlopen(file.c_str(), RTLD_NOW | RTLD_LOCAL);
  const SetHooks set = library == nullptr ? nullptr : reinterpret_cast<SetHooks>(dlsym(library, "yarf_set_custom_functions"));
#endif
  if (set == nullptr) {
    return false;
  }
  set(&hooks);
  return true;
}

// is it one of ours? Nothing else in the directory is ever deleted
bool is_kept_file(const fs::path& file) {
  const std::string name = file.stem().string();
  return file.extension() == LIBRARY_EXTENSION && name.size() == 64 && name.find_first_not_of("0123456789abcdef") == std::string::npos;
}

// Copies the compiled file to its place and deletes those that were not used for half a year. false if that is not possible.
bool keep_file(const fs::path& built, const fs::path& file) {
  std::error_code error, none;
  const bool is_new = fs::create_directories(file.parent_path(), error);
  if (is_new) {
    fs::permissions(file.parent_path(), fs::perms::owner_all, none);  // it holds code that will be run
  }
  // another session may do the same, so the file gets its name only when it is complete
  const fs::path part = file.parent_path() / ("new-" + random_name());
  if (!fs::copy_file(built, part, error)) {
    fs::remove(part, none);
    return false;
  }
  fs::rename(part, file, error);
  if (error) {
    fs::remove(part, none);
    return false;
  }
  const auto oldest = fs::file_time_type::clock::now() - std::chrono::hours(24 * 180);
  std::vector<fs::path> old;
  for (fs::directory_iterator it(file.parent_path(), error), end; !error && it != end; it.increment(error)) {
    const auto used = fs::last_write_time(it->path(), none);
    if (!none && used < oldest && is_kept_file(it->path())) {
      old.push_back(it->path());
    }
  }
  for (const fs::path& path : old) {
    fs::remove(path, none);
  }
  return true;
}

std::mutex compiled_mutex;  // for compiled_hooks()
std::map<std::string, Hooks>& compiled_hooks() {
  static std::map<std::string, Hooks> hooks;
  return hooks;
}

}  // namespace

Toolchain default_toolchain(const std::vector<std::string>& include_dirs) {
  std::string compiler = environment("YARF_CXX");
  if (compiler.empty()) {
    compiler = environment("CXX");
  }
  if (compiler.empty()) {
    compiler = "c++";
  }
  std::string flags = " -std=c++17 -O2 -DNDEBUG -fPIC -shared " + environment("YARF_CXXFLAGS");
#ifdef __APPLE__
  flags += " -undefined dynamic_lookup";
#endif
  for (const std::string& dir : include_dirs) {
    flags += " -I" + quote_argument(dir);
  }
  Toolchain result;
  result.command = [compiler, flags](const std::string& source, const std::string& output) {
    return compiler + flags + " " + quote_argument(source) + " -o " + quote_argument(output);
  };
  // the version of the compiler that the engine was built with stands for that of the standard library, which both must share
#ifdef __VERSION__
  result.depends.push_back(__VERSION__);
#endif
  result.depends.push_back(compiler + flags);
  return result;
}

std::string default_cache_dir() {
  const std::string given = environment("YARF_CACHE_DIR");
  if (!given.empty()) {
    return given;
  }
#ifdef _WIN32
  const std::string local = environment("LOCALAPPDATA");
  const fs::path base = local.empty() ? fs::temp_directory_path() : fs::path(local);
  return (base / "YARF" / "cache").string();
#else
  const std::string xdg = environment("XDG_CACHE_HOME"), home = environment("HOME");
  if (!xdg.empty()) {
    return (fs::path(xdg) / "YARF").string();
  }
#ifdef __APPLE__
  return (fs::path(home) / "Library" / "Caches" / "YARF").string();
#else
  return (fs::path(home) / ".cache" / "YARF").string();
#endif
#endif
}

std::string custom_functions_key(const std::vector<CustomScript>& scripts, const std::string& shared_scripts, const Toolchain& toolchain,
                                 const std::string& header_dir) {
  std::vector<std::string> parts = {custom_functions_source(scripts, shared_scripts, "") + set_hooks_source(scripts)};
  std::vector<fs::path> headers;
  for (const fs::directory_entry& entry : fs::directory_iterator(header_dir)) {
    if (entry.path().filename().string().compare(0, 4, "YARF") == 0 && entry.path().extension() == ".h") {
      headers.push_back(entry.path());
    }
  }
  if (headers.empty()) {
    throw std::invalid_argument("YARF.h is not in " + header_dir);
  }
  std::sort(headers.begin(), headers.end());
  for (const fs::path& header : headers) {
    parts.push_back(content_of(header));
  }
  bool native = false;
  for (const std::string& part : toolchain.depends) {
    parts.push_back(part);
    native = native || part.find("=native") != std::string::npos;
  }
  if (native) {
    parts.push_back(computer_name());  // others that share the directory may have another processor
  }
  std::string all;
  for (const std::string& part : parts) {
    all += std::to_string(part.size()) + ":" + part;
  }
  return sha256(all);
}

namespace {

// First looks in memory, then for the file, and only then compiles. The mutex is not held in the meantime: two threads may compile the same code, which
// is a waste but does no harm.
Hooks compile_cpp_functions(const std::vector<CustomScript>& scripts, const std::string& shared_scripts, const Toolchain& toolchain,
                            const CompileOptions& options) {
  Hooks hooks;
  if (scripts.empty()) {
    return hooks;
  }
  const std::string key = custom_functions_key(scripts, shared_scripts, toolchain, options.header_dir);
  {
    std::lock_guard<std::mutex> lock(compiled_mutex);
    const auto known = compiled_hooks().find(key);
    if (known != compiled_hooks().end()) {
      return known->second;
    }
  }
  const auto remember = [&key](const Hooks& found) {
    std::lock_guard<std::mutex> lock(compiled_mutex);
    compiled_hooks()[key] = found;
    return found;
  };
  std::error_code none;
  const fs::path cache_dir = options.cache_dir.empty() ? default_cache_dir() : options.cache_dir;
  const fs::path file = cache_dir / (key + LIBRARY_EXTENSION);
  if (load_hooks(file, hooks)) {
    fs::last_write_time(file, fs::file_time_type::clock::now(), none);  // it is in use
    return remember(hooks);
  }

  std::string arguments;
  for (const CustomScript& script : scripts) {
    arguments += (arguments.empty() ? "" : ", ") + std::string(custom_function_spec(script.hook).argument);
  }
  const std::string label = "YARF: compiling " + arguments;
  const auto show = [&options](const std::string& text) {
    if (options.show) {
      options.show(text);
    }
  };
  const fs::path dir = (options.temp_dir.empty() ? fs::temp_directory_path() : fs::path(options.temp_dir)) / ("yarf-" + random_name());
  if (!fs::create_directory(dir)) {
    throw std::runtime_error("cannot make the directory " + dir.string());
  }
  fs::permissions(dir, fs::perms::owner_all, none);
  // deletes the temporary directory at the end, also after an exception
  struct Remover {
    fs::path dir;
    bool on = true;
    ~Remover() {
      std::error_code ignored;
      if (on) {
        fs::remove_all(dir, ignored);
      }
    }
  } remover{dir};
  const fs::path source = dir / "custom_functions.cpp", built = dir / (key + LIBRARY_EXTENSION), log = dir / "log";
  {
    std::ofstream out(source, std::ios::binary);
    out << custom_functions_source(scripts, shared_scripts, key) << set_hooks_source(scripts);
  }

  const auto begin = std::chrono::steady_clock::now();
  if (!options.animate) {
    show(label + " ... ");
  }
  int status = 0;
  {
    const std::string command = toolchain.command(source.string(), built.string());
    // if show() throws, this waits for the compiler
    std::future<int> running = std::async(std::launch::async, run_command, command, log.string());
    const char* const signs = "/-\\|";
    for (int turn = 0; running.wait_for(std::chrono::milliseconds(turn == 0 ? 0 : 100)) != std::future_status::ready; turn++) {
      show(options.animate ? "\r" + label + " " + signs[turn % 4] : "");
    }
    status = running.get();
  }
  const double seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - begin).count();
  if (options.animate) {
    show("\r" + label + " ... ");
  }
  if (status != 0 || !fs::exists(built, none)) {
    show("failed\n" + content_of(log));
    throw std::runtime_error("the custom function(s) of " + arguments + " could not be compiled. The messages of the compiler are above");
  }
  const bool kept = keep_file(built, file);
  char text[64];
  std::snprintf(text, sizeof(text), "compiled in %.1fs", seconds);
  show(text + (kept ? std::string() : " (not kept: cannot write to " + cache_dir.string() + ")") + "\n");
  remover.on = kept;  // otherwise the file is used where it is
  if (!load_hooks(kept ? file : built, hooks)) {
    throw std::runtime_error("the custom function(s) of " + arguments + " were compiled but could not be loaded");
  }
  return remember(hooks);
}

}  // namespace

Hooks compile_custom_functions(const std::vector<CustomScript>& all_scripts, const std::string& all_shared_scripts, const Toolchain& toolchain,
                               const CompileOptions& options) {
  const bool javascript_shared = is_javascript_code(all_shared_scripts);
  const std::string shared_scripts = javascript_shared ? "" : all_shared_scripts;
  std::vector<CustomScript> scripts;
  Hooks from_javascript;
  std::vector<std::string> javascript_hooks;
  for (const CustomScript& script : all_scripts) {
    if (is_javascript_code(script.code)) {
      set_javascript_hook(from_javascript, script, javascript_shared ? all_shared_scripts : "");
      javascript_hooks.push_back(script.hook);
    } else {
      scripts.push_back(script);
    }
  }
  Hooks hooks = compile_cpp_functions(scripts, shared_scripts, toolchain, options);
  for (const std::string& hook : javascript_hooks) {
    copy_hook(hooks, from_javascript, hook);
  }
  return hooks;
}

void forget_custom_functions() {
  std::lock_guard<std::mutex> lock(compiled_mutex);
  compiled_hooks().clear();
}

}  // namespace yarf
