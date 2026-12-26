// From the code of custom functions to hooks that can be called
#ifndef YARF_TOOLCHAIN_H
#define YARF_TOOLCHAIN_H

#include "yarf_custom_functions.h"

// Compiles custom functions, keeps the compiled files and loads them, for every language that uses the engine. The same code is
// compiled once: the hooks are kept in memory and, for later sessions, in a file, both under a hash of the code and of all else that
// the compiled file depends on. The source is the same for every language, but a language's compiler command may link its own libraries (R's
// does), so what `depends` says must differ between them.
//
// The compiled files are code that is loaded without any check but their name, so no one else should be able to write to the cache directory. A new one
// can be read and written only by its owner.
namespace yarf {

struct Toolchain {
  // Returns the command that compiles the file `source` to the shared library `output`. Its output is shown if it fails.
  std::function<std::string(const std::string& source, const std::string& output)> command;
  // What the compiled file depends on besides the code and YARF.h: versions, flags, settings (or their files' contents). If "=native"
  // is in one of them, the name of the computer is added.
  std::vector<std::string> depends;
};

// A compiler that is called directly: the environment variable YARF_CXX, or CXX, or c++, with the flags in YARF_CXXFLAGS.
// include_dirs: those with YARF.h and Eigen/Core
Toolchain default_toolchain(const std::vector<std::string>& include_dirs);

struct CompileOptions {
  std::string header_dir;  // with YARF.h, whose files YARF*.h are a part of the hash
  std::string cache_dir;   // "": default_cache_dir()
  std::string temp_dir;    // "": that of the system. A file that cannot be kept stays there.
  // Shows text to the user, without a new line at the end; "\r" begins the line again. Always called on the thread of the caller, also
  // every 0.1 seconds while the compiler runs, and may throw to interrupt. Empty: nothing is shown.
  std::function<void(const std::string& text)> show;
  bool animate = false;  // can a line be written again and again?
};

// The environment variable YARF_CACHE_DIR, or YARF in the directory where the system keeps such files of a user
std::string default_cache_dir();

// The name of the compiled file, without its extension: 64 hexadecimal digits
std::string custom_functions_key(const std::vector<CustomScript>& scripts, const std::string& shared_scripts, const Toolchain& toolchain,
                                 const std::string& header_dir);

// Hooks with the custom functions of these scripts; the others are nullptr. They stay in memory until the program ends.
// Those in JavaScript (see yarf_javascript.h) are not compiled and need no toolchain. shared_scripts is used by the scripts of its own language.
// Throws std::runtime_error if the code cannot be compiled or loaded, std::invalid_argument if the JavaScript has an error, and what options.show throws.
Hooks compile_custom_functions(const std::vector<CustomScript>& scripts, const std::string& shared_scripts, const Toolchain& toolchain,
                               const CompileOptions& options);

// as in a new session: the files are used again, but not the hooks in memory
void forget_custom_functions();

extern const char* const LIBRARY_EXTENSION;  // of the compiled files: ".so" or ".dll"

// SHA-256 (NIST 2015, Secure hash standard, FIPS 180-4, https://doi.org/10.6028/NIST.FIPS.180-4)
std::string sha256(const std::string& text);  // in hexadecimal digits
std::string quote_argument(const std::string& argument);  // for a command

}  // namespace yarf

#endif
