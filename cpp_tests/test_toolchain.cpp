// Compiling, keeping and loading custom functions without R
#include "catch_amalgamated.hpp"

#include <filesystem>
#include <fstream>
#include <random>

#include "example.h"
#include "yarf_toolchain.h"

namespace fs = std::filesystem;
using Catch::Matchers::ContainsSubstring;

namespace {

struct TempDir {
  fs::path path = fs::temp_directory_path() / ("yarf-test-" + std::to_string(std::random_device{}()));
  TempDir() { fs::create_directory(path); }
  ~TempDir() { fs::remove_all(path); }
};

std::vector<yarf::CustomScript> leaf(const std::string& value) {
  return {{"node_assign", "double assignYhatToNode(Node& node) { return " + value + "; }"}};
}

const std::vector<std::string> INCLUDES = {YARF_INCLUDE, YARF_EIGEN};

std::size_t num_files(const fs::path& dir) {
  return static_cast<std::size_t>(std::distance(fs::directory_iterator(dir), fs::directory_iterator()));
}

double value_of(const yarf::Hooks& hooks) {
  yarf::Node node;
  std::vector<double> result;
  std::string error;
  REQUIRE(hooks.node_assign != nullptr);
  hooks.node_assign(node, result, error);
  REQUIRE(error.empty());
  return result.at(0);
}

}  // namespace

TEST_CASE("SHA-256 has the values of the standard") {
  CHECK(yarf::sha256("") == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
  CHECK(yarf::sha256("abc") == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  CHECK(yarf::sha256("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq") ==
        "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1");
  CHECK(yarf::sha256(std::string(1000000, 'a')) == "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0");
}

TEST_CASE("the key depends on the code and the settings") {
  const yarf::Toolchain usual = yarf::default_toolchain(INCLUDES);
  const auto key = [&](const std::string& value, const std::string& shared, const yarf::Toolchain& toolchain) {
    return yarf::custom_functions_key(leaf(value), shared, toolchain, YARF_INCLUDE);
  };
  CHECK(key("1", "", usual) == key("1", "", usual));
  CHECK(key("1", "", usual) != key("2", "", usual));
  CHECK(key("1", "", usual) != key("1", "int a;", usual));
  yarf::Toolchain other = usual;
  other.depends.push_back("-O3");
  CHECK(key("1", "", usual) != key("1", "", other));
  CHECK_THROWS_WITH(yarf::custom_functions_key(leaf("1"), "", usual, fs::temp_directory_path().string() + "/."),
                    ContainsSubstring("YARF.h"));
}

TEST_CASE("custom functions are compiled once, kept and loaded") {
  const TempDir temp;
  std::string shown;
  yarf::Toolchain toolchain = yarf::default_toolchain(INCLUDES);
  int num_compiled = 0;
  const auto command = toolchain.command;
  toolchain.command = [&](const std::string& source, const std::string& output) {
    num_compiled++;
    return command(source, output);
  };
  yarf::CompileOptions options;
  options.header_dir = YARF_INCLUDE;
  options.cache_dir = (temp.path / "it's a cache" / "sub").string();
  options.temp_dir = temp.path.string();
  options.show = [&](const std::string& text) { shown += text; };
  const auto compile = [&](const std::string& value) { return yarf::compile_custom_functions(leaf(value), "", toolchain, options); };

  options.animate = true;
  CHECK(value_of(compile("42")) == 42);
  CHECK_THAT(shown, ContainsSubstring("\rYARF: compiling node_assign_script /"));
  CHECK_THAT(shown, ContainsSubstring("... compiled in "));
  CHECK(num_files(options.cache_dir) == 1);
  CHECK(num_files(temp.path) == 1);  // only the directory of the kept files

  shown.clear();
  CHECK(value_of(compile("42")) == 42);  // from memory
  yarf::forget_custom_functions();
  CHECK(value_of(compile("42")) == 42);  // from the file
  CHECK(num_compiled == 1);
  CHECK(shown.empty());

  // a forest uses them
  const auto model = example_forest(example_data(60, 2), 2, 1, false);
  const yarf::Hooks hooks = compile("42");
  model->set_hooks([&](yarf::Hooks& h) { h.node_assign = hooks.node_assign; });
  model->build(1);
  model->wait(no_poll);
  for (const double y_hat : model->predict(model->data().X.data(), 60, 1, no_poll)) {
    REQUIRE(y_hat == 42);
  }

  CHECK_THROWS_WITH(compile("no_such_name"), ContainsSubstring("node_assign_script could not be compiled"));
  CHECK_THAT(shown, ContainsSubstring("no_such_name"));
  CHECK(num_files(options.cache_dir) == 1);
  CHECK(num_files(temp.path) == 1);

  // interrupted while the compiler runs: nothing is left, and it works the next time
  const auto show = options.show;
  options.show = [](const std::string&) { throw std::runtime_error("interrupted"); };
  CHECK_THROWS_WITH(compile("43"), "interrupted");
  CHECK(num_files(temp.path) == 1);
  options.show = show;
  CHECK(value_of(compile("43")) == 43);

  // no directory to keep them
  std::ofstream(temp.path / "file") << "";
  options.cache_dir = (temp.path / "file" / "sub").string();
  shown.clear();
  CHECK(value_of(compile("44")) == 44);
  CHECK_THAT(shown, ContainsSubstring("not kept"));
}

// (1 + e)^2 - (1 + 2 e) is e^2 if the multiply-add is fused, and 0 if the product is rounded first. The compiler must not know the numbers.
#if defined(__x86_64__) && defined(__GNUC__)
TEST_CASE("no multiply-add is fused in custom functions, whatever the flags") {
  if (!__builtin_cpu_supports("fma")) {
    SKIP("the processor has no fused multiply-add");
  }
  const TempDir temp;
  yarf::Toolchain toolchain = yarf::default_toolchain(INCLUDES);
  const auto command = toolchain.command;
  toolchain.command = [&](const std::string& source, const std::string& output) { return command(source, output) + " -mfma -O3"; };
  yarf::CompileOptions options;
  options.header_dir = YARF_INCLUDE;
  options.cache_dir = (temp.path / "cache").string();
  options.temp_dir = temp.path.string();
  const std::string code =
      "double assignYhatToNode(Node& node) { volatile double a = 1 + 0x1p-30, c = -(1 + 0x1p-29); const double x = a, z = c; return x * x + z; }";
  CHECK(value_of(yarf::compile_custom_functions({{"node_assign", code}}, "", toolchain, options)) == 0);
}
#endif
