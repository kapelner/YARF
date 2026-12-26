// The source that is made of custom functions, and the checks before it is compiled
#include "yarf_custom_functions.h"

#include "catch_amalgamated.hpp"

#include <set>

using Catch::Matchers::ContainsSubstring;
using yarf::CustomScript;

namespace {
std::size_t count_of(const std::string& text, const std::string& part) {
  std::size_t count = 0;
  for (std::size_t at = text.find(part); at != std::string::npos; at = text.find(part, at + 1)) {
    count++;
  }
  return count;
}
}  // namespace

TEST_CASE("each script has a namespace of its own and shared code is in none") {
  const std::string source = yarf::custom_functions_source(
      {{"oob_cost", "int helper() { return 1; }\ndouble oobCost(double a, double b) { return helper(); }"},
       {"prune_if", "int helper() { return 2; }\nbool pruneIf(Node& node) { return helper() == 2; }"}},
      "double shared() { return 3; }", "abc");
  CHECK_THAT(source, ContainsSubstring("namespace yarf_oob_cost {\n#line 1 \"oob_cost_calculation_script\"\nint helper() { return 1; }"));
  CHECK_THAT(source, ContainsSubstring("namespace yarf_prune_if {\n#line 1 \"prune_if_script\"\nint helper() { return 2; }"));
  CHECK_THAT(source, ContainsSubstring("result = yarf_prune_if::pruneIf(node);"));
  CHECK(source.find("shared()") < source.find("namespace yarf_oob_cost"));
  CHECK(count_of(source, "%s") == 0);
}

TEST_CASE("includes move out of the namespace once, and line numbers stay") {
  const std::string source = yarf::custom_functions_source(
      {{"oob_cost", "#include <map>\n  # include \"mine.h\"\ndouble oobCost(double a, double b);"}, {"prune_if", "#include <map>\nbool pruneIf(Node&);"}}, "",
      "abc");
  CHECK(count_of(source, "#include <map>") == 1);
  CHECK(source.find("mine.h") < source.find("namespace yarf_oob_cost"));
  CHECK_THAT(source, ContainsSubstring("#line 1 \"oob_cost_calculation_script\"\n\n\ndouble oobCost"));
  CHECK_THAT(source, !ContainsSubstring("shared_scripts"));
}

TEST_CASE("the source depends on the version of the header") {
  const std::vector<CustomScript> scripts = {{"oob_cost", "double oobCost(double a, double b);"}};
  CHECK(yarf::custom_functions_source(scripts, "", "abc") != yarf::custom_functions_source(scripts, "", "abd"));
  CHECK_THROWS_WITH(yarf::custom_functions_source({{"nothing", ""}}, "", "abc"), ContainsSubstring("nothing"));
}

TEST_CASE("the body of an adapter may have several statements that use the namespace") {
  CHECK(yarf::fill_in("int a = %s::f(node); result = a + %s::g(node);", "mine") == "int a = mine::f(node); result = a + mine::g(node);");
}

TEST_CASE("every hook of the engine has a specification") {
  std::set<std::string> hooks;
  for (const yarf::CustomFunctionSpec& spec : yarf::custom_function_specs()) {
    hooks.insert(spec.hook);
    CHECK_THAT(spec.body, ContainsSubstring(std::string("%s::") + spec.function + "("));
  }
  // the struct has nothing but function pointers
  CHECK(hooks.size() == sizeof(yarf::Hooks) / sizeof(yarf::Hook<yarf::Node&>));
}

TEST_CASE("scripts are checked before they are compiled") {
  CHECK_NOTHROW(yarf::check_script("double oobCost (double a, double b)", "arg", "oobCost"));
  CHECK_NOTHROW(yarf::check_script("std::function<int(int)> f; // no JavaScript", "arg", nullptr));
  CHECK_THROWS_WITH(yarf::check_script("var a;\n  function oobCost(a, b) { return 1; }", "arg", "oobCost"), ContainsSubstring("JavaScript"));
  CHECK_THROWS_WITH(yarf::check_script("double myoobCost(double a);", "arg", "oobCost"), ContainsSubstring("must contain"));
  CHECK_THROWS_WITH(yarf::check_script("double oobCost2(double a); int oobCost;", "arg", "oobCost"), ContainsSubstring("'arg'"));
  CHECK_NOTHROW(yarf::check_script(std::string(5000000, ' ') + "oobCost(", "arg", "oobCost"));  // long input
}
