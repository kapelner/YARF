// The interface to R of yarf_custom_functions.h and yarf_toolchain.h
#include "yarf_forest.h"

#include "yarf_custom_functions.h"
#include "yarf_toolchain.h"

#include <Rcpp.h>

// for each hook a list with the argument (arg) and the name of the function (fun)
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_custom_function_specs() {
  Rcpp::List result;
  for (const yarf::CustomFunctionSpec& spec : yarf::custom_function_specs()) {
    result[spec.hook] = Rcpp::List::create(Rcpp::_["arg"] = spec.argument, Rcpp::_["fun"] = spec.function);
  }
  return result;
}

// An error if the code cannot be right. required: the function that must be in there, or NULL
// [[Rcpp::export(rng = false)]]
void cpp_check_script(std::string code, std::string argument, Rcpp::RObject required) {
  const std::string name = Rf_isNull(required) ? "" : Rcpp::as<std::string>(required);
  yarf::check_script(code, argument, Rf_isNull(required) ? nullptr : name.c_str());
}

namespace {

// codes: one for each hook
std::vector<yarf::CustomScript> scripts_of(const std::vector<std::string>& hooks, const std::vector<std::string>& codes) {
  std::vector<yarf::CustomScript> scripts;
  for (std::size_t i = 0; i < hooks.size(); i++) {
    scripts.push_back(yarf::CustomScript{hooks[i], codes.at(i)});
  }
  return scripts;
}

// compiler: a command that gets the paths of the source and of the compiled file as its last arguments
yarf::Toolchain toolchain_of(const std::string& compiler, const std::vector<std::string>& depends) {
  yarf::Toolchain toolchain;
  toolchain.command = [compiler](const std::string& source, const std::string& output) {
    return compiler + " " + yarf::quote_argument(source) + " " + yarf::quote_argument(output);
  };
  toolchain.depends = depends;
  return toolchain;
}

}  // namespace

// the C++ source that is compiled for these scripts, and below its key; for the tests
// [[Rcpp::export(rng = false)]]
std::string cpp_custom_functions_source(std::vector<std::string> hooks, std::vector<std::string> codes, std::string shared_scripts,
                                        std::string header_hash) {
  return yarf::custom_functions_source(scripts_of(hooks, codes), shared_scripts, header_hash);
}

// [[Rcpp::export(rng = false)]]
std::string cpp_custom_functions_key(std::vector<std::string> hooks, std::vector<std::string> codes, std::string shared_scripts,
                                     std::vector<std::string> depends, std::string header_dir) {
  return yarf::custom_functions_key(scripts_of(hooks, codes), shared_scripts, toolchain_of("", depends), header_dir);
}

// A pointer to the Hooks with these custom functions, which R owns; the functions themselves stay in memory. show: a function of a text. An interrupt of
// the user ends the wait once the compiler is done.
// [[Rcpp::export(rng = false)]]
SEXP cpp_compile_custom_functions(std::vector<std::string> hooks, std::vector<std::string> codes, std::string shared_scripts,
                                        std::string compiler, std::vector<std::string> depends, std::string header_dir,
                                        std::string cache_dir, std::string temp_dir, Rcpp::Function show, bool animate) {
  yarf::CompileOptions options;
  options.header_dir = header_dir;
  options.cache_dir = cache_dir;
  options.temp_dir = temp_dir;
  options.show = [&show](const std::string& text) {
    if (text.empty()) {
      Rcpp::checkUserInterrupt();
    } else {
      show(text);
    }
  };
  options.animate = animate;
  return Rcpp::XPtr<yarf::Hooks>(new yarf::Hooks(
      yarf::compile_custom_functions(scripts_of(hooks, codes), shared_scripts, toolchain_of(compiler, depends), options)));
}

// for the tests: as in a new session
// [[Rcpp::export(rng = false)]]
void cpp_forget_custom_functions() { yarf::forget_custom_functions(); }
