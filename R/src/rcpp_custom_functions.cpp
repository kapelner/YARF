// The interface to R of yarf_custom_functions.h
#include "yarf_forest.h"

#include "yarf_custom_functions.h"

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

// [[Rcpp::export(rng = false)]]
void cpp_check_script(std::string code, std::string argument, Rcpp::RObject required) {
  const std::string name = Rf_isNull(required) ? "" : Rcpp::as<std::string>(required);
  yarf::check_script(code, argument, Rf_isNull(required) ? nullptr : name.c_str());
}

// [[Rcpp::export(rng = false)]]
std::string cpp_custom_functions_source(std::vector<std::string> hooks, std::vector<std::string> codes, std::string shared_scripts,
                                        std::string header_hash) {
  std::vector<yarf::CustomScript> scripts;
  for (std::size_t i = 0; i < hooks.size(); i++) {
    scripts.push_back(yarf::CustomScript{hooks[i], codes.at(i)});
  }
  return yarf::custom_functions_source(scripts, shared_scripts, header_hash);
}
