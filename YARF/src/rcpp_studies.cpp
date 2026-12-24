// The interface to R of yarf_studies.h
#include "yarf_forest.h"

#include "yarf_studies.h"

#include <Rcpp.h>

namespace {

yarf::ForestModel& forest_of(SEXP forest) {
  if (TYPEOF(forest) != EXTPTRSXP || R_ExternalPtrAddr(forest) == nullptr) {
    Rcpp::stop("this forest is not in memory");
  }
  return *static_cast<yarf::ForestModel*>(R_ExternalPtrAddr(forest));
}

}  // namespace

// `features` (from 1): the columns of the matrix to permute; none: y. `on_step`: an R function of the number of the permutation
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_permutation_test(SEXP forest, int num_classes, bool custom_cost, std::vector<int> features, int num_permutations,
                                double seed, Rcpp::Function on_step, int num_cores) {
  for (int& j : features) {
    j--;
  }
  const yarf::PermutationTest test = yarf::permutation_test(
      forest_of(forest), num_classes, custom_cost, features, num_permutations, static_cast<std::int64_t>(seed), num_cores,
      [&](int b) { on_step(b + 1); }, [] { Rcpp::checkUserInterrupt(); });
  return Rcpp::List::create(Rcpp::_["observed"] = test.observed, Rcpp::_["permuted"] = test.permuted,
                            Rcpp::_["p_value"] = test.p_value);
}
