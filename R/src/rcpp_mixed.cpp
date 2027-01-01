// The interface to R of yarf_mixed.h
#include "yarf_forest.h"

#include "rcpp_convert.h"
#include "yarf_mixed.h"

#include <numeric>

namespace {

std::vector<double> mixed_values_of(const Rcpp::NumericMatrix& matrix) { return std::vector<double>(matrix.begin(), matrix.end()); }

Rcpp::NumericMatrix matrix_of(const std::vector<double>& values, int num_columns) {
  return Rcpp::NumericMatrix(static_cast<int>(values.size()) / num_columns, num_columns, values.begin());
}

// the average of the custom cost of the known predictions for the responses that the model has; NaN if there are none
double average_cost(yarf::ForestModel& model, const std::vector<double>& y_hat) {
  const std::vector<double> costs = model.oob_costs(y_hat, 1, nullptr);
  std::vector<double> known;
  for (std::size_t i = 0; i < y_hat.size(); i++) {
    if (!yarf::is_missing(y_hat[i])) {
      known.push_back(costs[i]);
    }
  }
  return known.empty() ? yarf::MISSING : std::accumulate(known.begin(), known.end(), 0.0) / static_cast<double>(known.size());
}

}  // namespace

// clusters: from 1. slopes: a column for each feature with a random slope. on_iteration: a function of the fold (0: all rows), the deviance and the variance of the errors, or NULL
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_fit_mixed(SEXP forest, std::vector<int> clusters, Rcpp::NumericMatrix slopes, int min_iterations, int max_iterations, int em_steps, double tolerance, int num_folds, double seed, Rcpp::Nullable<Rcpp::Function> on_iteration, int num_cores) {
  yarf::ForestModel& model = yarf_r::forest_of(forest);
  yarf::MixedOptions options;
  for (int cluster : clusters) {
    options.clusters.push_back(cluster - 1);
  }
  options.slopes = mixed_values_of(slopes);
  options.num_slopes = slopes.ncol();
  options.min_iterations = min_iterations;
  options.max_iterations = max_iterations;
  options.em_steps = em_steps;
  options.tolerance = tolerance;
  options.num_folds = num_folds;
  options.seed = static_cast<std::int64_t>(seed);
  yarf::MixedModel fit = yarf::fit_mixed(model, options, [&](int fold, const yarf::MixedIteration& iteration) {
    if (on_iteration.isNotNull()) {
      const Rcpp::Function show(on_iteration);
      show(fold + 1, iteration.deviance, iteration.residual_variance);
    }
  }, num_cores, [] { Rcpp::checkUserInterrupt(); });
  const int q = fit.effects.num_effects;
  std::vector<double> deviances, glls, residual_variances;
  std::vector<int> steps;
  Rcpp::NumericMatrix variances(static_cast<int>(fit.history.size()), q);
  for (std::size_t r = 0; r < fit.history.size(); r++) {
    const yarf::MixedIteration& iteration = fit.history[r];
    deviances.push_back(iteration.deviance);
    glls.push_back(iteration.gll);
    residual_variances.push_back(iteration.residual_variance);
    steps.push_back(iteration.num_steps);
    for (int j = 0; j < q; j++) {
      variances(static_cast<int>(r), j) = iteration.variances[static_cast<std::size_t>(j)];
    }
  }
  std::vector<double> costs;
  if (num_folds > 0 && model.has_oob_cost()) {
    costs = {average_cost(model, fit.known_cluster), average_cost(model, fit.new_cluster)};
  }
  return Rcpp::List::create(Rcpp::_["effects"] = matrix_of(fit.effects.values, q), Rcpp::_["covariance"] = matrix_of(fit.effects.covariance, q), Rcpp::_["residual_variance"] = fit.effects.residual_variance,
                            Rcpp::_["deviance"] = deviances, Rcpp::_["gll"] = glls, Rcpp::_["residual_variances"] = residual_variances, Rcpp::_["variances"] = variances, Rcpp::_["em_steps"] = steps,
                            Rcpp::_["converged"] = fit.converged, Rcpp::_["num_without_prediction"] = fit.num_without_prediction, Rcpp::_["known_cluster"] = fit.known_cluster, Rcpp::_["new_cluster"] = fit.new_cluster,
                            Rcpp::_["num_folds_converged"] = fit.num_folds_converged, Rcpp::_["costs"] = costs, Rcpp::_["y"] = fit.y,
                            Rcpp::_["forest"] = yarf_r::pointer_to(std::move(fit.forest)));
}

// z'b. clusters: from 1, 0 for a new one
// [[Rcpp::export(rng = false)]]
std::vector<double> cpp_random_part(Rcpp::NumericMatrix effects, std::vector<int> clusters, Rcpp::NumericMatrix slopes) {
  yarf::RandomEffects random;
  random.num_effects = effects.ncol();
  random.values = mixed_values_of(effects);
  for (int& cluster : clusters) {
    cluster--;
  }
  return yarf::random_part(random, clusters, mixed_values_of(slopes));
}
