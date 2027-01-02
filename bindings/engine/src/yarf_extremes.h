// Extreme quantiles of a regression: a generalized Pareto distribution, fitted with the weights of a forest
#ifndef YARF_EXTREMES_H
#define YARF_EXTREMES_H

#include "yarf_forest.h"

namespace yarf {

// The generalized Pareto distribution of excesses z > 0: P(Z > z) = (1 + shape z / scale)^(-1 / shape), or exp(-z / scale) if the shape is 0. A shape above 0 is a heavy tail, and one below 0 has an end at -scale / shape
struct ParetoTail {
  double scale = MISSING, shape = MISSING;
};

const double LOWEST_SHAPE = -0.9, HIGHEST_SHAPE = 3;  // there is no maximum of the likelihood below -1, and the search needs an end

// The scale and the shape with the smallest
//   sum_i weights_i (log scale + (1 + 1 / shape) log(1 + shape z_i / scale)) + penalty (shape - center)^2
// among shapes from LOWEST_SHAPE to HIGHEST_SHAPE. penalty: from 0; infinity: the shape is `center`. z and weights: above 0. MISSING if there are none. For each shape, the best scale is the only root of a function
// that falls, and the best shape is searched for on a grid and then by golden sections, so nothing depends on where a search starts.
ParetoTail fit_pareto_tail(const std::vector<double>& z, const std::vector<double>& weights, double penalty, double center);

// The z that is exceeded with this probability (above 0, at most 1)
double pareto_excess(const ParetoTail& tail, double probability);

struct ExtremeOptions {
  double from = 0.8;      // the probability tau_n of the intermediate quantile, between 0 and 1
  double penalty = 1;  // lambda_n. The paper has 0.01 or less, with which the quantiles for 0.999 were often far too high: see benchmarking/extreme_quantiles
};

struct ExtremeQuantiles {
  std::vector<double> values;          // n_star x alphas, column-major. NaN: no tree predicts the row, or no response above its threshold has a weight for it
  std::vector<double> threshold;       // for each row, the quantile for `from`
  std::vector<ParetoTail> tails;       // for each row, of what is above it
  std::vector<double> num_effective;   // for each row, how many responses above their thresholds count for it: (sum of the weights)^2 / sum of their squares
  ParetoTail of_all;                   // the same weight for each observation (or its own), without a penalty; its shape is what the others are drawn to
  int num_excesses = 0;                // responses above their out-of-bag thresholds
  int num_missing = 0;                 // observations with a response and a weight that are never out of bag, so they have no threshold and do not count
};

// Extremal random forests: Gnecco, Terefe and Engelke (2024), Extremal random forests, https://doi.org/10.1080/01621459.2023.2300522, algorithm 1 with the penalty of equation 3.9.
// The excess of observation i is z_i = y_i - q(x_i), where q(x_i) is the quantile for `from` of its responses by ForestModel::quantiles(), with the trees for which i is out of bag: with all trees, y_i would pull it up.
// For a row x, the weights w_i(x) are those of all trees (add_shares()), and the scale and shape have the smallest sum_i w_i(x) l(z_i) / (1 - from) + penalty (shape - shape of all)^2 over the z_i above 0, where l is
// minus the logarithm of the density. The quantile for alpha is q(x) + scale / shape (((1 - alpha) / (1 - from))^-shape - 1), equation 2.5.
//
// X: n_star x p, column-major. alphas: from options.from and below 1.
// Throws std::invalid_argument for wrong arguments, a classification, trees that can depend on each other (a hook prepare_tree), if no observation is out of bag, and if no response is above its threshold.
ExtremeQuantiles extreme_quantiles(ForestModel& model, const double* X, int n_star, const std::vector<double>& alphas, const ExtremeOptions& options, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
