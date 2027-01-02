// Causal forests: the effect of a treatment as a function of the features, its average, and whether it differs between observations
#ifndef YARF_CAUSAL_H
#define YARF_CAUSAL_H

#include "yarf_forest.h"
#include "yarf_standard_errors.h"

namespace yarf {

// Two forests predict the response y and the treatment w from the features, out of bag. Here y~ and w~ are what is left of both, and v are the weights of the observations. The effect is the slope of y~ on w~
// (Robinson 1988; Athey, Tibshirani and Wager 2019, Generalized random forests, https://doi.org/10.1214/18-AOS1709, section 6; Nie and Wager 2021, https://doi.org/10.1093/biomet/asaa076).

// The responses y~ / w~ with the weights v w~^2, for a third forest. In each node the weighted mean is the slope through the origin, sum(v w~ y~) / sum(v w~^2), and the weighted sum of squares is that of its errors,
// sum(v (y~ - slope w~)^2), up to a constant. So the split that lowers it most is the one with the largest S_L S_R / (S_L + S_R) (slope_L - slope_R)^2, with S the sums of v w~^2 on both sides.
// That is the criterion of the gradients of generalized random forests (equations 9 and 20 there) but for two things: a side counts by its S and not by its number of observations, and the line goes
// through the origin, as the means of y~ and w~ are about 0 if the first two forests are good.
struct SlopeResponses {
  std::vector<double> y, weights;
};
// Observations with a w~ of almost 0 (up to 1e-7 times the root of the mean square) say nothing about a slope: they get the response and the weight 0, and so do those whose y~ or w~ is NaN. weights: or empty. Throws
// std::invalid_argument if no observation is left, so that the treatment is known from the features.
SlopeResponses slopes_as_responses(const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights);

// The slope at the rows of X of y~ on w~ with an intercept, with the weights alpha that the forest gives to the observations (see yarf_weights.h; v counts in them, w~^2 does not):
//   sum alpha (w~ - W) (y~ - Y) / sum alpha (w~ - W)^2, with the means W = sum alpha w~ and Y = sum alpha y~                       (equation 19 of the paper)
// The intercept makes up for first forests that are wrong in the neighborhood. only_oob: for the training data, by the trees that have the observation in neither half. NaN where the treatment does not vary.
std::vector<double> causal_effects(ForestModel& model, const double* X, int n_star, bool only_oob, const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights, int num_threads,
                                   const Poll& poll);
// Their standard errors by the delta method: the effect is changed by the observations of the leaf of tree b as by the mean psi_b over the leaf of (w~ - W) (y~ - Y - effect (w~ - W)) / sum alpha (w~ - W)^2. The mean of
// psi_b over the trees is 0, and its variance over training sets is estimated like that of the predictions of any forest.
StandardErrors causal_standard_errors(ForestModel& model, const double* X, int n_star, const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& weights,
                                      const StandardErrorOptions& options, int num_threads, const Poll& poll);

// What the average effect needs to know of each observation: y and w themselves, what the first two forests say about them (y_hat, w_hat), and the effect, all out of bag
struct CausalObservations {
  std::vector<double> y, w, y_hat, w_hat, effects;
  std::vector<double> variances;  // of w given the features. Empty for a treatment that is 0 or 1, where it is w_hat (1 - w_hat)
  std::vector<double> weights;    // or empty
  std::vector<int> clusters;      // from 0, or empty
};
// Whose average: all observations, the treated or the untreated ones, or all with the weights w_hat (1 - w_hat) (the variance of the treatment), which are small where there is little to compare with
enum class CausalTarget { ALL = 0, TREATED = 1, CONTROL = 2, OVERLAP = 3 };
struct AverageEffect {
  double estimate = MISSING, standard_error = MISSING;
  int num_rows = 0;     // that count: those with all numbers known and a weight above 0
  int num_bounded = 0;  // treated observations with a propensity below LOWEST_PROPENSITY or untreated ones with more than 1 minus it, whose weight was bounded by it
};
constexpr double LOWEST_PROPENSITY = 0.001;
// The augmented inverse propensity weighted score of each observation (Robins, Rotnitzky and Zhao 1994), whose mean is the average effect, if y_hat or w_hat is right (and the other one not too wrong):
//   effect + (w - w_hat) / variance * (y - y_hat - (w - w_hat) effect)
// NaN where something is not known
std::vector<double> effect_scores(const CausalObservations& data, int* num_bounded);
// ALL: the weighted mean of the scores. TREATED and CONTROL: the same idea, where the arm of the target stands for itself and the other arm is weighted to look like it, with weights that add up to 1.
// OVERLAP: the slope of y - y_hat on w - w_hat, with an intercept. The standard errors take the observations, or clusters, as independent, and the first two forests as known: their errors matter less, by the double robustness.
AverageEffect average_effect(const CausalObservations& data, CausalTarget target);

// A linear regression by least squares with weights, and standard errors that allow for errors of any variance: HC3 (MacKinnon and White 1985), or for clusters the sandwich with the factor G / (G - 1) (n - 1) / (n - k)
struct RobustRegression {
  std::vector<double> coefficients, standard_errors;
  int num_rows = 0, num_units = 0;
};
// columns: k columns of n numbers, with one of ones if there is to be an intercept. Rows with a NaN do not count. Throws std::invalid_argument if the columns depend on each other or there are too few rows.
RobustRegression robust_regression(const std::vector<std::vector<double>>& columns, const std::vector<double>& y, const std::vector<double>& weights, const std::vector<int>& clusters);

// For a test whether effects differ: the effects were predicted without these observations, by a forest that has seen others. z = b / its standard error in the regression
//   y~ = a w~ m + b w~ (effect - m) + error, with the weighted mean m of the effects,
// which is 1 on average if the effects are right, and 0 if they do not go together with the true ones (Chernozhukov, Demirer, Duflo and Fernandez-Val 2017, https://arxiv.org/abs/1712.04802, the best linear predictor).
// Without differences, z is about normal. NaN if the predicted effects are all the same, or there are too few observations.
double effect_differences(const std::vector<double>& y, const std::vector<double>& w, const std::vector<double>& effects, const std::vector<double>& weights, const std::vector<int>& clusters);

// P(Z > z) for a normal distribution, and the z with P(Z <= z) = p for 0 < p < 1. The same on every system
double normal_tail(double z);
double normal_quantile_of(double p);

}  // namespace yarf

#endif
