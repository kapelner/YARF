// Mixed-effects random forests: a forest for what all clusters have in common, and random effects for how each cluster differs. No random numbers but those of the forests and of the folds
#ifndef YARF_MIXED_H
#define YARF_MIXED_H

#include "yarf_forest.h"
#include "yarf_linear.h"

namespace yarf {

// The model is y = f(x) + z'b + error, where z is 1 and the values of the slopes, b is normal with mean 0 and one draw for each cluster, and the errors are independent and normal: equation 3.1 of
// Hajjem (2010), Mixed effects trees and forests for clustered data, thesis, HEC Montreal, chapter 3, http://biblos.hec.ca/biblio/theses/003002.PDF, published as Hajjem, Bellavance and Larocque (2014),
// Mixed-effects random forest for clustered data, https://doi.org/10.1080/00949655.2012.741599.
struct MixedOptions {
  std::vector<int> clusters;   // for each row 0, 1, ...
  std::vector<double> slopes;  // the features with a random slope: a column of n numbers for each, none missing
  int num_slopes = 0;
  int min_iterations = 6, max_iterations = 50;  // forests
  int em_steps = 1000;      // at most so many for each forest; 1 is the algorithm of the paper
  double tolerance = 0.001;  // of the deviance for each row, see MixedModel::converged
  int num_folds = 5;  // for the honest errors: 0 for none, or at least 3
  std::int64_t seed = 0;
};

// What is known of the clusters. The first of the q effects is the intercept
struct RandomEffects {
  int num_effects = 1;
  std::vector<double> values;  // a column of one number for each cluster, for each effect
  std::vector<double> covariance;  // q x q
  double residual_variance = 0;
};

// after the EM steps with the forest of this iteration
struct MixedIteration {
  double deviance = MISSING;  // -2 times the log-likelihood of y, if the out-of-bag predictions were the true f
  double gll = MISSING;       // the generalized log-likelihood of the paper (equation 3.2). It has no lower limit if a variance goes to 0, and is MISSING if one is 0
  double residual_variance = MISSING;
  std::vector<double> variances;  // of the effects
  int num_steps = 0;
};

struct MixedModel {
  std::unique_ptr<ForestModel> forest;  // the last one
  std::vector<double> y;                // the responses that it was fitted to: without the random effects of the iteration before
  RandomEffects effects;
  std::vector<MixedIteration> history;
  // the means of the deviance and of the variances over the last three iterations differ from those over the three before by at most the tolerance (of the variances: 1% of what they and the errors explain), or by no more than by chance
  bool converged = false;
  int num_without_prediction = 0;  // rows without an out-of-bag prediction, which say nothing about the effects

  // Honest predictions of all rows, by models that did not see the row in any step; empty without folds
  std::vector<double> known_cluster;  // by a model that saw others of the cluster; MISSING if there are none
  std::vector<double> new_cluster;    // by a model that did not see the cluster
  int num_folds_converged = 0;
};

// The fold in which a row is left out alone, while other rows of its cluster stay, and the one in which its whole cluster is. They always differ, so each fold does both at once
struct MixedFolds {
  std::vector<int> of_row;      // -1 for the only row of a cluster
  std::vector<int> of_cluster;  // for each cluster
};
MixedFolds mixed_folds(const std::vector<int>& clusters, int num_folds, std::int64_t seed);

// EM steps for given predictions of f: residuals = y - f, where MISSING rows do not count. `effects` has the variances to begin with, or no covariance. Then half of the variance of the residuals goes to the errors, and the other
// half in equal parts to the effects, so that the unit of y does not matter. (The paper begins with 1 for all.) The steps are those of the paper: the best predictions of the effects, then the
// variances (steps 1 iii and 2). They end after max_steps, or when the deviance falls by at most `tolerance` for each row. All is done with q x q matrices, however large a cluster is.
MixedIteration mixed_em(const std::vector<double>& residuals, const MixedOptions& options, int max_steps, double tolerance, RandomEffects& effects);

// z'b for rows of these clusters; 0 for the cluster -1, a new one, whose slopes may be missing. slopes: as in MixedOptions
std::vector<double> random_part(const RandomEffects& effects, const std::vector<int>& clusters, const std::vector<double>& slopes);

// model: a regression that need not be built, with the responses, settings and custom functions. Every forest is fitted with these, and with the same samples and random numbers, to the responses
// without the random effects that are known so far; its out-of-bag predictions are the f of the next EM steps. on_iteration: called with the number of the fold (-1: all rows) after each forest. Throws std::invalid_argument
// if the variances cannot be told apart, or if a prediction of the forest is not one number.
typedef std::function<void(int, const MixedIteration&)> OnMixedIteration;
MixedModel fit_mixed(const ForestModel& model, const MixedOptions& options, const OnMixedIteration& on_iteration, int num_threads, const Poll& poll);

}  // namespace yarf

#endif
