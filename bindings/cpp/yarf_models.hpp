// What is made of several forests: boosting, a linear part, random effects, counts with many zeros, outliers, the search for settings, ROC curves. As in yarf.hpp, arguments and results have the names of the R package.
#ifndef YARF_MODELS_HPP
#define YARF_MODELS_HPP

#include "yarf.hpp"

namespace yarf {
namespace api {

// YARF_boost_once(): a forest, and a second one for its out-of-bag residuals
class BoostedModel {
 public:
  // The arguments of YARF(), and `second` (a list of arguments that differ for the second forest) and oob_folds
  static BoostedModel fit(const Arguments& arguments, const Caller& caller);
  Value predict(const Arguments& arguments, const Caller& caller) const;  // new_data, type, se, interval, level
  const Results& results() const { return results_; }                     // the honest errors; empty without them
  std::string summary() const;
  const Model& first() const { return first_; }
  const Model& second() const { return second_; }
  // of a model that was saved: its parts, and results()
  static BoostedModel assemble(Model first, Model second, Results results);

 private:
  Model first_, second_;
  Results results_ = Value::list();
};

// YARF_offset(): a ridge regression, and a forest for its residuals
class OffsetModel {
 public:
  static OffsetModel fit(const Arguments& arguments, const Caller& caller);  // penalty, penalty_trees and the arguments of YARF()
  Value predict(const Arguments& arguments, const Caller& caller) const;     // new_data, type, interval, level
  const Results& results() const { return results_; }                        // the components of the model in R, but for the forest
  std::string summary() const;
  const Model& forest() const { return forest_; }
  static OffsetModel assemble(Model forest, Results results);

 private:
  Model forest_;
  Results results_ = Value::list();
};

// YARF_local_linear(): a ridge regression at each new observation, with the weights that a forest gives to the training data
class LocalLinearModel {
 public:
  // features, stepwise, penalty. The forest must be a regression that is complete
  static LocalLinearModel fit(const Model& forest, const Arguments& arguments, const Caller& caller);
  Value predict(const Arguments& arguments, const Caller& caller) const;  // new_data, type, interval, level
  const Results& results() const { return results_; }                     // the components of the model in R, but for the forest
  std::string summary() const;
  const Model& forest() const { return forest_; }
  static LocalLinearModel assemble(Model forest, Results results);

 private:
  Model forest_;
  Results results_ = Value::list();
};

// YARF_isolation(): outliers without a response, by how few random splits separate them from the others
class IsolationModel {
 public:
  static IsolationModel fit(const Arguments& arguments, const Caller& caller);  // X, num_trees, sample_size, max_depth, seed, verbose, and those arguments of YARF() that have a meaning without a response
  Value predict(const Arguments& arguments, const Caller& caller) const;        // new_data, type
  const Results& results() const { return results_; }                           // the components of the model in R, but for the forest
  std::string summary(const Arguments& arguments = Arguments()) const;          // num: how many of the highest scores
  const Model& forest() const { return forest_; }                               // its response is random, so its predictions and errors mean nothing
  static IsolationModel assemble(Model forest, Results results);

 private:
  Model forest_;
  Results results_ = Value::list();
};

// YARF_ordinal(): a regression forest for the scores of ordered classes, whose predictions are cut into classes
class OrdinalModel {
 public:
  static OrdinalModel fit(const Arguments& arguments, const Caller& caller);  // y: an ordered factor; scores, classes, measure, folds and the arguments of YARF()
  Value predict(const Arguments& arguments, const Caller& caller) const;      // new_data, type
  const Results& results() const { return results_; }                         // the components of the model in R, but for the forest
  std::string summary() const;
  const Model& forest() const { return forest_; }
  static OrdinalModel assemble(Model forest, Results results);

 private:
  Model forest_;
  Results results_ = Value::list();
};

// YARF_causal(): the effect of a treatment as a function of the features, from a forest for what two others leave of the response and the treatment
class CausalModel {
 public:
  // X, y, treatment, y_hat, propensity, outcome_forest, propensity_forest (lists of arguments of YARF() for the first two forests), and the arguments of YARF() for the third
  static CausalModel fit(const Arguments& arguments, const Caller& caller);
  Value predict(const Arguments& arguments, const Caller& caller) const;           // new_data, se, se_calibrate
  Results average_effect(const Arguments& arguments, const Caller& caller) const;  // target, level
  Results heterogeneity(const Arguments& arguments, const Caller& caller) const;   // features
  const Results& results() const { return results_; }                              // the components of the model in R, but for the forest
  std::string summary() const;
  const Model& forest() const { return forest_; }
  static CausalModel assemble(Model forest, Results results);

 private:
  Model forest_;
  Results results_ = Value::list();
};

// YARF_mixed(): a forest, and random effects of clusters
class MixedModel {
 public:
  static MixedModel fit(const Arguments& arguments, const Caller& caller);  // clusters, random, sample_clusters, min_iterations, ..., and the arguments of YARF()
  Value predict(const Arguments& arguments, const Caller& caller) const;    // new_data, clusters, random_effects
  const Results& results() const { return results_; }
  std::string summary() const;
  const Model& forest() const { return forest_; }
  static MixedModel assemble(Model forest, Results results);

 private:
  Model forest_;
  Results results_ = Value::list();
};

// YARF_counts(): a forest for zero or not, and one for the counts above zero; or a single one for counts, with the Poisson deviance
class CountsModel {
 public:
  // exposure, zero_forest, zero and counts (lists of arguments that differ for one of the two forests), and the arguments of YARF()
  static CountsModel fit(const Arguments& arguments, const Caller& caller);
  Value predict(const Arguments& arguments, const Caller& caller) const;  // new_data, type, exposure
  const Results& results() const { return results_; }                     // the components of the model in R, but for the forests
  std::string summary() const;
  const Model& zero() const { return zero_; }      // no model if there is a single forest
  const Model& counts() const { return counts_; }  // the forest for the counts above zero, or the single one
  static CountsModel assemble(Model zero, Model counts, Results results);

 private:
  Model zero_, counts_;
  Results results_ = Value::list();
};

struct Tuned {
  Model model;      // the best forest
  Results results;  // best, results (a table), error, corrected_error, error_type
};
Tuned tune(const Arguments& arguments, const Caller& caller);  // the arguments of YARF_tune() and YARF()
std::string summary_of_tuning(const Results& results, int num_rows = 5);

// model_fit_test(): whether a forest finds something in the residuals of another model. X, y; fitted: the predictions of that model for X, without which it is a linear regression; num_permutation_samples, plot, and the
// arguments of YARF(). Returns what Model::importance_test() does
Results model_fit_test(const Arguments& arguments, const Caller& caller);

// YARFROC(): a table with the two metrics and p_pos. on_step gets the points so far as "points"
Results roc(const Arguments& arguments, const Caller& caller);
double area_under_curve(const Arguments& arguments);  // x, y

}  // namespace api
}  // namespace yarf

#endif
