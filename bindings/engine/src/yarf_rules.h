// SIRUS: a short, stable list of rules instead of a forest
#ifndef YARF_RULES_H
#define YARF_RULES_H

#include "yarf_forest.h"

namespace yarf {

// Bénard, Biau, Da Veiga and Scornet (2021, Interpretable random forests via rule extraction, https://arxiv.org/abs/2004.14841). For regressions, and for two classes, whose second one has the response 1 and the others 0.
// 1. A forest of small trees, which split only at the quantiles of the features. So trees for other samples have the same splits often.
// 2. Each node but the root is a rule: the conditions on the way to it. The rules that are in the largest shares of the trees are kept, if the share is above a threshold.
// 3. A rule that is a linear combination of more frequent ones (and a constant) on the training data tells nothing new and is left out.
// 4. A rule predicts the mean response of the observations for which it holds, and otherwise that of the others. The prediction is a constant plus the weighted sum of the rules, by a ridge regression whose weights are not negative.
struct RuleOptions {
  int depth = 2;            // conditions of a rule, at most
  int num_quantiles = 10;   // splits are at the 1/10, 2/10, ..., 9/10 quantiles. A feature with fewer values is split between any of them
  int num_trees = 1000;
  int max_rules = 25;
  // Rules in more than this share of the trees are kept, though never more than max_rules. MISSING: by cross-validation, of those with 1, ..., max_rules rules, the one that is closest to an unexplained variance of 0 and a
  // stability of 0.9 (as in the supplement of the paper)
  double min_frequency = MISSING;
  int num_folds = 10;  // of whole clusters. Also for the penalty of the ridge regression, with the rules as they are
  std::int64_t seed = 0;
};

struct Condition {
  int feature = 0;
  double value = 0;           // the smallest value of the training data that is on the right, or MISSING: only whether the value is missing counts
  bool below = true;          // must the feature be below the value? With value MISSING: must it not be missing?
  bool missing_holds = false;  // does the condition hold for a missing value? Of features without any in the training data always false
  bool holds(double x) const { return is_missing(x) ? missing_holds : is_missing(value) ? below : (x < value) == below; }
};

struct Rule {
  std::vector<Condition> conditions;  // each feature and side once, in the order of the features
  double frequency = 0;               // the share of the trees that have it
  double weight = 0;                  // in the prediction
  double if_true = MISSING, if_false = MISSING;  // the means
  int num_true = 0;                   // the observations for which it holds
};

struct RuleList {
  std::vector<Rule> rules;  // the most frequent first
  double constant = 0, min_frequency = 0, penalty = 0;
  // of the cross-validation, for each threshold that was tried, from few to many rules
  struct Tried {
    double min_frequency = 0;
    int num_rules = 0;           // for all data
    double unexplained = 0;      // the squared error for the observations left out, as a part of the variance
    double stability = 0;        // the mean over all pairs of folds of 2 |A and B| / (|A| + |B|) for their lists A and B (Dice-Sorensen); 1 for two empty ones
  };
  std::vector<Tried> tried;  // empty if the threshold was given
  int chosen = -1;           // of these
  double predict(const double* x) const;  // of one observation with its p features
};

// The settings of the forest are those of the model, but for the depth of the trees and the values that are split at. Throws std::invalid_argument for more than two classes, factors whose levels are split in groups, given
// samples and custom functions other than for the out-of-bag cost and the aggregation, which play no role.
RuleList extract_rules(ForestModel& model, const RuleOptions& options, int num_threads, const Poll& poll);

// "size < 80 & not center": names of the features; is_level: for each, is it 0 or 1 for a level of a factor?
std::string text_of(const Rule& rule, const std::vector<std::string>& names, const std::vector<char>& is_level);

// The weights b >= 0 with the lowest sum(w (y - c - X b)^2) / sum(w) + penalty sum(b^2), and the constant c, which is not shrunk. X: a vector for each column. By coordinate descent
struct NonnegativeRidge {
  std::vector<double> weights;
  double constant = 0;
};
NonnegativeRidge nonnegative_ridge(const std::vector<std::vector<double>>& X, const std::vector<double>& y, const std::vector<double>& w, double penalty);

}  // namespace yarf

#endif
