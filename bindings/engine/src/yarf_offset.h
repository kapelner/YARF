// Regression-enhanced random forests: a ridge regression takes the linear part, a forest is fitted to its residuals, and the predictions are added
#ifndef YARF_OFFSET_H
#define YARF_OFFSET_H

#include "yarf_data.h"
#include "yarf_forest.h"

namespace yarf {

// Zhang, Nettleton and Zhu (2017), Regression-enhanced random forests, https://arxiv.org/abs/1904.10416, section 2, steps 2, 3 and 5. They take the lasso. Here it is a ridge regression, whose predictions
// without an observation are known without fitting it again, so that the out-of-bag errors of the sum can be honest.

// The columns of the regression, from the features of the trees: the numeric features, a dummy for each level of each factor, also of those that are one feature for the trees (Feature::GROUPED), and
// for each column of the data in `with_indicator` whether it is missing.
class LinearColumns {
 public:
  // columns: those of the training data. Their values are not used
  LinearColumns(std::vector<DataColumn> columns, std::vector<int> with_indicator);
  std::size_t size() const { return columns_.size(); }
  std::size_t num_features() const { return num_features_; }  // of the trees
  int num_data_columns() const { return num_data_columns_; }
  const std::vector<int>& with_indicator() const { return with_indicator_; }
  std::vector<std::string> names() const;
  // Row i of X (n x num_features(), column-major). NaN where nothing is known: a missing value, or a level that the training data do not have, which is 0 in all dummies
  void read(const double* X, int n, int i, std::vector<double>& values) const;

 private:
  enum class Kind { VALUE, DUMMY, LEVEL, INDICATOR };
  struct Column {
    Kind kind;
    int feature;      // the first one of the column of the data for INDICATOR
    int level;        // LEVEL: 1 if the feature has this value
    int data_column;
    std::string name;
  };
  std::vector<Column> columns_;
  std::vector<int> with_indicator_;
  std::size_t num_features_ = 0;
  int num_data_columns_ = 0;
};

// Which columns of the data have a missing value in these rows
std::vector<int> columns_with_missing_values(const std::vector<DataColumn>& columns, const double* X, int n);

// constant + the sum of coefficient times (value - mean). A value that is not known counts as the mean, so it adds nothing
struct LinearPart {
  double constant = 0;
  std::vector<double> means, coefficients;  // for each of the LinearColumns
  double intercept() const;                 // where all values are 0
};
std::vector<double> linear_predictions(const LinearPart& part, const LinearColumns& columns, const double* X, int n);

// Which of several penalties has the lowest mean error, the first one of equally good ones. The same observations choose it and judge it, so its error is a little too low. As in tune() of yarf_studies.h, optimism says by how much: one half
// of the rows chooses and the other half judges, and the other way round, and the mean of both errors is compared with that of the best. Never negative.
struct PenaltyChoice {
  int best = 0;
  double optimism = MISSING;
};
// errors: of each row for each penalty. NaN: there is none. Rows without one for the first penalty do not count, and a penalty that has none where this has one is not chosen. weights: or empty
PenaltyChoice choose_penalty(const std::vector<std::vector<double>>& errors, const std::vector<double>& weights, const std::vector<char>& in_first_half);
// About a half of the rows, by the seed, with all or none of a cluster
std::vector<char> half_of_rows(int n, std::int64_t seed, const std::vector<int>& clusters);

// The ridge regression for any penalty. It minimizes the weighted mean of the squared errors plus the penalty times the sum of the squared coefficients, for columns with mean 0 and variance 1 and an
// intercept that is not shrunk. Observations without a response or with weight 0 do not count. Constant columns get the coefficient 0. Takes about min(n, columns)^3 steps once, and n times columns for each penalty.
class OffsetRegression {
 public:
  // X: as for LinearColumns::read(). weights, clusters (from 0): or empty. Throws std::invalid_argument for infinite numbers and if no observation counts
  OffsetRegression(const double* X, const LinearColumns& columns, std::vector<double> y, const std::vector<double>& weights, const std::vector<int>& clusters, const Poll& poll);

  struct Fit {
    double penalty = 0;
    LinearPart part;
    std::vector<double> fitted;   // for all rows
    std::vector<double> without;  // what the regression without the observation, or without its whole cluster, predicts for it. Exact, but for the means and variances of the columns, which stay as they are. NaN: not to be had
    // By how much the coefficients, in the directions of the regression, fall if the observation or cluster is left out: a row for each block of observations. For out_of_bag()
    std::vector<double> changes;
  };
  // penalty > 0; infinity: the mean alone
  Fit fit(double penalty) const;
  std::vector<double> squared_errors(const Fit& fit) const;  // (y - without)^2. NaN for rows that do not count
  // of the regression alone
  PenaltyChoice best_penalty(const std::vector<double>& candidates, const std::vector<char>& in_first_half) const;

  // The predictions of the sum for the training data, each by what has not seen the observation, or its cluster: the regression without it, plus the trees for which it is out of bag. The forest was fitted to y - fitted. These
  // residuals of the other observations know the observation too, through the coefficients. If the forest is a mean of means, their values are replaced by those of the regression without it, which moves the
  // mean of a leaf by the mean of the products of its rows with `changes`. What stays is that the observation had a say in the choice of the splits. (Without this step the errors would be a little too large, not too
  // small: an observation that pulls the line up pulls the residuals of its neighbors down.) Other forests, with custom predictions or medians, are taken as they are. NaN where there is no out-of-bag prediction.
  std::vector<double> out_of_bag(const Fit& fit, ForestModel& model, int num_threads, const Poll& poll) const;

  int n() const { return n_; }
  const std::vector<double>& y() const { return y_; }

 private:
  int n_;
  std::vector<double> y_, w_;       // w_: sum to 1; 0 for those that do not count
  std::vector<double> means_, deviations_;  // deviations_: 0 for a constant column
  std::size_t K_ = 0;               // the directions: the intercept, and the eigenvectors
  std::vector<double> eigenvalues_; // of each direction; of the intercept: 1
  std::vector<double> directions_;  // K_ - 1 for each column
  std::vector<double> scores_;      // K_ for each row
  std::vector<double> gamma_;       // the products of the scores and the responses
  std::vector<std::vector<int>> blocks_;  // the rows that are left out together
  std::vector<int> block_of_row_;
};

// From the largest: for the regression alone, or for the sum with a forest, where each one costs a forest. The first is infinite, a forest without a regression
std::vector<double> offset_penalties(bool of_the_sum);

// How far the predictions are from the responses, with weights if there are any. Rows without a response or with weight 0 do not count
struct OffsetErrors {
  int num_missing = 0;  // rows that count, without a prediction
  double rmse = MISSING, mae = MISSING, r_squared = MISSING;
};
OffsetErrors offset_errors(const std::vector<double>& y, const std::vector<double>& y_hat, const std::vector<double>& weights);

// The custom out-of-bag costs of the predictions of the sum for these responses, not for the residuals that the forest has. As in OobSummary
struct OffsetCosts {
  std::vector<double> costs;  // 0 without a prediction
  double total = MISSING, average = MISSING, median = MISSING;
};
OffsetCosts offset_costs(ForestModel& model, const std::vector<double>& y, const std::vector<double>& y_hat);

}  // namespace yarf

#endif
