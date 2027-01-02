// The two methods for prototypes.R. Not a part of the package, and only as good as a comparison needs: one thread, no checks.
#include <Rcpp.h>
#include <cmath>
#include <vector>

using Rcpp::IntegerMatrix;
using Rcpp::IntegerVector;
using Rcpp::List;
using Rcpp::LogicalVector;
using Rcpp::NumericMatrix;
using Rcpp::NumericVector;

namespace {

const double NEGLIGIBLE = 1e-5;  // leaves with a smaller probability are left out

// Phi(z) from a table, to about 1e-7
class NormalTable {
 public:
  NormalTable() : values_(2 * REACH * STEPS + 2) {
    for (std::size_t k = 0; k < values_.size(); k++) {
      values_[k] = 0.5 * std::erfc(-(static_cast<double>(k) / STEPS - REACH) / std::sqrt(2.0));
    }
  }
  double operator()(double z) const {
    if (z <= -REACH) return 0;
    if (z >= REACH) return 1;
    const double at = (z + REACH) * STEPS;
    const int k = static_cast<int>(at);
    return values_[k] + (at - k) * (values_[k + 1] - values_[k]);
  }

 private:
  static const int REACH = 6, STEPS = 1000;
  std::vector<double> values_;
};
const NormalTable normal;

// z times the normal density: minus the derivative of Phi((u - x) / width) for log(width)
double z_density(double z) { return std::isfinite(z) ? z * 0.3989422804014327 * std::exp(-0.5 * z * z) : 0; }

// A tree as vectors, in the order of cpp_tree_nodes(): feature from 0, -1 for a leaf; left and right are places in the vectors
struct FlatTree {
  IntegerVector feature, left, right;
  LogicalVector on_missing, missing_right;
  NumericVector value, y;
};

// Equations 4 and 5 of Liu et al. by one walk through the tree: what is below a node gets the probability that a point drawn around x lands there
class Walk {
 public:
  Walk(const FlatTree& tree, int p) : tree_(tree), low_(p, 0), high_(p, 1), low_z_(p, R_NegInf), high_z_(p, R_PosInf) {}

  // width: of the kernel for each feature; 0: no smoothing. gradient: by the logarithms of the widths, or nullptr
  double predict(const double* x, const double* width, double* gradient) {
    x_ = x;
    width_ = width;
    gradient_ = gradient;
    smoothed_.clear();
    return visit(0, 1);
  }

 private:
  double visit(int node, double probability) {
    const int j = tree_.feature[node];
    if (j < 0) {
      const double value = probability * tree_.y[node];
      if (gradient_ != nullptr) {
        for (int k : smoothed_) {
          gradient_[k] += value * (z_density(low_z_[k]) - z_density(high_z_[k])) / (high_[k] - low_[k]);
        }
      }
      return value;
    }
    const bool missing = std::isnan(x_[j]);
    if (tree_.on_missing[node] || missing || width_[j] <= 0) {
      const bool right = tree_.on_missing[node] ? missing == static_cast<bool>(tree_.missing_right[node]) : missing ? static_cast<bool>(tree_.missing_right[node]) : x_[j] > tree_.value[node];
      return visit(right ? tree_.right[node] : tree_.left[node], probability);
    }
    const double z = (tree_.value[node] - x_[j]) / width_[j], cut = normal(z);
    const double low = low_[j], high = high_[j], low_z = low_z_[j], high_z = high_z_[j];
    const bool first = !std::isfinite(low_z) && !std::isfinite(high_z);
    if (first) smoothed_.push_back(j);
    double result = 0;
    const double to_left = probability * (cut - low) / (high - low), to_right = probability * (high - cut) / (high - low);
    if (to_left > NEGLIGIBLE) {
      high_[j] = cut;
      high_z_[j] = z;
      result += visit(tree_.left[node], to_left);
      high_[j] = high;
      high_z_[j] = high_z;
    }
    if (to_right > NEGLIGIBLE) {
      low_[j] = cut;
      low_z_[j] = z;
      result += visit(tree_.right[node], to_right);
      low_[j] = low;
      low_z_[j] = low_z;
    }
    if (first) smoothed_.pop_back();
    return result;
  }

  const FlatTree& tree_;
  std::vector<double> low_, high_, low_z_, high_z_;  // the interval of each feature here, as probabilities and in widths from x
  std::vector<int> smoothed_;
  const double *x_ = nullptr, *width_ = nullptr;
  double* gradient_ = nullptr;
};

}  // namespace

// Smoothed predictions. widths: a column for each tree, or one for all. leaves: of each row (rows) in each tree (columns), below 0 where the tree must not be used. pooled: is the loss that of single
// trees, as in the paper, and not that of their mean? y: only for the gradients of the mean squared error by the logarithms of the widths, which have the shape of widths
// [[Rcpp::export]]
List smooth_trees(List trees, NumericMatrix X, IntegerMatrix leaves, NumericMatrix widths, bool pooled, Rcpp::Nullable<NumericVector> y = R_NilValue) {
  const int n = X.nrow(), p = X.ncol(), T = trees.size();
  const bool one_for_all = widths.ncol() == 1, gradients = y.isNotNull();
  NumericVector responses = gradients ? NumericVector(y) : NumericVector(0);
  std::vector<FlatTree> flat;
  for (int t = 0; t < T; t++) {
    List tree = trees[t];
    flat.push_back({tree["feature"], tree["left"], tree["right"], tree["on_missing"], tree["missing_right"], tree["value"], tree["y"]});
  }
  std::vector<Walk> walks;
  for (int t = 0; t < T; t++) walks.emplace_back(flat[t], p);
  NumericVector y_hat(n, NA_REAL);
  NumericMatrix gradient(p, widths.ncol()), single(pooled ? n : 0, pooled ? T : 0);
  std::fill(single.begin(), single.end(), NA_REAL);
  std::vector<double> x(p), of_row(p);
  double num_used = 0;
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < p; j++) x[j] = X(i, j);
    std::fill(of_row.begin(), of_row.end(), 0);
    double sum = 0;
    int num = 0;
    for (int t = 0; t < T; t++) {
      if (leaves(i, t) < 0) continue;
      if (pooled) std::fill(of_row.begin(), of_row.end(), 0);
      const double value = walks[t].predict(x.data(), &widths(0, one_for_all ? 0 : t), gradients ? of_row.data() : nullptr);
      sum += value;
      num++;
      if (pooled) {
        single(i, t) = value;
        if (gradients) {
          for (int j = 0; j < p; j++) gradient(j, one_for_all ? 0 : t) += 2 * (value - responses[i]) * of_row[j];
        }
      }
    }
    if (num == 0) continue;
    y_hat[i] = sum / num;
    num_used += pooled ? num : 1;
    if (gradients && !pooled) {
      for (int j = 0; j < p; j++) gradient(j, 0) += 2 * (sum / num - responses[i]) * of_row[j] / num;
    }
  }
  if (gradients && num_used > 0) gradient = gradient / num_used;
  return List::create(Rcpp::_["y_hat"] = y_hat, Rcpp::_["single"] = single, Rcpp::_["gradient"] = gradient);
}

// RanBu (equation 2 of Mendonca dos Santos et al.): weights exp(-(d / h)^2) of all training observations, where d is the share of the trees in which the two are in different leaves. A column for
// each h. leaves: below 0 where the tree must not be used. of_training: are the rows those of the training data, so that each is left out of its own prediction?
// [[Rcpp::export]]
NumericMatrix ranbu(IntegerMatrix leaves, IntegerMatrix training_leaves, NumericVector y, NumericVector h, bool of_training) {
  const int n = leaves.nrow(), m = training_leaves.nrow(), T = leaves.ncol();
  NumericMatrix y_hat(n, h.size());
  std::fill(y_hat.begin(), y_hat.end(), NA_REAL);
  std::vector<int> same(m);
  for (int i = 0; i < n; i++) {
    std::fill(same.begin(), same.end(), 0);
    int num = 0;
    for (int t = 0; t < T; t++) {
      const int leaf = leaves(i, t);
      if (leaf < 0) continue;
      num++;
      const int* others = &training_leaves(0, t);
      for (int k = 0; k < m; k++) same[k] += others[k] == leaf;
    }
    if (num == 0) continue;
    int most = 0;
    for (int k = 0; k < m; k++) {
      if (!of_training || k != i) most = std::max(most, same[k]);
    }
    const double closest = 1 - static_cast<double>(most) / num;
    for (int l = 0; l < h.size(); l++) {
      double sum = 0, total = 0;
      for (int k = 0; k < m; k++) {
        if (of_training && k == i) continue;
        const double d = 1 - static_cast<double>(same[k]) / num, weight = std::exp(-(d * d - closest * closest) / (h[l] * h[l]));
        sum += weight * y[k];
        total += weight;
      }
      y_hat(i, l) = sum / total;
    }
  }
  return y_hat;
}
