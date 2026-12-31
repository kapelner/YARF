// Proximities, outliers and maps: see yarf_proximity.h
#include "yarf_forest.h"

#include "yarf_honest.h"
#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_proximity.h"

#include <map>
#include <numeric>

namespace yarf {

namespace {

std::vector<int> completed_trees(const ForestModel& model) {
  std::vector<int> trees;
  for (int t = 0; t < model.num_trees(); t++) {
    if (model.completed(t)) {
      trees.push_back(t);
    }
  }
  if (trees.empty()) {
    throw std::invalid_argument("there is no completed tree yet");
  }
  return trees;
}

// The leaf of each row in each of the trees
class LeavesOfRows {
 public:
  LeavesOfRows(ForestModel& model, const std::vector<int>& trees, const double* X, int n, int num_threads, const Poll& poll)
      : n_(X == nullptr ? model.n() : n), trees_(trees), ids_(static_cast<std::size_t>(n_) * model.num_trees()) {
    model.predict_node_ids(X == nullptr ? model.data().X.data() : X, n_, false, ids_.data(), num_threads, poll);
  }
  int n() const { return n_; }
  // k: the position of the tree in `trees`
  const int* in_tree(std::size_t k) const { return ids_.data() + static_cast<std::size_t>(trees_[k]) * n_; }

 private:
  int n_;
  const std::vector<int>& trees_;
  std::vector<int> ids_;
};

// For each leaf of each tree the rows in it
class RowsOfLeaves {
 public:
  struct Entry {
    int row;
    double weight;
  };
  // weight(tree, row): only the rows where it is positive
  template <class Weight>
  RowsOfLeaves(const LeavesOfRows& leaves, std::size_t num_trees, int num_threads, const Poll& poll, Weight weight) : starts_(num_trees), entries_(num_trees) {
    ForestModel::parallel_for(static_cast<int>(num_trees), num_threads, poll, [&](int k) {
      const int* leaf = leaves.in_tree(k);
      const int n = leaves.n();
      std::vector<double> weights(n);
      std::vector<std::size_t> starts(2 + *std::max_element(leaf, leaf + n), 0);
      for (int i = 0; i < n; i++) {
        weights[i] = weight(static_cast<std::size_t>(k), i);
        starts[leaf[i] + 1] += weights[i] > 0 ? 1 : 0;
      }
      std::partial_sum(starts.begin(), starts.end(), starts.begin());
      std::vector<Entry> entries(starts.back());
      std::vector<std::size_t> next = starts;
      for (int i = 0; i < n; i++) {
        if (weights[i] > 0) {
          entries[next[leaf[i]]++] = Entry{i, weights[i]};
        }
      }
      starts_[k] = std::move(starts);
      entries_[k] = std::move(entries);
    });
  }
  // f(entry) for each row in this leaf. A leaf that none of the rows reaches may be beyond the last one that is known.
  template <class F>
  void for_each(std::size_t k, int leaf, F f) const {
    if (static_cast<std::size_t>(leaf) + 1 < starts_[k].size()) {
      for (std::size_t at = starts_[k][leaf]; at < starts_[k][leaf + 1]; at++) {
        f(entries_[k][at]);
      }
    }
  }

 private:
  std::vector<std::vector<std::size_t>> starts_;  // for each tree and leaf
  std::vector<std::vector<Entry>> entries_;
};

// how much each row counts in the sample of a tree: how often it was drawn, times its weight. Class weights do not count, as in the probabilities
std::vector<std::vector<double>> weights_in_samples(ForestModel& model, const std::vector<int>& trees) {
  std::vector<std::vector<double>> result;
  for (int t : trees) {
    const Tree& tree = model.tree(t);
    std::vector<double> of_tree(model.n(), 0);
    for (int row : sample_of_leaves(tree, model.settings())) {
      of_tree[row] += model.observation_weight(tree, row);
    }
    result.push_back(std::move(of_tree));
  }
  return result;
}

// The proximities of single rows to all rows of a second data set
class ProximityRows {
 public:
  ProximityRows(ForestModel& model, Proximity type, const double* X1, int n1, const double* X2, int n2, int num_threads, const Poll& poll)
      : type_(type),
        trees_(completed_trees(model)),
        first_(model, trees_, X1, n1, num_threads, poll),
        other_second_(X1 == X2 ? nullptr : new LeavesOfRows(model, trees_, X2, n2, num_threads, poll)),
        in_samples_(type == Proximity::GAP ? weights_in_samples(model, trees_) : std::vector<std::vector<double>>()),
        rows_(second(), trees_.size(), num_threads, poll, [&](std::size_t k, int row) {
          return type == Proximity::GAP ? in_samples_[k][row] : type == Proximity::OOB && X2 == nullptr && !model.tree(trees_[k]).is_oob[row] ? 0.0 : 1.0;
        }) {
    if (type == Proximity::GAP && X2 != nullptr) {
      throw std::invalid_argument("the proximities of RF-GAP are to the training data");
    }
    std::vector<std::vector<double>>().swap(in_samples_);
    if (type != Proximity::LEAF) {
      for (int t : trees_) {
        oob_first_.push_back(X1 == nullptr ? &model.tree(t).is_oob : nullptr);
        oob_second_.push_back(X2 == nullptr ? &model.tree(t).is_oob : nullptr);
      }
    }
  }

  int num_second() const { return second().n(); }

  // `result` has num_second() numbers
  void compute(int i, std::vector<double>& result) const {
    std::fill(result.begin(), result.end(), 0);
    std::vector<int> num_trees(type_ == Proximity::OOB ? result.size() : 0, 0);
    int num = 0;
    for (std::size_t k = 0; k < trees_.size(); k++) {
      if (type_ != Proximity::LEAF && oob_first_[k] != nullptr && !(*oob_first_[k])[i]) {
        continue;
      }
      num++;
      const int leaf = first_.in_tree(k)[i];
      if (type_ == Proximity::GAP) {
        double sum = 0;
        rows_.for_each(k, leaf, [&](const RowsOfLeaves::Entry& e) { sum += e.weight; });
        rows_.for_each(k, leaf, [&](const RowsOfLeaves::Entry& e) { result[e.row] += e.weight / sum; });
        continue;
      }
      rows_.for_each(k, leaf, [&](const RowsOfLeaves::Entry& e) { result[e.row]++; });
      if (type_ == Proximity::OOB) {
        for (std::size_t j = 0; j < num_trees.size(); j++) {
          num_trees[j] += oob_second_[k] == nullptr || (*oob_second_[k])[j] ? 1 : 0;
        }
      }
    }
    for (std::size_t j = 0; j < result.size(); j++) {
      const int divisor = type_ == Proximity::OOB ? num_trees[j] : num;
      result[j] = divisor == 0 ? MISSING : result[j] / divisor;
    }
  }

 private:
  const LeavesOfRows& second() const { return other_second_ ? *other_second_ : first_; }

  const Proximity type_;
  const std::vector<int> trees_;
  const LeavesOfRows first_;
  const std::unique_ptr<const LeavesOfRows> other_second_;  // nullptr: both data sets are the training data
  std::vector<std::vector<double>> in_samples_;             // only while rows_ is made
  const RowsOfLeaves rows_;                                 // of the second data set
  std::vector<const std::vector<char>*> oob_first_, oob_second_;  // for each tree; nullptr: all are out of bag
};

}  // namespace

void proximities(ForestModel& model, Proximity type, const double* X1, int n1, const std::vector<int>& rows1, const double* X2, int n2, double* out,
                 int num_threads, const Poll& poll) {
  const ProximityRows rows(model, type, X1, n1, X2, n2, num_threads, poll);
  const int num_first = !rows1.empty() ? static_cast<int>(rows1.size()) : X1 == nullptr ? model.n() : n1;
  for (int row : rows1) {
    if (row < 0 || row >= (X1 == nullptr ? model.n() : n1)) {
      throw std::out_of_range("there is no observation " + std::to_string(row + 1));
    }
  }
  ForestModel::parallel_for(num_first, num_threads, poll, [&](int i) {
    std::vector<double> result(rows.num_second());
    rows.compute(rows1.empty() ? i : rows1[i], result);
    for (std::size_t j = 0; j < result.size(); j++) {
      out[j * num_first + i] = result[j];
    }
  });
}

std::vector<double> outlier_scores(ForestModel& model, Proximity type, int num_threads, const Poll& poll) {
  if (type == Proximity::GAP) {
    throw std::invalid_argument("outliers need symmetric proximities");
  }
  const ProximityRows rows(model, type, nullptr, 0, nullptr, 0, num_threads, poll);
  const TrainingData& data = model.data();
  const auto class_of = [&](int i) { return data.is_a_regression ? 0.0 : data.y[i]; };
  std::vector<double> scores(data.n, MISSING);
  ForestModel::parallel_for(data.n, num_threads, poll, [&](int i) {
    if (is_missing(class_of(i))) {
      return;
    }
    std::vector<double> row(data.n);
    rows.compute(i, row);
    double sum = 0;
    for (int j = 0; j < data.n; j++) {
      sum += class_of(j) == class_of(i) && !is_missing(row[j]) ? row[j] * row[j] : 0;
    }
    scores[i] = sum > 0 ? data.n / sum : MISSING;  // 0: never out of bag
  });
  std::map<double, std::vector<double>> by_class;
  for (int i = 0; i < data.n; i++) {
    if (!is_missing(scores[i])) {
      by_class[class_of(i)].push_back(scores[i]);
    }
  }
  std::map<double, std::pair<double, double>> centers;
  for (const auto& entry : by_class) {
    const double median = median_of(entry.second);
    std::vector<double> deviations;
    for (double score : entry.second) {
      deviations.push_back(std::abs(score - median));
    }
    centers[entry.first] = std::make_pair(median, 1.4826 * median_of(deviations));
  }
  for (int i = 0; i < data.n; i++) {
    if (!is_missing(scores[i])) {
      const std::pair<double, double> center = centers[class_of(i)];
      const double distance = scores[i] - center.first;
      scores[i] = distance == 0 ? 0 : distance / center.second;  // infinite if more than half of the class are the same
    }
  }
  return scores;
}

namespace {

typedef std::vector<std::vector<double>> Columns;

double dot(const std::vector<double>& a, const std::vector<double>& b) {
  double sum = 0;
  for (std::size_t i = 0; i < a.size(); i++) {
    sum += a[i] * b[i];
  }
  return sum;
}

void add_times(std::vector<double>& to, double factor, const std::vector<double>& from) {
  for (std::size_t i = 0; i < to.size(); i++) {
    to[i] += factor * from[i];
  }
}

void center(std::vector<double>& v) {
  double sum = 0;
  for (double value : v) {
    sum += value;
  }
  const double mean = sum / static_cast<double>(v.size());
  for (double& value : v) {
    value -= mean;
  }
}

// The eigenvalues of a symmetric matrix (its columns), descending, and its eigenvectors, by Jacobi's rotations (Golub and Van Loan 2013, Matrix Computations, section
// 8.5). Written out here, as those of Eigen depend on the processor in the last digits
void eigen(Columns A, std::vector<double>& values, Columns& vectors) {
  const std::size_t m = A.size();
  Columns V(m, std::vector<double>(m, 0));
  for (std::size_t i = 0; i < m; i++) {
    V[i][i] = 1;
  }
  for (int sweep = 0; sweep < 60; sweep++) {
    double off = 0, all = 0;
    for (std::size_t i = 0; i < m; i++) {
      for (std::size_t j = 0; j < m; j++) {
        all += A[i][j] * A[i][j];
        off += i == j ? 0 : A[i][j] * A[i][j];
      }
    }
    if (off <= 1e-32 * all) {
      break;
    }
    for (std::size_t p = 0; p < m; p++) {
      for (std::size_t q = p + 1; q < m; q++) {
        if (A[p][q] == 0) {
          continue;
        }
        const double theta = (A[q][q] - A[p][p]) / (2 * A[p][q]);
        const double t = (theta >= 0 ? 1 : -1) / (std::abs(theta) + std::sqrt(theta * theta + 1));
        const double c = 1 / std::sqrt(t * t + 1), s = t * c;
        for (std::size_t k = 0; k < m; k++) {
          const double x = A[p][k], y = A[q][k];
          A[p][k] = c * x - s * y;
          A[q][k] = s * x + c * y;
        }
        for (std::size_t k = 0; k < m; k++) {
          const double x = A[k][p], y = A[k][q];
          A[k][p] = c * x - s * y;
          A[k][q] = s * x + c * y;
          const double v = V[p][k], w = V[q][k];
          V[p][k] = c * v - s * w;
          V[q][k] = s * v + c * w;
        }
      }
    }
  }
  std::vector<std::size_t> order(m);
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) { return A[a][a] > A[b][b]; });
  values.clear();
  vectors.clear();
  for (std::size_t k : order) {
    values.push_back(A[k][k]);
    vectors.push_back(V[k]);
  }
}

// The matrix of the squared distances 1 - proximity, centered as for multidimensional scaling: C P C / 2, with the proximities P and C = I - 1/n
class CenteredProximities {
 public:
  CenteredProximities(ForestModel& model, int num_threads, const Poll& poll)
      : num_threads_(num_threads), poll_(poll), trees_(completed_trees(model)), leaves_(model, trees_, nullptr, 0, num_threads, poll) {
    for (std::size_t k = 0; k < trees_.size(); k++) {
      num_leaves_.push_back(1 + *std::max_element(leaves_.in_tree(k), leaves_.in_tree(k) + n()));
    }
  }
  int n() const { return leaves_.n(); }

  // P is the mean over the trees of Z Z', where Z has a column of 0 and 1 for each leaf. So P v needs the sum of v in each leaf only.
  Columns times(const Columns& V) const {
    const std::size_t width = V.size(), num_trees = trees_.size(), TOGETHER = 32;  // trees, to save memory
    std::vector<double> result(static_cast<std::size_t>(n()) * width, 0);
    std::vector<std::vector<double>> sums(TOGETHER);
    for (std::size_t first = 0; first < num_trees; first += TOGETHER) {
      const std::size_t num = std::min(TOGETHER, num_trees - first);
      ForestModel::parallel_for(static_cast<int>(num), num_threads_, poll_, [&](int k) {
        const int* leaf = leaves_.in_tree(first + k);
        sums[k].assign(static_cast<std::size_t>(num_leaves_[first + k]) * width, 0);
        for (int i = 0; i < n(); i++) {
          double* of_leaf = sums[k].data() + static_cast<std::size_t>(leaf[i]) * width;
          for (std::size_t c = 0; c < width; c++) {
            of_leaf[c] += V[c][i];
          }
        }
      });
      const int BLOCK_SIZE = 1024;
      ForestModel::parallel_for((n() + BLOCK_SIZE - 1) / BLOCK_SIZE, num_threads_, poll_, [&](int b) {
        for (std::size_t k = 0; k < num; k++) {  // always in this order, for the rounding
          const int* leaf = leaves_.in_tree(first + k);
          for (int i = b * BLOCK_SIZE; i < std::min(n(), (b + 1) * BLOCK_SIZE); i++) {
            const double* of_leaf = sums[k].data() + static_cast<std::size_t>(leaf[i]) * width;
            for (std::size_t c = 0; c < width; c++) {
              result[static_cast<std::size_t>(i) * width + c] += of_leaf[c];
            }
          }
        }
      });
    }
    Columns columns(width, std::vector<double>(n()));
    for (std::size_t c = 0; c < width; c++) {
      for (int i = 0; i < n(); i++) {
        columns[c][i] = result[static_cast<std::size_t>(i) * width + c] / (2 * static_cast<double>(num_trees));
      }
      center(columns[c]);
    }
    return columns;
  }

  // the sum of the eigenvalues: that of the diagonal, (n - the sum of P / n) / 2
  double trace() const {
    double sum = 0;
    for (std::size_t k = 0; k < trees_.size(); k++) {
      std::vector<double> sizes(num_leaves_[k], 0);
      for (int i = 0; i < n(); i++) {
        sizes[leaves_.in_tree(k)[i]]++;
      }
      for (double size : sizes) {
        sum += size * size;  // a whole number
      }
    }
    return (n() - sum / static_cast<double>(trees_.size()) / n()) / 2;
  }

 private:
  const int num_threads_;
  const Poll& poll_;
  const std::vector<int> trees_;
  const LeavesOfRows leaves_;
  std::vector<int> num_leaves_;  // of each tree, or more
};

// Makes v orthogonal to the basis, whose vectors have length 1, and gives it length 1. What is in their span already is replaced by a random vector.
void orthonormalize(std::vector<double>& v, const Columns& basis, Random& rng) {
  for (;;) {
    const double before = std::sqrt(dot(v, v));
    for (int pass = 0; pass < 2; pass++) {  // twice is enough (Giraud, Langou and Rozloznik 2005, https://doi.org/10.1016/j.camwa.2005.08.009)
      for (const std::vector<double>& b : basis) {
        add_times(v, -dot(v, b), b);
      }
      center(v);
    }
    const double after = std::sqrt(dot(v, v));
    if (after > 1e-10 * before && after > 0) {
      for (double& value : v) {
        value /= after;
      }
      return;
    }
    for (double& value : v) {
      value = rng.rand() - 0.5;
    }
    center(v);
  }
}

}  // namespace

// The largest eigenvalues by a block Krylov method with thick restarts (Stewart 2002, A Krylov-Schur algorithm for large eigenproblems,
// https://doi.org/10.1137/S0895479800371529): when the basis is full, only its best approximations of eigenvectors stay
ProximityMap proximity_map(ForestModel& model, int num_dimensions, std::int64_t seed, int num_threads, const Poll& poll) {
  const CenteredProximities B(model, num_threads, poll);
  const std::size_t n = static_cast<std::size_t>(B.n()), k = static_cast<std::size_t>(std::max(0, num_dimensions));
  if (k < 1 || k + 1 > n) {
    throw std::invalid_argument("a map needs between 1 and n - 1 dimensions");
  }
  const std::size_t most = n - 1, width = std::min(k + 2, most), largest_basis = std::min(most, std::max<std::size_t>(15 * width, 72)), kept = largest_basis / 3;
  Random rng(static_cast<std::int64_t>(static_cast<std::uint64_t>(seed) ^ 0x4D4150ULL));  // "MAP"
  Columns block(width, std::vector<double>(n));
  for (std::vector<double>& v : block) {
    for (double& value : v) {
      value = rng.rand() - 0.5;
    }
  }
  std::vector<double> values;
  Columns found, Q, BQ, H;  // the basis, B times it and Q' B Q
  for (int restart = 0;; restart++) {
    while (Q.size() < largest_basis) {
      const std::size_t before = Q.size();
      for (std::vector<double>& v : block) {
        if (Q.size() < most) {
          orthonormalize(v, Q, rng);
          Q.push_back(v);
        }
      }
      block = B.times(Columns(Q.begin() + static_cast<std::ptrdiff_t>(before), Q.end()));
      BQ.insert(BQ.end(), block.begin(), block.end());
      H.resize(Q.size());
      for (std::vector<double>& h : H) {
        h.resize(Q.size());
      }
      for (std::size_t j = before; j < Q.size(); j++) {
        for (std::size_t i = 0; i <= j; i++) {
          H[i][j] = H[j][i] = dot(Q[i], BQ[j]);
        }
      }
    }
    Columns vectors;
    eigen(H, values, vectors);
    const std::size_t num = Q.size() == most ? k : std::max(kept, k);
    Columns images(num, std::vector<double>(n, 0));
    found.assign(num, std::vector<double>(n, 0));
    ForestModel::parallel_for(static_cast<int>(num), num_threads, poll, [&](int c) {
      for (std::size_t j = 0; j < Q.size(); j++) {
        add_times(found[c], vectors[c][j], Q[j]);
        add_times(images[c], vectors[c][j], BQ[j]);
      }
    });
    double error = 0;
    for (std::size_t c = 0; c < k; c++) {
      std::vector<double> rest = images[c];
      add_times(rest, -values[c], found[c]);
      error = std::max(error, std::sqrt(dot(rest, rest)));
    }
    if (Q.size() == most || error <= 1e-7 * values[0]) {
      break;
    }
    if (restart >= 300) {
      throw std::runtime_error("the map was not found, as many of its dimensions are equally important");
    }
    for (std::vector<double>& v : block) {
      orthonormalize(v, Q, rng);
    }
    Q = found;
    BQ = std::move(images);
    H.assign(num, std::vector<double>(num, 0));
    for (std::size_t c = 0; c < num; c++) {
      H[c][c] = values[c];
    }
  }
  ProximityMap map;
  map.total = B.trace();
  for (std::size_t c = 0; c < k; c++) {
    std::vector<double>& v = found[c];
    const double value = std::max(0.0, values[c]), length = std::sqrt(value);
    double largest = 0;
    for (double x : v) {
      // clearly larger: which of two equal ones comes first must not depend on rounding
      largest = std::abs(x) > std::abs(largest) * (1 + 1e-6) ? x : largest;
    }
    for (double x : v) {
      map.points.push_back((largest < 0 ? -x : x) * length);
    }
    map.eigenvalues.push_back(value);
  }
  return map;
}

}  // namespace yarf
