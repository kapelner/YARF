// Standard errors of predictions: see yarf_standard_errors.h
#include "yarf_forest.h"

#include "yarf_linear.h"
#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_standard_errors.h"

#include <array>

namespace yarf {

namespace {

const std::size_t COLUMNS = 64;  // rows that are computed at a time

// The samples from the side of the units: for each unit of a range, the trees that have it and how often. All of them take as much memory as the samples of the forest, so they are made for some units at a time.
class UnitsOfTrees {
 public:
  struct Entry {
    int tree, count;
  };

  UnitsOfTrees(const Resampling& resampling, const Poll& poll) : resampling_(resampling), poll_(poll), num_entries_(resampling.num_units, 0), times_(resampling.num_units, 0) {
    std::vector<double> squares;  // sums of the squared counts
    bool repeated = false;
    for (int b = 0; b < resampling_.num_trees; b++) {
      collect(b);
      std::int64_t size = 0, square = 0;
      for (int unit : distinct_) {
        const std::int64_t times = times_[unit];
        size += times;
        square += times * times;
        repeated = repeated || times > 1;
        num_entries_[unit]++;
        times_[unit] = 0;
      }
      num_entries_of_all_ += distinct_.size();
      sizes_.push_back(static_cast<double>(size));
      squares.push_back(static_cast<double>(square));
      poll_();
    }
    const double n = resampling_.num_units, num_trees = resampling_.num_trees;
    if (repeated && !resampling_.replace) {
      throw std::invalid_argument("standard errors: an observation is in a sample more than once, though they are drawn without replacement");
    }
    // where nothing varies, nothing can be learned
    bool varies = false;
    for (int i = 0; i < resampling_.num_units && !varies; i++) {
      varies = num_entries_[i] > 0 && num_entries_[i] < resampling_.num_trees;
    }
    if (!varies && !repeated) {
      throw std::invalid_argument("there are no standard errors if all trees have the same observations: they come from how the trees differ with their samples. Use bootstrap samples, or a 'sample_fraction' below 1");
    }
    Sum noise;
    for (int b = 0; b < resampling_.num_trees; b++) {
      if (!resampling_.replace && sizes_[b] >= n) {
        throw std::invalid_argument("there are no standard errors if a sample without replacement has all observations: each tree must be without some. Take a smaller 'sample_fraction'");
      }
      factors_.push_back(resampling_.replace ? 1 : 1 / (1 - sizes_[b] / n));
      noise.add(factors_[b] * factors_[b] * (squares[b] - sizes_[b] * sizes_[b] / n) / num_trees);
    }
    // minus the squared means over the trees
    Sum center;
    for (int b = 0; b < resampling_.num_trees; b++) {
      center.add(factors_[b] * sizes_[b] / n);
    }
    for_ranges([&](int begin, int end) {
      for (int i = begin; i < end; i++) {
        Sum sum;
        for (const Entry* entry = first(i); entry != first(i + 1); entry++) {
          sum.add(factors_[entry->tree] * entry->count);
        }
        const double mean = (sum.value() - center.value()) / num_trees;
        noise.add(-mean * mean);
      }
    });
    noise_ = noise.value();
    if (!(noise_ > 1e-9)) {  // all units are in all trees equally often
      throw std::invalid_argument("there are no standard errors if all trees have the same observations: they come from how the trees differ with their samples");
    }
  }

  // f(begin, end) for all units, in their order. In it, first(i) is the first entry of unit i in begin, ..., end, by tree. f runs on this thread
  void for_ranges(const std::function<void(int, int)>& f) {
    for (int begin = 0, end = 0; begin < resampling_.num_units; begin = end) {
      std::size_t size = 0;
      for (; end < resampling_.num_units && (end == begin || size + num_entries_[end] <= MOST_ENTRIES); end++) {
        size += num_entries_[end];
      }
      if (begin != begin_ || end != end_) {
        load(begin, end, size);
      }
      f(begin, end);
    }
  }
  const Entry* first(int i) const { return entries_.data() + starts_[i - begin_]; }
  int num_entries(int i) const { return num_entries_[i]; }
  std::size_t num_entries_of_all() const { return num_entries_of_all_; }
  double size(int b) const { return sizes_[b]; }
  double factor(int b) const { return factors_[b]; }  // f_b
  double noise() const { return noise_; }             // the sum over the units of var_i

 private:
  static constexpr std::size_t MOST_ENTRIES = std::size_t(1) << 24;  // 128 MB
  const Resampling& resampling_;
  const Poll& poll_;
  std::vector<int> num_entries_;  // for each unit, the trees that have it
  std::size_t num_entries_of_all_ = 0;
  std::vector<double> sizes_, factors_;  // of each tree
  double noise_ = 0;
  // of the units begin_, ..., end_ - 1
  int begin_ = 0, end_ = 0;
  std::vector<std::size_t> starts_;
  std::vector<Entry> entries_;
  // of one tree
  std::vector<int> units_, distinct_, times_;

  void collect(int b) {
    units_.clear();
    distinct_.clear();
    resampling_.units_of(b, units_);
    for (int unit : units_) {
      if (times_[unit]++ == 0) {
        distinct_.push_back(unit);
      }
    }
  }

  void load(int begin, int end, std::size_t size) {
    begin_ = begin;
    end_ = end;
    entries_.resize(size);
    starts_.assign(1, 0);
    for (int i = begin; i < end; i++) {
      starts_.push_back(starts_.back() + num_entries_[i]);
    }
    std::vector<std::size_t> next(starts_.begin(), starts_.end() - 1);
    for (int b = 0; b < resampling_.num_trees; b++) {
      collect(b);
      for (int unit : distinct_) {
        if (unit >= begin && unit < end) {
          entries_[next[unit - begin]++] = Entry{b, times_[unit]};
        }
        times_[unit] = 0;
      }
      poll_();
    }
  }
};

void add_times(double factor, const double* __restrict from, double* __restrict to) {
  for (std::size_t r = 0; r < COLUMNS; r++) {
    to[r] += factor * from[r];
  }
}

// The deviations of the trees from their mean, for COLUMNS rows and one output
struct Deviations {
  std::vector<double> values;             // trees x COLUMNS, tree by tree
  std::array<double, COLUMNS> variances;  // v of each row; NaN if a tree does not predict it

  Deviations() { variances.fill(0); }

  // predictions: tree by tree, `stride` numbers for each, of which the first num_rows are used. chosen: the trees that count, the others get 0; nullptr: all
  void set(const double* predictions, std::size_t stride, std::size_t num_rows, std::size_t num_trees, const std::vector<char>* chosen) {
    values.assign(num_trees * COLUMNS, 0);
    for (std::size_t r = 0; r < num_rows; r++) {
      Sum sum;
      int num = 0;
      double lowest = std::numeric_limits<double>::infinity(), highest = -lowest;
      bool known = true;
      for (std::size_t b = 0; b < num_trees; b++) {
        if (chosen == nullptr || (*chosen)[b]) {
          const double value = predictions[b * stride + r];
          known = known && std::isfinite(value);
          lowest = std::min(lowest, value);
          highest = std::max(highest, value);
          sum.add(value);
          num++;
        }
      }
      const double mean = lowest == highest ? lowest : sum.value() / num;  // trees that agree have no variance, not that of rounding
      Sum squares;
      for (std::size_t b = 0; known && b < num_trees; b++) {
        if (chosen == nullptr || (*chosen)[b]) {
          const double deviation = predictions[b * stride + r] - mean;
          values[b * COLUMNS + r] = deviation;
          squares.add(deviation * deviation);
        }
      }
      variances[r] = known ? squares.value() / num : MISSING;
    }
  }

  // each tree times its factor
  template <class Factor>
  void scale(Factor factor) {
    for (std::size_t b = 0; b < values.size() / COLUMNS; b++) {
      const double by = factor(static_cast<int>(b));
      for (std::size_t r = 0; r < COLUMNS; r++) {
        values[b * COLUMNS + r] *= by;
      }
    }
  }
};

// Sums over the units, for COLUMNS rows
struct Sums {
  std::array<Sum, COLUMNS> squares, sums;
};

// The sum over the units of the squares of D'M, with a column for each row in D and M_bi = N_bi - S_b / n, is d'(MM')d for each row d. The matrix MM' has only the trees on its sides, and needs to be made once.
// So for many rows and fewer trees than units, this is much faster than going through all units for each row. The sums of products of counts are whole numbers and exact, in whatever order Eigen adds.
Eigen::MatrixXd products_of_trees(UnitsOfTrees& units, int num_units, int num_trees, int num_threads, const Poll& poll) {
  const int TOGETHER = 256;
  const int num_parts = std::max(1, std::min(num_threads, 16));
  std::vector<Eigen::MatrixXd> parts(num_parts, Eigen::MatrixXd::Zero(num_trees, num_trees));
  units.for_ranges([&](int begin, int end) {
    const int num_blocks_of_units = (end - begin + TOGETHER - 1) / TOGETHER;
    ForestModel::parallel_for(num_parts, num_threads, poll, [&](int part) {
      Eigen::MatrixXd counts(num_trees, TOGETHER);
      for (int block = part; block < num_blocks_of_units; block += num_parts) {
        counts.setZero();
        const int from = begin + block * TOGETHER, to = std::min(end, from + TOGETHER);
        for (int i = from; i < to; i++) {
          for (const UnitsOfTrees::Entry* entry = units.first(i); entry != units.first(i + 1); entry++) {
            counts(entry->tree, i - from) = entry->count;
          }
        }
        parts[part].selfadjointView<Eigen::Upper>().rankUpdate(counts);
      }
    });
  });
  for (int part = 1; part < num_parts; part++) {
    parts[0] += parts[part];
  }
  for (int b = 0; b < num_trees; b++) {
    for (int a = 0; a <= b; a++) {
      parts[0](a, b) -= units.size(a) * units.size(b) / num_units;
    }
  }
  return std::move(parts[0]);
}

class Computation {
 public:
  Computation(const Resampling& resampling, const TreePredictions& predictions, int num_rows, int num_outputs, const StandardErrorOptions& options, std::int64_t seed, int num_threads, const Poll& poll)
      : resampling_(resampling), predictions_(predictions), num_rows_(num_rows), num_outputs_(num_outputs), num_threads_(num_threads), poll_(poll),
        jackknife_(options.method == StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP), units_(resampling, poll) {
    const std::size_t size = static_cast<std::size_t>(num_rows) * num_outputs;
    variances.resize(size);
    if (options.calibrate && num_rows > MOST_ROWS_WITHOUT_CALIBRATION && resampling.num_trees >= 4) {
      half_ = half_of_trees(resampling.num_trees, seed);
      of_half.resize(size);
      spreads.resize(size);
    }
  }

  std::vector<double> variances;  // rows x outputs
  std::vector<double> of_half;    // from the random half of the trees; empty if it is not needed
  std::vector<double> spreads;    // v, if the half is needed

  double noise() const { return units_.noise(); }

  void run() {
    const std::size_t num_trees = static_cast<std::size_t>(resampling_.num_trees), n = static_cast<std::size_t>(resampling_.num_units);
    // twice for the half
    const std::size_t num_columns = static_cast<std::size_t>(num_rows_) * num_outputs_ * (half_.empty() ? 1 : 2);
    // what each way costs. The matrix has at most 32 MB, for each thread
    const double by_units = static_cast<double>(units_.num_entries_of_all()) * static_cast<double>(num_columns);
    const double by_trees = static_cast<double>(num_trees * num_trees) * static_cast<double>(n + num_columns) / 2;
    use_products_ = !jackknife_ && num_trees <= 2048 && by_trees < by_units;
    if (use_products_) {
      products_ = products_of_trees(units_, resampling_.num_units, resampling_.num_trees, num_threads_, poll_);
    }
    // the predictions of all trees, for some rows at a time
    const std::size_t MOST_NUMBERS = std::size_t(1) << 24;  // 128 MB
    const std::size_t most = std::max<std::size_t>(1, MOST_NUMBERS / (num_trees * num_outputs_ * COLUMNS)) * COLUMNS;
    std::vector<double> predictions;
    for (int begin = 0; begin < num_rows_;) {
      const int end = static_cast<int>(std::min<std::size_t>(num_rows_, begin + most));
      predictions_(begin, end, predictions);
      of_rows(begin, end, predictions);
      begin = end;
    }
  }

 private:
  const Resampling& resampling_;
  const TreePredictions& predictions_;
  const int num_rows_, num_outputs_, num_threads_;
  const Poll& poll_;
  const bool jackknife_;
  UnitsOfTrees units_;
  std::vector<char> half_;
  bool use_products_ = false;
  Eigen::MatrixXd products_;  // its upper triangle

  void of_rows(int begin, int end, const std::vector<double>& predictions) {
    const std::size_t num_trees = static_cast<std::size_t>(resampling_.num_trees), stride = static_cast<std::size_t>(end - begin);
    const std::size_t blocks = (stride + COLUMNS - 1) / COLUMNS, halves = half_.empty() ? 1 : 2, num_tasks = blocks * num_outputs_ * halves;
    // A task is a block of rows, an output, and all trees or the half. The deviations are made again for each range of units, of which there are seldom several.
    std::vector<Sums> sums(num_tasks);
    const auto deviations_of = [&](std::size_t task, Deviations& deviations) {
      const std::size_t block = task / halves % blocks, output = task / halves / blocks, first = block * COLUMNS;
      deviations.set(predictions.data() + output * num_trees * stride + first, stride, std::min(COLUMNS, stride - first), num_trees, task % halves == 1 ? &half_ : nullptr);
    };
    const auto num_trees_of = [&](std::size_t task) { return task % halves == 1 ? resampling_.num_trees / 2 : resampling_.num_trees; };
    const auto prepare = [&](std::size_t task, Deviations& deviations) {
      deviations_of(task, deviations);
      if (!jackknife_) {
        deviations.scale([&](int b) { return units_.factor(b) / num_trees_of(task); });
      }
    };
    if (use_products_) {
      ForestModel::parallel_for(static_cast<int>(num_tasks), num_threads_, poll_, [&](int task) {
        Deviations deviations;
        prepare(static_cast<std::size_t>(task), deviations);
        const double* d = deviations.values.data();
        for (std::size_t b = 0; b < num_trees; b++) {
          double products[COLUMNS] = {0};
          const double* of_tree = products_.data() + b * num_trees;
          for (std::size_t a = 0; a < b; a++) {
            add_times(2 * of_tree[a], d + a * COLUMNS, products);
          }
          add_times(of_tree[b], d + b * COLUMNS, products);
          for (std::size_t r = 0; r < COLUMNS; r++) {
            sums[task].squares[r].add(d[b * COLUMNS + r] * products[r]);
          }
        }
      });
    } else {
      units_.for_ranges([&](int first_unit, int last_unit) {
        ForestModel::parallel_for(static_cast<int>(num_tasks), num_threads_, poll_, [&](int task) {
          Deviations deviations;
          prepare(static_cast<std::size_t>(task), deviations);
          const double* d = deviations.values.data();
          for (int i = first_unit; i < last_unit; i++) {
            const double num_without = resampling_.num_trees - units_.num_entries(i);
            if (jackknife_ && num_without == 0) {
              continue;
            }
            double products[COLUMNS] = {0};
            for (const UnitsOfTrees::Entry* entry = units_.first(i); entry != units_.first(i + 1); entry++) {
              // all deviations add up to 0, so those of the trees without the unit add up to minus these
              add_times(jackknife_ ? 1 / num_without : entry->count, d + static_cast<std::size_t>(entry->tree) * COLUMNS, products);
            }
            for (std::size_t r = 0; r < COLUMNS; r++) {
              sums[task].squares[r].add(products[r] * products[r]);
              sums[task].sums[r].add(products[r]);
            }
          }
        });
      });
    }
    int num_without_some = 0;  // m
    Sum size;
    for (int i = 0; jackknife_ && i < resampling_.num_units; i++) {
      num_without_some += units_.num_entries(i) < resampling_.num_trees ? 1 : 0;
    }
    for (int b = 0; b < resampling_.num_trees; b++) {
      size.add(units_.size(b));
    }
    const double n = resampling_.num_units, m = num_without_some, share = size.value() / resampling_.num_trees / n;
    if (jackknife_ && num_without_some < 2) {
      throw std::invalid_argument("the jackknife needs observations that are out of bag for some trees. Use smaller samples or more trees");
    }
    for (std::size_t task = 0; task < num_tasks; task++) {
      Deviations deviations;
      deviations_of(task, deviations);
      const std::size_t block = task / halves % blocks, output = task / halves / blocks;
      std::vector<double>& result = task % halves == 1 ? of_half : variances;
      for (std::size_t r = 0; r < std::min(COLUMNS, stride - block * COLUMNS); r++) {
        const double v = deviations.variances[r], squares = sums[task].squares[r].value(), sum = use_products_ ? 0 : sums[task].sums[r].value();
        const std::size_t at = output * num_rows_ + begin + block * COLUMNS + r;
        if (jackknife_) {
          const double correction = resampling_.replace ? exp_of(share) - 1 : share / (1 - share);
          result[at] = is_missing(v) ? MISSING : (m - 1) / m * squares - correction * m * v / resampling_.num_trees;
        } else {
          result[at] = is_missing(v) ? MISSING : squares - sum * sum / n - units_.noise() * v / num_trees_of(task);
        }
        if (!spreads.empty() && task % halves == 0) {
          spreads[at] = v;
        }
      }
    }
  }
};

// The polynomials of Legendre with the degrees 1, ..., 5 on [-1, 1], with a mean square of 1
const std::size_t DEGREE = 5;
std::array<double, DEGREE> polynomials_at(double x) {
  std::array<double, DEGREE> result;
  double before = 1, now = x;
  for (std::size_t k = 1; k <= DEGREE; k++) {
    result[k - 1] = std::sqrt(2.0 * static_cast<double>(k) + 1) * now;
    const double next = ((2.0 * static_cast<double>(k) + 1) * x * now - static_cast<double>(k) * before) / (static_cast<double>(k) + 1);
    before = now;
    now = next;
  }
  return result;
}

double log_density(const std::array<double, DEGREE>& coefficients, const std::array<double, DEGREE>& polynomials) {
  double sum = 0;
  for (std::size_t k = 0; k < DEGREE; k++) {
    sum += coefficients[k] * polynomials[k];
  }
  return sum;
}

// The distribution of true values between 0 and `top` from observed ones with normal noise. Throws std::runtime_error if there is no solution
class Prior {
 public:
  Prior(std::vector<double> observed, double top, double noise) : top_(top) {
    // Many values are joined to groups of neighbors, which hardly changes the likelihood
    std::sort(observed.begin(), observed.end());
    const std::size_t num_groups = std::min<std::size_t>(observed.size(), 1000);
    std::vector<double> means, weights;
    for (std::size_t g = 0; g < num_groups; g++) {
      const std::size_t begin = g * observed.size() / num_groups, end = (g + 1) * observed.size() / num_groups;
      Sum sum;
      for (std::size_t i = begin; i < end; i++) {
        sum.add(observed[i]);
      }
      means.push_back(sum.value() / static_cast<double>(end - begin));
      weights.push_back(static_cast<double>(end - begin));
    }
    std::vector<std::array<double, DEGREE>> polynomials;
    std::vector<double> places;
    for (std::size_t j = 0; j < POINTS; j++) {
      const double u = (static_cast<double>(j) + 0.5) / static_cast<double>(POINTS);
      places.push_back(top * u);
      polynomials.push_back(polynomials_at(2 * u - 1));
    }
    // between the points, the noise must not be narrower than their distance
    const double width = std::max(std::sqrt(noise), top / static_cast<double>(POINTS));
    std::vector<double> likelihoods(num_groups * POINTS);  // divided by the largest of the group, whose logarithm does not matter
    for (std::size_t g = 0; g < num_groups; g++) {
      double smallest = std::numeric_limits<double>::infinity();
      const auto exponent = [&](std::size_t j) {
        const double z = (means[g] - places[j]) / width;
        return z * z / 2;
      };
      for (std::size_t j = 0; j < POINTS; j++) {
        smallest = std::min(smallest, exponent(j));
      }
      for (std::size_t j = 0; j < POINTS; j++) {
        likelihoods[g * POINTS + j] = exp_of(smallest - exponent(j));
      }
    }

    struct Fit {
      double value = 0;  // the penalized log likelihood
      std::array<double, DEGREE> gradient{};
      Square information{DEGREE};
    };
    const auto fit_at = [&](const std::array<double, DEGREE>& at, bool derivatives) {
      Fit fit;
      std::vector<double> density;
      double highest = -std::numeric_limits<double>::infinity();
      for (const std::array<double, DEGREE>& p : polynomials) {
        density.push_back(log_density(at, p));
        highest = std::max(highest, density.back());
      }
      Sum total;
      for (double& d : density) {
        d = exp_of(d - highest);
        total.add(d);
      }
      std::array<double, DEGREE> mean{};
      for (std::size_t j = 0; j < POINTS; j++) {
        density[j] /= total.value();
        for (std::size_t k = 0; k < DEGREE; k++) {
          mean[k] += density[j] * polynomials[j][k];
        }
      }
      Sum value;
      for (std::size_t g = 0; g < num_groups; g++) {
        double sum = 0;
        std::array<double, DEGREE> posterior{};
        for (std::size_t j = 0; j < POINTS; j++) {
          const double p = likelihoods[g * POINTS + j] * density[j];
          sum += p;
          for (std::size_t k = 0; derivatives && k < DEGREE; k++) {
            posterior[k] += p * polynomials[j][k];
          }
        }
        value.add(weights[g] * log_of(sum));
        for (std::size_t k = 0; derivatives && k < DEGREE; k++) {
          posterior[k] = posterior[k] / sum - mean[k];
          fit.gradient[k] += weights[g] * posterior[k];
          for (std::size_t l = 0; l <= k; l++) {
            fit.information(k, l) += weights[g] * posterior[k] * posterior[l];
          }
        }
      }
      for (std::size_t k = 0; k < DEGREE; k++) {
        value.add(-at[k] * at[k] / 2);
        fit.gradient[k] -= at[k];
        fit.information(k, k) += 1;
      }
      fit.value = value.value();
      return fit;
    };
    // Steps as in Fisher's scoring, with the information of the paper, halved until they help
    Fit fit = fit_at(coefficients_, true);
    for (int step = 0; step < 1000; step++) {
      std::vector<double> direction(fit.gradient.begin(), fit.gradient.end());
      if (!std::isfinite(fit.value) || !solve_positive_definite(fit.information, direction)) {
        throw std::runtime_error("the deconvolution has no solution");
      }
      double gain = 0;
      for (double part = 1; part > 1e-10; part /= 2) {
        std::array<double, DEGREE> next = coefficients_;
        for (std::size_t k = 0; k < DEGREE; k++) {
          next[k] += part * direction[k];
        }
        const double value = fit_at(next, false).value;
        if (value > fit.value) {
          gain = value - fit.value;
          coefficients_ = next;
          break;
        }
      }
      if (gain <= 1e-9) {
        return;
      }
      fit = fit_at(coefficients_, true);
    }
    throw std::runtime_error("the deconvolution does not converge");
  }

  // The posterior mean for an observed value, over the part of [0, top] where the noise can have come from
  double posterior_mean(double observed, double noise) const {
    const double width = std::sqrt(noise);
    const double low = std::min(top_, std::max(0.0, observed - 8 * width)), high = std::min(top_, std::max(low + width, observed + 8 * width));
    std::array<double, POINTS> logs, places;
    double highest = -std::numeric_limits<double>::infinity();
    for (std::size_t j = 0; j < POINTS; j++) {
      places[j] = low + (high - low) * (static_cast<double>(j) + 0.5) / static_cast<double>(POINTS);
      const double z = (observed - places[j]) / width;
      logs[j] = log_density(coefficients_, polynomials_at(2 * (places[j] / top_) - 1)) - z * z / 2;
      highest = std::max(highest, logs[j]);
    }
    Sum total, weighted;
    for (std::size_t j = 0; j < POINTS; j++) {
      const double p = exp_of(logs[j] - highest);
      total.add(p);
      weighted.add(p * places[j]);
    }
    return weighted.value() / total.value();
  }

 private:
  static constexpr std::size_t POINTS = 200;
  const double top_;
  std::array<double, DEGREE> coefficients_{};
};

}  // namespace

std::vector<char> half_of_trees(int num_trees, std::int64_t seed) {
  std::uint64_t state = static_cast<std::uint64_t>(seed) ^ 0x48414C4654524545ULL;  // "HALFTREE": not the numbers of the trees
  std::vector<int> order(num_trees);
  for (int b = 0; b < num_trees; b++) {
    order[b] = b;
  }
  Random(static_cast<std::int64_t>(split_mix(state))).shuffle(order);
  std::vector<char> half(num_trees, 0);
  for (int b = 0; b < num_trees / 2; b++) {
    half[order[b]] = 1;
  }
  return half;
}

double monte_carlo_noise(const std::vector<double>& variances, const std::vector<double>& of_half, double half, double quadratic) {
  Sum sum;
  for (std::size_t i = 0; i < variances.size(); i++) {
    const double difference = of_half[i] - variances[i];
    sum.add(difference * difference);
  }
  const double mean = sum.value() / static_cast<double>(variances.size());
  return quadratic + std::max(0.0, mean - quadratic * (1 / (half * half) - 1)) * half / (1 - half);
}

bool calibrate_variances(std::vector<double>& variances, double noise) {
  const double top = variances.empty() ? 0 : *std::max_element(variances.begin(), variances.end());
  if (!(top > 0) || !std::isfinite(top) || !(noise > 0) || !std::isfinite(noise)) {
    return false;
  }
  std::vector<double> means;
  try {
    const Prior prior(variances, top, noise);
    for (double variance : variances) {
      means.push_back(prior.posterior_mean(variance, noise));
      if (!std::isfinite(means.back())) {
        return false;
      }
    }
  } catch (const std::runtime_error&) {
    return false;
  }
  variances = means;
  return true;
}

StandardErrors standard_errors(const Resampling& resampling, const TreePredictions& predictions, int num_rows, int num_outputs, const StandardErrorOptions& options, std::int64_t seed, int num_threads,
                               const Poll& poll) {
  const bool jackknife = options.method == StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP;
  if (jackknife && options.calibrate) {
    throw std::invalid_argument("only the standard errors of the infinitesimal jackknife can be calibrated");
  }
  if (resampling.num_trees < 2) {
    throw std::invalid_argument("one tree has no standard error: it comes from how the trees differ with their samples");
  }
  StandardErrors result;
  result.num_outputs = num_outputs;
  result.num_units = resampling.num_units;
  result.num_trees = resampling.num_trees;
  if (num_rows == 0) {
    return result;
  }
  Computation computation(resampling, predictions, num_rows, num_outputs, options, seed, num_threads, poll);
  computation.run();
  std::vector<double>& variances = computation.variances;
  if (options.calibrate) {
    result.calibration = num_rows <= MOST_ROWS_WITHOUT_CALIBRATION ? CalibrationResult::TOO_FEW_ROWS : CalibrationResult::DONE;
  }
  // each class on its own, as their variances can be of another size
  std::vector<double> calibrated = variances;
  for (int l = 0; result.calibration == CalibrationResult::DONE && l < num_outputs; l++) {
    std::vector<std::size_t> known;
    std::vector<double> of_all, of_half;
    Sum quadratic;
    for (std::size_t at = static_cast<std::size_t>(l) * num_rows; at < static_cast<std::size_t>(l + 1) * num_rows; at++) {
      // rows where all trees agree have the variance 0 without any noise
      if (!is_missing(variances[at]) && !computation.of_half.empty() && computation.spreads[at] > 0) {
        known.push_back(at);
        of_all.push_back(variances[at]);
        of_half.push_back(computation.of_half[at]);
        const double noise = computation.noise() * computation.spreads[at] / resampling.num_trees;
        quadratic.add(2 * noise * noise / resampling.num_units);
      }
    }
    const double half = static_cast<double>(resampling.num_trees / 2) / resampling.num_trees;
    if (computation.of_half.empty()) {
      result.calibration = CalibrationResult::FAILED;
    } else if (known.empty()) {
      continue;
    } else if (known.size() <= static_cast<std::size_t>(MOST_ROWS_WITHOUT_CALIBRATION)) {
      result.calibration = CalibrationResult::TOO_FEW_ROWS;
    } else if (!calibrate_variances(of_all, monte_carlo_noise(of_all, of_half, half, quadratic.value() / static_cast<double>(known.size())))) {
      result.calibration = CalibrationResult::FAILED;
    }
    for (std::size_t i = 0; i < known.size(); i++) {
      calibrated[known[i]] = of_all[i];
    }
  }
  if (result.calibration == CalibrationResult::DONE) {
    variances = calibrated;
  }
  result.values.resize(variances.size());
  std::vector<char> negative(num_rows, 0), incomplete(num_rows, 0);
  for (std::size_t at = 0; at < variances.size(); at++) {
    const double variance = variances[at];
    incomplete[at % num_rows] |= is_missing(variance);
    negative[at % num_rows] |= variance < 0;
    result.values[at] = variance < 0 ? (jackknife ? 0 : MISSING) : std::sqrt(variance);
  }
  result.num_negative = static_cast<int>(std::count(negative.begin(), negative.end(), 1));
  result.num_incomplete = static_cast<int>(std::count(incomplete.begin(), incomplete.end(), 1));
  return result;
}

namespace {

// throws for all forests that are not covered
void check_forest(ForestModel& model, int num_classes, const StandardErrorOptions& options) {
  const auto refuse = [](const std::string& why) { throw std::invalid_argument("there are no standard errors " + why); };
  const Settings& settings = model.settings();
  const Hooks hooks = model.current_hooks();
  if (model.is_building()) {
    refuse("while the forest is being built, as the trees change. Wait for it, or stop it");
  }
  if ((num_classes == 0) != model.data().is_a_regression) {
    refuse("for the classes that a classification predicts, only for their probabilities, and none for probabilities of a regression");
  }
  if (num_classes > 0 && options.method == StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP) {
    refuse("of probabilities by the jackknife after bootstrap, which is for regressions");
  }
  if (num_classes == 0 && hooks.aggregation != nullptr) {
    refuse("with an 'aggregation_script': they are for the mean of the trees");
  }
  if (num_classes == 0 && model.num_outputs() > 1) {
    refuse("for forests that predict several numbers");
  }
  if (hooks.prepare_tree != nullptr) {
    refuse("with a 'prepare_tree_script', which can make trees depend on each other and change their samples");
  }
  if (std::any_of(settings.feature_penalties.begin(), settings.feature_penalties.end(), [](double penalty) { return penalty > 0; })) {
    refuse("with a 'feature_penalty', as each tree then depends on the features that the trees before it use");
  }
  if (settings.sample_size > 0 && (settings.stratify_by_class || !settings.strata.empty())) {
    refuse("for samples with 'strata' or 'sample_sizes': new data would not have the same number of observations in each stratum");
  }
  if (settings.sample_size > 0 && settings.block_length > 0) {
    refuse("for samples with 'blocks', which are not drawn independently of where the others in the block are. With 'clusters' made of blocks, there are");
  }
  if (model.pruned_by_hand()) {
    refuse("for trees that were pruned by a function of your own, as not all of them need be pruned the same way");
  }
}

// predictions(trees): of these completed trees, which are all
StandardErrors errors_of(ForestModel& model, int n_star, int num_outputs, const StandardErrorOptions& options, int num_threads, const Poll& poll,
                         const std::function<TreePredictions(const std::vector<int>& trees)>& predictions) {
  std::vector<int> trees;
  for (int t = 0; t < model.num_trees(); t++) {
    if (model.completed(t)) {
      trees.push_back(t);
    }
  }
  const Settings& settings = model.settings();
  const int n = model.n();
  Resampling resampling;
  resampling.num_units = n;
  resampling.num_trees = static_cast<int>(trees.size());

  // Of the other indices, custom functions can make anything. If the two parts of a sample have no observation in common, and none twice, they are together a sample without replacement that is divided at random,
  // as for the honest trees of Wager and Athey (2018), and an observation is in the tree if it is in one of them: which one is a part of the randomness of the tree (footnote 3 there). Without a custom function they play no role, unless the trees are honest.
  const bool with_others = (model.has_custom_functions() || settings.honest) && std::any_of(trees.begin(), trees.end(), [&](int t) { return !model.other_indices_of(t).empty(); });
  if (settings.sample_size > 0) {
    resampling.replace = settings.replace || settings.poisson_bootstrap;
  }
  std::vector<int> times(n, 0);
  if (settings.sample_size <= 0 || with_others) {  // samples in which nothing comes twice are drawn without replacement
    bool repeated = false;
    for (int t : trees) {
      for (const std::vector<int>* rows : {&model.sample_of(t), &model.other_indices_of(t)}) {
        for (std::size_t k = 0; k < rows->size() && (with_others || rows == &model.sample_of(t)); k++) {
          repeated = ++times[(*rows)[k]] > 1 || repeated;
        }
      }
      std::fill(times.begin(), times.end(), 0);
      poll();
    }
    if (repeated && with_others) {
      throw std::invalid_argument("there are no standard errors with 'other_indices', unless they and the sample of each tree are parts of one sample without replacement: no observation may be twice in "
                                  "a tree, or in both parts");
    }
    if (settings.sample_size <= 0 || !repeated) {
      resampling.replace = repeated;
    }
  }

  // clusters that have rows, as others can never be drawn
  std::vector<int> cluster_of = settings.clusters, size_of_cluster, first_of_cluster;
  if (!cluster_of.empty()) {
    std::vector<int> number(num_groups(cluster_of), -1);
    for (int i = 0; i < n; i++) {
      int& c = number[cluster_of[i]];
      if (c < 0) {
        c = static_cast<int>(size_of_cluster.size());
        size_of_cluster.push_back(0);
        first_of_cluster.push_back(i);
      }
      cluster_of[i] = c;
      size_of_cluster[c]++;
    }
    resampling.num_units = static_cast<int>(size_of_cluster.size());
  }
  resampling.units_of = [&](int b, std::vector<int>& units) {
    const int t = trees[b];
    units = model.sample_of(t);
    if (with_others) {
      units.insert(units.end(), model.other_indices_of(t).begin(), model.other_indices_of(t).end());
    }
    if (cluster_of.empty()) {
      return;
    }
    for (int row : units) {
      times[row]++;
    }
    units.clear();
    bool whole = true;
    for (int i = 0; i < n; i++) {
      const int c = cluster_of[i];
      whole = whole && times[i] == times[first_of_cluster[c]];
      if (i == first_of_cluster[c]) {
        units.insert(units.end(), times[i], c);
      }
    }
    std::fill(times.begin(), times.end(), 0);
    if (!whole) {
      throw std::invalid_argument("there are no standard errors with 'clusters' unless each tree has whole clusters, and tree " + std::to_string(t + 1) + " has a part of one");
    }
  };
  return standard_errors(resampling, predictions(trees), n_star, num_outputs, options, model.seed(), num_threads, poll);
}

}  // namespace

TreePredictions tree_predictions(ForestModel& model, const std::vector<int>& trees, const double* X, int n_star, int num_classes, int num_threads, const Poll& poll) {
  const std::size_t p = static_cast<std::size_t>(model.p()), K = static_cast<std::size_t>(std::max(1, num_classes));
  // The forest has a column for each tree that it could have, which can be many more than there are if it has converged. So its predictions are taken for a part of the rows at a time
  const std::size_t MOST_NUMBERS = std::size_t(1) << 24;
  const std::size_t num_trees = trees.size(), columns = static_cast<std::size_t>(model.num_trees()), most = std::max<std::size_t>(1, MOST_NUMBERS / columns);
  std::vector<double> rows, of_columns;
  std::vector<int> leaves;
  return [=, &model, &trees, &poll](int first, int last, std::vector<double>& result) mutable {
    const std::size_t stride = static_cast<std::size_t>(last - first);
    result.resize(stride * num_trees * K);
    for (std::size_t begin = 0; begin < stride; begin += most) {
      const std::size_t size = std::min(most, stride - begin);
      rows.clear();
      for (std::size_t j = 0; j < p; j++) {
        const double* from = X + j * n_star + first + begin;
        rows.insert(rows.end(), from, from + size);
      }
      if (num_classes == 0) {
        of_columns.resize(size * columns);
        model.predict_all_trees(rows.data(), static_cast<int>(size), false, of_columns.data(), num_threads, poll);
        for (std::size_t b = 0; b < num_trees; b++) {
          std::copy_n(of_columns.data() + trees[b] * size, size, result.data() + b * stride + begin);
        }
        continue;
      }
      leaves.resize(size * columns);
      model.predict_node_ids(rows.data(), static_cast<int>(size), false, leaves.data(), num_threads, poll);
      ForestModel::parallel_for(static_cast<int>(num_trees), num_threads, poll, [&](int b) {
        const std::vector<double> shares = model.class_shares(trees[b], num_classes);
        const int* of_tree = leaves.data() + trees[b] * size;
        for (std::size_t k = 0; k < K; k++) {
          double* to = result.data() + (k * num_trees + b) * stride + begin;
          for (std::size_t i = 0; i < size; i++) {
            to[i] = shares[of_tree[i] * K + k];
          }
        }
      });
    }
  };
}

StandardErrors standard_errors(ForestModel& model, const double* X, int n_star, int num_classes, const StandardErrorOptions& options, int num_threads, const Poll& poll) {
  check_forest(model, num_classes, options);
  if (num_classes > 0) {
    const VectorXd& y = model.data().y;
    if (std::any_of(y.data(), y.data() + model.n(), [num_classes](double value) { return !is_missing(value) && !(value >= 1 && value <= num_classes); })) {
      throw std::invalid_argument("the responses are not all in the classes 1, ..., " + std::to_string(num_classes));
    }
  }
  return errors_of(model, n_star, std::max(1, num_classes), options, num_threads, poll, [&](const std::vector<int>& trees) { return tree_predictions(model, trees, X, n_star, num_classes, num_threads, poll); });
}

StandardErrors standard_errors_of(ForestModel& model, int n_star, int num_outputs, const StandardErrorOptions& options, int num_threads, const Poll& poll,
                                  const std::function<TreePredictions(const std::vector<int>& trees)>& predictions) {
  check_forest(model, 0, options);
  return errors_of(model, n_star, num_outputs, options, num_threads, poll, predictions);
}

}  // namespace yarf
