// Standard errors of predictions against a direct calculation of their formulas
#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_standard_errors.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Matchers::ContainsSubstring;
using Catch::Matchers::WithinAbs;
using Catch::Matchers::WithinRel;

namespace {

const StandardErrorMethod INFJACK = StandardErrorMethod::INFINITESIMAL_JACKKNIFE, JACK = StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP;

typedef std::vector<std::vector<double>> Matrix;  // one vector for each row

std::unique_ptr<ForestModel> forest(const TrainingData& data, int num_trees, const Settings& settings, const std::vector<std::vector<int>>& samples = {}, const std::vector<std::vector<int>>& others = {},
                                    const std::function<void(Hooks&)>& hooks = [](Hooks&) {}) {
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, samples, others, tree_seeds(5, num_trees), 5));
  model->set_hooks(hooks);
  model->build(3);
  model->wait(no_poll);
  return model;
}

Settings usual(const TrainingData& data) {
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 5;
  settings.sample_size = data.n;
  return settings;
}

double mean_over(const std::vector<double>& t, const std::function<bool(std::size_t)>& chosen = [](std::size_t) { return true; }) {
  double sum = 0, num = 0;
  for (std::size_t b = 0; b < t.size(); b++) {
    if (chosen(b)) {
      sum += t[b];
      num++;
    }
  }
  return sum / num;
}

// The variance from the formulas as they are in the papers, one unit after the other. N: trees x units; t: the predictions of the trees for one row
double direct_variance(const Matrix& N, const std::vector<double>& t, bool replace, StandardErrorMethod method) {
  const std::size_t B = N.size(), n = N[0].size();
  const double mean = mean_over(t);
  double v = 0;
  for (double value : t) {
    v += (value - mean) * (value - mean) / B;
  }
  std::vector<double> size(B, 0);
  for (std::size_t b = 0; b < B; b++) {
    for (double times : N[b]) {
      size[b] += times;
    }
  }
  double result = 0, noise = 0, units = 0;
  for (std::size_t i = 0; i < n; i++) {
    if (method == JACK) {
      const auto without = [&](std::size_t b) { return N[b][i] == 0; };
      const double mean_without = mean_over(t, without);
      if (!is_missing(mean_without)) {
        units++;
        result += (mean_without - mean) * (mean_without - mean);
      }
      continue;
    }
    const auto M = [&](std::size_t b) { return (N[b][i] - size[b] / n) / (replace ? 1 : 1 - size[b] / n); };
    double sum = 0, square = 0, covariance = 0;
    for (std::size_t b = 0; b < B; b++) {
      sum += M(b);
      square += M(b) * M(b);
      covariance += M(b) * (t[b] - mean) / B;
    }
    result += covariance * covariance;
    noise += square / B - sum / B * (sum / B);
  }
  if (method == INFJACK) {
    return result - noise * v / B;
  }
  const double share = mean_over(size) / n;
  return (units - 1) / units * result - (replace ? std::exp(share) - 1 : share / (1 - share)) * units * v / B;
}

Matrix counts_of(ForestModel& model, const std::vector<int>& clusters = {}, bool others = false) {
  Matrix N;
  for (int t = 0; t < model.num_trees(); t++) {
    N.emplace_back(model.n(), 0.0);
    for (int row : model.sample_of(t)) {
      N.back()[row]++;
    }
    for (int row : others ? model.other_indices_of(t) : std::vector<int>()) {
      N.back()[row]++;
    }
    if (!clusters.empty()) {
      std::vector<double> of_clusters(num_groups(clusters));
      for (int i = 0; i < model.n(); i++) {
        of_clusters[clusters[i]] = N.back()[i];
      }
      N.back() = of_clusters;
    }
  }
  return N;
}

// rows x trees, of a regression or for the probability of class k
Matrix trees_of(ForestModel& model, const std::vector<double>& X, int n_star, int k = 0, int num_classes = 0) {
  Matrix result(n_star, std::vector<double>(model.num_trees()));
  for (int t = 0; t < model.num_trees(); t++) {
    for (int i = 0; i < n_star; i++) {
      const Node* node = model.tree(t).root;
      std::vector<double> x;
      for (int j = 0; j < model.p(); j++) {
        x.push_back(X[j * n_star + i]);
      }
      while (!node->is_leaf) {
        node = goes_right(*node, x[node->split_attribute]) ? node->right : node->left;
      }
      const VectorXd ys = node->node_ys();
      result[i][t] = num_classes == 0 ? node->y_pred : static_cast<double>((ys.array() == k + 1).count()) / static_cast<double>(ys.size());
    }
  }
  return result;
}

std::vector<double> new_rows(int n, int p, int seed = 8) {
  Random rng(seed);
  std::vector<double> X(n * p);
  for (double& x : X) {
    x = rng.rand();
  }
  return X;
}

StandardErrors errors_of(ForestModel& model, const std::vector<double>& X, StandardErrorMethod method = INFJACK, bool calibrate = false, int num_classes = 0, int num_threads = 2) {
  StandardErrorOptions options;
  options.method = method;
  options.calibrate = calibrate;
  return standard_errors(model, X.data(), static_cast<int>(X.size()) / model.p(), num_classes, options, num_threads, no_poll);
}

// Compares with the direct calculation, and other numbers of threads with each other. Returns how many variances are negative
int check(ForestModel& model, const Matrix& N, bool replace, StandardErrorMethod method, int num_classes = 0, int n_star = 70) {
  const std::vector<double> X = new_rows(n_star, model.p());
  const StandardErrors found = errors_of(model, X, method, false, num_classes);
  const std::vector<double> again = errors_of(model, X, method, false, num_classes, 1).values;
  int num_negative = 0;
  for (int k = 0; k < std::max(1, num_classes); k++) {
    const Matrix t = trees_of(model, X, n_star, k, num_classes);
    for (int i = 0; i < n_star; i++) {
      const double expected = direct_variance(N, t[i], replace, method), se = found.values[k * n_star + i];
      if (expected < 0) {
        num_negative++;
        CHECK((method == JACK ? se == 0 : is_missing(se)));
      } else {
        CHECK_THAT(se * se, WithinAbs(expected, 1e-13));
      }
      CHECK(((is_missing(se) && is_missing(again[k * n_star + i])) || se == again[k * n_star + i]));
    }
  }
  CHECK(found.num_units == static_cast<int>(N[0].size()));
  CHECK(found.num_trees == static_cast<int>(N.size()));
  CHECK((found.num_negative > 0) == (num_negative > 0));
  CHECK(found.num_incomplete == 0);
  return num_negative;
}

void nothing_to_prepare(Tree&, Forest&, std::string&) {}
void constant_aggregation(const double*, int, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& y_hat, std::string&) { y_hat = {1}; }
void two_numbers(Node&, std::vector<double>& y_hat, std::string&) { y_hat = {1, 2}; }
void prune_nothing(Node&, bool& prune, std::string&) { prune = false; }
void no_change(Node& node, std::vector<double>& y_hat, std::string&) { y_hat = {node.y_mean()}; }

// the mean of the other observations, for honest trees
void mean_of_others(Node& node, std::vector<double>& y_hat, std::string&) {
  const VectorXd ys = node.other_ys();
  double sum = 0;
  for (int i = 0; i < ys.size(); i++) {
    sum += ys[i];
  }
  y_hat = {ys.size() > 0 ? sum / static_cast<double>(ys.size()) : 0};
}

}  // namespace

TEST_CASE("standard errors are those of a direct calculation, for all ways to draw samples") {
  const TrainingData data = example_data(80, 3);
  for (StandardErrorMethod method : {INFJACK, JACK}) {
    int num_negative = 0;
    for (int num_trees : {30, 300}) {
      for (double share : {0.5, 1.0, 1.6}) {
        Settings settings = usual(data);
        settings.sample_size = static_cast<int>(data.n * share);
        auto model = forest(data, num_trees, settings);
        num_negative += check(*model, counts_of(*model), true, method);
        settings.poisson_bootstrap = true;
        model = forest(data, num_trees, settings);
        num_negative += check(*model, counts_of(*model), true, method);
        if (share < 1) {
          settings.poisson_bootstrap = settings.replace = false;
          model = forest(data, num_trees, settings);
          num_negative += check(*model, counts_of(*model), false, method);
        }
      }
    }
    CHECK(num_negative > 0);  // or this has not been tested
  }
}

TEST_CASE("many rows and few trees are computed in another way, with the same results") {
  const TrainingData data = example_data(400, 3);
  auto model = forest(data, 40, usual(data));
  check(*model, counts_of(*model), true, INFJACK, 0, 900);
  Settings settings = usual(data);
  settings.replace = false;
  settings.sample_size = 200;
  model = forest(data, 40, settings);
  check(*model, counts_of(*model), false, INFJACK, 0, 900);
  // the two ways: 900 rows together, and some of them alone
  const std::vector<double> X = new_rows(900, 3), together = errors_of(*model, X).values;
  std::vector<double> some;
  for (int j = 0; j < 3; j++) {
    some.insert(some.end(), X.begin() + j * 900, X.begin() + j * 900 + 10);
  }
  const std::vector<double> alone = errors_of(*model, some).values;
  for (int i = 0; i < 10; i++) {
    CHECK((is_missing(alone[i]) ? is_missing(together[i]) : std::abs(alone[i] - together[i]) < 1e-12));
  }
}

TEST_CASE("probabilities have standard errors too, by the infinitesimal jackknife") {
  TrainingData data = example_data(90, 3, 3);
  Random rng(3);
  for (int i = 0; i < data.n; i += 3) {
    data.y[i] = 1 + rng.rand_int(3);
  }
  for (bool replace : {true, false}) {
    Settings settings = usual(data);
    settings.replace = replace;
    settings.sample_size = replace ? 90 : 45;
    const auto model = forest(data, 400, settings);
    check(*model, counts_of(*model), replace, INFJACK, 3);
    CHECK_THROWS_WITH(errors_of(*model, new_rows(5, 3), JACK, false, 3), ContainsSubstring("for regressions"));
    CHECK_THROWS_WITH(errors_of(*model, new_rows(5, 3)), ContainsSubstring("probabilities"));
  }
}

TEST_CASE("given samples, whose sizes may differ, and clusters") {
  const TrainingData data = example_data(80, 3);
  Settings settings = usual(data);
  settings.sample_size = 0;
  Random rng(4);
  for (bool replace : {true, false}) {
    std::vector<std::vector<int>> samples;
    for (int b = 0; b < 200; b++) {
      std::vector<int> rows(data.n);
      for (int i = 0; i < data.n; i++) {
        rows[i] = i;
      }
      rng.shuffle(rows);
      rows.resize(30 + b % 20);
      for (int& row : rows) {
        row = replace ? rng.rand_int(data.n) : row;
      }
      samples.push_back(rows);
    }
    const auto model = forest(data, 200, settings, samples);
    for (StandardErrorMethod method : {INFJACK, JACK}) {
      check(*model, counts_of(*model), replace, method);
    }
  }
  settings = usual(data);
  for (int i = 0; i < data.n; i++) {
    settings.clusters.push_back(i % 7 == 0 ? 0 : i % 25);
  }
  settings.clusters[3] = 24;
  for (bool replace : {true, false}) {
    settings.replace = replace;
    settings.sample_size = replace ? data.n : 40;
    const auto model = forest(data, 200, settings);
    for (StandardErrorMethod method : {INFJACK, JACK}) {
      check(*model, counts_of(*model, settings.clusters), replace, method);
    }
  }
  // given samples need not have whole clusters
  settings.sample_size = 0;
  CHECK_THROWS_WITH(errors_of(*forest(data, 20, settings, bootstrap(data.n, data.n, tree_seeds(1, 20))), new_rows(3, 3)), ContainsSubstring("whole clusters"));
}

TEST_CASE("honest trees: both parts of a sample without replacement count") {
  const TrainingData data = example_data(80, 3);
  Settings settings = usual(data);
  settings.sample_size = 0;
  Random rng(4);
  std::vector<std::vector<int>> samples, others;
  for (int b = 0; b < 200; b++) {
    std::vector<int> rows(data.n);
    for (int i = 0; i < data.n; i++) {
      rows[i] = i;
    }
    rng.shuffle(rows);
    samples.emplace_back(rows.begin(), rows.begin() + 20);
    others.emplace_back(rows.begin() + 20, rows.begin() + 40);
  }
  const auto honest = forest(data, 200, settings, samples, others, [](Hooks& h) { h.node_assign = mean_of_others; });
  for (StandardErrorMethod method : {INFJACK, JACK}) {
    check(*honest, counts_of(*honest, {}, true), false, method);
  }
  // without a custom function, they change nothing
  const auto usual_trees = forest(data, 200, settings, samples, others);
  check(*usual_trees, counts_of(*usual_trees), false, INFJACK);
  // drawn with replacement, or with observations in both parts, nobody can tell
  others[7][3] = samples[7][3];
  CHECK_THROWS_WITH(errors_of(*forest(data, 200, settings, samples, others, [](Hooks& h) { h.node_assign = mean_of_others; }), new_rows(3, 3)), ContainsSubstring("other_indices"));
}

TEST_CASE("forests whose standard errors are not known are errors") {
  const TrainingData data = example_data(60, 3);
  const std::vector<double> X = new_rows(4, 3);
  const auto fails = [&](ForestModel& model, const char* message) { CHECK_THROWS_WITH(errors_of(model, X), ContainsSubstring(message)); };
  fails(*forest(data, 1, usual(data)), "one tree");
  Settings settings = usual(data);
  settings.sample_size = 0;
  std::vector<int> all;
  for (int i = 0; i < data.n; i++) {
    all.push_back(i);
  }
  fails(*forest(data, 9, settings, std::vector<std::vector<int>>(9, all)), "all trees have the same observations");
  std::vector<int> repeated = all;
  repeated[0] = 1;
  fails(*forest(data, 9, settings, std::vector<std::vector<int>>(9, repeated)), "all trees have the same observations");
  settings = usual(data);
  for (int i = 0; i < data.n; i++) {
    settings.strata.push_back(i % 2);
  }
  fails(*forest(data, 9, settings), "strata");
  settings = usual(data);
  settings.feature_penalties = {0.5, 0, 0};
  fails(*forest(data, 9, settings), "feature_penalty");
  const auto with = [&](const std::function<void(Hooks&)>& hooks) { return forest(data, 9, usual(data), {}, {}, hooks); };
  fails(*with([](Hooks& h) { h.prepare_tree = nothing_to_prepare; }), "prepare_tree_script");
  fails(*with([](Hooks& h) { h.aggregation = constant_aggregation; }), "aggregation_script");
  fails(*with([](Hooks& h) { h.node_assign = two_numbers; }), "several numbers");
  // one number of your own for each leaf is fine
  const auto one = with([](Hooks& h) { h.node_assign = no_change; });
  check(*one, counts_of(*one), true, INFJACK);
  const auto pruned = with([](Hooks& h) { h.prune_if = prune_nothing; });
  pruned->prune(0);
  fails(*pruned, "pruned");
  // all trees have all observations but for one: the jackknife has too few that are ever out of bag
  std::vector<std::vector<int>> samples(9, all);
  samples[3].erase(samples[3].begin());
  settings = usual(data);
  settings.sample_size = 0;
  CHECK_THROWS_WITH(errors_of(*forest(data, 9, settings, samples), X, JACK), ContainsSubstring("each tree must be without some"));
  CHECK_THROWS_WITH(errors_of(*forest(data, 9, usual(data)), X, JACK, true), ContainsSubstring("infinitesimal jackknife"));
}

TEST_CASE("shrunk and trimmed trees, and those from a file") {
  const TrainingData data = example_data(80, 3);
  const auto model = forest(data, 300, usual(data));
  const auto copy = model->prepare_refit(Refit());
  const std::vector<unsigned char> bytes = model->serialize();
  copy->deserialize(bytes.data(), bytes.size());
  const std::vector<double> X = new_rows(40, 3);
  CHECK(errors_of(*copy, X, JACK).values == errors_of(*model, X, JACK).values);
  CHECK(errors_of(*copy, X, INFJACK, true).values == errors_of(*model, X, INFJACK, true).values);
  model->change_all_leaves(0.5, 3, 2);
  check(*model, counts_of(*model), true, INFJACK);
}

TEST_CASE("a forest that has fewer trees than it could have") {
  for (int num_classes : {0, 2}) {
    TrainingData data = example_data(80, 3, num_classes);
    Settings settings = usual(data);
    settings.stop_at_convergence = true;
    settings.tolerance = 0.05;
    ForestModel model(data, settings, {}, {}, tree_seeds(5, 10000), 5);
    model.build(3);
    model.wait(no_poll);
    const int num_trees = model.progress();
    REQUIRE(num_trees < 1000);
    settings.stop_at_convergence = false;
    const auto same = forest(data, num_trees, settings);
    const std::vector<double> X = new_rows(4000, 3);  // more than one part
    const std::vector<double> found = errors_of(model, X, INFJACK, false, num_classes).values, expected = errors_of(*same, X, INFJACK, false, num_classes).values;
    for (std::size_t i = 0; i < found.size(); i++) {
      CHECK((found[i] == expected[i] || (is_missing(found[i]) && is_missing(expected[i]))));
    }
    if (num_classes == 0) {
      const std::vector<double> alone = trees_of(*same, std::vector<double>({X[3999], X[7999], X[11999]}), 1)[0];
      const double variance = direct_variance(counts_of(*same), alone, true, INFJACK);
      CHECK((variance < 0 ? is_missing(found[3999]) : std::abs(found[3999] * found[3999] - variance) < 1e-13));
    }
  }
}

TEST_CASE("rows where all trees agree have no standard error, not one of rounding") {
  Resampling resampling;
  resampling.num_units = 30;
  resampling.num_trees = 50;
  const std::vector<std::vector<int>> samples = bootstrap(30, 30, tree_seeds(1, 50));
  resampling.units_of = [&](int b, std::vector<int>& units) { units = samples[b]; };
  const auto predictions = [](int begin, int end, std::vector<double>& result) { result.assign(static_cast<std::size_t>(end - begin) * 50, 0.1); };
  for (bool calibrate : {false, true}) {
    StandardErrorOptions options;
    options.calibrate = calibrate;
    const StandardErrors found = standard_errors(resampling, predictions, 25, 1, options, 1, 1, no_poll);
    CHECK(found.num_negative == 0);
    CHECK(std::all_of(found.values.begin(), found.values.end(), [](double se) { return se == 0; }));
  }
}

TEST_CASE("the calibration, step by step") {
  const TrainingData data = example_data(150, 3);
  const auto model = forest(data, 101, usual(data));  // an odd number: the halves differ
  const int n_star = 200;
  const std::vector<double> X = new_rows(n_star, 3);
  const Matrix N = counts_of(*model), t = trees_of(*model, X, n_star);
  const std::vector<char> half = half_of_trees(101, 5);
  CHECK(std::count(half.begin(), half.end(), 1) == 50);
  Matrix N_half;
  for (int b = 0; b < 101; b++) {
    if (half[b]) {
      N_half.push_back(N[b]);
    }
  }
  std::vector<double> variances, of_half;
  double noise_of_counts = 0, quadratic = 0;
  for (int i = 0; i < data.n; i++) {
    double sum = 0, square = 0;
    for (const std::vector<double>& row : N) {
      sum += row[i] / 101;
      square += row[i] * row[i] / 101;
    }
    noise_of_counts += square - sum * sum;
  }
  for (const std::vector<double>& row : t) {
    std::vector<double> chosen;
    double v = 0;
    for (int b = 0; b < 101; b++) {
      v += std::pow(row[b] - mean_over(row), 2) / 101;
      if (half[b]) {
        chosen.push_back(row[b]);
      }
    }
    variances.push_back(direct_variance(N, row, true, INFJACK));
    // the noise of the counts is that of all trees
    double v_half = 0, noise_of_half = 0;
    for (double value : chosen) {
      v_half += std::pow(value - mean_over(chosen), 2) / 50;
    }
    for (int i = 0; i < data.n; i++) {
      double sum = 0, square = 0;
      for (const std::vector<double>& counts : N_half) {
        sum += counts[i] / 50;
        square += counts[i] * counts[i] / 50;
      }
      noise_of_half += square - sum * sum;
    }
    of_half.push_back(direct_variance(N_half, chosen, true, INFJACK) + (noise_of_half - noise_of_counts) * v_half / 50);
    quadratic += 2 * std::pow(noise_of_counts * v / 101, 2) / data.n / n_star;
  }
  const double noise = monte_carlo_noise(variances, of_half, 50 / 101.0, quadratic);
  std::vector<double> expected = variances;
  REQUIRE(calibrate_variances(expected, noise));
  const StandardErrors found = errors_of(*model, X, INFJACK, true);
  CHECK(found.calibration == CalibrationResult::DONE);
  CHECK(found.num_negative == 0);
  CHECK(std::any_of(variances.begin(), variances.end(), [](double v) { return v < 0; }));
  for (int i = 0; i < n_star; i++) {
    CHECK_THAT(found.values[i], WithinRel(std::sqrt(expected[i]), 1e-8));
  }
  CHECK(errors_of(*model, X, INFJACK, true, 0, 5).values == found.values);

  // too few rows
  const std::vector<double> few = new_rows(20, 3);
  const StandardErrors not_calibrated = errors_of(*model, few, INFJACK, true);
  CHECK(not_calibrated.calibration == CalibrationResult::TOO_FEW_ROWS);
  const std::vector<double> plain = errors_of(*model, few).values;
  for (int i = 0; i < 20; i++) {
    CHECK((not_calibrated.values[i] == plain[i] || (is_missing(plain[i]) && is_missing(not_calibrated.values[i]))));
  }
  CHECK(errors_of(*model, new_rows(21, 3), INFJACK, true).calibration == CalibrationResult::DONE);
}

namespace {
double normal(Random& rng) {  // Box and Muller
  return std::sqrt(-2 * std::log(1 - rng.rand())) * std::cos(6.283185307179586 * rng.rand());
}
}  // namespace

TEST_CASE("the noise from a part of the trees is that of the estimates") {
  // e_i is the mean of the noise of two parts of the trees, and c_i is known
  Random rng(12);
  const int n = 20, repetitions = 250000;
  for (double signal : {0.0, 0.3, 3.0}) {
    for (double half : {0.5, 0.4}) {
      std::vector<double> of_all, of_half;
      double sum = 0, squares = 0;
      for (int r = 0; r < repetitions; r++) {
        double all = 0, part = 0;
        for (int i = 0; i < n; i++) {
          const double e1 = normal(rng) / std::sqrt(half), e2 = normal(rng) / std::sqrt(1 - half), e = half * e1 + (1 - half) * e2;
          all += (signal + e) * (signal + e) - 1;
          part += (signal + e1) * (signal + e1) - 1 / half;
        }
        of_all.push_back(all);
        of_half.push_back(part);
        sum += all / repetitions;
        squares += all * all / repetitions;
      }
      CHECK_THAT(monte_carlo_noise(of_all, of_half, half, 2.0 * n), WithinRel(squares - sum * sum, 0.04));
    }
  }
  // never less than the part that is known
  CHECK(monte_carlo_noise({1, 2}, {1, 2}, 0.5, 0.7) == 0.7);
}

TEST_CASE("the deconvolution finds the true values better than the estimates do") {
  Random rng(2);
  for (int n : {60, 3000}) {
    for (double sd : {0.05, 0.4, 1.5}) {
      std::vector<double> truth, observed;
      for (int i = 0; i < n; i++) {
        truth.push_back(0.5 + rng.rand() * rng.rand() * 2);
        observed.push_back(truth.back() + sd * normal(rng));
      }
      std::vector<double> calibrated = observed;
      REQUIRE(calibrate_variances(calibrated, sd * sd));
      double before = 0, after = 0;
      for (int i = 0; i < n; i++) {
        CHECK(calibrated[i] > 0);
        before += std::pow(std::max(0.0, observed[i]) - truth[i], 2) / n;
        after += std::pow(calibrated[i] - truth[i], 2) / n;
      }
      INFO("n " << n << ", sd " << sd << ", squared error before " << before << " and after " << after);
      CHECK(after < (sd > 0.1 ? 0.8 : 1.15) * before);  // little noise leaves nothing to gain, but nothing is lost either
    }
  }
  // hardly any noise: hardly any change
  std::vector<double> values = {1, 5, 2, 8}, same = values;
  REQUIRE(calibrate_variances(values, 1e-12));
  for (int i = 0; i < 4; i++) {
    CHECK_THAT(values[i], WithinAbs(same[i], 1e-5));
  }
  // nothing to go by
  std::vector<double> negative = {-1, -2};
  CHECK(!calibrate_variances(negative, 1));
  CHECK(negative == std::vector<double>({-1, -2}));
  CHECK(!calibrate_variances(values, 0));
  CHECK(!calibrate_variances(values, MISSING));
}
