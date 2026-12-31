// Tests of the engine without R, for sanitizers and compilers that R is not built with. Run by run.sh. They are few and need no library; the unit tests
// are in test_*.cpp.
#include "yarf_forest.h"

#include "yarf_leaves.h"
#include "yarf_proximity.h"
#include "yarf_shap.h"
#include "yarf_conformal.h"
#include "yarf_standard_errors.h"

#include <cstdio>
#include <cstdlib>

using namespace yarf;

#define CHECK(condition)                                                  \
  if (!(condition)) {                                                     \
    std::fprintf(stderr, "%s:%d: failed: %s\n", __FILE__, __LINE__, #condition); \
    std::exit(1);                                                         \
  }

namespace {

const int N = 200, P = 4, TREES = 24, NEW = 50;
const Poll NO_POLL = [] {};

void absolute_errors(Node& node, double& result, std::string& error) {
  guard(error, [&] {
    const VectorXd ys = node.node_ys();
    node.y_pred = median(ys);
    node.other_info["median"] = {node.y_pred};
    result = (ys.array() - node.y_pred).abs().sum();
  });
}
void always_fails(Node&, double&, std::string& error) {
  guard(error, [] { throw std::runtime_error("as expected"); });
}
void first_tree(const double* y_hats, int, int, const double*, int, int, const int*, const Node* const*, Forest&, std::vector<double>& result,
                std::string&) {
  result = {y_hats[0]};
}
void below_depth_2(Node& node, bool& result, std::string&) { result = node.depth >= 3; }

// Data with missing values and ties, always the same; not built. until_convergence: with a tolerance that hardly any forest reaches
std::unique_ptr<ForestModel> make_model(bool regression, bool until_convergence = false) {
  Random rng(7);
  TrainingData data;
  data.n = N;
  data.p = P;
  data.is_a_regression = regression;
  data.X.resize(N, P);
  data.y.resize(N);
  data.Xother.resize(N, 0);
  for (int i = 0; i < N; i++) {
    for (int j = 0; j < P; j++) {
      data.X(i, j) = rng.rand() < 0.1 ? MISSING : j == 1 ? rng.rand_int(3) : rng.rand();
    }
    data.y[i] = regression ? rng.rand() + (data.X(i, 0) > 0.5) : 1 + rng.rand_int(3);
  }
  std::vector<std::vector<int>> bootstrap(TREES);
  std::vector<std::int64_t> seeds;
  for (std::vector<int>& rows : bootstrap) {
    for (int i = 0; i < N; i++) {
      rows.push_back(rng.rand_int(N));
    }
    seeds.push_back(rng.rand_int(1 << 30));
  }
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 2;
  settings.stop_at_convergence = until_convergence;
  settings.tolerance = 1e-9;
  return std::unique_ptr<ForestModel>(new ForestModel(std::move(data), settings, bootstrap, {}, seeds, 3));
}

// NaN equals NaN here
bool same(const std::vector<double>& a, const std::vector<double>& b) {
  if (a.size() != b.size()) {
    return false;
  }
  for (std::size_t i = 0; i < a.size(); i++) {
    if (a[i] != b[i] && !(is_missing(a[i]) && is_missing(b[i]))) {
      return false;
    }
  }
  return true;
}

void test_random() {
  // the state 1, 2, 3, 4 cannot be set from outside, so this is the start of the stream of seed 0
  Random a(0), b(0), c(1);
  CHECK(a.next() == b.next());
  CHECK(a.next() != c.next());
  int counts[5] = {0};
  for (int i = 0; i < 50000; i++) {
    counts[a.rand_int(5)]++;
    const double u = a.rand();
    CHECK(u >= 0 && u < 1);
  }
  for (int count : counts) {
    CHECK(count > 9500 && count < 10500);
  }
}

void test_kernels() {
  // the portable functions and those chosen for this processor agree up to rounding
  Random rng(5);
  for (int count : {1, 3, 4, 7, 64, 101}) {
    std::vector<std::uint64_t> keys(count + 1);
    std::vector<double> sums(count), left(count), right(count), a(count), b(count);
    double sum = 0;
    for (int i = 0; i <= count; i++) {
      keys[i] = (static_cast<std::uint64_t>(i / 2) << 32) | i;
    }
    for (int i = 0; i < count; i++) {
      sums[i] = sum += rng.rand() - 0.5;
      left[i] = i + 1;
      right[i] = 2 * count - i;
    }
    const RegressionSums s = {1, 0.25, count + 1.0, sum + 0.5};
    const double low_a = portable_kernels().score_regression(keys.data(), sums.data(), count, s, a.data());
    const double low_b = kernels().score_regression(keys.data(), sums.data(), count, s, b.data());
    CHECK(low_a == low_b || std::abs(low_a - low_b) < 1e-12);
    for (int i = 0; i < count; i++) {
      CHECK(a[i] == b[i] || std::abs(a[i] - b[i]) < 1e-12);
      CHECK(std::isinf(a[i]) == (i % 2 == 0));  // between equal values
    }
    const double class_a = portable_kernels().score_classification(keys.data(), left.data(), right.data(), count, 1, count + 1, a.data());
    const double class_b = kernels().score_classification(keys.data(), left.data(), right.data(), count, 1, count + 1, b.data());
    CHECK(class_a == class_b || std::abs(class_a - class_b) < 1e-12);
    for (bool squares : {true, false}) {  // the sizes are `left` and `right`
      const auto score = [&](const Kernels& k, std::vector<double>& scores) {
        return k.score_weighted(keys.data(), sums.data(), right.data(), left.data(), right.data(), squares, count, scores.data());
      };
      const double weighted_a = score(portable_kernels(), a), weighted_b = score(kernels(), b);
      CHECK(weighted_a == weighted_b || std::abs(weighted_a - weighted_b) < 1e-12);
      for (int i = 0; i < count; i++) {
        const double top = squares ? sums[i] * sums[i] : sums[i], expected = -(top / left[i] + (squares ? right[i] : 1));
        CHECK(a[i] == b[i] || std::abs(a[i] - b[i]) < 1e-12);
        CHECK(i % 2 == 0 ? std::isinf(a[i]) : std::abs(a[i] - expected) < 1e-12 * std::abs(expected));
      }
    }
  }
}

// Uses a forest from several threads while it grows, compares it with one thread, saves, damages and prunes it. hooks: with custom functions
void test_forest(bool regression, bool hooks) {
  std::unique_ptr<ForestModel> model = make_model(regression);
  if (hooks) {
    model->set_hooks([](Hooks& h) {
      h.cost_single_node = absolute_errors;
      h.aggregation = first_tree;
    });
  }
  std::vector<double> X(NEW * P, 0.4);
  X[3] = MISSING;
  model->track_oob_costs(true);
  model->build(4);
  for (int k = 0; k < 5; k++) {  // use the forest while it grows
    model->predict(X.data(), NEW, 3, NO_POLL);
    model->predict_out_of_bag(3, NO_POLL);
    model->attribute_counts(true);
    model->oob_costs_by_iteration();
  }
  model->wait(NO_POLL);
  CHECK(model->progress() == TREES && !model->stopped());

  // the number of threads does not matter
  std::unique_ptr<ForestModel> serial = make_model(regression);
  if (hooks) {
    serial->set_hooks([](Hooks& h) {
      h.cost_single_node = absolute_errors;
      h.aggregation = first_tree;
    });
  }
  serial->build(1);
  serial->wait(NO_POLL);
  const std::vector<double> y_hats = model->predict(X.data(), NEW, 3, NO_POLL);
  CHECK(same(y_hats, serial->predict(X.data(), NEW, 1, NO_POLL)));
  CHECK(same(model->predict_out_of_bag(3, NO_POLL), serial->predict_out_of_bag(1, NO_POLL)));

  std::vector<std::string> paths;
  std::vector<std::vector<double>> costs;
  model->proximity(X.data(), NEW, paths, costs, 3, NO_POLL);
  CHECK(paths[0].size() == costs[0].size() && paths[0].back() == 'T');
  model->interaction_counts();

  // a saved forest predicts the same, and a damaged one is an error, not a crash
  const std::vector<unsigned char> bytes = model->serialize();
  std::unique_ptr<ForestModel> loaded = make_model(regression);
  loaded->deserialize(bytes.data(), bytes.size());
  if (!hooks) {
    CHECK(same(y_hats, loaded->predict(X.data(), NEW, 1, NO_POLL)));
  }
  for (std::size_t cut = 0; cut < bytes.size(); cut += bytes.size() / 60 + 1) {
    bool failed = false;
    try {
      make_model(regression)->deserialize(bytes.data(), cut);
    } catch (const std::exception&) {
      failed = true;
    }
    CHECK(failed);
    std::vector<unsigned char> damaged = bytes;
    for (int k = 0; k < 4; k++) {
      damaged[30 + (cut * 7 + k * 131) % (damaged.size() - 30)] ^= 0x55;
    }
    std::unique_ptr<ForestModel> other = make_model(regression);
    try {
      other->deserialize(damaged.data(), damaged.size());
      other->predict(X.data(), NEW, 1, NO_POLL);
    } catch (const std::exception&) {
    }
  }

  model->set_hooks([](Hooks& h) { h.prune_if = below_depth_2; });
  for (int t = 0; t < TREES; t++) {
    model->prune(t);
    std::vector<const Node*> todo(1, model->tree(t).root);
    while (!todo.empty()) {
      const Node& node = *todo.back();
      todo.pop_back();
      CHECK(node.depth <= 3 && (node.depth < 3 || node.is_leaf));
      if (!node.is_leaf) {
        todo.push_back(node.left);
        todo.push_back(node.right);
      }
    }
  }
  model->predict(X.data(), NEW, 2, NO_POLL);
}

// a forest that is deleted while it grows, one that may converge and one whose custom function fails
void test_stopping() {
  for (bool regression : {true, false}) {
    std::unique_ptr<ForestModel> dropped = make_model(regression, true);
    dropped->build(4);
    dropped.reset();  // while it is built
    std::unique_ptr<ForestModel> converging = make_model(regression, true);
    converging->build(3);
    converging->wait(NO_POLL);
    CHECK(converging->progress() > 0);
  }
  std::unique_ptr<ForestModel> failing = make_model(true);
  failing->set_hooks([](Hooks& h) { h.cost_single_node = always_fails; });
  failing->build(3);
  std::string message;
  try {
    failing->wait(NO_POLL);
  } catch (const std::exception& e) {
    message = e.what();
  }
  CHECK(message.find("as expected") != std::string::npos);
}

// samples that the engine draws while the trees grow: without replacement, by class and by cluster
void test_sampling() {
  for (int kind = 0; kind < 3; kind++) {
    const TrainingData data = make_model(false)->data();
    Settings settings;
    settings.mtry = 2;
    settings.sample_size = N / 2;
    settings.replace = kind != 0;
    settings.stratify_by_class = kind == 1;
    for (int i = 0; i < N && kind == 2; i++) {
      settings.clusters.push_back(i / 6);
    }
    std::vector<std::vector<double>> y_hats;
    for (int num_threads : {1, 4}) {
      ForestModel model(data, settings, {}, {}, std::vector<std::int64_t>(TREES, 5), 3);
      model.track_oob_costs(true);
      model.build(num_threads);
      model.wait(NO_POLL);
      y_hats.push_back(model.predict_out_of_bag(num_threads, NO_POLL));
    }
    CHECK(same(y_hats[0], y_hats[1]));
  }
}

// a forest whose time is over while several threads build it, with and without waiting for convergence
void test_time_limit() {
  for (bool until_convergence : {false, true}) {
    Settings settings;
    settings.mtry = 2;
    settings.sample_size = N;
    settings.max_seconds = 0.02;
    settings.stop_at_convergence = until_convergence;
    settings.tolerance = 1e-9;
    std::vector<std::int64_t> seeds(100000);
    for (std::size_t t = 0; t < seeds.size(); t++) {
      seeds[t] = static_cast<std::int64_t>(t);
    }
    ForestModel model(make_model(true)->data(), settings, {}, {}, seeds, 3);
    model.build(4);
    while (model.is_building()) {
      model.progress();
      model.out_of_time();
    }
    model.wait(NO_POLL);
    const int k = model.progress();
    CHECK(model.out_of_time() && model.stopped() && k >= 1 && k < model.num_trees());
    CHECK(model.completed(k - 1) && !model.completed(k));
  }
}

// what is computed from a finished forest, on several threads
void test_finished() {
  std::unique_ptr<ForestModel> model = make_model(true), other = make_model(true);
  model->build(4);
  model->wait(NO_POLL);
  other->build(1);
  other->wait(NO_POLL);
  const std::vector<double> errors = errors_of_leaves(*model, {{0, 0}, {1, 0}, {0, 10}}, 4, NO_POLL);
  CHECK(errors.size() == 3);
  std::vector<double> P(static_cast<std::size_t>(N) * N), Q(P.size());
  for (ForestModel* m : {model.get(), other.get()}) {
    const int num_threads = m == model.get() ? 4 : 1;
    m->change_all_leaves(0.5, 0, num_threads);
    m->change_all_leaves(0, 10, num_threads);
    for (Proximity type : {Proximity::LEAF, Proximity::OOB, Proximity::GAP}) {
      proximities(*m, type, nullptr, 0, {}, nullptr, 0, (m == model.get() ? P : Q).data(), num_threads, NO_POLL);
    }
  }
  CHECK(same(P, Q));
  CHECK(same(outlier_scores(*model, Proximity::LEAF, 4, NO_POLL), outlier_scores(*other, Proximity::LEAF, 1, NO_POLL)));
  CHECK(same(proximity_map(*model, 2, 1, 4, NO_POLL).points, proximity_map(*other, 2, 1, 1, NO_POLL).points));
  const double* X = model->data().X.data();
  CHECK(same(shap_values(*model, X, N, 0, 4, NO_POLL).values, shap_values(*other, X, N, 0, 1, NO_POLL).values));
  CHECK(same(model->quantiles(X, N, {0.1, 0.5, 0.9}, 4, NO_POLL), other->quantiles(X, N, {0.1, 0.5, 0.9}, 1, NO_POLL)));
  for (StandardErrorMethod method : {StandardErrorMethod::INFINITESIMAL_JACKKNIFE, StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP}) {
    StandardErrorOptions options;
    options.method = method;
    options.calibrate = method == StandardErrorMethod::INFINITESIMAL_JACKKNIFE;
    const std::vector<double> several = standard_errors(*model, X, N, 0, options, 4, NO_POLL).values, one = standard_errors(*other, X, N, 0, options, 1, NO_POLL).values;
    CHECK(same(several, one));
  }
  CHECK(same(conformal_intervals(*model, X, N, 0.9, 4, NO_POLL).upper, conformal_intervals(*other, X, N, 0.9, 1, NO_POLL).upper));
}

// other ways to split a node, on several threads
void test_split_rules() {
  for (SplitRule rule : {SplitRule::USUAL, SplitRule::EXTRATREES, SplitRule::POISSON, SplitRule::ABSOLUTE, SplitRule::RANK, SplitRule::ENTROPY}) {
  for (bool constrained : {false, true}) {
  for (bool regression : {true, false}) {
    if (rule != SplitRule::USUAL && rule != SplitRule::EXTRATREES && regression == (rule == SplitRule::ENTROPY)) {
      continue;
    }
    std::vector<std::vector<double>> y_hats;
    for (int num_threads : {1, 4}) {
      Settings settings;
      settings.mtry = 2;
      settings.sample_size = N;
      settings.split_rule = rule;
      settings.num_random_splits = 3;
      if (constrained) {
        settings.monotone = {1, 0, -1, 0};
        settings.interaction_groups = {{0, 1}, {1, 2, 3}};
        settings.feature_penalties = {0.5, 0.5, 0.9, 0.5};
      }
      TrainingData data = make_model(regression)->data();
      data.levels = {{}, {"a", "b"}, {}, {}};  // feature 1 has the values 0, 1 and 2, or none
      if (constrained && !regression) {
        data.y = data.y.cwiseMin(2.0);  // two classes
      }
      ForestModel model(data, settings, {}, {}, std::vector<std::int64_t>(TREES, 5), 3);
      model.build(num_threads);
      model.wait(NO_POLL);
      y_hats.push_back(model.predict_out_of_bag(num_threads, NO_POLL));
    }
    CHECK(same(y_hats[0], y_hats[1]));
  }
  }
  }
}

}  // namespace

int main() {
  test_random();
  test_kernels();
  for (bool regression : {true, false}) {
    for (bool hooks : {false, true}) {
      test_forest(regression, hooks);
    }
  }
  test_stopping();
  test_sampling();
  test_time_limit();
  test_finished();
  test_split_rules();
  std::printf("all tests of the engine passed (kernels: %s)\n", kernels().name);
}
