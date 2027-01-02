// The same results on every system: forests, predictions and studies of all kinds, against checksums that are committed (reference_checksums.txt).
// CI runs this on Linux, macOS and Windows, on x86-64 and ARM, with several compilers and flags. One bit that differs in one number changes a checksum.
//
// After a change of results that NEWS.md describes: YARF_WRITE_REFERENCE=1 build/test_reference writes the file anew. If a checksum differs on one system
// only, it is not the file that is wrong.
#include "example.h"

#include "yarf_conformal.h"
#include "yarf_data.h"
#include "yarf_importance.h"
#include "yarf_isolation.h"
#include "yarf_javascript.h"
#include "yarf_local_errors.h"
#include "yarf_math.h"
#include "yarf_oob.h"
#include "yarf_options.h"
#include "yarf_calibration.h"
#include "yarf_extremes.h"
#include "yarf_forest_plots.h"
#include "yarf_linear.h"
#include "yarf_causal.h"
#include "yarf_local_linear.h"
#include "yarf_offset.h"
#include "yarf_ordinal.h"
#include "yarf_oob_intervals.h"
#include "yarf_plots.h"
#include "yarf_rules.h"
#include "yarf_standard_errors.h"
#include "yarf_tree_html.h"
#include "yarf_studies.h"

#include "catch_amalgamated.hpp"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <map>
#include <thread>

using namespace yarf;

namespace {

// FNV-1a with 64 bits (Fowler, Noll and Vo, RFC 9923) of the bits of all that is added
class Checksum {
 public:
  Checksum& add(const unsigned char* bytes, std::size_t size) {
    for (std::size_t i = 0; i < size; i++) {
      hash_ = (hash_ ^ bytes[i]) * 0x100000001B3ULL;
    }
    return *this;
  }
  Checksum& add(double value) {
    std::uint64_t bits;
    std::memcpy(&bits, &value, sizeof(bits));
    if (is_missing(value)) {
      bits = 0x7FF8000000000000ULL;  // the sign of a NaN depends on the processor and means nothing
    }
    unsigned char bytes[8];
    for (int k = 0; k < 8; k++) {
      bytes[k] = static_cast<unsigned char>(bits >> (8 * k));
    }
    return add(bytes, 8);
  }
  template <class T>
  Checksum& add(const std::vector<T>& values) {
    add(static_cast<double>(values.size()));
    for (const T& value : values) {
      add(static_cast<double>(value));
    }
    return *this;
  }
  std::string text() const {
    char text[17];
    std::snprintf(text, sizeof(text), "%016llx", static_cast<unsigned long long>(hash_));
    return text;
  }

 private:
  std::uint64_t hash_ = 0xCBF29CE484222325ULL;
};

std::map<std::string, std::string> read_reference() {
  std::map<std::string, std::string> reference;
  std::ifstream file(YARF_REFERENCE);
  std::string checksum, name;
  while (file >> checksum && std::getline(file >> std::ws, name)) {
    if (!name.empty() && name.back() == '\r') {
      name.pop_back();
    }
    reference[name] = checksum;
  }
  return reference;
}

std::map<std::string, std::string> found;
void check(const std::string& name, const Checksum& checksum) {
  static const std::map<std::string, std::string> reference = read_reference();
  found[name] = checksum.text();
  if (std::getenv("YARF_WRITE_REFERENCE") != nullptr) {
    std::ofstream file(YARF_REFERENCE, std::ios::binary);
    for (const auto& entry : found) {
      file << entry.second << " " << entry.first << "\n";
    }
    return;
  }
  INFO(name);
  const auto expected = reference.find(name);
  CHECK((expected == reference.end() ? "no such name in reference_checksums.txt" : expected->second) == checksum.text());
}

// Numbers of many sizes, ties and missing values. y is far from a round number, so that sums are rounded.
TrainingData reference_data(int num_classes = 0) {
  TrainingData data = example_data(300, 5, num_classes, 41);
  Random rng(42);
  for (int i = 0; i < data.n; i++) {
    data.X(i, 1) = static_cast<double>(rng.rand_int(6));
    data.X(i, 2) = data.X(i, 2) * 1e6 / 3;
    data.X(i, 3) = rng.rand() < 0.2 ? MISSING : data.X(i, 3) / 7;
    if (num_classes == 0) {
      data.y[i] = data.y[i] / 3 + data.X(i, 1) * 0.1 + (i % 50 == 0 ? 1e5 / 7 : 0);
    } else if (rng.rand() < 0.2) {
      data.y[i] = 1 + rng.rand_int(num_classes);
    }
  }
  return data;
}

struct Example {
  int num_classes = 0;
  int num_trees = 40;
  bool weighted = false;
  std::vector<double> class_weights;
  std::function<void(Settings&)> set = [](Settings&) {};
  std::function<void(TrainingData&)> change_data = [](TrainingData&) {};
  std::vector<std::pair<std::string, std::string>> scripts;  // hooks in JavaScript
};

std::unique_ptr<ForestModel> build(const Example& example, int num_threads) {
  TrainingData data = reference_data(example.num_classes);
  if (example.weighted) {
    Random rng(43);
    for (int i = 0; i < data.n; i++) {
      data.weights.push_back(rng.rand() / 3);
    }
  }
  data.class_weights = example.class_weights;
  example.change_data(data);
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = default_nodesize(data.is_a_regression);
  settings.sample_size = data.n;
  example.set(settings);
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(2026, example.num_trees), 2026));
  for (const auto& script : example.scripts) {
    model->set_hooks([&](Hooks& hooks) { set_javascript_hook(hooks, {script.first, std::string(JAVASCRIPT_MARK) + "\n" + script.second}, ""); });
  }
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

Checksum checksum_of(ForestModel& model, int num_classes, bool custom_cost) {
  Checksum checksum;
  std::vector<unsigned char> bytes = model.serialize();
  std::memset(bytes.data() + 14, 0, sizeof(double));  // the time of completion
  checksum.add(bytes.data(), bytes.size());
  const TrainingData& data = model.data();
  checksum.add(model.predict(data.X.data(), data.n, 2, no_poll));
  const OobSummary s = oob_summary(model, num_classes, nullptr, custom_cost, 2, no_poll);
  checksum.add(s.y_hat).add(s.residuals).add(s.costs).add(s.confusion).add(s.model_errors).add(s.use_errors);
  for (double value : {s.l1, s.l2, s.pseudo_rsq, s.rmse, s.mae, s.total_cost, s.average_cost, s.median_cost, s.misclassification}) {
    checksum.add(value);
  }
  checksum.add(static_cast<double>(model.progress())).add(model.oob_costs_by_iteration());
  checksum.add(model.convergence().gap).add(static_cast<double>(model.convergence().num_trees_needed));
  return checksum;
}

// with one thread and with four
void check_forest(const std::string& name, const Example& example, bool custom_cost = false) {
  const Checksum one = checksum_of(*build(example, 1), example.num_classes, custom_cost);
  CHECK(one.text() == checksum_of(*build(example, 4), example.num_classes, custom_cost).text());
  check(name, one);
}

void converge(Settings& settings, double tolerance) {
  settings.stop_at_convergence = true;
  settings.tolerance = tolerance;
}

}  // namespace

TEST_CASE("the numbers of a generator") {
  Checksum checksum;
  Random rng(5);
  std::vector<int> order(100, 1);
  for (int i = 0; i < 1000; i++) {
    checksum.add(rng.rand()).add(static_cast<double>(rng.rand_int(1 + i)));
  }
  check("random numbers", checksum);
  checksum = Checksum().add(validation_order(1000, 7)).add(tree_seeds(7, 100)).add(bootstrap_sample(1000, 1000, 7));
  check("samples, seeds and the validation part", checksum);
}

TEST_CASE("logarithms, exponentials, powers and Poisson samples") {
  Checksum numbers, samples;
  Random rng(12);
  for (int i = 0; i < 5000; i++) {
    const double u = rng.rand();
    numbers.add(log_of(u)).add(log_of(1e9 * u)).add(exp_of(-16 * u)).add(exp_of(1400 * u - 700)).add(power_of(u, i % 40));
  }
  check("logarithms, exponentials and powers", numbers);
  for (int size : {30, 200, 5000}) {
    samples.add(poisson_bootstrap_sample(200, size, 7));
  }
  check("Poisson samples", samples);
}

TEST_CASE("sums, means, medians and percentiles") {
  std::vector<double> values;
  Random rng(6);
  for (int i = 0; i < 10001; i++) {
    values.push_back((rng.rand() - 0.5) * (i % 7 == 0 ? 1e12 : 1) / 3);
  }
  Checksum checksum;
  checksum.add(sum_of(values)).add(mean_of(values)).add(median_of(values));
  const Eigen::Map<const VectorXd> vector(values.data(), static_cast<Eigen::Index>(values.size()));
  for (double p : {1.0, 12.5, 50.0, 99.9}) {
    checksum.add(percentile(vector, p));
  }
  check("sums and quantiles", checksum);
}

TEST_CASE("forests without custom functions") {
  check_forest("a regression", {});
  Example weighted;
  weighted.weighted = true;
  check_forest("a regression with weights", weighted);
  Example small;
  small.set = [](Settings& settings) {
    settings.max_leaves = 7;
    settings.missing_by_quantile = true;
  };
  check_forest("a regression with few leaves", small);
  Example classes;
  classes.num_classes = 3;
  check_forest("a classification", classes);
  classes.weighted = true;
  check_forest("a classification with weights", classes);
}

TEST_CASE("forests with other samples") {
  Example without;
  without.set = [](Settings& settings) {
    settings.replace = false;
    settings.sample_size = 190;
  };
  check_forest("a regression without replacement", without);
  Example clusters;
  clusters.set = [](Settings& settings) {
    for (int i = 0; i < 300; i++) {
      settings.clusters.push_back(i / 7);
    }
  };
  check_forest("a regression with clusters", clusters);
  Example balanced;
  balanced.num_classes = 3;
  balanced.set = [](Settings& settings) {
    settings.stratify_by_class = true;
    settings.stratum_sizes = {20, 20, 20};
  };
  check_forest("a classification with balanced samples", balanced);
}

TEST_CASE("forests with limits and with weights of classes and features") {
  Example limited;
  limited.set = [](Settings& settings) {
    settings.max_depth = 6;
    settings.min_leaf_size = 4;
    settings.feature_weights = {1, 0.1, 3, 1, 1};
    settings.always_try = {3};
  };
  check_forest("a regression with limits and feature weights", limited);
  limited.num_classes = 3;
  limited.weighted = true;
  limited.class_weights = {1, 1.0 / 3, 7};
  check_forest("a classification with limits and class weights", limited);
}

TEST_CASE("class probabilities") {
  Example classes;
  classes.num_classes = 3;
  for (bool weighted : {false, true}) {
    classes.weighted = weighted;
    const auto model = build(classes, 2);
    const ProbabilitySummary s = oob_probabilities(*model, 3, nullptr, 2, no_poll);
    check(weighted ? "class probabilities with weights" : "class probabilities",
          Checksum().add(model->class_probabilities(model->data().X.data(), model->n(), 3, 2, no_poll)).add(s.probabilities).add(s.log_score).add(s.brier_score));
  }
}

TEST_CASE("forests with other split rules") {
  for (int num_classes : {0, 3}) {
    Example random;
    random.num_classes = num_classes;
    random.weighted = num_classes > 0;
    random.set = [](Settings& settings) {
      settings.split_rule = SplitRule::EXTRATREES;
      settings.num_random_splits = 2;
    };
    Example grouped = random;
    grouped.set = [](Settings&) {};
    grouped.change_data = [](TrainingData& data) {  // feature 1 has the values 0, ..., 5
      data.levels = {{}, {"a", "b", "c", "d", "e"}, {}, {}, {}};
    };
    check_forest(num_classes == 0 ? "groups of levels" : "groups of levels in a classification with weights", grouped);
    check_forest(num_classes == 0 ? "extremely randomized trees" : "extremely randomized trees of a classification with weights", random);
  }
}

TEST_CASE("forests with other costs of a regression") {
  for (const auto& rule : {std::make_pair("Poisson deviances", SplitRule::POISSON), std::make_pair("absolute errors as the split rule", SplitRule::ABSOLUTE), std::make_pair("ranks", SplitRule::RANK)}) {
    Example example;
    example.weighted = rule.second != SplitRule::RANK;
    example.set = [&](Settings& settings) { settings.split_rule = rule.second; };
    check_forest(rule.first, example);
  }
}

TEST_CASE("forests that split by the entropy") {
  Example example;
  example.num_classes = 3;
  example.set = [](Settings& settings) { settings.split_rule = SplitRule::ENTROPY; };
  check_forest("entropy", example);
  example.weighted = true;
  example.class_weights = {1, 2, 0.5};
  check_forest("entropy with weights", example);
}

TEST_CASE("forests with constraints") {
  Example example;
  example.set = [](Settings& settings) { settings.monotone = {1, -1, 0, 1, 0}; };
  check_forest("monotone features", example);
  example.weighted = true;
  example.set = [](Settings& settings) {
    settings.monotone = {-1, 0, 1, 1, 0};
    settings.split_rule = SplitRule::ABSOLUTE;
    settings.min_leaf_size = 3;
  };
  check_forest("monotone features with absolute errors and weights", example);
  example.num_classes = 2;
  example.class_weights = {1, 1.7};
  example.set = [](Settings& settings) {
    settings.monotone = {1, -1, 1, -1, 0};
    settings.max_leaves = 20;
  };
  check_forest("monotone features of a classification", example);
  example.set = [](Settings& settings) {
    settings.interaction_groups = {{0, 1}, {1, 2, 3}};
    settings.feature_weights = {1, 2, 1, 1, 0.5};
  };
  check_forest("groups of features", example);
  example.set = [](Settings& settings) { settings.feature_penalties = {0.3, 0.8, 0, 0.7, 0.9}; };
  check_forest("penalties for new features", example);
}

TEST_CASE("forests that are built until they converge") {
  Example regression;
  regression.num_trees = 2000;
  regression.set = [](Settings& settings) { converge(settings, 0.01); };
  check_forest("a regression until convergence", regression);
  Example classes;
  classes.num_classes = 3;
  classes.num_trees = 2000;
  classes.set = [](Settings& settings) { converge(settings, 0.012); };
  check_forest("a classification until convergence", classes);
}

// The functions use +, -, * and / only: log() etc. come from the system
TEST_CASE("forests with custom functions in JavaScript") {
  Example absolute;
  absolute.num_trees = 10;
  absolute.scripts = {
      {"cost_single_node",
       "function nodeCost(node) { const y = node.node_ys(), m = median(y); let s = 0; for (const v of y) s += Math.abs(v - m); return s; }"},
      {"node_assign", "function assignYhatToNode(node) { return node.y_mean() / 3 + node.y_quantile(37); }"},
      {"oob_cost", "function oobCost(y_hat, y) { return Math.abs(y_hat - y) / 7; }"}};
  check_forest("absolute errors", absolute, true);
  Example boosting;
  boosting.set = [](Settings& settings) { settings.max_leaves = 6; };
  boosting.scripts = {{"prepare_tree",
                       "function prepareTree(tree, yarf) {\n"
                       "  const r = yarf.data.y;\n"
                       "  for (let t = 0; t < tree.tree_num; t++) { const f = yarf.fitted(t); for (let i = 0; i < r.length; i++) r[i] -= 0.1 * f[i]; }\n"
                       "  tree.y = r;\n"
                       "}"},
                      {"aggregation", "function aggregateYhatsIntoOneYhat(y_hats, yarf) { let s = 0; for (const v of y_hats) s += 0.1 * v; return s; }"}};
  check_forest("boosting", boosting);
}

TEST_CASE("studies") {
  Example example;
  const auto regression = build(example, 2);
  const PermutationTest test = permutation_test(*regression, 0, false, {0}, 10, 2026, 2, [](int) {}, no_poll);
  check("a permutation test", Checksum().add(test.observed).add(test.permuted).add(test.p_value));
  const PermutationTest exchange = tree_exchange_test(*regression, {0}, ExchangeOptions(), 2, no_poll);
  const NegativeImportances negative = negative_importances_test(*regression, {}, 2026, 2, no_poll);
  check("fast tests", Checksum().add(exchange.observed).add(exchange.permuted).add(exchange.p_value).add(negative.importance).add(negative.p_values));
  SelectOptions of_selection;
  of_selection.max_rounds = 12;
  const Selection selection = select_features(*regression, of_selection, 2, [](int, int, int, int) {}, no_poll);
  check("feature selection", Checksum().add(selection.decisions).add(selection.hits).add(selection.importance).add(selection.highest_shadow));
  InteractionOptions of_interactions;
  of_interactions.num_bootstraps = 4;
  Checksum of_sets;
  for (int num_classes : {0, 3}) {
    example.num_classes = num_classes;
    of_interactions.of_class = num_classes == 0 ? 0 : 2;
    const StableInteractions interactions = stable_interactions(*build(example, 2), of_interactions, 2, no_poll);
    of_sets.add(interactions.losses).add(interactions.weights);
    for (const StableInteractions::Set& set : interactions.sets) {
      of_sets.add(set.features).add(set.stability).add(set.prevalence).add(set.by_chance);
    }
  }
  example.num_classes = 0;
  check("stable interactions", of_sets);
  RuleOptions of_rules;
  of_rules.num_trees = 100;
  const RuleList list = extract_rules(*regression, of_rules, 2, no_poll);
  Checksum of_list;
  of_list.add(list.constant).add(list.min_frequency).add(list.penalty);
  for (const Rule& rule : list.rules) {
    of_list.add(rule.frequency).add(rule.weight).add(rule.if_true).add(rule.if_false);
    for (const Condition& condition : rule.conditions) {
      of_list.add(static_cast<double>(condition.feature)).add(condition.value);
    }
  }
  for (const RuleList::Tried& one : list.tried) {
    of_list.add(one.unexplained).add(one.stability);
  }
  check("a list of rules", of_list);
  const Histogram histogram = permutation_histogram(test.permuted, test.observed, test.p_value, {"a"}, ErrorKind::REGRESSION);
  const TreeDrawing drawing = tree_drawing(*regression, 0, TreeOptions());
  Checksum of_plots;
  of_plots.add(histogram.left).add(histogram.right).add(histogram.count).add(drawing.x).add(drawing.label_x).add(drawing.from_x).add(drawing.to_y);
  for (const std::string& text : drawing.label) {
    of_plots.add(reinterpret_cast<const unsigned char*>(text.data()), text.size());
  }
  check("a histogram and the drawing of a tree", of_plots);
  check("counts", Checksum().add(regression->attribute_counts(false)).add(regression->attribute_counts(true)).add(regression->interaction_counts()));
  ImportanceOptions of_importance;
  of_importance.num_subsamples = 4;
  for (const std::string& type : importance_types()) {
    of_importance.type = importance_type_called(type);
    Checksum checksum;
    for (int num_classes : {0, 3}) {
      example.num_classes = num_classes;
      const Importance result = importance(*build(example, 2), of_importance, 2, no_poll);
      checksum.add(result.loss);
      for (const Importance::Group& group : result.groups) {
        checksum.add(static_cast<double>(group.number)).add(group.value).add(group.standard_error);
      }
    }
    check(type == "permutation" ? "permutation importance" : "importance " + type, checksum);
  }
  check("quantiles", Checksum().add(regression->quantiles(regression->data().X.data(), regression->n(), {0.05, 0.5, 0.95}, 2, no_poll)));
  Checksum of_local;
  for (int num_classes : {0, 3}) {
    example.num_classes = num_classes;
    const auto model = build(example, 2);
    const LocalImportance local = local_mdi_plus(*model, model->data().X.data(), model->n(), num_classes, 2, no_poll);
    of_local.add(local.values).add(local.baseline);
  }
  check("importance for single observations", of_local);
  example.num_classes = 2;
  RocOptions options;
  options.seed = 2026;
  options.desired_interval = 0.2;
  std::vector<double> x, y, p;
  for (const RocPoint& point : roc_search(*build(example, 2), options, 2, [](const std::vector<RocPoint>&) {}, no_poll)) {
    x.push_back(point.x);
    y.push_back(point.y);
    p.push_back(point.p_pos);
  }
  check("a ROC curve and its area", Checksum().add(x).add(y).add(p).add(simpson_auc(x, y)));
}

TEST_CASE("the tables of plots and the correction of probabilities") {
  Example example;
  example.num_classes = 3;
  const auto model = build(example, 2);
  const auto text = [](const std::string& of) { return Checksum().add(reinterpret_cast<const unsigned char*>(of.data()), of.size()); };
  TreePictureOptions options;
  options.color = options.show_data = true;
  options.branch_width = 10;
  options.class_names = {"a", "b", "c"};
  check("a tree as an HTML file", text(tree_html(*model, 0, options, HtmlStyle())));
  std::vector<std::vector<int>> groups;
  std::vector<double> importance;
  for (int j = 0; j < model->p(); j++) {
    groups.push_back({j});
    importance.push_back(1.0 / (j + 1));
  }
  const std::vector<std::string>& names = model->data().feature_names;
  const SplitValues values = split_values(*model, {0}, {}, 0);
  const FirstDepths depths = first_depths(*model, groups, names, 20);
  const ImportanceMatrix matrix = importance_matrix(*model, groups, names, importance, "permutation", "", 20);
  check("plots of a forest", Checksum().add(values.left).add(values.count).add(depths.mean).add(depths.count).add(matrix.value).add(matrix.shade));
  const std::vector<double> raw = model->class_probabilities_out_of_bag(3, 2, no_poll), y(model->data().y.data(), model->data().y.data() + model->n());
  Checksum corrected;
  for (CalibrationMethod method : {CalibrationMethod::LOGISTIC, CalibrationMethod::ISOTONIC}) {
    corrected.add(cross_calibrated(method, raw, 3, y, {}, {}, 1));
    for (const CalibrationCurve& curve : fit_calibration(method, raw, 3, y, {}).curves) {
      corrected.add(curve.numbers);
    }
  }
  check("corrected probabilities", corrected);
}

TEST_CASE("standard errors of predictions") {
  Checksum checksum;
  for (int num_classes : {0, 3}) {
    for (int num_trees : {40, 200}) {  // fewer trees than rows are computed in another way than more
      Example example;
      example.num_classes = num_classes;
      example.num_trees = num_trees;
      const auto model = build(example, 3);
      for (StandardErrorMethod method : {StandardErrorMethod::INFINITESIMAL_JACKKNIFE, StandardErrorMethod::JACKKNIFE_AFTER_BOOTSTRAP}) {
        for (bool calibrate : {false, true}) {
          if (method == StandardErrorMethod::INFINITESIMAL_JACKKNIFE || (num_classes == 0 && !calibrate)) {
            StandardErrorOptions options;
            options.method = method;
            options.calibrate = calibrate;
            checksum.add(standard_errors(*model, model->data().X.data(), model->n(), num_classes, options, 3, no_poll).values);
          }
        }
      }
    }
  }
  check("standard errors", checksum);
}

TEST_CASE("prediction intervals from out-of-bag errors") {
  Example example;
  example.num_classes = 0;
  const auto model = build(example, 3);
  Checksum checksum;
  for (double level : {0.5, 0.9}) {
    checksum.add(oob_intervals(*model, model->data().X.data(), model->n(), level, 3, no_poll).values);
  }
  check("prediction intervals from out-of-bag errors", checksum);
}

TEST_CASE("errors of similar observations") {
  Example example;
  example.num_classes = 0;
  const auto model = build(example, 3);
  const LocalErrors errors = local_errors(*model, model->data().X.data(), model->n(), {0.05, 0.5, 0.95}, 3, no_poll);
  check("errors of similar observations", Checksum().add(errors.quantiles).add(errors.bias).add(errors.mean_square));
}

TEST_CASE("extreme quantiles") {
  Example example;
  example.num_classes = 0;
  const auto model = build(example, 3);
  Checksum checksum;
  for (double penalty : {0.0, 0.01, std::numeric_limits<double>::infinity()}) {
    const ExtremeQuantiles found = extreme_quantiles(*model, model->data().X.data(), model->n(), {0.99, 0.999}, {0.8, penalty}, 3, no_poll);
    checksum.add(found.values).add(found.threshold).add(found.num_effective).add(found.of_all.shape);
  }
  check("extreme quantiles", checksum);
}

TEST_CASE("conformal intervals and sets") {
  Checksum checksum;
  for (bool clusters : {false, true}) {
    for (int num_classes : {0, 3}) {
      Example example;
      example.num_classes = num_classes;
      example.num_trees = 100;
      if (clusters) {
        example.set = [](Settings& settings) {
          for (int i = 0; i < 300; i++) {
            settings.clusters.push_back(i < 200 ? i / 4 : 50 + (i - 200) / 3);
          }
        };
      }
      const auto model = build(example, 3);
      const double* X = model->data().X.data();
      if (num_classes == 0) {
        const ConformalIntervals intervals = conformal_intervals(*model, X, model->n(), 0.9, 3, no_poll);
        checksum.add(intervals.lower).add(intervals.upper);
      } else {
        checksum.add(conformal_sets(*model, X, model->n(), num_classes, 0.9, 3, no_poll).in_set);
      }
    }
  }
  check("conformal intervals and sets", checksum);
}

TEST_CASE("honest trees") {
  for (const int num_classes : {0, 3}) {
    Example example;
    example.num_classes = num_classes;
    example.weighted = true;
    example.set = [&](Settings& s) {
      s.honest = true;
      s.replace = false;
      s.sample_size = 150;
      s.min_leaf_size = num_classes == 0 ? 1 : 3;
      s.stratify_by_class = num_classes > 0;
    };
    check_forest(num_classes == 0 ? "honest trees" : "honest trees of a classification", example);
  }
}

TEST_CASE("a gap around the samples") {
  Example example;
  example.set = [](Settings& s) {
    for (int i = 0; i < 300; i++) {
      s.clusters.push_back(i / 12);
    }
    s.oob_gap = 11;
  };
  check_forest("a gap around the samples", example);
}

TEST_CASE("an isolation forest") {
  Example example;
  example.num_trees = 100;
  example.change_data = [](TrainingData& data) {
    const std::vector<double> y = isolation_responses(data.n, 9);
    std::copy(y.begin(), y.end(), data.y.data());
  };
  example.set = [](Settings& s) {
    s.replace = false;
    s.sample_size = 64;
    s.nodesize = 2;
    s.max_depth = 7;
    s.split_rule = SplitRule::EXTRATREES;
    s.redraw_constant = true;
  };
  const auto model = build(example, 3);
  Checksum checksum;
  for (bool only_oob : {true, false}) {
    const PathLengths paths = model->path_lengths(model->data().X.data(), model->n(), only_oob, 3, no_poll);
    checksum.add(paths.means).add(paths.scores).add(paths.num_trees);
  }
  checksum.add(average_path_lengths(1000)).add(isolation_donors({0, 1, 0, 1, 1}, 3, 9));
  check("an isolation forest", checksum);
}

TEST_CASE("a ridge regression and a forest for its residuals") {
  Checksum checksum;
  TrainingData data = reference_data();
  std::vector<DataColumn> columns(static_cast<std::size_t>(data.p));
  for (int j = 0; j < data.p; j++) {
    columns[j].name = data.feature_names[j];
  }
  const LinearColumns linear(columns, columns_with_missing_values(columns, data.X.data(), data.n));
  std::vector<int> clusters;
  for (int i = 0; i < data.n; i++) {
    clusters.push_back(i < 60 ? 0 : i / 3 - 19);
  }
  const std::vector<double> y(data.y.data(), data.y.data() + data.n);
  for (const std::vector<int>& groups : {std::vector<int>(), clusters}) {
    const OffsetRegression regression(data.X.data(), linear, y, data.weights, groups, no_poll);
    const std::vector<double> candidates = offset_penalties(false);
    const PenaltyChoice choice = regression.best_penalty(candidates, half_of_rows(data.n, 7, groups));
    checksum.add(choice.optimism);
    const double best = candidates[choice.best];
    for (double penalty : {best, 0.01}) {
      const OffsetRegression::Fit fit = regression.fit(penalty);
      checksum.add(penalty).add(fit.part.constant).add(fit.part.coefficients).add(fit.fitted).add(fit.without);
      TrainingData residuals = data;
      for (int i = 0; i < data.n; i++) {
        residuals.y[i] = y[i] - fit.fitted[i];
      }
      Settings settings;
      settings.mtry = 2;
      settings.nodesize = 5;
      settings.sample_size = data.n;
      settings.clusters = groups;
      ForestModel model(residuals, settings, {}, {}, tree_seeds(5, 40), 5);
      model.build(3);
      model.wait(no_poll);
      checksum.add(regression.out_of_bag(fit, model, 3, no_poll));
    }
  }
  check("a ridge regression and a forest for its residuals", checksum);
}

TEST_CASE("local linear forests") {
  Checksum checksum;
  TrainingData data = reference_data();
  std::vector<int> features;
  for (int j = 0; j < data.p; j++) {
    features.push_back(j);
  }
  std::vector<int> clusters;
  for (int i = 0; i < data.n; i++) {
    clusters.push_back(i < 60 ? 0 : i / 3 - 19);
  }
  for (const std::vector<int>& groups : {std::vector<int>(), clusters}) {
    Settings settings;
    settings.mtry = 2;
    settings.nodesize = 5;
    settings.sample_size = data.n;
    settings.clusters = groups;
    ForestModel model(data, settings, {}, {}, tree_seeds(5, 40), 5);
    model.build(3);
    model.wait(no_poll);
    for (const bool stepwise : {false, true}) {
      LocalLinearOptions options;
      options.features = features;
      options.stepwise = stepwise;
      const LocalLinearFit fit = fit_local_linear(model, options, false, 3, no_poll);
      checksum.add(fit.penalty).add(fit.errors).add(fit.optimism).add(fit.y_hat);
      const LocalLinearPredictions found = local_linear_predictions(model, data.X.data(), data.n, fit.features, 0.01, 3, no_poll);
      checksum.add(found.y_hat).add(found.slopes);
    }
  }
  check("local linear forests", checksum);
}

TEST_CASE("the residuals of a linear regression") {
  Checksum checksum;
  const TrainingData data = reference_data();
  std::vector<double> X(data.X.data(), data.X.data() + data.X.size());
  for (double& x : X) {
    x = is_missing(x) ? 0 : x;
  }
  checksum.add(least_squares_residuals(X, static_cast<std::size_t>(data.p), std::vector<double>(data.y.data(), data.y.data() + data.n)));
  check("the residuals of a linear regression", checksum);
}

TEST_CASE("cuts and probabilities for ordered classes") {
  Checksum checksum;
  TrainingData data = reference_data();
  std::vector<double> y;
  for (int i = 0; i < data.n; i++) {
    y.push_back(1 + (data.y[i] > -1) + (data.y[i] > 0) + (data.y[i] > 2));
    data.y[i] = y.back();
  }
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 5;
  settings.sample_size = data.n;
  ForestModel model(data, settings, {}, {}, tree_seeds(5, 40), 5);
  model.build(3);
  model.wait(no_poll);
  const std::vector<int> fold = folds_of(data.n, 7, {}, 3);
  OrdinalOptions options;
  options.num_classes = 4;
  const OrdinalScores scores = given_scores({1, 2, 3.5, 4}, classes_that_are_there(y, data.weights, 4));
  for (OrdinalMeasure measure : {OrdinalMeasure::KAPPA_QUADRATIC, OrdinalMeasure::KAPPA_LINEAR, OrdinalMeasure::MAE, OrdinalMeasure::ACCURACY, OrdinalMeasure::YOUDEN}) {
    options.measure = measure;
    const OrdinalPredictions found = ordinal_out_of_bag(model, y, scores, options, fold, 3, no_poll);
    checksum.add(found.cuts).add(found.classes).add(found.honest_classes).add(measure_classes(measure, y, found.honest_classes, data.weights, 4));
  }
  const std::vector<double> probabilities = probabilities_of_classes(model, y, 4, nullptr, 0, 3, no_poll);
  checksum.add(probabilities).add(median_classes(probabilities, 4)).add(ranked_probability_scores(y, probabilities, 4));
  check("cuts and probabilities for ordered classes", checksum);
}

TEST_CASE("causal forests") {
  Checksum checksum;
  const TrainingData data = reference_data();
  std::vector<double> y, w, treatment;
  for (int i = 0; i < data.n; i++) {
    treatment.push_back(i % 5 < 2 ? 1 : 0);
    w.push_back(treatment.back() - 0.4);
    y.push_back(data.y[i]);
  }
  const SlopeResponses responses = slopes_as_responses(y, w, data.weights);
  checksum.add(responses.y).add(responses.weights);
  TrainingData of_slopes = data;
  for (int i = 0; i < data.n; i++) {
    of_slopes.y[i] = responses.y[static_cast<std::size_t>(i)];
  }
  of_slopes.weights = responses.weights;
  Settings settings;
  settings.mtry = data.p;
  settings.nodesize = 10;
  settings.min_leaf_size = 5;
  settings.honest = true;
  settings.replace = false;
  settings.sample_size = data.n / 2;
  ForestModel model(of_slopes, settings, {}, {}, tree_seeds(5, 60), 5);
  model.build(3);
  model.wait(no_poll);
  CausalObservations observations;
  observations.effects = causal_effects(model, data.X.data(), data.n, true, y, w, data.weights, 3, no_poll);
  checksum.add(observations.effects).add(causal_effects(model, data.X.data(), data.n, false, y, w, data.weights, 3, no_poll));
  checksum.add(causal_standard_errors(model, data.X.data(), 20, y, w, data.weights, StandardErrorOptions(), 3, no_poll).values);
  observations.y = y;
  observations.w = treatment;
  observations.y_hat.assign(y.size(), 0);
  observations.w_hat.assign(y.size(), 0.4);
  for (const CausalTarget target : {CausalTarget::ALL, CausalTarget::TREATED, CausalTarget::CONTROL, CausalTarget::OVERLAP}) {
    const AverageEffect average = average_effect(observations, target);
    checksum.add(average.estimate).add(average.standard_error);
  }
  checksum.add(effect_differences(y, w, observations.effects, data.weights, {})).add(normal_tail(1.5)).add(normal_tail(5)).add(normal_quantile_of(0.9));
  check("causal forests", checksum);
}
