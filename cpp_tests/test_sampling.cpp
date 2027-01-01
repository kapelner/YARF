// The samples that the engine draws for the trees: without replacement, of other sizes, by stratum and by cluster
#include "yarf_oob.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>
#include <functional>
#include <map>
#include <set>

using namespace yarf;
using Catch::Matchers::ContainsSubstring;

namespace {

Settings sampling(int size, bool replace = true) {
  Settings settings;
  settings.sample_size = size;
  settings.replace = replace;
  return settings;
}

std::vector<int> draw(const TrainingData& data, const Settings& settings, std::int64_t seed) { return Sampler(data, settings).draw(seed); }

std::vector<int> counts_of(const std::vector<int>& sample, const std::vector<int>& group, int num_groups) {
  std::vector<int> counts(num_groups, 0);
  for (int row : sample) {
    counts[group[row]]++;
  }
  return counts;
}

bool all_differ(const std::vector<int>& sample) { return std::set<int>(sample.begin(), sample.end()).size() == sample.size(); }

std::vector<int> repeated(const std::vector<int>& sizes) {
  std::vector<int> groups;
  for (std::size_t g = 0; g < sizes.size(); g++) {
    groups.insert(groups.end(), sizes[g], static_cast<int>(g));
  }
  return groups;
}

std::unique_ptr<ForestModel> forest(const TrainingData& data, const Settings& settings, int num_trees, int num_threads = 1) {
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  model->build(num_threads);
  model->wait(no_poll);
  return model;
}

}  // namespace

TEST_CASE("the usual sample is the one from before there were others") {
  const TrainingData data = example_data(50, 1);
  for (int size : {1, 30, 50, 120}) {
    CHECK(draw(data, sampling(size), 7) == bootstrap_sample(50, size, 7));
  }
}

TEST_CASE("without replacement no row comes twice, and all sets of rows are equally likely") {
  const TrainingData data = example_data(5, 1);
  std::map<std::set<int>, int> counts;
  for (std::int64_t seed : tree_seeds(1, 20000)) {
    const std::vector<int> sample = draw(data, sampling(2, false), seed);
    REQUIRE(sample.size() == 2);
    REQUIRE(all_differ(sample));
    counts[std::set<int>(sample.begin(), sample.end())]++;
  }
  REQUIRE(counts.size() == 10);
  double chi_squared = 0;
  for (const auto& entry : counts) {
    chi_squared += (entry.second - 2000.0) * (entry.second - 2000.0) / 2000;
  }
  CHECK(chi_squared < 33.7);  // the 0.9999 quantile with 9 degrees of freedom
  CHECK(all_differ(draw(data, sampling(5, false), 1)));
  CHECK_THROWS_AS(Sampler(data, sampling(6, false)), std::invalid_argument);
}

TEST_CASE("strata get the numbers asked for, or their share") {
  const TrainingData data = example_data(60, 1);
  Settings settings = sampling(60);
  settings.strata = repeated({40, 15, 5});
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{40, 15, 5});
  settings.sample_size = 30;
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{20, 8, 3});  // 7.5 and 2.5 are rounded up
  settings.sample_size = 1;
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{1, 1, 1});
  settings.stratum_sizes = {5, 5, 50};
  settings.sample_size = 60;
  CHECK(counts_of(draw(data, settings, 1), settings.strata, 3) == std::vector<int>{5, 5, 50});
  settings.replace = false;
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
  settings.stratum_sizes = {5, 0, 5};
  const std::vector<int> sample = draw(data, settings, 1);
  CHECK(all_differ(sample));
  CHECK(counts_of(sample, settings.strata, 3) == std::vector<int>{5, 0, 5});
  settings.stratum_sizes = {5, 5};
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
  settings.stratum_sizes = {0, 0, 0};
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
  settings.stratum_sizes = {};
  settings.strata.pop_back();
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
}

TEST_CASE("a cluster is drawn with all of its rows") {
  const TrainingData data = example_data(60, 1);
  Settings settings = sampling(30);
  settings.clusters = repeated({1, 2, 3, 4, 10, 20, 5, 5, 5, 5});
  std::vector<int> times_drawn(10, 0);
  for (std::int64_t seed : tree_seeds(1, 2000)) {
    std::vector<int> times(60, 0);
    for (int row : draw(data, settings, seed)) {
      times[row]++;
    }
    int num_clusters = 0, row = 0;
    for (int size : {1, 2, 3, 4, 10, 20, 5, 5, 5, 5}) {
      CHECK(std::all_of(times.begin() + row, times.begin() + row + size, [&](int k) { return k == times[row]; }));
      times_drawn[settings.clusters[row]] += times[row];
      num_clusters += times[row];
      row += size;
    }
    CHECK(num_clusters == 5);
  }
  double chi_squared = 0;
  for (int times : times_drawn) {
    chi_squared += (times - 1000.0) * (times - 1000.0) / 1000;
  }
  CHECK(chi_squared < 33.7);  // large clusters are not drawn more often
  settings.replace = false;
  CHECK(all_differ(draw(data, settings, 1)));
  settings.strata = settings.clusters;
  CHECK_THROWS_AS(Sampler(data, settings), std::invalid_argument);
}

TEST_CASE("a cluster is out of bag with all of its rows, also if other indices or given samples use a part of it") {
  const TrainingData data = example_data(60, 2);
  Settings settings;
  settings.clusters = repeated({20, 20, 20});
  ForestModel model(data, settings, {{0, 1, 2}, {25}}, {{45}, {}}, {1, 2}, 3);
  model.build(1);
  model.wait(no_poll);
  for (int i = 0; i < 60; i++) {
    CHECK(model.tree(0).is_oob[i] == (i >= 20 && i < 40));
    CHECK(model.tree(1).is_oob[i] == (i < 20 || i >= 40));
  }
  settings.clusters.pop_back();
  CHECK_THROWS_AS(ForestModel(data, settings, {{0}}, {}, {1}, 3), std::invalid_argument);
}

TEST_CASE("strata that are the classes follow the responses in a refit, others stay") {
  const TrainingData data = example_data(90, 2, 3);
  Settings settings = sampling(30);
  settings.stratify_by_class = true;
  settings.stratum_sizes = {5, 10, 15};
  const auto classes_in = [](ForestModel& model, int t) {
    std::vector<int> counts(3, 0);
    for (int row : model.tree(t).bootstrap_indices) {
      counts[static_cast<int>(model.data().y[row]) - 1]++;
    }
    return counts;
  };
  const auto model = forest(data, settings, 4);
  CHECK(classes_in(*model, 3) == std::vector<int>{5, 10, 15});
  Refit change;
  change.y.assign(data.y.data(), data.y.data() + 90);
  std::reverse(change.y.begin(), change.y.end());
  const auto again = model->refit(change, 1, no_poll);
  CHECK(classes_in(*again, 3) == std::vector<int>{5, 10, 15});

  settings.stratify_by_class = false;
  settings.strata = repeated({30, 30, 30});
  const auto fixed = forest(data, settings, 4);
  CHECK(fixed->refit(change, 1, no_poll)->tree(3).bootstrap_indices == fixed->tree(3).bootstrap_indices);

  settings.strata.clear();
  settings.stratify_by_class = true;
  CHECK_THROWS_AS(Sampler(example_data(90, 2), settings), std::invalid_argument);  // a regression has no classes
}

TEST_CASE("the forest is the same on any number of threads and after it was saved, however its samples are drawn") {
  const TrainingData data = example_data(80, 3);
  std::vector<Settings> all = {sampling(50, false), sampling(160), sampling(40, false), sampling(40)};
  all[2].strata = repeated({10, 30, 40});
  all[3].clusters = repeated(std::vector<int>(16, 5));
  for (const Settings& settings : all) {
    const auto one = forest(data, settings, 20), four = forest(data, settings, 20, 4);
    const std::vector<double> y_hat = one->predict(data.X.data(), 80, 1, no_poll);
    CHECK(y_hat == four->predict(data.X.data(), 80, 1, no_poll));
    const std::vector<unsigned char> bytes = one->serialize();
    ForestModel loaded(data, settings, {}, {}, tree_seeds(3, 20), 3);
    loaded.deserialize(bytes.data(), bytes.size());
    CHECK(loaded.predict(data.X.data(), 80, 1, no_poll) == y_hat);
    CHECK(loaded.tree(5).is_oob == one->tree(5).is_oob);
    CHECK(one->refit(Refit(), 2, no_poll)->predict(data.X.data(), 80, 1, no_poll) == y_hat);
    // with other seeds the refit keeps the samples
    Refit change;
    change.tree_seeds = tree_seeds(4, 20);
    CHECK(one->refit(change, 2, no_poll)->tree(7).bootstrap_indices == one->tree(7).bootstrap_indices);
  }
}

namespace {
// the rows `rows` of these data, and some of their settings
TrainingData rows_of(const TrainingData& data, const std::vector<int>& rows) {
  TrainingData part = data;
  part.n = static_cast<int>(rows.size());
  part.X.resize(part.n, data.p);
  part.y.resize(part.n);
  part.Xother.resize(part.n, data.Xother.cols());
  part.weights.clear();
  for (int i = 0; i < part.n; i++) {
    part.X.row(i) = data.X.row(rows[i]);
    part.Xother.row(i) = data.Xother.row(rows[i]);
    part.y[i] = data.y[rows[i]];
    if (!data.weights.empty()) {
      part.weights.push_back(data.weights[rows[i]]);
    }
  }
  return part;
}

std::vector<int> take(const std::vector<int>& values, const std::vector<int>& rows) {
  std::vector<int> part;
  for (int row : rows) {
    part.push_back(values[row]);
  }
  return part;
}

// without the time of completion, bytes 14 to 21
std::vector<unsigned char> built(ForestModel& model, int num_threads) {
  model.build(num_threads);
  model.wait(no_poll);
  std::vector<unsigned char> bytes = model.serialize();
  std::fill_n(bytes.begin() + 14, sizeof(double), static_cast<unsigned char>(0));
  return bytes;
}
}  // namespace

TEST_CASE("a refit with other rows is the forest that is built from them") {
  for (int num_classes : {0, 3}) {
    for (int kind = 0; kind < 6; kind++) {
      TrainingData all = example_data(130, 3, num_classes);
      all.Xother.resize(130, 1);
      std::vector<int> groups, before, kept, after;
      for (int i = 0; i < 130; i++) {
        all.Xother(i, 0) = i;
        all.weights.push_back(kind == 1 ? 1 + i % 3 : 1);
        groups.push_back(i % 13);
        if (i % 11 == 0) {
          all.X(i, 1) = MISSING;
        }
      }
      if (kind != 1) {
        all.weights.clear();
      }
      for (int i = 0; i < 100; i++) {
        before.push_back(i);
        if (i % 7 != 3) {
          kept.push_back(i);
        }
      }
      after = kept;
      for (int i = 100; i < 130; i++) {
        after.push_back(i);
      }
      const auto settings_for = [&](const std::vector<int>& rows) {
        Settings settings = sampling(static_cast<int>(rows.size()), kind != 2);
        settings.mtry = 2;
        settings.poisson_bootstrap = kind == 3;
        settings.strata = kind == 4 ? take(groups, rows) : std::vector<int>();
        settings.clusters = kind == 5 ? take(groups, rows) : std::vector<int>();
        settings.max_leaves = 9;
        return settings;
      };
      const std::vector<std::int64_t> seeds = tree_seeds(8, 6);
      ForestModel old(rows_of(all, before), settings_for(before), {}, {}, seeds, 8), expected(rows_of(all, after), settings_for(after), {}, {}, seeds, 8);
      std::vector<int> added(after.begin() + static_cast<std::ptrdiff_t>(kept.size()), after.end());
      const TrainingData extra = rows_of(all, added);
      OtherRows rows;
      rows.kept = kept;
      rows.num_new = extra.n;
      rows.X.assign(extra.X.data(), extra.X.data() + extra.X.size());
      rows.y.assign(extra.y.data(), extra.y.data() + extra.n);
      rows.Xother.assign(extra.Xother.data(), extra.Xother.data() + extra.n);
      rows.weights = extra.weights;
      rows.strata = kind == 4 ? take(groups, added) : std::vector<int>();
      rows.clusters = kind == 5 ? take(groups, added) : std::vector<int>();
      Refit change;
      change.rows = std::make_shared<OtherRows>(rows);
      const std::unique_ptr<ForestModel> again = old.prepare_refit(change);
      INFO("classes " << num_classes << ", kind " << kind);
      CHECK((built(*again, 1 + kind % 3) == built(expected, 2)));
      CHECK(again->data().weights == expected.data().weights);
      CHECK(again->data().X.cwiseEqual(expected.data().X).count() + again->data().X.array().isNaN().count() == expected.data().X.size());
      CHECK(again->data().Xother == expected.data().Xother);
      CHECK(old.n() == 100);
    }
  }
}

TEST_CASE("a refit with other rows says what is wrong") {
  const TrainingData data = example_data(40, 2);
  ForestModel model(data, sampling(40), {}, {}, tree_seeds(1, 2), 1);
  const auto refit = [&](const ForestModel& from, const std::function<void(OtherRows&, Refit&)>& f) {
    OtherRows rows;
    rows.kept = {0, 5, 9, 20, 21};
    Refit change;
    f(rows, change);
    change.rows = std::make_shared<OtherRows>(rows);
    return from.prepare_refit(change)->n();
  };
  CHECK(refit(model, [](OtherRows&, Refit&) {}) == 5);
  CHECK_THROWS_WITH(refit(model, [](OtherRows& r, Refit&) { r.kept = {}; }), ContainsSubstring("no observations are left"));
  CHECK_THROWS_WITH(refit(model, [](OtherRows& r, Refit&) { r.kept = {3, 3}; }), ContainsSubstring("ascending"));
  CHECK_THROWS_WITH(refit(model, [](OtherRows& r, Refit&) { r.kept = {40}; }), ContainsSubstring("must exist"));
  CHECK_THROWS_WITH(refit(model, [](OtherRows& r, Refit&) { r.num_new = 1; }), ContainsSubstring("another size"));
  CHECK_THROWS_WITH(refit(model, [](OtherRows& r, Refit&) { r.num_new = 1; r.X = {1, 2}; r.y = {1}; r.weights = {1}; }), ContainsSubstring("a weight"));
  CHECK_THROWS_WITH(refit(model, [](OtherRows&, Refit& c) { c.y = {1}; }), ContainsSubstring("neither X"));
  CHECK_THROWS_WITH(refit(*example_forest(data, 2, 1), [](OtherRows&, Refit&) {}), ContainsSubstring("were given"));
}

TEST_CASE("in numbered samples, rows that come or go do not change the others") {
  const int n = 4000;
  std::vector<int> numbers, places;  // of the rows that stay
  for (int i = 0; i < n; i++) {
    if (i % 3 != 1) {
      numbers.push_back(i);
      places.push_back(i);
    }
  }
  const std::vector<int> each = [&] {
    std::vector<int> rows(n);
    for (int i = 0; i < n; i++) {
      rows[i] = i;
    }
    return rows;
  }();
  double sum = 0, sum_sq = 0, never = 0, of_neighbors = 0;
  const std::vector<std::int64_t> seeds = tree_seeds(3, 40);
  for (std::int64_t seed : seeds) {
    const std::vector<int> sample = numbered_bootstrap_sample({}, n, n, seed), counts = counts_of(sample, each, n);
    CHECK((sample == numbered_bootstrap_sample(each, n, n, seed)));
    CHECK(std::is_sorted(sample.begin(), sample.end()));
    const int num = static_cast<int>(numbers.size());
    const std::vector<int> some = counts_of(numbered_bootstrap_sample(numbers, num, num, seed), each, num);
    CHECK((some == take(counts, places)));
    const std::vector<int> more = counts_of(numbered_bootstrap_sample({}, n - 1000, n - 1000, seed), each, n - 1000);
    CHECK((more == std::vector<int>(counts.begin(), counts.end() - 1000)));
    for (int i = 0; i < n; i++) {
      sum += counts[i];
      sum_sq += counts[i] * counts[i];
      never += counts[i] == 0;
      of_neighbors += (counts[i] - 1) * (counts[(i + 1) % n] - 1);
    }
  }
  const double all = 160000;  // each has the mean 1 and the variance 1
  CHECK(std::abs(sum / all - 1) < 0.0125);
  CHECK(std::abs(sum_sq / all - 2) < 0.035);
  CHECK(std::abs(never / all - std::exp(-1)) < 0.006);
  CHECK(std::abs(of_neighbors / all) < 0.0125);
  // large means are sums of several numbers
  const std::vector<int> large = counts_of(numbered_bootstrap_sample({}, n, 40 * n, 5), each, n);
  double mean = 0, variance = 0;
  for (int count : large) {
    mean += count / static_cast<double>(n);
    variance += (count - 40.0) * (count - 40.0) / n;
  }
  CHECK(std::abs(mean - 40) < 0.5);
  CHECK(std::abs(variance - 40) < 4.5);
  for (std::int64_t seed : tree_seeds(4, 200)) {
    CHECK(!numbered_bootstrap_sample({}, 1, 1, seed).empty());
  }
}

namespace {
void random_prediction(Node& node, std::vector<double>& y, std::string&) { y.push_back(node.tree->rng.rand()); }
}  // namespace

// Every random number that a tree takes while it grows: which features are tried and in which order, also with weights and if more are drawn because the first ones are constant; to which side missing values go if the
// node has none; random split values; which class a leaf with a tie predicts; and what custom functions draw. The left half of the data changes, and with it how many random numbers its nodes use up.
TEST_CASE("with draws_by_node, no random number of a node depends on the other nodes") {
  const char* const kinds[] = {"features", "weighted features", "redrawn features", "side of missing values", "side by quantile", "random split values", "ties between classes", "best first", "custom function"};
  for (int kind = 0; kind < 9; kind++) {
    const bool classes = kind == 6;
    TrainingData data = example_data(600, 6, classes ? 5 : 0), other = data;
    for (int i = 0; i < data.n; i++) {
      const bool left = data.X(i, 0) <= 0.5;
      if (kind == 2) {
        for (int j = 3; j < 6; j++) {
          data.X(i, j) = data.X(i, j) > 0.97;  // constant in most nodes
        }
      }
      if ((kind == 3 || kind == 4) && left && i % 3 == 0) {
        data.X(i, 2) = data.X(i, 3) = MISSING;  // so these features have missing values, but not on the right
      }
      if (classes) {
        data.y[i] = other.y[i] = left ? 1 + i % 2 : 3 + i % 3;
        if (left) {
          other.y[i] = 1 + (i / 7) % 2;
        }
      } else {
        data.y[i] = other.y[i] = (left ? 0 : 100) + std::sin(9 * data.X(i, 1)) + data.X(i, 2 + (kind == 3 || kind == 4 ? 2 : 0));
        if (left) {
          other.y[i] = i % 2 == 0 ? 0 : std::cos(7 * data.X(i, 1));
        }
      }
    }
    for (int i = 0; kind == 5 && i < data.n; i++) {
      data.X(i, 0) = data.X(i, 0) > 0.5;  // so that every random value divides the root in the same way
    }
    other.X = data.X;
    const auto right_side = [&](const TrainingData& of, bool by_node) {
      Settings settings = sampling(of.n);
      settings.mtry = kind == 2 ? 1 : 2;
      settings.nodesize = classes ? 60 : 5;
      settings.always_try = {0};
      settings.draws_by_node = by_node;
      settings.feature_weights = kind == 1 ? std::vector<double>{1, 3, 1, 0.2, 1, 2} : std::vector<double>();
      settings.redraw_constant = kind == 2;
      settings.missing_by_quantile = kind == 4;
      settings.split_rule = kind == 5 ? SplitRule::EXTRATREES : SplitRule::USUAL;
      settings.num_random_splits = 3;
      settings.max_leaves = kind == 7 ? 100000 : 0;
      ForestModel model(of, settings, {}, {}, tree_seeds(6, 8), 6);
      if (kind == 8) {
        model.set_hooks([](Hooks& hooks) { hooks.node_assign = &random_prediction; });
      }
      built(model, 2);
      std::vector<double> rules;
      for (int t = 0; t < 8; t++) {
        const Node& root = *model.tree(t).root;
        CHECK(root.split_attribute == 0);
        std::vector<const Node*> todo(1, root.right);
        while (!todo.empty()) {
          const Node* node = todo.back();
          todo.pop_back();
          if (node->is_leaf) {
            rules.push_back(node->y_pred);
            continue;
          }
          rules.push_back(node->split_attribute);
          rules.push_back(node->split_value);
          rules.push_back(node->send_missing_data_right);
          todo.push_back(node->right);
          todo.push_back(node->left);
        }
      }
      return rules;
    };
    INFO(kinds[kind]);
    CHECK((right_side(data, true) == right_side(other, true)));
    CHECK((right_side(data, false) != right_side(other, false)));  // so there is something to see
  }
}

TEST_CASE("draws_by_node in every kind of forest, on any number of threads and in refits") {
  for (int num_classes : {0, 3}) {
    TrainingData data = example_data(200, 6, num_classes);
    for (int i = 0; i < data.n; i++) {
      data.X(i, 4) = i % 3;
      if (i % 5 == 0) {
        data.X(i, 1) = MISSING;
      }
    }
    for (int kind = 0; kind < 7; kind++) {
      Settings settings = sampling(data.n);
      settings.mtry = 2;
      settings.draws_by_node = true;
      settings.max_leaves = kind == 1 ? 12 : 0;
      settings.split_rule = kind == 2 ? SplitRule::EXTRATREES : SplitRule::USUAL;
      settings.feature_weights = kind == 3 ? std::vector<double>{1, 2, 3, 1, 1, 0.1} : std::vector<double>();
      settings.redraw_constant = kind == 4;
      settings.missing_by_quantile = kind == 5;
      settings.feature_penalties = kind == 6 ? std::vector<double>(6, 0.2) : std::vector<double>();
      ForestModel one(data, settings, {}, {}, tree_seeds(9, 12), 9), four(data, settings, {}, {}, tree_seeds(9, 12), 9);
      const std::vector<unsigned char> expected = built(one, 1);
      INFO("classes " << num_classes << ", kind " << kind);
      CHECK((built(four, 4) == expected));
      CHECK((built(*one.prepare_refit(Refit()), 2) == expected));
      settings.draws_by_node = false;
      ForestModel usual(data, settings, {}, {}, tree_seeds(9, 12), 9);
      CHECK((built(usual, 1) != expected));
    }
  }
  Settings settings = sampling(3);
  settings.row_numbers = {0, 2, 2};
  CHECK_THROWS_WITH(ForestModel(example_data(3, 1), settings, {}, {}, tree_seeds(1, 1), 1), ContainsSubstring("ascending"));
}

TEST_CASE("rows keep their numbers in refits with other rows") {
  const TrainingData all = example_data(100, 3);
  Settings settings = sampling(60);
  settings.poisson_bootstrap = settings.draws_by_node = true;
  std::vector<int> first(60);
  for (int i = 0; i < 60; i++) {
    first[i] = i;
  }
  ForestModel model(rows_of(all, first), settings, {}, {}, tree_seeds(2, 5), 2);
  const auto change = [&](const ForestModel& from, const std::vector<int>& kept, int begin, int end) {
    std::shared_ptr<OtherRows> rows(new OtherRows());
    rows->kept = kept;
    rows->num_new = end - begin;
    for (int j = 0; j < 3; j++) {
      for (int i = begin; i < end; i++) {
        rows->X.push_back(all.X(i, j));
      }
    }
    for (int i = begin; i < end; i++) {
      rows->y.push_back(all.y[i]);
    }
    Refit refit;
    refit.rows = rows;
    return from.prepare_refit(refit);
  };
  const auto once = change(model, {0, 5, 6, 40}, 60, 70);
  CHECK((once->settings().row_numbers == std::vector<int>{0, 5, 6, 40, 60, 61, 62, 63, 64, 65, 66, 67, 68, 69}));
  const auto twice = change(*once, {1, 3, 12}, 70, 72);
  CHECK((twice->settings().row_numbers == std::vector<int>{5, 40, 68, 70, 71}));
  // the last row goes: its number is not used again
  CHECK((change(*twice, {0, 3}, 72, 73)->settings().row_numbers == std::vector<int>{5, 70, 72}));
}
