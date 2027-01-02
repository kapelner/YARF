// Ordered classes: cuts against all possible ones, and folds and probabilities against their definitions
#include "yarf_ordinal.h"
#include "yarf_options.h"

#include "example.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Approx;
using Catch::Matchers::ContainsSubstring;

namespace {

const double INFINITE = std::numeric_limits<double>::infinity();

std::vector<double> classes_from(const TrainingData& data) { return std::vector<double>(data.y.data(), data.y.data() + data.n); }

// the example with its classes, and a regression forest for their numbers that is not built
std::unique_ptr<ForestModel> forest_of_ranks(TrainingData data) {
  data.is_a_regression = true;
  Settings settings;
  settings.mtry = 2;
  settings.nodesize = 5;
  settings.sample_size = data.n;
  return std::unique_ptr<ForestModel>(new ForestModel(data, settings, {}, {}, tree_seeds(5, 40), 5));
}

}  // namespace

TEST_CASE("no other cuts are better") {
  Random random(3);
  for (int example = 0; example < 60; example++) {
    const int K = 3, n = 14;
    std::vector<double> y, x, w;
    for (int i = 0; i < n; i++) {
      y.push_back(example % 4 == 0 ? 1 + 2 * random.rand_int(2) : 1 + random.rand_int(K));  // sometimes without class 2
      x.push_back(y.back() + random.rand_int(5));
      if (example % 2 == 0) {
        w.push_back(random.rand_int(3));
      }
    }
    y[3] = MISSING;
    x[5] = MISSING;
    // of the observations that count: the others have no say in which classes there are
    std::vector<double> counted = y;
    counted[5] = MISSING;
    const std::vector<char> there = classes_that_are_there(counted, w, K);
    std::vector<double> places = {-INFINITE, INFINITE};
    for (int v = 0; v < 9; v++) {
      places.push_back(v + 0.5);
    }
    for (OrdinalMeasure measure : {OrdinalMeasure::KAPPA_QUADRATIC, OrdinalMeasure::KAPPA_LINEAR, OrdinalMeasure::MAE, OrdinalMeasure::ACCURACY, OrdinalMeasure::YOUDEN}) {
      const double sign = measure == OrdinalMeasure::MAE ? -1 : 1;
      const std::vector<double> cuts = best_cuts(measure, y, x, w, K);
      REQUIRE(cuts.size() == 2);
      CHECK(cuts[0] <= cuts[1]);
      const double best = measure_classes(measure, y, classes_of(x, cuts), w, K);
      for (double first : places) {
        for (double second : places) {
          if (first > second) {
            continue;
          }
          const std::vector<double> classes = classes_of(x, {first, second});
          // a class that nobody has is never predicted, even if it would be best as the one in the middle
          if (std::all_of(classes.begin(), classes.end(), [&](double k) { return is_missing(k) || there[static_cast<std::size_t>(k) - 1]; })) {
            CHECK_FALSE(sign * measure_classes(measure, y, classes, w, K) > sign * best + 1e-12);
          }
        }
      }
    }
  }
}

TEST_CASE("predictions are never cut into classes that nobody has") {
  const std::vector<char> there = {0, 1, 0, 1, 1, 0};
  const OrdinalScores ranks = given_scores({1, 2, 3, 4, 5, 6}, there);
  CHECK(ranks.cuts == std::vector<double>{-INFINITE, 3, 3, 4.5, INFINITE});
  CHECK(is_missing(ranks.scores[2]));
  for (double x : {-100.0, 1.0, 3.0, 3.1, 4.6, 100.0}) {
    CHECK(there[static_cast<std::size_t>(class_of(x, ranks.cuts)) - 1] == 1);
  }
  CHECK(class_of(3, ranks.cuts) == 2);  // a cut belongs to the lower class
  CHECK(is_missing(class_of(MISSING, ranks.cuts)));
  CHECK_THROWS_WITH(given_scores({1, 1, 2, 3, 4, 5}, there), ContainsSubstring("larger than the one before"));
  CHECK_THROWS_WITH(given_scores({1, 2}, there), ContainsSubstring("for each class"));
}

TEST_CASE("the same for all numbers of threads, and folds are judged by cuts without their rows") {
  const TrainingData data = example_data(80, 3, 4);
  const std::vector<double> y = classes_from(data);
  const std::unique_ptr<ForestModel> model = forest_of_ranks(data);
  model->build(2);
  model->wait(no_poll);
  OrdinalOptions options;
  options.num_classes = 4;
  const std::vector<int> fold = folds_of(data.n, 5, {}, 4);
  const OrdinalScores scores = given_scores({1, 2, 3, 4}, classes_that_are_there(y, {}, 4));
  for (ClassRule rule : {ClassRule::CUTS, ClassRule::MIDDLE, ClassRule::MEDIAN}) {
    options.rule = rule;
    const OrdinalPredictions a = ordinal_out_of_bag(*model, y, scores, options, fold, 1, no_poll), b = ordinal_out_of_bag(*model, y, scores, options, fold, 3, no_poll);
    CHECK(a.cuts == b.cuts);
    CHECK(a.probabilities == b.probabilities);
    CHECK(a.honest_classes == b.honest_classes);
    CHECK(measure_classes(OrdinalMeasure::KAPPA_QUADRATIC, y, a.honest_classes, {}, 4) > 0.5);
    for (int i = 0; i < data.n; i++) {
      // the scores are the classes, so the mean of the probabilities is the prediction
      double mean = 0;
      for (int k = 0; k < 4; k++) {
        mean += (k + 1) * a.probabilities[static_cast<std::size_t>(k * data.n + i)];
      }
      CHECK(mean == Approx(a.predictions[static_cast<std::size_t>(i)]));
    }
    if (rule != ClassRule::CUTS) {
      CHECK(a.honest_classes == a.classes);
      continue;
    }
    for (int f = 0; f < 4; f++) {
      std::vector<double> others = y;
      for (std::size_t i = 0; i < y.size(); i++) {
        others[i] = fold[i] == f ? MISSING : y[i];
      }
      const std::vector<double> cuts = best_cuts(options.measure, others, a.predictions, {}, 4);
      for (std::size_t i = 0; i < y.size(); i++) {
        CHECK((fold[i] != f || a.honest_classes[i] == class_of(a.predictions[i], cuts)));
      }
    }
  }
  CHECK_THROWS_WITH(folds_of(10, 1, {0, 0, 0, 1, 1, 1, 1, 1, 1, 1}, 3), ContainsSubstring("2 clusters"));
}

TEST_CASE("what cannot be done throws") {
  CHECK_THROWS_WITH(best_cuts(OrdinalMeasure::MAE, {1, 2}, {MISSING, MISSING}, {}, 2), ContainsSubstring("no out-of-bag prediction"));
  CHECK_THROWS_WITH(measure_classes(OrdinalMeasure::MAE, {1, 5}, {1, 1}, {}, 2), ContainsSubstring("the classes must be"));
  CHECK_THROWS_AS(measure_classes(OrdinalMeasure::MAE, {1, 2}, {1}, {}, 2), std::invalid_argument);
  CHECK(is_missing(measure_classes(OrdinalMeasure::KAPPA_LINEAR, {1, 1}, {1, 1}, {}, 2)));  // all in one class: nothing to compare with
}
