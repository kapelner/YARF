// Proximities, outliers and maps, against their definitions
#include "yarf_math.h"
#include "yarf_options.h"
#include "yarf_proximity.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <Eigen/Eigenvalues>

using namespace yarf;
using Catch::Matchers::WithinAbs;

namespace {

// weights: with some of 0
std::unique_ptr<ForestModel> forest(int num_classes, bool weights, int num_trees = 60, int n = 80) {
  TrainingData data = example_data(n, 3, num_classes);
  for (int i = 0; i < n; i += 7) {
    data.X(i, 1) = MISSING;
  }
  for (int i = 0; i < n && weights; i++) {
    data.weights.push_back(i % 9 == 0 ? 0 : 1 + i % 4);
  }
  Settings settings;
  settings.sample_size = n;
  settings.nodesize = 5;
  std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(3, num_trees), 3));
  model->build(2);
  model->wait(no_poll);
  return model;
}

std::vector<double> matrix(ForestModel& model, Proximity type, int num_threads = 1) {
  std::vector<double> P(static_cast<std::size_t>(model.n()) * model.n());
  proximities(model, type, nullptr, 0, {}, nullptr, 0, P.data(), num_threads, no_poll);
  return P;
}

}  // namespace

TEST_CASE("the average of the responses with the proximities of RF-GAP is the out-of-bag prediction") {
  for (bool weights : {false, true}) {
    const auto model = forest(0, weights);
    const int n = model->n();
    const std::vector<double> P = matrix(*model, Proximity::GAP), y_hat = model->predict_out_of_bag(1, no_poll);
    for (int i = 0; i < n; i++) {
      double sum = 0, average = 0;
      for (int j = 0; j < n; j++) {
        sum += P[static_cast<std::size_t>(j) * n + i];
        average += P[static_cast<std::size_t>(j) * n + i] * model->data().y[j];
      }
      CHECK(P[static_cast<std::size_t>(i) * n + i] == 0);
      CHECK_THAT(sum, WithinAbs(1, 1e-12));
      CHECK_THAT(average, WithinAbs(y_hat[i], 1e-12));
    }
    // new data: the prediction, by all trees
    const std::vector<double> X = {0.1, 0.7, 0.3, MISSING, 0.5, 0.6}, expected = model->predict(X.data(), 2, 1, no_poll);
    std::vector<double> of_new(2 * n);
    proximities(*model, Proximity::GAP, X.data(), 2, {}, nullptr, 0, of_new.data(), 1, no_poll);
    for (int i = 0; i < 2; i++) {
      double average = 0;
      for (int j = 0; j < n; j++) {
        average += of_new[2 * j + i] * model->data().y[j];
      }
      CHECK_THAT(average, WithinAbs(expected[i], 1e-12));
    }
    CHECK_THROWS_AS(proximities(*model, Proximity::GAP, nullptr, 0, {}, X.data(), 2, of_new.data(), 1, no_poll), std::invalid_argument);
  }
}

TEST_CASE("the usual proximities count the trees with both in the same leaf") {
  const auto model = forest(3, true, 9);
  const int n = model->n(), T = model->num_trees();
  std::vector<int> leaf(static_cast<std::size_t>(n) * T);
  model->predict_node_ids(model->data().X.data(), n, false, leaf.data(), 1, no_poll);
  const std::vector<double> P = matrix(*model, Proximity::LEAF), O = matrix(*model, Proximity::OOB);
  CHECK(P == matrix(*model, Proximity::LEAF, 4));
  bool any_missing = false;
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < n; j++) {
      int same = 0, both = 0, same_oob = 0;
      for (int t = 0; t < T; t++) {
        const bool together = leaf[static_cast<std::size_t>(t) * n + i] == leaf[static_cast<std::size_t>(t) * n + j];
        const bool oob = model->tree(t).is_oob[i] && model->tree(t).is_oob[j];
        same += together;
        both += oob;
        same_oob += oob && together;
      }
      CHECK(P[static_cast<std::size_t>(j) * n + i] == static_cast<double>(same) / T);
      const double found = O[static_cast<std::size_t>(j) * n + i];
      any_missing = any_missing || both == 0;
      CHECK((both == 0 ? is_missing(found) : found == static_cast<double>(same_oob) / both));
    }
  }
  CHECK(any_missing);
  // some rows, and other data that are the same rows
  std::vector<double> some(2 * n);
  proximities(*model, Proximity::OOB, nullptr, 0, {5, 2}, nullptr, 0, some.data(), 1, no_poll);
  CHECK((some[2 * 9] == O[static_cast<std::size_t>(9) * n + 5] || is_missing(some[2 * 9])));
  std::vector<double> again(P.size());
  proximities(*model, Proximity::LEAF, model->data().X.data(), n, {}, nullptr, 0, again.data(), 1, no_poll);
  CHECK(again == P);
  CHECK_THROWS_AS(proximities(*model, Proximity::LEAF, nullptr, 0, {n}, nullptr, 0, some.data(), 1, no_poll), std::out_of_range);
}

TEST_CASE("outliers are far from their class") {
  const auto model = forest(3, false);
  const int n = model->n();
  for (Proximity type : {Proximity::LEAF, Proximity::OOB}) {
    const std::vector<double> P = matrix(*model, type), scores = outlier_scores(*model, type, 3, no_poll);
    for (int c = 1; c <= 3; c++) {
      std::vector<double> raw, deviations;
      std::vector<int> rows;
      for (int i = 0; i < n; i++) {
        double sum = 0;
        for (int j = 0; j < n; j++) {
          const double p = P[static_cast<std::size_t>(j) * n + i];
          sum += model->data().y[j] == c && !is_missing(p) ? p * p : 0;
        }
        if (model->data().y[i] == c) {
          raw.push_back(n / sum);
          rows.push_back(i);
        }
      }
      const double median = median_of(raw);
      for (double r : raw) {
        deviations.push_back(std::abs(r - median));
      }
      for (std::size_t k = 0; k < raw.size(); k++) {
        CHECK_THAT(scores[rows[k]], WithinAbs((raw[k] - median) / (1.4826 * median_of(deviations)), 1e-9));
      }
    }
  }
  CHECK_THROWS_AS(outlier_scores(*model, Proximity::GAP, 1, no_poll), std::invalid_argument);
}

TEST_CASE("the map is that of the eigenvectors of the centered proximities") {
  for (int n : {6, 80, 400}) {
    const auto model = forest(0, false, 40, n);
    const std::vector<double> P = matrix(*model, Proximity::LEAF);
    const MatrixXd C = MatrixXd::Identity(n, n) - MatrixXd::Constant(n, n, 1.0 / n);
    const MatrixXd B = 0.5 * C * Eigen::Map<const MatrixXd>(P.data(), n, n) * C;
    const Eigen::SelfAdjointEigenSolver<MatrixXd> solver(B);
    const int k = 3;
    const ProximityMap map = proximity_map(*model, k, 1, 1, no_poll);
    CHECK(map.points == proximity_map(*model, k, 1, 4, no_poll).points);
    CHECK_THAT(map.total, WithinAbs(B.trace(), 1e-9));
    const ProximityMap other = proximity_map(*model, k, 2, 1, no_poll);  // another start gives the same, signs included
    for (int c = 0; c < k; c++) {
      const double value = solver.eigenvalues()[n - 1 - c];
      CHECK_THAT(map.eigenvalues[c], WithinAbs(value, 1e-9));
      const Eigen::Map<const VectorXd> x(map.points.data() + static_cast<std::size_t>(c) * n, n), y(other.points.data() + static_cast<std::size_t>(c) * n, n);
      CHECK((B * x - value * x).norm() < 1e-6);
      CHECK_THAT(x.squaredNorm(), WithinAbs(value, 1e-9));
      CHECK((x - y).norm() < 1e-4);
      Eigen::Index largest;
      x.cwiseAbs().maxCoeff(&largest);
      CHECK(x[largest] >= 0);
    }
  }
  const auto model = forest(0, false, 5, 6);
  CHECK(proximity_map(*model, 5, 1, 1, no_poll).eigenvalues.size() == 5);
  CHECK_THROWS_AS(proximity_map(*model, 6, 1, 1, no_poll), std::invalid_argument);
  CHECK_THROWS_AS(proximity_map(*model, 0, 1, 1, no_poll), std::invalid_argument);
}
