// The line through the out-of-bag predictions of a regression, against direct calculations
#include "example.h"

#include "yarf_line.h"
#include "yarf_oob.h"
#include "yarf_oob_intervals.h"

#include "catch_amalgamated.hpp"

using Catch::Approx;
using Catch::Matchers::ContainsSubstring;
using namespace yarf;

namespace {

struct Points {
  std::vector<double> y_hat, y, weights;
  std::vector<int> clusters;
};

// noise: of the responses around a line with the slope 1.5
Points points(int n, double noise, int seed = 3) {
  Random rng(seed);
  Points result;
  for (int i = 0; i < n; i++) {
    const double x = 100 + rng.rand();
    result.y_hat.push_back(x);
    result.y.push_back(1.5 * x + noise * (rng.rand() - 0.5));
    result.weights.push_back(i % 5 == 0 ? 0 : 1 + i % 3);
    result.clusters.push_back(i / 4);
  }
  return result;
}

// the normal equations, with all rows that are kept
Line direct_line(const Points& p, const std::vector<char>& kept, bool weighted) {
  double w = 0, x = 0, y = 0, xx = 0, xy = 0;
  for (std::size_t i = 0; i < p.y.size(); i++) {
    const double weight = weighted ? p.weights[i] : 1;
    if (kept[i] != 0 && !is_missing(p.y[i]) && !is_missing(p.y_hat[i])) {
      w += weight;
      x += weight * p.y_hat[i];
      y += weight * p.y[i];
    }
  }
  x /= w;
  y /= w;
  for (std::size_t i = 0; i < p.y.size(); i++) {
    const double weight = weighted ? p.weights[i] : 1;
    if (kept[i] != 0 && !is_missing(p.y[i]) && !is_missing(p.y_hat[i])) {
      xx += weight * (p.y_hat[i] - x) * (p.y_hat[i] - x);
      xy += weight * (p.y_hat[i] - x) * (p.y[i] - y);
    }
  }
  const double slope = std::max(0.0, xy / xx);
  return Line{y - slope * x, slope};
}

}  // namespace

TEST_CASE("the line has the least squared errors, and a slope that is not negative") {
  Points p = points(40, 1);
  p.y[3] = MISSING;
  p.y_hat[7] = MISSING;
  const std::vector<char> all(40, 1);
  const Line line = fit_line(p.y_hat, p.y, {}), expected = direct_line(p, all, false);
  CHECK(line.slope == Approx(expected.slope).epsilon(1e-9));
  CHECK(line.intercept + line.slope * 100.5 == Approx(expected.intercept + expected.slope * 100.5).epsilon(1e-12));
  CHECK(fit_line(p.y_hat, p.y, p.weights).slope == Approx(direct_line(p, all, true).slope).epsilon(1e-9));

  // turned around: the mean
  std::vector<double> falling;
  for (double y : p.y) {
    falling.push_back(-y);
  }
  const Line flat = fit_line(p.y_hat, falling, {});
  CHECK(flat.slope == 0);
  CHECK(flat.intercept == Approx(direct_line(Points{p.y_hat, falling, {}, {}}, all, false).intercept).epsilon(1e-12));
  // predictions that are all the same, but for rounding
  const Line same = fit_line({0.1 + 0.2, 0.3, 0.3}, {1, 2, 3}, {});
  CHECK(same.slope == 0);
  CHECK(same.intercept == Approx(2));
  CHECK_THROWS_WITH(fit_line({MISSING, 1}, {1, MISSING}, {}), ContainsSubstring("no observation"));
  CHECK_THROWS_WITH(fit_line({1, 2}, {1, 2}, {0, 0}), ContainsSubstring("no observation"));
  CHECK_THROWS_AS(fit_line({1, 2}, {1}, {}), std::invalid_argument);
}

TEST_CASE("each prediction is on the line that is fitted without its row or cluster") {
  // with little noise and with so much that some of the lines are flat
  for (double noise : {1.0, 30.0}) {
    Points p = points(42, noise);
    p.y[3] = MISSING;  // has a prediction all the same
    p.y_hat[7] = MISSING;
    for (bool weighted : {false, true}) {
      for (bool clustered : {false, true}) {
        const std::vector<double> found = on_lines_without(p.y_hat, p.y, weighted ? p.weights : std::vector<double>(), clustered ? p.clusters : std::vector<int>());
        for (std::size_t i = 0; i < p.y.size(); i++) {
          std::vector<char> kept(p.y.size(), 1);
          for (std::size_t j = 0; j < p.y.size(); j++) {
            kept[j] = i == j || (clustered && p.clusters[i] == p.clusters[j]) ? 0 : 1;
          }
          const Line line = direct_line(p, kept, weighted);
          if (i == 7) {
            CHECK(is_missing(found[i]));
          } else {
            CHECK(found[i] == Approx(line.intercept + line.slope * p.y_hat[i]).epsilon(1e-9));
          }
        }
      }
    }
  }
  // no other row, and no other cluster
  CHECK(is_missing(on_lines_without({1, MISSING}, {1, 2}, {}, {})[0]));
  CHECK(is_missing(on_lines_without({1, 2}, {1, 2}, {}, {0, 0})[1]));
  CHECK(on_lines_without({1, 2}, {5, 7}, {}, {}) == std::vector<double>{7, 5});
}

TEST_CASE("rows that follow each other are left out within the gap, and so is the cluster") {
  Points p = points(42, 3);
  p.y[3] = MISSING;
  p.y_hat[7] = MISSING;
  for (int gap : {1, 5, 40, 60}) {
    for (bool weighted : {false, true}) {
      for (bool clustered : {false, true}) {
        std::vector<int> clusters;  // not next to each other
        for (int i = 0; clustered && i < 42; i++) {
          clusters.push_back(i % 6);
        }
        const std::vector<double> found = on_lines_without(p.y_hat, p.y, weighted ? p.weights : std::vector<double>(), clusters, gap);
        for (int i = 0; i < 42; i++) {
          std::vector<char> kept(42, 1);
          int num_kept = 0;
          for (int j = 0; j < 42; j++) {
            kept[j] = std::abs(i - j) <= gap || (clustered && clusters[i] == clusters[j]) ? 0 : 1;
            num_kept += kept[j] != 0 && j != 3 && j != 7 && !(weighted && p.weights[j] == 0) ? 1 : 0;
          }
          if (i == 7 || num_kept == 0) {
            CHECK(is_missing(found[i]));
          } else if (num_kept > 2) {  // the slope of two points may be 0 by rounding only
            const Line line = direct_line(p, kept, weighted);
            CHECK(found[i] == Approx(line.intercept + line.slope * p.y_hat[i]).epsilon(1e-8));
          }
        }
      }
    }
  }
}

TEST_CASE("a response does not count in its own prediction") {
  Points p = points(30, 1);
  const std::vector<double> before = on_lines_without(p.y_hat, p.y, {}, {});
  p.y[4] += 1000;
  const std::vector<double> after = on_lines_without(p.y_hat, p.y, {}, {});
  CHECK(after[4] == Approx(before[4]).epsilon(1e-9));
  CHECK(std::abs(after[5] - before[5]) > 1);
}

TEST_CASE("the line in the summaries of a forest, the same for all numbers of threads") {
  const TrainingData data = example_data(80, 3);
  const auto model = example_forest(data, 40, 2);
  const std::vector<double> y(data.y.data(), data.y.data() + data.n);
  const OobSummary plain = oob_summary(*model, 0, nullptr, false, 1, no_poll), on_line = oob_summary(*model, 0, nullptr, false, 1, no_poll, ClassThreshold(), true);
  CHECK(on_line.y_hat == on_lines_without(plain.y_hat, y, {}, {}));
  CHECK(oob_summary(*model, 0, nullptr, false, 4, no_poll, ClassThreshold(), true).y_hat == on_line.y_hat);
  const std::vector<int> rows = {5, 2};
  CHECK(oob_summary(*model, 0, &rows, false, 1, no_poll, ClassThreshold(), true).y_hat == std::vector<double>{on_line.y_hat[5], on_line.y_hat[2]});

  const Line line = fit_line(plain.y_hat, y, {});
  const Calibration calibration{CalibrationMethod::LINE, {CalibrationCurve{{line.intercept, line.slope}}}};
  const OobIntervals without = oob_intervals(*model, data.X.data(), data.n, 0.8, 2, no_poll), with = oob_intervals(*model, data.X.data(), data.n, 0.8, 2, no_poll, calibration);
  const OobErrorQuantiles errors = quantiles_of_errors(y, on_line.y_hat, {}, {}, 0.8);
  const double expected = line.intercept + line.slope * without.values[0];
  CHECK(with.values[0] == expected);
  CHECK(with.values[static_cast<std::size_t>(data.n)] == expected + errors.lower);

  CHECK_THROWS_WITH(on_lines_without(*model, std::vector<double>(160, 1), 2), ContainsSubstring("2 numbers"));
  CHECK_THROWS_WITH(oob_summary(*example_forest(example_data(30, 2, 3), 5, 1), 3, nullptr, false, 1, no_poll, ClassThreshold(), true), ContainsSubstring("regression"));
}

TEST_CASE("predictions are put on a line, and what is none is an error") {
  const Calibration line{CalibrationMethod::LINE, {CalibrationCurve{{1, 2}}}};
  std::vector<double> y_hat = {1, MISSING, -1}, differences = {1, -1}, same = {3};
  put_on_line(line, y_hat);
  CHECK(y_hat[0] == 3);
  CHECK(is_missing(y_hat[1]));
  CHECK(y_hat[2] == -1);
  put_on_line(line, differences, true);
  CHECK(differences == std::vector<double>{2, -2});
  put_on_line(Calibration(), same);
  CHECK(same == std::vector<double>{3});
  for (const std::vector<double>& numbers : std::vector<std::vector<double>>{{}, {1}, {1, 2, 3}, {1, -2}, {1, MISSING}, {MISSING, 1}}) {
    CHECK_THROWS_AS(check_calibration(Calibration{CalibrationMethod::LINE, {CalibrationCurve{numbers}}}, 0), std::invalid_argument);
  }
  CHECK_THROWS_AS(check_calibration(line, 2), std::invalid_argument);
  std::vector<double> probabilities = {0.5, 0.5};
  CHECK_THROWS_AS(calibrate(line, probabilities, 2), std::invalid_argument);
  CHECK_THROWS_AS(fit_calibration(CalibrationMethod::LINE, probabilities, 2, {1}, {}), std::invalid_argument);
  CHECK_THROWS_AS(put_on_line(Calibration{CalibrationMethod::LOGISTIC, {CalibrationCurve{{1, 2}}}}, same), std::invalid_argument);
}
