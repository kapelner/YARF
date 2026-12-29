// Corrected probabilities, against direct calculations and scikit-learn
#include "example.h"

#include "yarf_calibration.h"
#include "yarf_math.h"
#include "yarf_oob.h"

#include "catch_amalgamated.hpp"

#include <numeric>

using Catch::Approx;
using namespace yarf;

namespace {

struct Simulated {
  std::vector<double> p, y, weights;  // p: both classes
};
Simulated simulated(int n, bool ties) {
  Random rng(4);
  Simulated s;
  s.p.resize(static_cast<std::size_t>(2 * n));
  for (int i = 0; i < n; i++) {
    const double p = ties ? rng.rand_int(12) / 11.0 : rng.rand();
    s.p[static_cast<std::size_t>(n + i)] = p;
    s.p[static_cast<std::size_t>(i)] = 1 - p;
    s.y.push_back(rng.rand() < p * p ? 2 : 1);
    s.weights.push_back(0.5 + rng.rand_int(3));
  }
  return s;
}

}  // namespace

TEST_CASE("the logistic curve minimizes the log loss to Platt's goals") {
  const Simulated s = simulated(200, false);
  for (bool weighted : {false, true}) {
    const std::vector<double> weights = weighted ? s.weights : std::vector<double>();
    const Calibration c = fit_calibration(CalibrationMethod::LOGISTIC, s.p, 2, s.y, weights);
    REQUIRE(c.curves.size() == 1);
    const double mean = weighted ? mean_of(s.weights) : 1;
    double hits = 0;
    for (std::size_t i = 0; i < 200; i++) {
      hits += s.y[i] == 2 ? (weighted ? s.weights[i] / mean : 1) : 0;
    }
    const auto loss = [&](double a, double b) {
      double sum = 0;
      for (std::size_t i = 0; i < 200; i++) {
        const double q = 1 / (1 + std::exp(-(a + b * s.p[200 + i]))), goal = s.y[i] == 2 ? (hits + 1) / (hits + 2) : 1 / (200 - hits + 2);
        sum -= (weighted ? s.weights[i] / mean : 1) * (goal * std::log(q) + (1 - goal) * std::log(1 - q));
      }
      return sum;
    };
    const double a = c.curves[0].numbers[0], b = c.curves[0].numbers[1], best = loss(a, b);
    for (double step : {-1e-3, 1e-3}) {
      CHECK(loss(a + step, b) > best);
      CHECK(loss(a, b + step) > best);
      CHECK(loss(a + step, b - step) > best);
    }
    std::vector<double> p = s.p;
    calibrate(c, p, 2);
    CHECK(p[200] == Approx(1 / (1 + std::exp(-(a + b * s.p[200])))));
    CHECK(p[0] + p[200] == 1);
  }
}

TEST_CASE("the monotone curve has the heights of the max-min formula") {
  for (bool ties : {false, true}) {
    const Simulated s = simulated(80, ties);
    const Calibration c = fit_calibration(CalibrationMethod::ISOTONIC, s.p, 2, s.y, s.weights);
    std::vector<double> p = s.p;
    calibrate(c, p, 2);
    const auto mean_between = [&](double from, double to) {
      double sum = 0, weight = 0;
      for (std::size_t i = 0; i < 80; i++) {
        if (s.p[80 + i] >= from && s.p[80 + i] <= to) {
          sum += s.weights[i] * (s.y[i] - 1);
          weight += s.weights[i];
        }
      }
      return sum / weight;
    };
    for (std::size_t i = 0; i < 80; i++) {
      double highest = 0;
      for (std::size_t a = 80; a < 160; a++) {
        if (s.p[a] <= s.p[80 + i]) {
          double lowest = 1;
          for (std::size_t b = 80; b < 160; b++) {
            lowest = s.p[b] >= s.p[80 + i] ? std::min(lowest, mean_between(s.p[a], s.p[b])) : lowest;
          }
          highest = std::max(highest, lowest);
        }
      }
      CHECK(p[80 + i] == Approx(highest).margin(1e-12));
    }
  }
}

TEST_CASE("three classes have a curve each, and sum to 1") {
  const int n = 60;
  std::vector<double> p(180), y;
  Random rng(2);
  for (std::size_t i = 0; i < 60; i++) {
    const double a = rng.rand(), b = rng.rand() * (1 - a);
    p[i] = a;
    p[n + i] = b;
    p[120 + i] = 1 - a - b;
    y.push_back(1 + rng.rand_int(3));
  }
  p[5] = p[65] = p[125] = MISSING;
  for (CalibrationMethod method : {CalibrationMethod::LOGISTIC, CalibrationMethod::ISOTONIC}) {
    const Calibration c = fit_calibration(method, p, 3, y, {});
    CHECK(c.curves.size() == 3);
    std::vector<double> q = p;
    calibrate(c, q, 3);
    CHECK(is_missing(q[5]));
    for (std::size_t i = 0; i < 60; i++) {
      CHECK((i == 5 || std::abs(q[i] + q[60 + i] + q[120 + i] - 1) < 1e-12));
    }
    CHECK_THROWS_AS(check_calibration(c, 4), std::invalid_argument);
  }
}

TEST_CASE("probabilities are judged by curves that did not see them") {
  const Simulated s = simulated(100, false);
  std::vector<int> clusters;
  for (int i = 0; i < 100; i++) {
    clusters.push_back(i / 4);
  }
  for (const std::vector<int>& groups : {std::vector<int>(), clusters}) {
    const std::vector<int> folds = calibration_folds(100, groups, 7);
    const std::vector<double> q = cross_calibrated(CalibrationMethod::ISOTONIC, s.p, 2, s.y, s.weights, groups, 7);
    for (int fold = 0; fold < 10; fold++) {
      std::vector<double> p, y, weights;
      for (int k : {0, 1}) {
        for (std::size_t i = 0; i < 100; i++) {
          if (folds[i] != fold) {
            p.push_back(s.p[static_cast<std::size_t>(k) * 100 + i]);
            if (k == 0) {
              y.push_back(s.y[i]);
              weights.push_back(s.weights[i]);
            }
          }
        }
      }
      std::vector<double> all = s.p;
      calibrate(fit_calibration(CalibrationMethod::ISOTONIC, p, 2, y, weights), all, 2);
      for (std::size_t i = 0; i < 100; i++) {
        CHECK((folds[i] != fold || q[100 + i] == all[100 + i]));
        CHECK((groups.empty() || folds[i] == folds[i / 4 * 4]));
      }
    }
  }
}

TEST_CASE("the calibration plot has the shares of the class in groups of equal size") {
  const Simulated s = simulated(100, false);
  const CalibrationPlot plot = calibration_plot(s.p, {}, {"no", "yes"}, s.y, {}, 5);
  CHECK(plot.classes == std::vector<std::string>{"yes"});
  REQUIRE(plot.x.size() == 5);
  std::vector<std::size_t> order(100);
  std::iota(order.begin(), order.end(), std::size_t(0));
  std::sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) { return s.p[100 + a] < s.p[100 + b]; });
  for (std::size_t point = 0; point < 5; point++) {
    double p = 0, hits = 0;
    for (std::size_t k = 20 * point; k < 20 * point + 20; k++) {
      p += s.p[100 + order[k]] / 20;
      hits += (s.y[order[k]] - 1) / 20;
    }
    CHECK(plot.x[point] == Approx(p));
    CHECK(plot.y[point] == Approx(hits).margin(1e-12));
    CHECK(plot.count[point] == 20);
  }
}
