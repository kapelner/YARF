// Errors of predictions that did not come from one forest, against direct calculations
#include "yarf_errors.h"
#include "yarf_oob_intervals.h"

#include "catch_amalgamated.hpp"

using namespace yarf;
using Catch::Approx;

TEST_CASE("errors count where there is a response and a prediction") {
  const std::vector<double> y = {1, 2, MISSING, 4, 7}, y_hat = {0, 4, 3, MISSING, 7};
  const ErrorSummary s = summarize_errors(y, y_hat, {});
  CHECK(s.num_errors == 3);
  CHECK(s.num_missing == 1);
  CHECK(s.residuals[1] == -2);
  CHECK(is_missing(s.residuals[2]));
  CHECK(is_missing(s.residuals[3]));
  CHECK(s.mae == Approx(1));
  CHECK(s.rmse == Approx(std::sqrt(5.0 / 3)));
  // the mean of 1, 2 and 7 is 10 / 3
  CHECK(s.pseudo_rsq == Approx(1 - 5 / (54 - 100.0 / 3)));
}

TEST_CASE("a weight of 2 is an observation that is there twice") {
  const ErrorSummary weighted = summarize_errors({1, 2, 5}, {0, 4, 5.5}, {2, 1, 0}), twice = summarize_errors({1, 1, 2}, {0, 0, 4}, {});
  CHECK(weighted.rmse == Approx(twice.rmse));
  CHECK(weighted.mae == Approx(twice.mae));
  CHECK(weighted.pseudo_rsq == Approx(twice.pseudo_rsq));
}

TEST_CASE("without errors, or without differences between the responses, there is no number") {
  CHECK(is_missing(summarize_errors({1, 2}, {MISSING, MISSING}, {}).rmse));
  CHECK(is_missing(summarize_errors({}, {}, {}).rmse));
  const ErrorSummary same = summarize_errors({3, 3}, {2, 4}, {});
  CHECK(same.rmse == 1);
  CHECK(is_missing(same.pseudo_rsq));
  CHECK_THROWS_AS(summarize_errors({1, 2}, {1}, {}), std::invalid_argument);
  CHECK_THROWS_AS(summarize_errors({1}, {1}, {1, 2}), std::invalid_argument);
}

TEST_CASE("the quantiles of such errors") {
  std::vector<double> y, y_hat(20, 0);
  for (int i = 0; i < 20; i++) {
    y.push_back(i + 1);
  }
  y_hat[4] = MISSING;  // y = 5
  const OobErrorQuantiles q = quantiles_of_errors(y, y_hat, {}, {0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8, 9, 9}, 0.8);
  CHECK(q.num_errors == 19);
  CHECK(q.num_missing == 1);
  CHECK(q.num_units == 10);
  CHECK(q.lower == 2);    // of 19, the share 0.1 is reached by the second one
  CHECK(q.upper == 19);   // and 0.9 by the 18th
  CHECK_THROWS_AS(quantiles_of_errors(y, y_hat, {}, {}, 1), std::invalid_argument);
  CHECK_THROWS_AS(quantiles_of_errors({1}, {MISSING}, {}, {}, 0.5), std::invalid_argument);
}
