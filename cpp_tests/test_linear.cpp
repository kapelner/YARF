// Linear algebra for regressions
#include "example.h"

#include "yarf_linear.h"

#include "catch_amalgamated.hpp"

using Catch::Approx;
using namespace yarf;

TEST_CASE("eigenvalues and eigenvectors make the matrix again") {
  Random rng(4);
  for (std::size_t n : {1, 2, 3, 10, 60}) {
    for (int kind = 0; kind < 4; kind++) {
      Square A(n);
      if (kind == 0 || kind == 3) {  // any symmetric one; 3: tiny numbers
        for (std::size_t i = 0; i < n; i++) {
          for (std::size_t j = 0; j <= i; j++) {
            A(i, j) = A(j, i) = (rng.rand() - 0.5) * (kind == 3 ? 1e-200 : 1);
          }
        }
      } else if (kind == 1) {  // of rank 2, so with many eigenvalues 0
        for (int r = 0; r < 2; r++) {
          std::vector<double> x(n);
          for (double& value : x) {
            value = rng.rand();
          }
          for (std::size_t i = 0; i < n; i++) {
            for (std::size_t j = 0; j < n; j++) {
              A(i, j) += x[i] * x[j];
            }
          }
        }
      } else {  // diagonal, with equal ones
        for (std::size_t i = 0; i < n; i++) {
          A(i, i) = static_cast<double>(i / 2);
        }
      }
      Square V = A;
      std::vector<double> d;
      symmetric_eigen(V, d);
      double worst = 0, size = 0;
      for (std::size_t i = 0; i < n; i++) {
        for (std::size_t j = 0; j < n; j++) {
          double again = 0, product = 0;
          for (std::size_t k = 0; k < n; k++) {
            again += V(k, i) * d[k] * V(k, j);
            product += V(i, k) * V(j, k);
          }
          worst = std::max(worst, std::abs(again - A(i, j)));
          size = std::max(size, std::abs(A(i, j)));
          CHECK(product == Approx(i == j ? 1 : 0).margin(1e-12));
        }
      }
      CHECK(worst <= 1e-13 * static_cast<double>(n) * size);
    }
  }
  Square bad(2);
  bad(0, 1) = MISSING;
  std::vector<double> d;
  CHECK_THROWS_AS(symmetric_eigen(bad, d), std::runtime_error);
}

TEST_CASE("equations with a positive definite matrix") {
  Square A(3);
  A.values = {4, 0, 0, 2, 5, 0, 1, 3, 6};  // the upper triangle is not read
  std::vector<double> b = {4 * 1 + 2 * 2 + 1 * 3, 2 * 1 + 5 * 2 + 3 * 3, 1 * 1 + 3 * 2 + 6 * 3};
  REQUIRE(solve_positive_definite(A, b));
  CHECK(b[0] == Approx(1));
  CHECK(b[1] == Approx(2));
  CHECK(b[2] == Approx(3));
  Square B(2);
  B.values = {1, 0, 2, 1};
  std::vector<double> any = {1, 1};
  CHECK_FALSE(solve_positive_definite(B, any));
}

TEST_CASE("the residuals of a linear regression are orthogonal to its columns, and columns that say nothing new do not matter") {
  const std::size_t n = 40;
  std::vector<double> X, y;
  for (std::size_t i = 0; i < n; i++) {
    X.push_back(std::sqrt(static_cast<double>(i)) * 1000);
  }
  for (std::size_t i = 0; i < n; i++) {
    X.push_back(static_cast<double>(i * i % 17) - 5);
    y.push_back(3 + X[i] / 500 - 2 * X[n + i] + (i % 2 == 0 ? 0.25 : -0.25));
  }
  const std::vector<double> residuals = least_squares_residuals(X, 2, y);
  for (std::size_t j = 0; j < 3; j++) {
    double product = 0;
    for (std::size_t i = 0; i < n; i++) {
      product += residuals[i] * (j == 0 ? 1 : X[(j - 1) * n + i]);
    }
    CHECK(std::abs(product) < 1e-9);
  }
  std::vector<double> more = X;
  more.insert(more.end(), n, 7.0);  // a constant, and the sum of both columns
  for (std::size_t i = 0; i < n; i++) {
    more.push_back(X[i] + X[n + i]);
  }
  CHECK(least_squares_residuals(more, 4, y) == residuals);
  double mean = 0, sum = 0;
  for (double value : y) {
    mean += value / static_cast<double>(n);
  }
  const std::vector<double> centered = least_squares_residuals({}, 0, y);
  for (std::size_t i = 0; i < n; i++) {
    sum += std::abs(centered[i] - (y[i] - mean));
  }
  CHECK(sum < 1e-10);
}
