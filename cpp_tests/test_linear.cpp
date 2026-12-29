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
