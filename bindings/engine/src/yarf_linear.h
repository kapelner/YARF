// Linear algebra for regressions on what trees have found. Written out with plain loops in a fixed order, as the results of Eigen depend on the instructions of the processor
#ifndef YARF_LINEAR_H
#define YARF_LINEAR_H

#include "yarf_forest.h"

namespace yarf {

// A square matrix, row by row
struct Square {
  std::size_t size = 0;
  std::vector<double> values;
  explicit Square(std::size_t n) : size(n), values(n * n, 0) {}
  double& operator()(std::size_t i, std::size_t j) { return values[i * size + j]; }
  double operator()(std::size_t i, std::size_t j) const { return values[i * size + j]; }
  double* row(std::size_t i) { return values.data() + i * size; }
  const double* row(std::size_t i) const { return values.data() + i * size; }
};

// The eigenvalues d and orthonormal eigenvectors of a symmetric matrix A, which becomes V: A = V' diag(d) V, so row k of V is the vector of d[k]. In no particular order. Householder's tridiagonal form and QR steps
// with implicit shifts (Golub and Van Loan 2013, Matrix computations, sections 8.3.1 and 8.3.4), about 6 n^3 operations. Throws std::runtime_error if it does not converge, as for numbers that are not finite.
void symmetric_eigen(Square& A, std::vector<double>& d);

// Solves A x = b for a symmetric, positive definite A, of which only the lower triangle is read and which is overwritten; b becomes x (Cholesky). False if A is not positive definite
bool solve_positive_definite(Square& A, std::vector<double>& b);

// y less what a linear regression on the num_columns columns of X (column-major, y.size() rows) and an intercept predicts, by least squares: the modified Gram-Schmidt process, where each column is made orthogonal to those
// before it twice (Golub and Van Loan 2013, section 5.2.8). A column that is a linear combination of these, but for 1e-7 of its length as in lm() of R, adds nothing. All numbers must be finite.
std::vector<double> least_squares_residuals(const std::vector<double>& X, std::size_t num_columns, std::vector<double> y);

}  // namespace yarf

#endif
