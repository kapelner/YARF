// Linear algebra: see yarf_linear.h
#include "yarf_forest.h"

#include "yarf_linear.h"

namespace yarf {

namespace {

// x, y become c x + s y, c y - s x
void rotate(double* x, double* y, std::size_t n, double c, double s) {
  for (std::size_t i = 0; i < n; i++) {
    const double a = x[i], b = y[i];
    x[i] = c * a + s * b;
    y[i] = c * b - s * a;
  }
}

double length(double a, double b) { return std::sqrt(a * a + b * b); }  // std::hypot is not the same everywhere

}  // namespace

void symmetric_eigen(Square& A, std::vector<double>& d) {
  const std::size_t n = A.size;
  d.assign(n, 0);
  if (n == 0) {
    return;
  }
  // The matrix is scaled, so that no square is too large or too small
  double largest = 0;
  for (double value : A.values) {
    if (!std::isfinite(value)) {
      throw std::runtime_error("symmetric_eigen: a number is not finite");
    }
    largest = std::max(largest, std::abs(value));
  }
  Square V(n);
  for (std::size_t i = 0; i < n; i++) {
    V(i, i) = 1;
  }
  if (largest == 0) {
    A = V;
    return;
  }
  for (double& value : A.values) {
    value /= largest;
  }
  // Tridiagonal form T = Q A Q', where Q is the product of reflections I - beta v v'. V becomes Q.
  std::vector<double> e(n, 0), v(n), p(n);
  std::vector<std::vector<double>> reflections;
  std::vector<double> betas;
  for (std::size_t k = 0; k + 1 < n; k++) {
    // makes column k zero below k + 1
    double below = 0;
    for (std::size_t i = k + 2; i < n; i++) {
      below += A(i, k) * A(i, k);
    }
    const double first = A(k + 1, k);
    if (below == 0) {
      e[k] = first;
      reflections.emplace_back();
      betas.push_back(0);
      continue;
    }
    const double norm = std::sqrt(first * first + below), alpha = first > 0 ? -norm : norm;
    v.assign(n, 0);
    v[k + 1] = first - alpha;
    for (std::size_t i = k + 2; i < n; i++) {
      v[i] = A(i, k);
    }
    const double beta = 2 / (v[k + 1] * v[k + 1] + below);
    // A becomes A - v w' - w v' for the rest of the matrix, whose lower triangle is used
    p.assign(n, 0);
    for (std::size_t i = k + 1; i < n; i++) {
      const double* row = A.row(i);
      double sum = row[i] * v[i];
      for (std::size_t j = k + 1; j < i; j++) {
        sum += row[j] * v[j];
        p[j] += row[j] * v[i];
      }
      p[i] += sum;
    }
    double vp = 0;
    for (std::size_t i = k + 1; i < n; i++) {
      p[i] *= beta;
      vp += v[i] * p[i];
    }
    const double half = beta * vp / 2;
    for (std::size_t i = k + 1; i < n; i++) {
      p[i] -= half * v[i];
    }
    for (std::size_t i = k + 1; i < n; i++) {
      double* row = A.row(i);
      const double vi = v[i], pi = p[i];
      for (std::size_t j = k + 1; j <= i; j++) {
        row[j] -= vi * p[j] + pi * v[j];
      }
    }
    e[k] = alpha;
    reflections.push_back(v);
    betas.push_back(beta);
  }
  for (std::size_t i = 0; i < n; i++) {
    d[i] = A(i, i);
  }
  // V = H_(n-2) ... H_0, built from the last one, so that only the lower right part changes. The rows of V are the vectors at the end, so V = Q with T = Q A Q'
  for (std::size_t k = reflections.size(); k-- > 0;) {
    if (betas[k] == 0) {
      continue;
    }
    const std::vector<double>& u = reflections[k];
    // V := V (I - beta u u'), and rows k + 1, ... are the only ones with numbers in these columns
    for (std::size_t i = k + 1; i < n; i++) {
      double* row = V.row(i);
      double sum = 0;
      for (std::size_t j = k + 1; j < n; j++) {
        sum += row[j] * u[j];
      }
      sum *= betas[k];
      for (std::size_t j = k + 1; j < n; j++) {
        row[j] -= sum * u[j];
      }
    }
  }
  // QR steps with Wilkinson's shift, from the end: each rotation of two neighbors moves the number outside of the tridiagonal form one place on, until it is gone
  const double small = 0x1p-60;  // the matrix has no number above 1
  int steps = 0;
  for (std::size_t last = n - 1; last > 0;) {
    const auto is_zero = [&](std::size_t k) { return std::abs(e[k]) <= 0x1p-53 * (std::abs(d[k]) + std::abs(d[k + 1])) || std::abs(e[k]) <= small; };
    if (is_zero(last - 1)) {
      last--;
      steps = 0;
      continue;
    }
    std::size_t first = last - 1;
    while (first > 0 && !is_zero(first - 1)) {
      first--;
    }
    if (++steps > 100) {
      throw std::runtime_error("symmetric_eigen: no convergence");
    }
    const double half = (d[last - 1] - d[last]) / 2, off = e[last - 1], root = length(half, off);
    double x = d[first] - (d[last] - off * off / (half + (half < 0 ? -root : root))), z = e[first];
    for (std::size_t k = first; k < last; k++) {
      const double r = length(x, z), c = r > 0 ? x / r : 1, s = r > 0 ? z / r : 0;
      if (k > first) {
        e[k - 1] = r;
      }
      const double a = d[k], b = d[k + 1], between = e[k];
      d[k] = c * c * a + 2 * c * s * between + s * s * b;
      d[k + 1] = s * s * a - 2 * c * s * between + c * c * b;
      e[k] = c * s * (b - a) + (c * c - s * s) * between;
      if (k + 1 < last) {
        x = e[k];
        z = s * e[k + 1];
        e[k + 1] *= c;
      }
      rotate(V.row(k), V.row(k + 1), n, c, s);
    }
  }
  for (double& value : d) {
    value *= largest;
  }
  A = std::move(V);
}

bool solve_positive_definite(Square& A, std::vector<double>& b) {
  const std::size_t n = A.size;
  for (std::size_t j = 0; j < n; j++) {
    double* row_j = A.row(j);
    double pivot = row_j[j];
    for (std::size_t k = 0; k < j; k++) {
      pivot -= row_j[k] * row_j[k];
    }
    if (!(pivot > 0)) {
      return false;
    }
    row_j[j] = std::sqrt(pivot);
    for (std::size_t i = j + 1; i < n; i++) {
      double* row_i = A.row(i);
      double sum = row_i[j];
      for (std::size_t k = 0; k < j; k++) {
        sum -= row_i[k] * row_j[k];
      }
      row_i[j] = sum / row_j[j];
    }
  }
  for (std::size_t i = 0; i < n; i++) {
    for (std::size_t k = 0; k < i; k++) {
      b[i] -= A(i, k) * b[k];
    }
    b[i] /= A(i, i);
  }
  for (std::size_t i = n; i-- > 0;) {
    for (std::size_t k = i + 1; k < n; k++) {
      b[i] -= A(k, i) * b[k];
    }
    b[i] /= A(i, i);
  }
  return true;
}

std::vector<double> least_squares_residuals(const std::vector<double>& X, std::size_t num_columns, std::vector<double> y) {
  const std::size_t n = y.size();
  std::vector<double> basis;  // orthonormal columns, the first for the intercept
  const auto remove_direction = [n, &basis](std::size_t k, std::vector<double>& x) {
    const double* q = basis.data() + k * n;
    double product = 0;
    for (std::size_t i = 0; i < n; i++) {
      product += q[i] * x[i];
    }
    for (std::size_t i = 0; i < n; i++) {
      x[i] -= product * q[i];
    }
  };
  const auto length_of = [](const std::vector<double>& x) {
    double sum = 0;
    for (double value : x) {
      sum += value * value;
    }
    return std::sqrt(sum);
  };
  for (std::size_t j = 0; j <= num_columns && n > 0; j++) {
    std::vector<double> x(n, 1.0);
    if (j > 0) {
      std::copy(X.begin() + static_cast<std::ptrdiff_t>((j - 1) * n), X.begin() + static_cast<std::ptrdiff_t>(j * n), x.begin());
    }
    const double before = length_of(x);
    for (int pass = 0; pass < 2; pass++) {
      for (std::size_t k = 0; k < basis.size() / n; k++) {
        remove_direction(k, x);
      }
    }
    const double after = length_of(x);
    if (!(after > 1e-7 * before)) {
      continue;
    }
    for (double& value : x) {
      value /= after;
    }
    basis.insert(basis.end(), x.begin(), x.end());
    remove_direction(basis.size() / n - 1, y);
  }
  return y;
}

}  // namespace yarf
