// Sums, means and medians
#ifndef YARF_MATH_H
#define YARF_MATH_H

#include "yarf_forest.h"

#include <cmath>
#include <limits>

// Sums keep their rounding errors and add them at the end, so they are about as exact as with twice the digits. They use doubles only: a long double
// has 80 bits on Intel processors with GCC but 64 on those of Apple and with Microsoft's compiler, and the results must be the same everywhere. All leave out
// missing values.
namespace yarf {

// Neumaier (1974), Rundungsfehleranalyse einiger Verfahren zur Summation endlicher Summen, https://doi.org/10.1002/zamm.19740540106
class Sum {
 public:
  void add(double value) {
    const double sum = sum_ + value;
    error_ += std::abs(sum_) >= std::abs(value) ? (sum_ - sum) + value : (value - sum) + sum_;
    sum_ = sum;
  }
  double value() const { return std::isfinite(sum_) ? sum_ + error_ : sum_; }  // the error of an infinite sum is Inf - Inf

 private:
  double sum_ = 0, error_ = 0;
};

// the sum of transform(value); 0 if there are no values
template <class Transform>
double sum_of(const std::vector<double>& values, Transform transform) {
  Sum sum;
  for (double value : values) {
    if (!is_missing(value)) {
      sum.add(transform(value));
    }
  }
  return sum.value();
}

inline double sum_of(const std::vector<double>& values) {
  return sum_of(values, [](double value) { return value; });
}

// MISSING if there are no values
inline double mean_of(const std::vector<double>& values) {
  int num = 0;
  for (double value : values) {
    num += is_missing(value) ? 0 : 1;
  }
  if (num == 0) {
    return MISSING;
  }
  const double sum = sum_of(values);
  if (std::isfinite(sum)) {
    return sum / num;
  }
  return sum_of(values, [num](double value) { return value / num; });  // for huge numbers, whose sum is too large but not their mean
}

// MISSING if there are no values
inline double median_of(std::vector<double> values) {
  values.erase(std::remove_if(values.begin(), values.end(), is_missing), values.end());
  if (values.empty()) {
    return MISSING;
  }
  std::sort(values.begin(), values.end());
  const std::size_t half = values.size() / 2;
  return values.size() % 2 == 1 ? values[half] : mean_of({values[half - 1], values[half]});
}

// The natural logarithm, to about the last digit. That of the system can differ in it between systems, so whatever is reported uses this one. With
// x = m 2^e and s = (m - 1) / (m + 1) it is e log(2) + 2 (s + s^3 / 3 + s^5 / 5 + ...), where |s| < 0.172. -Inf for 0, NaN for negative numbers.
inline double log_of(double x) {
  if (is_missing(x) || x < 0) {
    return MISSING;
  }
  if (x == 0 || std::isinf(x)) {
    return x == 0 ? -std::numeric_limits<double>::infinity() : x;
  }
  int e = 0;
  double m = std::frexp(x, &e);  // exact, in [0.5, 1)
  if (m < 0.70710678118654752) {
    m *= 2;
    e--;
  }
  const double f = m - 1, s = f / (2 + f), square = s * s;  // f is exact
  static constexpr double INVERSES[] = {1.0 / 25, 1.0 / 23, 1.0 / 21, 1.0 / 19, 1.0 / 17, 1.0 / 15, 1.0 / 13, 1.0 / 11, 1.0 / 9, 1.0 / 7, 1.0 / 5, 1.0 / 3};
  double series = 0;
  for (double inverse : INVERSES) {
    series = series * square + inverse;
  }
  // 2 s = f - s f, which keeps the digits that rounding s loses
  const double tail = 2 * (s * square * series);
  const double LOG2_HIGH = 6.93147180369123816490e-01, LOG2_LOW = 1.90821492927058770002e-10;  // so that e times the first is exact
  return e * LOG2_HIGH + (f - (s * f - (tail + e * LOG2_LOW)));
}

// The exponential function, to about the last digit, and the same on every system like log_of(). With x = k log(2) + r and |r| < 0.35 it is 2^k (1 + r + r^2 / 2 + ...).
inline double exp_of(double x) {
  if (is_missing(x)) {
    return MISSING;
  }
  if (x > 709.782712893384) {  // above the largest number
    return std::numeric_limits<double>::infinity();
  }
  if (x < -745.1332191019412) {
    return 0;
  }
  const double k = std::floor(x * 1.4426950408889634 + 0.5);
  const double LOG2_HIGH = 6.93147180369123816490e-01, LOG2_LOW = 1.90821492927058770002e-10;  // so that k times the first is exact
  const double high = x - k * LOG2_HIGH, low = k * LOG2_LOW, r = high - low;
  double series = 1;
  for (int i = 14; i >= 3; i--) {
    series = 1 + series * r / i;
  }
  // 1 + r + r^2 / 2 * series, with the digits that rounding r loses
  return std::ldexp(1 + (high - (low - r * r * (series / 2))), static_cast<int>(k));
}

// x to a power that is not negative, by products only, so the same on every system
inline double power_of(double x, int exponent) {
  double result = 1;
  for (; exponent > 0; exponent /= 2) {
    if (exponent % 2 == 1) {
      result *= x;
    }
    x *= x;
  }
  return result;
}

// A split value for two neighbors a < b: their mean, or a if the mean is not finite, as between -Inf and Inf (NaN), 0 and Inf (Inf) or two huge numbers.
// So a is at or below it and b is not, except that the mean of numbers that nearly touch can be rounded to b.
inline double between(double a, double b) {
  const double mean = (a + b) / 2;
  return std::isfinite(mean) ? mean : a;
}

}  // namespace yarf

#endif
