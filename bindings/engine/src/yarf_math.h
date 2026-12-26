// Sums, means and medians as R computes them
#ifndef YARF_MATH_H
#define YARF_MATH_H

#include "yarf_forest.h"

// What used to be computed in R stays the same to the last digit: sums are long doubles, and a second pass corrects the rounding of a
// mean. All leave out missing values.
namespace yarf {

// the sum of transform(value); 0 if there are no values
template <class Transform>
double sum_of(const std::vector<double>& values, Transform transform) {
  long double sum = 0;
  for (double value : values) {
    if (!is_missing(value)) {
      sum += transform(value);
    }
  }
  return static_cast<double>(sum);
}

inline double sum_of(const std::vector<double>& values) {
  return sum_of(values, [](double value) { return value; });
}

// MISSING if there are no values
inline double mean_of(const std::vector<double>& values) {
  long double sum = 0, correction = 0;
  int num = 0;
  for (double value : values) {
    if (!is_missing(value)) {
      sum += value;
      num++;
    }
  }
  if (num == 0) {
    return MISSING;
  }
  const long double mean = sum / num;
  if (!std::isfinite(static_cast<double>(mean))) {
    return static_cast<double>(mean);  // the correction would be Inf - Inf
  }
  for (double value : values) {
    if (!is_missing(value)) {
      correction += value - mean;
    }
  }
  return static_cast<double>(mean + correction / num);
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

// A split value for two neighbors a < b: their mean, or a if the mean is not finite, as between -Inf and Inf (NaN), 0 and Inf (Inf) or two huge numbers.
// So a is at or below it and b is not, except that the mean of numbers that nearly touch can be rounded to b.
inline double between(double a, double b) {
  const double mean = (a + b) / 2;
  return std::isfinite(mean) ? mean : a;
}

}  // namespace yarf

#endif
