#ifndef YARF_MATH_H
#define YARF_MATH_H

#include "yarf_forest.h"

// Sums and means as R computes them, so that what used to be computed in R stays the same to the last digit. All leave out
// missing values.
namespace yarf {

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

inline double median_of(std::vector<double> values) {
  values.erase(std::remove_if(values.begin(), values.end(), is_missing), values.end());
  if (values.empty()) {
    return MISSING;
  }
  std::sort(values.begin(), values.end());
  const std::size_t half = values.size() / 2;
  return values.size() % 2 == 1 ? values[half] : mean_of({values[half - 1], values[half]});
}

}  // namespace yarf

#endif
