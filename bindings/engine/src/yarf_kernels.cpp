// The innermost loops: see yarf_kernels.h
#include "yarf_forest.h"

// AVX2 versions need a compiler that can compile single functions for other processors. Not on Windows, where GCC does not
// align the stack for AVX (GCC bug 54412).
#if defined(__x86_64__) && defined(__GNUC__) && !defined(_WIN32) && !defined(YARF_NO_SIMD)
#define YARF_AVX2 1
#endif

#include <cstring>

namespace yarf {

namespace {

// Four doubles. The compiler makes them two registers of two where there is nothing longer.
typedef double Doubles __attribute__((vector_size(32)));
typedef std::uint64_t Bits __attribute__((vector_size(32)));

#define YARF_INLINE inline __attribute__((always_inline))

const double INF = std::numeric_limits<double>::infinity();

// The bodies are macros of a kind: always inlined, so that each is compiled with the instructions of its caller. This one reads from
// memory of any alignment.
template <class Vector, class T>
YARF_INLINE void load(Vector& to, const T* from) {
  std::memcpy(&to, from, sizeof(Vector));
}

// Four splits at a time and then the rest one by one; both compute the same
YARF_INLINE double score_regression_body(const std::uint64_t* keys, const double* sum, int count,
                                         const RegressionSums& s, double* scores) {
  double lowest = INF;
  int i = 0;
  if (count >= 4) {
    Doubles low = {INF, INF, INF, INF};
    const Doubles inf = low;
    Doubles n_left = {s.first_n, s.first_n + 1, s.first_n + 2, s.first_n + 3};
    for (; i + 4 <= count; i += 4) {
      Doubles left, score;
      Bits key, next_key;
      load(left, sum + i);
      load(key, keys + i);
      load(next_key, keys + i + 1);
      left += s.left_sum;
      const Doubles right = s.total_sum - left;
      score = -(left * left / n_left + right * right / (s.n - n_left));
      score = ((key ^ next_key) >> 32) == 0 ? inf : score;
      low = score < low ? score : low;
      std::memcpy(scores + i, &score, sizeof(score));
      n_left += 4.0;
    }
    for (int k = 0; k < 4; k++) {
      lowest = low[k] < lowest ? low[k] : lowest;
    }
  }
  for (; i < count; i++) {
    const double n_left = s.first_n + i, left = sum[i] + s.left_sum, right = s.total_sum - left;
    const double score = -(left * left / n_left + right * right / (s.n - n_left));
    scores[i] = ((keys[i] ^ keys[i + 1]) >> 32) == 0 ? INF : score;
    lowest = scores[i] < lowest ? scores[i] : lowest;
  }
  return lowest;
}

YARF_INLINE double score_classification_body(const std::uint64_t* keys, const double* left_sq, const double* right_sq,
                                             int count, double first_n, double n, double* scores) {
  double lowest = INF;
  int i = 0;
  if (count >= 4) {
    Doubles low = {INF, INF, INF, INF};
    const Doubles inf = low;
    Doubles n_left = {first_n, first_n + 1, first_n + 2, first_n + 3};
    for (; i + 4 <= count; i += 4) {
      Doubles left, right, score;
      Bits key, next_key;
      load(left, left_sq + i);
      load(right, right_sq + i);
      load(key, keys + i);
      load(next_key, keys + i + 1);
      score = -(left / n_left + right / (n - n_left));
      score = ((key ^ next_key) >> 32) == 0 ? inf : score;
      low = score < low ? score : low;
      std::memcpy(scores + i, &score, sizeof(score));
      n_left += 4.0;
    }
    for (int k = 0; k < 4; k++) {
      lowest = low[k] < lowest ? low[k] : lowest;
    }
  }
  for (; i < count; i++) {
    const double n_left = first_n + i;
    scores[i] = ((keys[i] ^ keys[i + 1]) >> 32) == 0 ? INF : -(left_sq[i] / n_left + right_sq[i] / (n - n_left));
    lowest = scores[i] < lowest ? scores[i] : lowest;
  }
  return lowest;
}

template <bool squares>
YARF_INLINE double score_weighted_body(const std::uint64_t* keys, const double* left_top, const double* right_top,
                                       const double* left_size, const double* right_size, int count, double* scores) {
  double lowest = INF;
  int i = 0;
  if (count >= 4) {
    Doubles low = {INF, INF, INF, INF};
    const Doubles inf = low;
    for (; i + 4 <= count; i += 4) {
      Doubles left, right, n_left, n_right, score;
      Bits key, next_key;
      load(left, left_top + i);
      load(right, right_top + i);
      load(n_left, left_size + i);
      load(n_right, right_size + i);
      load(key, keys + i);
      load(next_key, keys + i + 1);
      score = squares ? -(left * left / n_left + right * right / n_right) : -(left / n_left + right / n_right);
      score = ((key ^ next_key) >> 32) == 0 ? inf : score;
      low = score < low ? score : low;
      std::memcpy(scores + i, &score, sizeof(score));
    }
    for (int k = 0; k < 4; k++) {
      lowest = low[k] < lowest ? low[k] : lowest;
    }
  }
  for (; i < count; i++) {
    const double left = left_top[i], right = right_top[i];
    const double score = squares ? -(left * left / left_size[i] + right * right / right_size[i]) : -(left / left_size[i] + right / right_size[i]);
    scores[i] = ((keys[i] ^ keys[i + 1]) >> 32) == 0 ? INF : score;
    lowest = scores[i] < lowest ? scores[i] : lowest;
  }
  return lowest;
}

double score_weighted(const std::uint64_t* keys, const double* left_top, const double* right_top, const double* left_size,
                      const double* right_size, bool squares, int count, double* scores) {
  return squares ? score_weighted_body<true>(keys, left_top, right_top, left_size, right_size, count, scores)
                 : score_weighted_body<false>(keys, left_top, right_top, left_size, right_size, count, scores);
}

double score_regression(const std::uint64_t* keys, const double* sum, int count, const RegressionSums& s,
                        double* scores) {
  return score_regression_body(keys, sum, count, s, scores);
}

double score_classification(const std::uint64_t* keys, const double* left_sq, const double* right_sq, int count,
                            double first_n, double n, double* scores) {
  return score_classification_body(keys, left_sq, right_sq, count, first_n, n, scores);
}

YARF_INLINE void means_body(const double* values, int n, double* means) {
  static_assert(MEANS == 8, "two times four doubles");
  Doubles sum_a = {0, 0, 0, 0}, sum_b = sum_a, more_a = sum_a, more_b = sum_a, value;
  for (int i = 0; i < n; i++) {
    load(value, values + static_cast<std::ptrdiff_t>(i) * MEANS);
    sum_a += value;
    load(value, values + static_cast<std::ptrdiff_t>(i) * MEANS + 4);
    sum_b += value;
  }
  const double size = n;
  const Doubles mean_a = sum_a / size, mean_b = sum_b / size;
  for (int i = 0; i < n; i++) {
    load(value, values + static_cast<std::ptrdiff_t>(i) * MEANS);
    more_a += value - mean_a;
    load(value, values + static_cast<std::ptrdiff_t>(i) * MEANS + 4);
    more_b += value - mean_b;
  }
  sum_a = mean_a + more_a / size;
  sum_b = mean_b + more_b / size;
  std::memcpy(means, &sum_a, sizeof(sum_a));
  std::memcpy(means + 4, &sum_b, sizeof(sum_b));
}

void means_of(const double* values, int n, double* means) { means_body(values, n, means); }

// `at` itself for a leaf
YARF_INLINE std::uint32_t next_node(const FlatNode* nodes, std::uint32_t at, const double* x) {
  const FlatNode& node = nodes[at];
  const double value = x[node.attribute_and_missing >> 1];
  const std::uint32_t missing = value != value;
  const std::uint32_t above = !(value <= node.split_value);  // also true for missing values
  return node.left + ((above & (missing ^ 1u)) | (missing & node.attribute_and_missing));
}

YARF_INLINE void locate_one_by_one(const FlatNode* nodes, const double* rows, std::size_t width, int begin, int end,
                                   std::uint32_t* leaves) {
  for (int i = begin; i < end; i++) {
    const double* x = rows + static_cast<std::size_t>(i) * width;
    std::uint32_t at = 0;
    for (std::uint32_t to = next_node(nodes, at, x); to != at; to = next_node(nodes, at, x)) {
      at = to;
    }
    leaves[i] = at;
  }
}

// Takes the rows down the tree in groups, one level at a time and without branches: the processor waits for the memory of
// several rows at once and has no turns to guess. (A version with the gather instructions of AVX2 was slower.)
void locate(const FlatNode* nodes, const double* rows, std::size_t width, int num_rows, std::uint32_t* leaves) {
  const int GROUP = 8;
  int i = 0;
  for (; i + GROUP <= num_rows; i += GROUP) {
    std::uint32_t at[GROUP] = {0};
    std::uint32_t moved;
    do {
      moved = 0;
      for (int k = 0; k < GROUP; k++) {
        const std::uint32_t to = next_node(nodes, at[k], rows + static_cast<std::size_t>(i + k) * width);
        moved |= to ^ at[k];
        at[k] = to;
      }
    } while (moved != 0);
    std::copy(at, at + GROUP, leaves + i);
  }
  locate_one_by_one(nodes, rows, width, i, num_rows, leaves);
}

#ifdef YARF_AVX2

__attribute__((target("avx2"))) double score_regression_avx2(const std::uint64_t* keys, const double* sum, int count,
                                                             const RegressionSums& s, double* scores) {
  return score_regression_body(keys, sum, count, s, scores);
}

__attribute__((target("avx2"))) double score_classification_avx2(const std::uint64_t* keys, const double* left_sq,
                                                                 const double* right_sq, int count, double first_n, double n,
                                                                 double* scores) {
  return score_classification_body(keys, left_sq, right_sq, count, first_n, n, scores);
}

__attribute__((target("avx2"))) double score_weighted_avx2(const std::uint64_t* keys, const double* left_top, const double* right_top,
                                                           const double* left_size, const double* right_size, bool squares, int count,
                                                           double* scores) {
  return squares ? score_weighted_body<true>(keys, left_top, right_top, left_size, right_size, count, scores)
                 : score_weighted_body<false>(keys, left_top, right_top, left_size, right_size, count, scores);
}

__attribute__((target("avx2"))) void means_avx2(const double* values, int n, double* means) { means_body(values, n, means); }

#endif

}  // namespace

std::uint64_t* sort_few(std::uint64_t* keys, std::uint64_t* buffer, std::size_t n) {
  const auto order = [](std::uint64_t& a, std::uint64_t& b) {
    const std::uint64_t low = a < b ? a : b, high = a < b ? b : a;
    a = low;
    b = high;
  };
  // groups of four with a sorting network
  std::size_t i = 0;
  for (; i + 4 <= n; i += 4) {
    order(keys[i], keys[i + 1]);
    order(keys[i + 2], keys[i + 3]);
    order(keys[i], keys[i + 2]);
    order(keys[i + 1], keys[i + 3]);
    order(keys[i + 1], keys[i + 2]);
  }
  if (n - i > 1) {
    order(keys[i], keys[i + 1]);
    if (n - i > 2) {
      order(keys[i + 1], keys[i + 2]);
      order(keys[i], keys[i + 1]);
    }
  }
  std::uint64_t *from = keys, *to = buffer;
  for (std::size_t width = 4; width < n; width *= 2) {
    std::size_t begin = 0;
    // Two groups of the same size are merged from both ends at a time. Neither end can run out of keys in `width` steps, so nothing needs to be checked.
    for (; begin + 2 * width <= n; begin += 2 * width) {
      const std::uint64_t *a = from + begin, *b = a + width, *a_end = b - 1, *b_end = b + width - 1;
      std::uint64_t *first = to + begin, *last = first + 2 * width - 1;
      for (std::size_t k = 0; k < width; k++) {
        const bool from_a = *a < *b, from_b_end = *a_end < *b_end;
        *first++ = from_a ? *a : *b;
        a += from_a;
        b += !from_a;
        *last-- = from_b_end ? *b_end : *a_end;
        b_end -= from_b_end;
        a_end -= !from_b_end;
      }
    }
    // what is left: a whole group and a smaller one, or only one
    std::size_t a = begin, b = begin + width < n ? begin + width : n, k = begin;
    const std::size_t middle = b;
    while (a < middle && b < n) {
      const bool from_a = from[a] < from[b];
      to[k++] = from_a ? from[a] : from[b];
      a += from_a;
      b += !from_a;
    }
    while (a < middle) {
      to[k++] = from[a++];
    }
    while (b < n) {
      to[k++] = from[b++];
    }
    std::uint64_t* const swapped = from;
    from = to;
    to = swapped;
  }
  return from;
}

const Kernels& portable_kernels() {
  static const Kernels portable = {"portable", score_regression, score_classification, score_weighted, locate, means_of};
  return portable;
}

const Kernels& kernels() {
#ifdef YARF_AVX2
  static const Kernels avx2 = {"avx2", score_regression_avx2, score_classification_avx2, score_weighted_avx2, locate, means_avx2};
  static const bool has_avx2 = __builtin_cpu_supports("avx2");
  if (has_avx2) {
    return avx2;
  }
#endif
  return portable_kernels();
}

void sort_on_few_ranks(const std::uint64_t* keys, std::uint64_t* sorted, std::size_t n) {
  std::uint32_t starts[FEW_RANKS + 1] = {0};
  for (std::size_t i = 0; i < n; i++) {
    starts[(keys[i] >> 32) + 1]++;
  }
  for (int rank = 1; rank < FEW_RANKS; rank++) {
    starts[rank] += starts[rank - 1];
  }
  for (std::size_t i = 0; i < n; i++) {
    sorted[starts[keys[i] >> 32]++] = keys[i];
  }
}

}  // namespace yarf
