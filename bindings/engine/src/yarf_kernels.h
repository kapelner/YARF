#ifndef YARF_KERNELS_H
#define YARF_KERNELS_H

#include <cstddef>
#include <cstdint>

// The innermost loops, compiled for the instructions that every processor has and, where possible, once more for AVX2. The
// faster ones are chosen when the package is loaded, so that a binary runs everywhere. The results do not depend on the
// choice: the scores only say which splits are computed exactly, and the others compute no sums.
namespace yarf {

// What prediction needs of a node, in 16 bytes. The daughters are neighbors, so the next node is `left` or `left + 1`.
// A leaf is its own left daughter, and all values go left there. A split on missingness has an infinite split value.
struct FlatNode {
  double split_value;
  std::uint32_t left;
  std::uint32_t attribute_and_missing;  // 2 * attribute + (do missing values go right?)
};

// The scores of the splits after each of the observations 0, ..., count - 1 of a sorted sample: lower is better. The splits
// between observations with the same value (the same upper half of keys[i] and keys[i + 1]) get infinity; keys has count + 1
// elements. All functions return the lowest score.

// How the splits of a part of a regression sample begin: first_n observations are on the left in the first split; left_sum
// comes on top of the sums, for the observations before this part and the missing ones on the left; n and total_sum are of all.
struct RegressionSums {
  double first_n, left_sum;
  double n, total_sum;
};

struct Kernels {
  const char* name;
  // minus the sum over the daughters of (the squared sum of the responses) / (the number of observations): the sum of squared
  // errors of both daughters, less the sum of all squares, which is the same for all splits
  double (*score_regression)(const std::uint64_t* keys, const double* sum, int count, const RegressionSums& s, double* scores);
  // minus the sum over the daughters of (the sum of the squared class counts) / (the number of observations)
  double (*score_classification)(const std::uint64_t* keys, const double* left_sq, const double* right_sq, int count,
                                 double first_n, double n, double* scores);
  // With weights, for both: minus the sum over the daughters of (left_top[i] / left_size[i]) and (right_top[i] / right_size[i]). `squares`: the tops are sums,
  // to be squared. The splits are after the observations 0, ..., count - 1.
  double (*score_weighted)(const std::uint64_t* keys, const double* left_top, const double* right_top, const double* left_size,
                           const double* right_size, bool squares, int count, double* scores);
  // the leaves of num_rows rows of `width` values each
  void (*locate)(const FlatNode* nodes, const double* rows, std::size_t width, int num_rows, std::uint32_t* leaves);
};

const Kernels& kernels();
const Kernels& portable_kernels();

}  // namespace yarf

#endif
