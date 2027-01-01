// The weights that a forest gives to the training observations for a row, as a neighborhood of it
#ifndef YARF_WEIGHTS_H
#define YARF_WEIGHTS_H

#include "yarf_forest.h"

namespace yarf {

// The weight of an observation is the mean over the trees of its share of the sample in the leaf of the row, as in Query::weights(). With weights of the observations, it is its share of their weight.
// Calls add(observation, share) for each time that an observation whose response is known is in the leaf and has a weight above 0; the shares add up to 1. False if there is none, so that the tree does not count.
// known(observation): is its response known?
template <class Known, class Add>
bool add_shares(const LeafOfRow& leaf, const Known& known, const Add& add) {
  double total = 0, num_known = 0;
  for (std::size_t l = 0; l < leaf.num; l++) {
    if (known(leaf.rows[l])) {
      total += leaf.weights == nullptr ? 1 : (*leaf.weights)[leaf.rows[l]];
      num_known++;
    }
  }
  if (num_known == 0) {
    return false;
  }
  const bool weighted = leaf.weights != nullptr && total > 0;  // if all have weight 0, they count the same, as in class_shares()
  const double share = 1 / num_known;
  for (std::size_t l = 0; l < leaf.num; l++) {
    const double weight = weighted ? (*leaf.weights)[leaf.rows[l]] / total : share;
    if (known(leaf.rows[l]) && weight > 0) {
      add(leaf.rows[l], weight);
    }
  }
  return true;
}

// Sums at places of which most stay 0, and which ones do not
struct SparseSums {
  std::vector<double> sums;
  std::vector<int> used;

  explicit SparseSums(std::size_t size) : sums(size, 0) {}
  void add(int place, double value) {  // value > 0
    if (sums[place] == 0) {
      used.push_back(place);
    }
    sums[place] += value;
  }
  void clear() {
    for (int place : used) {
      sums[place] = 0;
    }
    used.clear();
  }
  // so that used is ascending
  void sort() {
    if (used.size() < sums.size() / 16) {
      std::sort(used.begin(), used.end());
      return;
    }
    used.clear();
    for (std::size_t place = 0; place < sums.size(); place++) {
      if (sums[place] != 0) {
        used.push_back(static_cast<int>(place));
      }
    }
  }
};

}  // namespace yarf

#endif
