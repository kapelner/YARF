// compute_raw_proximity_info() and tree_average_proximity_info(): the pairs of observations. This file uses R.
#include "yarf_forest.h"

#include <Rcpp.h>

#include <array>
#include <unordered_map>

using yarf::ForestModel;
using yarf::Node;

namespace {

int length_of(const std::string& s) { return static_cast<int>(s.size()); }

// Pairs of observations in the same two leaves share one R object, and so do observations in the same leaf. The number of
// objects depends on the number of leaves, not of observations.
class PairInfo {
 public:
  PairInfo(ForestModel& model, SEXP forest)
      : model_(model), forest_(forest), nodes_(model.num_trees()), pairs_(model.num_trees()) {}

  // The result is safe from the garbage collector only once it is an element of the result: put it there at once.
  // Everything kept here is part of such an element.
  SEXP get(int t, int id1, int id2) {
    const std::uint64_t key = (static_cast<std::uint64_t>(static_cast<std::uint32_t>(id1)) << 32) | static_cast<std::uint32_t>(id2);
    SEXP& pair = pairs_[t][key];
    if (pair == nullptr) {
      pair = make_pair(t, id1, id2);
    }
    return pair;
  }

 private:
  ForestModel& model_;
  SEXP forest_;
  std::vector<std::unordered_map<int, SEXP>> nodes_;
  std::vector<std::unordered_map<std::uint64_t, SEXP>> pairs_;

  // an object of the class YARFNode, as YARF_node_info.R makes them
  Rcpp::List node_object(int t, const Node& node) {
    SEXP& known = nodes_[t][node.id];
    if (known == nullptr) {
      const bool custom = !node.is_leaf && node.custom_split != nullptr;
      Rcpp::List object = Rcpp::List::create(
          Rcpp::_["tree"] = t + 1, Rcpp::_["id"] = node.id, Rcpp::_["location"] = node.stringLocation(),
          Rcpp::_["depth"] = node.depth, Rcpp::_["is_leaf"] = node.is_leaf,
          Rcpp::_["split_attribute"] = node.is_leaf || custom ? NA_INTEGER : node.split_attribute + 1,
          Rcpp::_["split_value"] = node.is_leaf || custom || node.split_on_missing ? NA_REAL : node.split_value,
          Rcpp::_["split_on_missing"] = node.split_on_missing,
          Rcpp::_["send_missing_data_right"] = node.send_missing_data_right,
          Rcpp::_["y_pred"] = yarf::is_missing(node.y_pred) ? NA_REAL : node.y_pred, Rcpp::_["cost"] = node.cost(),
          Rcpp::_["parent_cost"] = node.parentCost(), Rcpp::_["size"] = node.nodeSize());
      if (custom) {
        const std::vector<int>& features = node.custom_split->features;
        object["custom_features"] = Rcpp::IntegerVector(Rcpp::IntegerVector(features.begin(), features.end()) + 1);
        object["custom_values"] = Rcpp::wrap(node.custom_split->values);
      }
      object.attr("class") = "YARFNode";
      object.attr("forest") = forest_;
      known = object;
      return object;
    }
    return known;
  }

  // all that is known about two leaves of tree t, and the last node that the ways to both have in common ("shared")
  SEXP make_pair(int t, int id1, int id2) {
    yarf::Tree& tree = model_.tree(t);
    const Node &a = *tree.nodes.at(id1), &b = *tree.nodes.at(id2);
    const Node *up = &a, *other = &b;
    // the deeper one goes up until they meet, at the root at the latest
    while (up != other) {
      (up->depth >= other->depth ? up : other) = up->depth >= other->depth ? up->parent : other->parent;
    }
    const Node& shared = *up;
    const std::string location1 = a.stringLocation(), location2 = b.stringLocation();
    // the common beginning of both: empty for the root, unless the root is a leaf
    const std::string shared_location = shared.parent == nullptr && !shared.is_leaf ? "" : shared.stringLocation();
    const char* names[] = {"node1", "node2", "node1_location", "node2_location", "same_node", "node1_depth", "node2_depth",
                           "node1_cost", "node2_cost", "node1_parent_cost", "node2_parent_cost", "node1_size", "node2_size",
                           "shared_node_location", "node1_depth_diff", "node2_depth_diff", "shared_node", "shared_node_depth",
                           "shared_node_cost", "shared_node_parent_cost", "shared_node_size"};
    const int num = sizeof(names) / sizeof(names[0]);
    Rcpp::List pair(num);
    pair.names() = Rcpp::CharacterVector(names, names + num);
    int k = 0;
    pair[k++] = node_object(t, a);
    pair[k++] = node_object(t, b);
    pair[k++] = location1;
    pair[k++] = location2;
    pair[k++] = &a == &b;
    pair[k++] = a.depth;
    pair[k++] = b.depth;
    pair[k++] = a.cost();
    pair[k++] = b.cost();
    pair[k++] = a.parentCost();
    pair[k++] = b.parentCost();
    pair[k++] = a.nodeSize();
    pair[k++] = b.nodeSize();
    pair[k++] = shared_location;
    pair[k++] = length_of(location1) - length_of(shared_location);
    pair[k++] = length_of(location2) - length_of(shared_location);
    pair[k++] = node_object(t, shared);
    pair[k++] = shared.depth;
    pair[k++] = shared.cost();
    pair[k++] = shared.parentCost();
    pair[k++] = shared.nodeSize();
    return pair;
  }
};

}  // namespace

// For each i a list over j of lists over the trees with the pairs of leaves (see make_pair()).
// ids1 and ids2: the leaf of each observation (rows) in each tree (columns), NA to leave a tree out. below_diagonal: only the
// pairs (i, j) with j < i. The lists over the trees end with the last tree that has both observations.
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_pairs(SEXP forest_pointer, SEXP forest, Rcpp::IntegerMatrix ids1, Rcpp::IntegerMatrix ids2,
                            bool below_diagonal, bool verbose) {
  if (TYPEOF(forest_pointer) != EXTPTRSXP || R_ExternalPtrAddr(forest_pointer) == nullptr) {
    Rcpp::stop("this forest is not in memory");
  }
  ForestModel& model = *static_cast<ForestModel*>(R_ExternalPtrAddr(forest_pointer));
  const int n1 = ids1.nrow(), n2 = ids2.nrow(), num_trees = model.num_trees();
  if (ids1.ncol() != num_trees || ids2.ncol() != num_trees) {
    Rcpp::stop("there must be a column for every tree");
  }
  // rows next to each other in memory
  const Rcpp::IntegerMatrix by_tree1 = Rcpp::transpose(ids1), by_tree2 = Rcpp::transpose(ids2);
  PairInfo info(model, forest);
  Rcpp::List result(n1);
  for (int i = 0; i < n1; i++) {
    Rcpp::checkUserInterrupt();
    const int* row1 = by_tree1.begin() + static_cast<std::size_t>(i) * num_trees;
    const int num_j = below_diagonal ? std::min(i, n2) : n2;
    Rcpp::List of_i(num_j);
    result[i] = of_i;
    for (int j = 0; j < num_j; j++) {
      const int* row2 = by_tree2.begin() + static_cast<std::size_t>(j) * num_trees;
      int size = num_trees;
      while (size > 0 && (row1[size - 1] == NA_INTEGER || row2[size - 1] == NA_INTEGER)) {
        size--;
      }
      Rcpp::List of_j(size);
      of_i[j] = of_j;
      for (int t = 0; t < size; t++) {
        if (row1[t] != NA_INTEGER && row2[t] != NA_INTEGER) {
          SET_VECTOR_ELT(of_j, t, info.get(t, row1[t], row2[t]));
        }
      }
    }
    if (verbose) {
      Rcpp::Rcout << "Row " << i + 1 << " of " << n1 << " i.e. " << std::round(1000.0 * (i + 1) / n1) / 10 << "% complete.\n";
    }
  }
  return result;
}

// The means over the trees of the numbers called `keys`, for each pair of observations; NaN if no tree has both. raw: of cpp_forest_pairs()
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_average_pairs(Rcpp::List raw, Rcpp::CharacterVector keys) {
  const int num_keys = keys.size();
  std::unordered_map<SEXP, std::vector<double>> values_of;  // the pairs share objects
  const auto values = [&](SEXP pair) -> const std::vector<double>& {
    std::vector<double>& values = values_of[pair];
    if (values.empty()) {
      const Rcpp::List list(pair);
      for (int k = 0; k < num_keys; k++) {
        values.push_back(Rcpp::as<double>(list[std::string(keys[k])]));
      }
    }
    return values;
  };
  Rcpp::List result(raw.size());
  for (R_xlen_t i = 0; i < raw.size(); i++) {
    Rcpp::checkUserInterrupt();
    const Rcpp::List of_i = raw[i];
    Rcpp::List means_i(of_i.size());
    result[i] = means_i;
    for (R_xlen_t j = 0; j < of_i.size(); j++) {
      const Rcpp::List of_j = of_i[j];
      std::vector<const std::vector<double>*> known;
      for (R_xlen_t t = 0; t < of_j.size(); t++) {
        SEXP pair = VECTOR_ELT(of_j, t);
        if (!Rf_isNull(pair)) {
          known.push_back(&values(pair));
        }
      }
      Rcpp::List means(num_keys);
      means.names() = keys;
      for (int k = 0; k < num_keys; k++) {
        double sum = 0;
        for (const std::vector<double>* v : known) {
          sum += (*v)[k];
        }
        means[k] = known.empty() ? R_NaN : sum / static_cast<double>(known.size());
      }
      means_i[j] = means;
    }
  }
  return result;
}
