// compute_raw_proximity_info(), tree_average_proximity_info() and the class YARFNode, which only R has: its objects share memory. Other languages have Model::proximity() and Model::tree_nodes(), so this is not in the C++
// interface, and is the only file for R that looks at the nodes of the engine itself.
#include "yarf_forest.h"

#include "rcpp_interface.h"
#include "yarf_api_internal.hpp"

#include <Rcpp.h>

#include <array>
#include <unordered_map>

using yarf::ForestModel;
using yarf::Node;

namespace {

ForestModel& forest_behind(SEXP pointer) { return *yarf_r::model_of(pointer).core().forest; }

Rcpp::CharacterVector names_of_levels(const yarf::TrainingData& data, int feature, const yarf::LevelSet& levels) {
  Rcpp::CharacterVector names;
  for (int level : levels.levels()) {
    names.push_back(Rcpp::String(data.levels.at(static_cast<std::size_t>(feature)).at(static_cast<std::size_t>(level) - 1), CE_UTF8));
  }
  return names;
}

// an R character vector that lives as long as the caller protects it
template <std::size_t N>
Rcpp::CharacterVector texts(const char* const (&names)[N]) {
  return Rcpp::CharacterVector(names, names + N);
}

// Makes objects of the class YARFNode, lists that YARF_node_info.R works with. All objects of a call share their names and class, which take longer to make
// than the rest.
class NodeMaker {
 public:
  explicit NodeMaker(SEXP forest)
      : forest_(forest), class_(Rcpp::CharacterVector::create("YARFNode")), forest_symbol_(Rf_install("forest")),
        names_(texts(NAMES)), names_of_custom_(NUM + 2), names_of_levels_(NUM + 1) {
    for (int k = 0; k < NUM; k++) {
      names_of_custom_[k] = NAMES[k];
      names_of_levels_[k] = NAMES[k];
    }
    names_of_levels_[NUM] = "left_levels";
    names_of_custom_[NUM] = "custom_features";
    names_of_custom_[NUM + 1] = "custom_values";
  }

  static constexpr int LOCATION = 2;  // the element with the way from the root

  // t from 0. The result is not protected.
  SEXP make(int t, const Node& node) const {
    const bool custom = !node.is_leaf && node.custom_split != nullptr;
    const bool levels = !node.is_leaf && !node.left_levels.empty();
    Rcpp::Shield<SEXP> object(Rf_allocVector(VECSXP, NUM + (custom ? 2 : levels ? 1 : 0)));
    int k = 0;
    const auto add = [&](SEXP value) { SET_VECTOR_ELT(object, k++, value); };
    add(Rf_ScalarInteger(t + 1));
    add(Rf_ScalarInteger(node.id));
    add(Rf_mkString(node.stringLocation().c_str()));
    add(Rf_ScalarInteger(node.depth));
    add(Rf_ScalarLogical(node.is_leaf));
    add(Rf_ScalarInteger(node.is_leaf || custom ? NA_INTEGER : node.split_attribute + 1));
    add(Rf_ScalarReal(node.is_leaf || custom || node.split_on_missing ? NA_REAL : node.split_value));
    add(Rf_ScalarLogical(node.split_on_missing));
    add(Rf_ScalarLogical(node.send_missing_data_right));
    add(Rf_ScalarReal(yarf::is_missing(node.y_pred) ? NA_REAL : node.y_pred));
    add(Rf_ScalarReal(node.cost()));
    add(Rf_ScalarReal(node.parentCost()));
    add(Rf_ScalarInteger(node.nodeSize()));
    if (custom) {
      const std::vector<int>& features = node.custom_split->features;
      add(Rcpp::IntegerVector(Rcpp::IntegerVector(features.begin(), features.end()) + 1));
      add(Rcpp::NumericVector(node.custom_split->values.begin(), node.custom_split->values.end()));
    }
    if (levels) {
      add(names_of_levels(*node.tree->data, node.split_attribute, node.left_levels));
    }
    Rf_setAttrib(object, R_NamesSymbol, custom ? names_of_custom_ : levels ? names_of_levels_ : names_);
    Rf_setAttrib(object, R_ClassSymbol, class_);
    Rf_setAttrib(object, forest_symbol_, forest_);
    return object;
  }

 private:
  static constexpr int NUM = 13;
  static constexpr const char* NAMES[NUM] = {"tree", "id", "location", "depth", "is_leaf", "split_attribute", "split_value", "split_on_missing",
                                             "send_missing_data_right", "y_pred", "cost", "parent_cost", "size"};
  SEXP forest_;  // an argument of the call, which R protects
  Rcpp::CharacterVector class_;
  SEXP forest_symbol_;
  Rcpp::CharacterVector names_, names_of_custom_, names_of_levels_;
};

// Pairs of observations in the same two leaves share one R object, and so do observations in the same leaf. The number of
// objects depends on the number of leaves, not of observations.
class PairInfo {
 public:
  PairInfo(ForestModel& model, SEXP forest)
      : model_(model), maker_(forest), names_(texts(NAMES)), nodes_(model.num_trees()), pairs_(model.num_trees()) {}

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
  static constexpr int NUM = 21;
  static constexpr const char* NAMES[NUM] = {"node1", "node2", "node1_location", "node2_location", "same_node", "node1_depth", "node2_depth",
                                             "node1_cost", "node2_cost", "node1_parent_cost", "node2_parent_cost", "node1_size", "node2_size",
                                             "shared_node_location", "node1_depth_diff", "node2_depth_diff", "shared_node", "shared_node_depth",
                                             "shared_node_cost", "shared_node_parent_cost", "shared_node_size"};
  ForestModel& model_;
  const NodeMaker maker_;
  const Rcpp::CharacterVector names_;
  std::vector<std::unordered_map<int, SEXP>> nodes_;
  std::vector<std::unordered_map<std::uint64_t, SEXP>> pairs_;

  // not protected if it is new
  SEXP node_object(int t, const Node& node) {
    SEXP& known = nodes_[t][node.id];
    if (known == nullptr) {
      known = maker_.make(t, node);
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
    Rcpp::Shield<SEXP> pair(Rf_allocVector(VECSXP, NUM));
    // the nodes first: from here on they are protected, and their locations can be used
    SET_VECTOR_ELT(pair, 0, node_object(t, a));
    SET_VECTOR_ELT(pair, 1, node_object(t, b));
    SET_VECTOR_ELT(pair, 16, node_object(t, shared));
    const auto location = [&](int of) { return VECTOR_ELT(VECTOR_ELT(pair, of), NodeMaker::LOCATION); };
    const auto length = [](SEXP text) { return static_cast<int>(LENGTH(STRING_ELT(text, 0))); };
    int k = 2;
    const auto add = [&](SEXP value) { SET_VECTOR_ELT(pair, k++, value); };
    add(location(0));
    add(location(1));
    add(Rf_ScalarLogical(&a == &b));
    add(Rf_ScalarInteger(a.depth));
    add(Rf_ScalarInteger(b.depth));
    add(Rf_ScalarReal(a.cost()));
    add(Rf_ScalarReal(b.cost()));
    add(Rf_ScalarReal(a.parentCost()));
    add(Rf_ScalarReal(b.parentCost()));
    add(Rf_ScalarInteger(a.nodeSize()));
    add(Rf_ScalarInteger(b.nodeSize()));
    // the common beginning of both: empty for the root, unless the root is a leaf
    add(shared.parent == nullptr && !shared.is_leaf ? Rf_mkString("") : location(16));
    const int shared_length = length(VECTOR_ELT(pair, 13));
    add(Rf_ScalarInteger(length(location(0)) - shared_length));
    add(Rf_ScalarInteger(length(location(1)) - shared_length));
    k++;
    add(Rf_ScalarInteger(shared.depth));
    add(Rf_ScalarReal(shared.cost()));
    add(Rf_ScalarReal(shared.parentCost()));
    add(Rf_ScalarInteger(shared.nodeSize()));
    Rf_setAttrib(pair, R_NamesSymbol, names_);
    return pair;
  }
};

constexpr const char* NodeMaker::NAMES[];
constexpr const char* PairInfo::NAMES[];

}  // namespace

// a list with a YARFNode for each of these ids of nodes of tree t (from 0). forest: the environment of the model, which the nodes keep
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_yarf_nodes(SEXP forest_pointer, SEXP forest, int t, Rcpp::IntegerVector ids) {
  const std::vector<std::unique_ptr<Node>>& nodes = forest_behind(forest_pointer).tree(t).nodes;
  const NodeMaker maker(forest);
  Rcpp::List result(ids.size());
  for (R_xlen_t i = 0; i < ids.size(); i++) {
    if (ids[i] < 0 || static_cast<std::size_t>(ids[i]) >= nodes.size()) {  // NA too
      Rcpp::stop("there is no such node");
    }
    SET_VECTOR_ELT(result, i, maker.make(t, *nodes[ids[i]]));
  }
  return result;
}

// For each i a list over j of lists over the trees with the pairs of leaves (see make_pair()).
// ids1 and ids2: the leaf of each observation (rows) in each tree (columns), NA to leave a tree out. below_diagonal: only the
// pairs (i, j) with j < i. The lists over the trees end with the last tree that has both observations.
// [[Rcpp::export(rng = false)]]
Rcpp::List cpp_forest_pairs(SEXP forest_pointer, SEXP forest, Rcpp::IntegerMatrix ids1, Rcpp::IntegerMatrix ids2,
                            bool below_diagonal, bool verbose) {
  ForestModel& model = forest_behind(forest_pointer);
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
  SEXP names = nullptr;       // the names for which `places` holds, those of an element of raw
  std::vector<int> places;    // of the keys
  const auto values = [&](SEXP pair) -> const std::vector<double>& {
    std::vector<double>& values = values_of[pair];
    if (values.empty()) {
      const Rcpp::List list(pair);
      if (names == nullptr || Rf_getAttrib(pair, R_NamesSymbol) != names) {
        names = Rf_getAttrib(pair, R_NamesSymbol);
        places.clear();
        for (int k = 0; k < num_keys; k++) {
          places.push_back(static_cast<int>(list.findName(std::string(keys[k]))));
        }
      }
      for (int place : places) {
        values.push_back(Rcpp::as<double>(VECTOR_ELT(pair, place)));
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
