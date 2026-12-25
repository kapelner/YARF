#ifndef YARF_MODEL_FILE_H
#define YARF_MODEL_FILE_H

#include "yarf_custom_functions.h"
#include "yarf_data.h"
#include "yarf_forest.h"

#include <map>

// A file with all of a model, for every language. The format is described in inst/model_file_format.md.
namespace yarf {

struct ModelFile {
  // The training data. A column that is no factor but has levels is ordered: the trees split on the numbers of its levels.
  std::vector<DataColumn> X, Xother;
  std::vector<double> y;              // of a classification: the number of the class, 1, 2, ...
  std::vector<double> weights;        // of the observations; empty: none
  std::vector<std::string> y_levels;  // the classes; empty: a regression
  Settings settings;
  std::int64_t seed = 0;
  std::vector<std::int64_t> tree_seeds;
  std::vector<std::vector<int>> bootstrap_indices, other_indices;  // for each tree; other_indices may be empty
  std::vector<CustomScript> scripts;
  std::string shared_scripts;
  std::vector<std::string> output_names;         // of the numbers of a prediction; may be empty
  std::map<std::string, std::string> r_options;  // what only the R package needs
  std::vector<unsigned char> trees;              // of ForestModel::serialize()
};

std::uint64_t fnv1a(const unsigned char* bytes, std::size_t size);

std::vector<unsigned char> write_model(const ModelFile& model);

// Throws std::runtime_error if it is no such file or damaged. What it returns is consistent, but `trees` are only checked by
// ForestModel::deserialize(). Nothing here runs the code in `scripts`: compile it only if the file can be trusted.
ModelFile read_model(const unsigned char* bytes, std::size_t size);

}  // namespace yarf

#endif
