// Writes and reads a file with all of a model, for every language
#ifndef YARF_MODEL_FILE_H
#define YARF_MODEL_FILE_H

#include "yarf_calibration.h"
#include "yarf_custom_functions.h"
#include "yarf_data.h"
#include "yarf_forest.h"

#include <map>

// The format is described in R/inst/model_file_format.md. Rows are counted from 0, levels and classes from 1.
namespace yarf {

struct ModelFile {
  // The training data. A column that is no factor but has levels is ordered: the trees split on the numbers of its levels.
  std::vector<DataColumn> X, Xother;
  std::vector<double> y;              // of a classification: the number of the class, 1, 2, ...
  std::vector<double> weights;        // of the observations; empty: none
  std::vector<double> class_weights;  // of each class; empty: none
  std::vector<std::string> y_levels;  // the classes; empty: a regression
  Settings settings;                  // but strata and clusters are in the next two
  std::vector<DataColumn> strata, clusters;  // one factor each, or none
  Calibration calibration;                   // of the probabilities of a classification, or of the predictions of a regression
  std::int64_t seed = 0;
  std::vector<std::int64_t> tree_seeds;
  std::vector<std::vector<int>> bootstrap_indices, other_indices;  // for each tree; other_indices may be empty
  std::vector<CustomScript> scripts;
  std::string shared_scripts;
  std::vector<std::string> output_names;         // of the numbers of a prediction; may be empty
  std::map<std::string, std::string> r_options;  // what only the R package needs
  std::vector<unsigned char> trees;              // of ForestModel::serialize()
  // Settings::honest, and block_length, circular_blocks and oob_gap, are the last parts of the file, and only there if they are used
};

// The checksum of the file: the hash FNV-1a (Fowler, Noll and Vo) with 64 bits. It finds damage, not changes made on purpose.
std::uint64_t fnv1a(const unsigned char* bytes, std::size_t size);

std::vector<unsigned char> write_model(const ModelFile& model);

// Throws std::runtime_error if it is no such file or damaged. What it returns is consistent, except that mtry can be larger than the number of
// features, always_try and feature_weights need not fit the features, and the hooks of `scripts` need not exist; `trees` are only checked by ForestModel::deserialize().
// Nothing here runs the code in `scripts`: compile it only if the file can be trusted.
ModelFile read_model(const unsigned char* bytes, std::size_t size);

}  // namespace yarf

#endif
