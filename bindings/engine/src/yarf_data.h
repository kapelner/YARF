// From columns with names and types to the numeric matrix that the trees split on
#ifndef YARF_DATA_H
#define YARF_DATA_H

#include "yarf_forest.h"

// Every function that takes columns throws std::invalid_argument if one has another length than n or a value that is none of its levels.
namespace yarf {

struct DataColumn {
  std::string name;
  std::vector<double> values;       // numbers; of a factor the level, 1, 2, ...; NaN: missing
  bool is_factor = false;
  std::vector<std::string> levels;  // of a factor
  bool grouped = false;             // a factor whose levels are split in groups: one feature with their numbers, not a dummy for each
};

// A column of the matrix: a numeric column of the data (level 0), the dummy of a level (1, 2, ...) of a factor, or the numbers of its levels (GROUPED)
constexpr int GROUPED = -1;
struct Feature {
  int column = 0;  // of the data, from 0
  int level = 0;
  std::string name;
};

// for each of num_columns columns of the data the features that come from it. columns: the column of each feature
std::vector<std::vector<int>> feature_groups(const std::vector<int>& columns, int num_columns);

// A missing value of a factor is missing in all its dummies
struct ModelMatrix {
  int n = 0;
  std::vector<double> x;  // n x features.size(), column-major
  std::vector<Feature> features;
};

struct NewData {
  std::vector<double> x;             // n x the number of features, column-major
  std::vector<std::string> ignored;  // columns and dummies that the training data do not have
};

// Missing numbers become the mean of the column in `reference` (of its finite numbers if it has both -Inf and Inf, or 0 if there are none), missing levels its most frequent level (the first one of
// several). Columns with a missing value are left out if they have no value there. std::invalid_argument unless both have the same number of
// columns with the same types and levels.
std::vector<DataColumn> impute(const std::vector<DataColumn>& data, const std::vector<DataColumn>& reference);

// The numeric columns and the grouped factors, then for each other factor a dummy "<column>_<level>" for each of its levels
ModelMatrix model_matrix(const std::vector<DataColumn>& data, int n);

// The same features for new data. Columns are matched by name and levels by their text, so neither their order nor the levels
// that the new data have matter. A level that the training data do not have is 0 in all dummies, and has the number 0 in a grouped factor. Of the training data
// only the names, types and levels are used. Throws if a column of the training data is missing or has another type.
NewData match_new_data(const std::vector<DataColumn>& data, int n, const std::vector<DataColumn>& training,
                       const std::vector<Feature>& features);

}  // namespace yarf

#endif
