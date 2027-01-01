// What the files of the interface share. Not for languages: they include yarf.hpp
#ifndef YARF_API_INTERNAL_HPP
#define YARF_API_INTERNAL_HPP

#include "yarf_forest.h"

#include "yarf.hpp"
#include "yarf_calibration.h"
#include "yarf_custom_functions.h"
#include "yarf_data.h"
#include "yarf_options.h"
#include "yarf_standard_errors.h"
#include "yarf_threshold.h"

#include <set>
#include <sstream>

namespace yarf {
namespace api {

constexpr double DEFAULT_MEMORY_CACHE = 2;  // stream_max_memory_cache, in gigabytes

// --- texts ---
inline void write_to(std::ostringstream&) {}
template <class First, class... Rest>
void write_to(std::ostringstream& out, const First& first, const Rest&... rest) {
  out << first;
  write_to(out, rest...);
}
template <class... Parts>
std::string concat(const Parts&... parts) {
  std::ostringstream out;
  out.imbue(std::locale::classic());
  out.precision(15);
  write_to(out, parts...);
  return out.str();
}
template <class... Parts>
[[noreturn]] void refuse(const Parts&... parts) {
  throw std::invalid_argument(concat(parts...));
}
std::string joined(const std::vector<std::string>& texts, const std::string& between = ", ");
std::string significant(double x, int digits);         // as signif() and paste() in R
std::string rounded(double x, int decimals);           // as round() and paste() in R
double round_half_even(double x, int decimals);        // as round() in R

// with so many significant digits, all with the same number of decimals, as format(trim = TRUE) in R
std::vector<std::string> format_numbers(const std::vector<double>& x, int digits);

inline void warn(const Caller& caller, const std::string& text) {
  if (caller.warn) {
    caller.warn(text);
  }
}
inline void print(const Caller& caller, const std::string& text) {
  if (caller.print) {
    caller.print(text);
  }
}
inline void note(const Caller& caller, const std::string& text) { caller.note ? caller.note(text) : print(caller, text + "\n"); }
inline Poll poll_of(const Caller& caller) {
  return caller.poll ? caller.poll : [] {};
}

// Reads arguments and checks their kinds. Each function reads all that it knows, and then calls finish(), which refuses the names that nobody has asked for.
class Reader {
 public:
  Reader(const Arguments& arguments, std::string function) : arguments_(arguments), function_(std::move(function)) {}

  bool given(const std::string& name) const { return find(name) != nullptr; }
  const Value* find(const std::string& name) const {  // nullptr: not given
    known_.insert(name);
    return arguments_.find(name);
  }
  bool flag(const std::string& name, bool usual) const;
  // a whole number of at least `lowest`; more than an int can hold are its largest value
  int count(const std::string& name, int usual, int lowest = 1, int highest = std::numeric_limits<int>::max()) const;
  double number(const std::string& name, double usual, double lowest = -std::numeric_limits<double>::infinity(), double highest = std::numeric_limits<double>::infinity(), bool finite = true) const;
  double above_0(const std::string& name, double usual) const;  // finite
  std::string text(const std::string& name, const std::string& usual) const;
  std::string choice(const std::string& name, const std::string& usual, const std::vector<std::string>& choices) const;
  std::vector<std::string> texts(const std::string& name) const;     // empty: not given
  std::vector<double> numbers(const std::string& name, double lowest = -std::numeric_limits<double>::infinity(), double highest = std::numeric_limits<double>::infinity(), bool finite = true) const;  // none missing
  std::vector<int> indices(const std::string& name, int num, const std::string& of_what) const;  // from 0, whatever the language counts from
  std::vector<std::vector<int>> lists_of_rows(const std::string& name, int num_lists, int n) const;
  std::int64_t seed(const std::string& name, std::int64_t usual) const;

  void also(const std::vector<std::string>& names) const { known_.insert(names.begin(), names.end()); }  // read by others
  void finish() const;
  int first_index() const { return arguments_.first_index; }
  const Arguments& arguments() const { return arguments_; }

 private:
  const Arguments& arguments_;
  std::string function_;
  mutable std::set<std::string> known_;
};

// --- models ---

struct Corrections {
  std::string calibration_method;  // "logistic" or "isotonic", for a regression "line"; "": none
  Calibration calibration;
  Value scores;                    // of the probabilities before and after, or the errors of a regression
  std::string aggregation;         // the custom function whose predictions a line was fitted to; "": the mean
  int num_prunings = 0;            // that of the forest, when the curves were fitted
  // "prevalence", or a number for each class; NONE: the trees vote
  Value threshold;
  // for finish()
  bool probabilities = false, tell = false, waited = false;  // waited: it is complete, though it was to be built in the background
};

struct Core {
  std::unique_ptr<ForestModel> forest;
  // the columns of X without their values; the features that the trees see; the column of each
  std::vector<DataColumn> columns;
  std::vector<Feature> features;
  std::vector<int> of_column;
  std::vector<DataColumn> other_columns;     // of Xother, with their values
  std::vector<std::string> y_levels;         // empty: a regression
  std::map<std::string, std::string> scripts;  // of each hook that has one
  std::string shared_scripts;
  std::vector<DataColumn> strata, clusters;  // one factor each, or none
  std::vector<std::vector<int>> bootstrap_indices, other_indices;  // as given, also for trees that may be added; empty: none were
  std::vector<std::int64_t> tree_seeds;
  std::int64_t seed = 0;
  std::vector<std::string> output_names;
  Value used;                                // the arguments as describe() returns them
  double started = 0;                        // in seconds since 1970
  int num_prunings = 0;                      // how often the trees were changed, by prune() and shrink(), so that a correction that was fitted before is noticed
  Value pruning, shrinkage;                  // of the last prune() with alpha and shrink(); NONE: not done

  bool is_a_regression() const { return y_levels.empty(); }
  int num_classes() const { return static_cast<int>(y_levels.size()); }
  bool has_script(const std::string& hook) const { return scripts.count(hook) > 0; }
  bool use_missing_data() const { return used.at("use_missing_data").as_flag(); }
  std::vector<std::string> column_names() const;
  const char* units() const { return clusters.empty() ? "observations" : "clusters"; }
};

// the lists of the trees that there are, of all that were given
inline std::vector<std::vector<int>> for_trees(std::vector<std::vector<int>> lists, std::size_t num_trees) {
  if (lists.size() > num_trees) {
    lists.resize(num_trees);
  }
  return lists;
}

struct ModelAccess {
  static Model make(std::shared_ptr<Core> core, Corrections corrections = Corrections()) {
    Model model;
    model.core_ = std::move(core);
    model.corrections_ = std::make_shared<const Corrections>(std::move(corrections));
    return model;
  }
  static const Corrections& corrections(const Model& model) {
    model.core();
    return *model.corrections_;
  }
  static std::shared_ptr<Core> share(const Model& model) { return model.core_; }
};

// Settings::row_numbers as an argument and in files, where the first observation has the number 1 in every language
Value value_of_row_numbers(const std::vector<int>& numbers);

// the names of all arguments of Model::fit()
const std::vector<std::string>& fit_arguments();

// a column of a table; `ordered_as_factor`: otherwise ordered factors are numbers. Texts become factors, with the levels in the order of their bytes
DataColumn column_of(const Value& values, const std::string& name, bool grouped = false, bool ordered_as_factor = false);
std::vector<DataColumn> columns_of(const Value& table, const std::string& name, bool grouped = false);
int num_rows(const Value& table);
Value value_of(const DataColumn& column);
void drop_unused_levels(DataColumn& column);
Value table_of(const std::vector<DataColumn>& columns);
Value only_rows(const Value& values, const std::vector<char>& kept);  // some rows of a table or a column. One with another number of rows stays as it is, for fit() to refuse it
// the training data back from the matrix that the trees see
std::vector<DataColumn> columns_with_values(const Core& core);

// Places among the names, for columns given by name or number. Throws with the name of the argument
std::vector<int> columns_called(const Value& columns, const std::vector<std::string>& names, const std::string& argument, int first_index);
std::vector<int> features_of_columns(const Core& core, const std::vector<int>& columns);

// the code of a script argument: itself, or that of the file it names. Checked, unless `as_it_is`
std::string read_script(const std::string& script, const std::string& argument, const char* function, bool as_it_is = false);
Hooks compile(const std::map<std::string, std::string>& scripts, const std::string& shared_scripts, const Caller& caller);
void set_scripts(Core& core, const std::map<std::string, std::string>& scripts, const Caller& caller);  // "": removes it

// --- observations in the order of time, see yarf_oob_gap.h ---
// which observations must stay together when the data are divided at random: 0, 1, ... for each; empty: each is on its own
std::vector<int> groups_that_stay(const Core& core);
bool has_gap(const Value& arguments);  // is there an 'oob_gap' in these arguments of YARF()?
void refuse_gap(const Core& core, const std::string& what);  // for what builds forests on a part of the observations

// What two nodes of a tree have in common. shared: the last node that the ways to both go through, which can be one of them
struct ComparedNodes {
  const Node* shared = nullptr;
  std::string location1, location2;
  std::string shared_location;  // the beginning that both have in common: "" for the root, unless it is a leaf
  int depth_diff1 = 0, depth_diff2 = 0;  // how much longer the location of each is
};
ComparedNodes compare(const Node& first, const Node& second);

std::vector<int> completed_trees(const Core& core);  // throws if there are none, or the forest is being built
void check_output_names(const Core& core);
double seconds_since_1970();
double draw_seed(const Caller& caller);

// --- corrections, as in YARF_threshold() and YARF_calibrate() ---
const Calibration& calibration_of(const Core& core, const Corrections& corrections);  // throws if the trees were changed since
const Calibration& line_of(const Core& core, const Corrections& corrections);  // of a regression, as calibration_of(); NONE for a classification
inline bool has_line(const Corrections& corrections) { return corrections.calibration.method == CalibrationMethod::LINE; }
std::vector<double> shares_of(Core& core, const Corrections& corrections, bool corrected);
ClassThreshold threshold_of(Core& core, const Corrections& corrections);
Corrections fit_corrections(Core& core, const std::string& method, Corrections corrections, const Caller& caller);
void check_probabilities(const Core& core, const Caller& caller);
void warn_of_votes(const Corrections& corrections, const std::string& what, const Caller& caller);  // of a threshold, or a line, that plays no role

Value limits_or_none(double low, double high);

void warn_of_standard_errors(const Core& core, const StandardErrors& errors, int num_rows, bool negative_is_0, const Caller& caller);

}  // namespace api
}  // namespace yarf

#endif
