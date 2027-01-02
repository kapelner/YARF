// The interface to YARF for languages that can bind to C++: R, Python, Ruby, MATLAB, JavaScript. bindings/c/yarf.h has the same for those that can only call C.
//
// A function takes its arguments by name and returns named results (see yarf_value.hpp), so a language converts these once, and needs to know nothing else about them. The names, their meaning and the defaults are
// those of the R package, whose help pages explain them. All checks, defaults, warnings and messages are made here, and nowhere else. A language only
//   - gives the functions the names that are usual there, and its own types for models and results;
//   - reads its data frames as lists of columns, and formulas if it has them;
//   - draws what the functions for plots return.
//
// Errors are exceptions: std::invalid_argument for wrong arguments, whatever Caller::poll throws, and std::runtime_error for the rest. Eigen and the engine's own headers are not needed here.
#ifndef YARF_HPP
#define YARF_HPP

#include "yarf_value.hpp"

#include <cstdint>
#include <functional>
#include <map>
#include <memory>

#define YARF_VERSION "2.0.0"  // of the engine. That of R/DESCRIPTION: scripts/check_core_no_r.py compares them

namespace yarf {
namespace api {

// What the language does for the engine. All of it is called on the thread that called the function, and may throw to end it. What is empty is not done.
struct Caller {
  int num_threads = 1;
  std::function<void()> poll;                              // about every 0.1 seconds: throws if the user has interrupted
  std::function<void(const std::string& text)> print;      // text for the user, with its line ends. Only with the argument verbose, where there is one
  std::function<void(const std::string& text)> note;       // what is no warning but should not be between the printed results. Empty: print
  std::function<void(const std::string& text)> warn;       // a warning, once the arguments are known to be right
  std::function<void(const std::string& what, const Results& results)> on_step;  // what is known so far, of functions that take long
  std::function<double()> draw_seed;                       // a whole number from 0 to 2^31 - 1, if no seed is given. Empty: from the system

  // --- to compile custom functions in C++: see yarf_toolchain.h ---
  std::string compiler;               // a command that gets the paths of the source and of the library as its last arguments. "": the engine finds a compiler
  std::vector<std::string> depends;   // what the compiled files depend on besides the code
  std::vector<std::string> include_dirs;  // with YARF.h, first, and Eigen. Not needed for functions in JavaScript
  std::string cache_dir, temp_dir;    // "": those of the system
  std::function<void(const std::string& text)> show;  // the progress of the compiler
  bool animate = false;               // can a line be written again and again?
};

struct Core;  // what copies of a model share: the data, the trees and the custom functions

// A forest with its data. Copies are cheap, as they share the trees: what changes these (prune(), shrink(), the custom functions) changes all copies. The corrections of predictions, by calibrate() and
// threshold(), belong to one copy, and these functions return a new one.
class Model {
 public:
  Model() = default;  // no model: all functions throw
  explicit operator bool() const { return core_ != nullptr; }

  // --- making a model ---
  // X: a table; y: numbers, or a factor or texts for a classification; and all arguments of YARF(). With wait = false it returns when the threads have started.
  static Model fit(const Arguments& arguments, const Caller& caller);
  // Presets: YARFBAG(), whose trees try all features in each node, and YARFCART(), a single tree for all observations
  static Model fit_bag(const Arguments& arguments, const Caller& caller);
  static Model fit_tree(const Arguments& arguments, const Caller& caller);
  // the same without trees, for functions that build others. build() makes them
  static Model prepare(const Arguments& arguments, const Caller& caller);
  void build(const Caller& caller);
  // The arguments that make this model again, with other X or y if they are given, as yarf_duplicate() in R
  Model duplicate(const Arguments& changes, const Caller& caller) const;
  // num_trees, and with given samples bootstrap_indices and other_indices for the new trees
  Model add_trees(const Arguments& arguments, const Caller& caller) const;
  // X_new and y_new, remove (numbers of observations), weights_new, strata_new, clusters_new and Xother_new if the model has these, and stream_max_memory_cache: the model for the observations that are left and the new ones, as
  // fit() makes it. Models of several forests (yarf_models.hpp) cannot be updated
  Model update(const Arguments& arguments, const Caller& caller) const;
  Results update_counts() const;                            // how much of the old trees was looked at, and the bytes that are kept for the next update(). For tests
  static Model merge(const std::vector<Model>& models, const Caller& caller);

  // --- while it is built ---
  Results status() const;                                   // building, num_trees_completed, stopped, converged, out_of_time, pruned_by_hand, completion_time, error, gap, num_trees_needed
  Results progress(const Arguments& arguments, const Caller& caller) const;  // console_message: print it in words (`text`). And the time that is left
  void wait(const Caller& caller) const;                    // throws what went wrong
  void stop() const;
  void track_oob_costs(bool on) const;
  Results convergence(const Arguments& arguments, const Caller& caller) const;  // trail_pts. The errors after each tree, and the curves to draw
  // What users expect to know of a model once they have it: num_trees_completed, and the out-of-bag results if they are wanted. To be called after every function that returns a model or changes its trees, and after
  // wait(). calculate_oob_error: instead of what the model was fitted with. probabilities: of the classes too; by default after calibrate(), and if they were there before
  Results finish(const Arguments& arguments, const Caller& caller) const;

  // --- what is in it ---
  Results describe() const;                                 // the arguments as they are used, and what is known of the data. Not the data themselves
  Value data() const;                                       // the table of the features, after imputation
  Value features() const;                                   // their matrix, as the trees see it
  Value responses() const;
  Value bootstrap_indices(int num_trees = -1) const;        // a list with the rows of each tree; -1: of all
  Value other_indices() const;                              // NONE without any
  std::vector<std::string> feature_names() const;
  std::vector<int> feature_columns() const;                 // for each feature its column of the data, from 0
  bool samples_are_drawn() const;

  // --- predictions. new_data: a table with the columns of X, in any order ---
  Value predict(const Arguments& arguments, const Caller& caller) const;    // new_data, type, se, se_method, se_calibrate, interval, level, quantiles, extreme_from, extreme_penalty
  Value predict_if(const Arguments& arguments, const Caller& caller) const;  // new_data, predict_if_script, type
  Value predict_all_trees(const Arguments& arguments, const Caller& caller) const;  // new_data; without it the training data, out of bag
  Value node_ids(const Arguments& arguments, const Caller& caller) const;    // the same: which leaf
  // The matrix that the trees see. for_predictions: as predict() does it, with a warning about other columns, and without the rows with missing values if the model cannot use these
  Value new_features(const Value& new_data, const Caller& caller, bool for_predictions = false) const;

  // --- out of bag ---
  Results oob_results(const Arguments& arguments, const Caller& caller) const;  // indices, probabilities, oob_cost_calculation_script
  Results validation_rows(const Arguments& arguments) const;                    // validation_proportion. validation, test, and the titles of their results
  // The out-of-bag results of the rows for validation, printed, and of the others for the test. The second needs the n_validation that the first returned, and test_data_revealed if it was called before
  Results validation_results(const Arguments& arguments, const Caller& caller) const;  // validation_proportion, probabilities
  Results test_results(const Arguments& arguments, const Caller& caller) const;        // n_validation, probabilities, test_data_revealed
  Model calibrate(const Arguments& arguments, const Caller& caller) const;      // method
  Model threshold(const Arguments& arguments, const Caller& caller) const;      // threshold
  Results corrections() const;                                                  // calibration and threshold, for set_corrections() of a model that was saved, and the shares of the threshold
  void set_corrections(const Results& corrections);

  // --- changes of the trees, for all copies ---
  // After shrink() and prune(), a correction by calibrate() no longer fits. They return it fitted again, as `corrections` for set_corrections(). Other copies that were calibrated before refuse to predict.
  Results shrink(const Arguments& arguments, const Caller& caller) const;       // lambda
  Results prune(const Arguments& arguments, const Caller& caller) const;        // prune_if_script and trees_to_prune, or prune = "alpha" and alpha
  void set_custom_functions(const Arguments& scripts, const Caller& caller) const;  // by the names of their arguments; NONE removes one

  // --- studies ---
  Results importance(const Arguments& arguments, const Caller& caller) const;
  Results importance_test(const Arguments& arguments, const Caller& caller) const;
  Results interactions(const Arguments& arguments, const Caller& caller) const;
  Value prevalence(const Arguments& arguments, const Caller& caller) const;      // sets, class: for each set of columns the share of the paths that have all of them
  Results select(const Arguments& arguments, const Caller& caller) const;
  Results rules(const Arguments& arguments, const Caller& caller) const;
  Value predict_rules(const Results& rules, const Arguments& arguments, const Caller& caller) const;
  Value proximity(const Arguments& arguments, const Caller& caller) const;
  Value outliers(const Arguments& arguments, const Caller& caller) const;
  Results map(const Arguments& arguments, const Caller& caller) const;
  Value variable_counts(const Arguments& arguments) const;                      // type; proportions: the shares of all
  Results interaction_counts(const Arguments& arguments) const;

  // --- single trees and nodes. tree and node: numbers in the arguments' way of counting ---
  Results tree_sizes() const;
  Results tree_nodes(const Arguments& arguments) const;
  Results tree_samples(const Arguments& arguments) const;
  Results node_rows(const Arguments& arguments) const;
  Results compare_nodes(const Arguments& arguments) const;  // tree, node1, node2: what both have in common, as compute_raw_proximity_info() in R
  Results paths(const Arguments& arguments, const Caller& caller) const;

  // --- files ---
  // The whole model, for every language. for_language: texts that only this language needs, which import() returns
  std::vector<unsigned char> export_bytes(const std::map<std::string, std::string>& for_language = {}) const;
  // arguments: custom_functions, whether the code in the file may be run
  static Model import_bytes(const unsigned char* bytes, std::size_t size, const Arguments& arguments, const Caller& caller, std::map<std::string, std::string>* for_language = nullptr);

  std::string summary(const Results& oob_results) const;    // the text that print() shows

  Core& core() const;                                       // for the other files of the interface. Throws if there is no model

 private:
  friend struct ModelAccess;
  std::shared_ptr<Core> core_;
  std::shared_ptr<const struct Corrections> corrections_;
};

// How the engine was compiled, and which kernels this processor uses
Results build_info();
// the names of all arguments of Model::fit(), so that a language can compare them with its own
std::vector<std::string> argument_names();
// Marks code as JavaScript, or reads the file it names, for the arguments of custom functions: js() in R
std::string javascript(const std::string& code);
// The beginning that two texts have in common, as of two paths of Model::paths()
std::string shared_beginning(const std::string& first, const std::string& second);
// What print() shows of the results of Model::importance() etc. Arguments: num_rows and digits
std::string summary_of_importance(const Results& results, const Arguments& arguments);
std::string summary_of_interactions(const Results& results, const Arguments& arguments);
std::string summary_of_selection(const Results& results, const Arguments& arguments);
std::string summary_of_node(const Results& node);  // one row of Model::tree_nodes(), with `tree`
std::string summary_of_rules(const Results& results, const Arguments& arguments);
// for each custom function its argument and the name of the function in the code
Results custom_functions();
// Compiles custom functions without a model, so that models find them ready: scripts by the names of their arguments, shared_scripts, and compile = false for the results alone. key: the name of the file that is kept; source: what was compiled
Results compile_custom_functions(const Arguments& scripts, const Caller& caller);
// As in a new session: the files are used again, but not the functions in memory. For tests
void forget_custom_functions();

}  // namespace api
}  // namespace yarf

#endif
