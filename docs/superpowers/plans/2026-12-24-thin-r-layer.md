# Thin R Layer Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Move YARF's statistical R code into the R-free C++ engine, leaving R to check arguments, convert data and shape results.

**Architecture:** New `yarf_*.{h,cpp}` files in `YARF/src`, one per responsibility, free of R. `rcpp_*.cpp` files convert between R and them.
R functions keep names, arguments and results. Golden files from commit 2ae9c1f prove that results stay the same.

**Tech Stack:** C++17, Eigen (RcppEigen), Rcpp, R, testthat 3; CMake and Catch2 3 for `cpp_tests/`.

**Spec:** `docs/superpowers/specs/2026-12-24-thin-r-layer-design.md`

## Global Constraints

- Work in `/home/kapelner/workspace/YARF-thin-r`, branch `thin-r-layer`. Stage files by name, never `git add -A`.
- No R or Rcpp in `YARF/src` outside `rcpp_*.cpp` and `RcppExports.cpp`. Every engine `.cpp` includes `yarf_forest.h` first (it sets `fp-contract`).
- Do not change `YARF/src/yarf_builder.cpp` or `YARF/inst/include/YARF.h`.
- `tests/testthat/fixtures/forests.rds` and `java_forests.rds` pass **unchanged**, on 1 and 3 cores.
- Results change only for the five bugs of the spec and the bootstrap rows. Each has a bullet in `YARF/NEWS.md` under the present version.
- R names, arguments, model components and roxygen docs stay. `demos/`, `test_scripts/` and `variants/` must still run.
- Errors are `std::runtime_error` or `std::invalid_argument`; long engine calls take a `const Poll&` and can be interrupted.
- C++17. No new R dependencies. `Bolstad2` is dropped in Task 6.
- Rows and columns are counted from 0 in the engine and from 1 in R; `rcpp_*.cpp` converts.

**Running tests.** Never install from the working tree. `TEST` below means: copy `YARF/` to `$TMPDIR`, `MAKEFLAGS=-j4 R CMD INSTALL` it into a private library there (ccache if
configured), then one `Rscript` per test file, at most 4 at once, with `NOT_CRAN=true`. Task 1 makes this `scripts/test.sh [filter]`.
After changing exports run `Rscript -e 'Rcpp::compileAttributes("YARF")'`.

## Review Focus

- New data with one row, or a factor with only one of the training levels: the same prediction as within a larger data set (Task 2).
- Factor levels or column names with spaces, `_` or UTF-8, and two columns that give the same dummy name: features stay apart, by position (Task 2).
- A class of `y` with no observations: a row and column of zeros in the confusion matrix, not an error (Task 4).
- Rows that are never out of bag (few trees): left out of every summary and counted in `num_oob_obs_missing` (Task 4).
- A cut or altered model file: an error, never a crash or a huge allocation (Task 8).

## Files

| File | Responsibility |
|---|---|
| `YARF/src/yarf_data.{h,cpp}` | columns to model matrix, matching of new data, imputation |
| `YARF/src/yarf_options.{h,cpp}` | defaults, seeds of trees, bootstrap samples |
| `YARF/src/yarf_oob.{h,cpp}` | out-of-bag summaries |
| `YARF/src/yarf_studies.{h,cpp}` | permutation test, ROC search, AUC, ranking of interactions |
| `YARF/src/yarf_custom_functions.{h,cpp}` | specs and source of custom functions |
| `YARF/src/yarf_model_file.{h,cpp}` | the model file |
| `YARF/src/rcpp_data.cpp`, `rcpp_studies.cpp`, `rcpp_model_file.cpp` | conversion to and from R |
| `YARF/src/yarf_forest.{h,cpp}` | gains `refit()` and `only_oob` for node ids |
| `YARF/configure`, `configure.win` | the header dependencies of the new objects |
| `cpp_tests/` | `CMakeLists.txt`, `test_*.cpp`, Catch2 copied from `../bartMachine/cpp_tests/third_party` |
| `scripts/test.sh`, `scripts/check_core_no_r.py` | test runner; the check that the engine has no R |

---

### Task 1: Safety net

**Files:** Create `scripts/test.sh`, `scripts/check_core_no_r.py`, `cpp_tests/CMakeLists.txt`, `cpp_tests/test_forest.cpp`,
`YARF/tests/testthat/fixtures/make_r_layer.R`, `fixtures/r_layer.rds`, `test-r-layer.R`.

**Interfaces:** Produces `scripts/test.sh [filter]`, `cmake -S cpp_tests -B <dir>`, and `r_layer.rds`, a named list of inputs and results of 2ae9c1f.

- [ ] **Step 1:** Write `make_r_layer.R`, run it against an install of 2ae9c1f. All models get `bootstrap_indices` and `seed`. It stores inputs and results of:
  - `pre_process_data()`: numeric, integer, logical, factor (with `NA`, an unused level, one level), ordered and character columns;
  - `pre_process_new_data()`, with its warnings: one row, an unseen level, a missing level, other column order;
  - `imputeMatrixByXbarjContinuousOrModalForBinary()`: tied modes, a column of only `NA`;
  - every component that `YARF_update_with_oob_results()` sets: regression, 2 and 3 classes, custom cost, `indices` (regression), rows never out of bag;
  - `first_order_interaction_investigator()` with both values of `only_non_self_interactions`; `prediction_nodes()`; `compute_raw_proximity_info()`;
  - `calcAUC(plot = FALSE)` on 3 curves, one with tied x; `custom_functions_source()` for 1 and for all 13 functions with shared code.
- [ ] **Step 2:** `test-r-layer.R` compares each with `expect_identical()` (the AUC with tolerance 1e-12). Run `scripts/test.sh r-layer`. Expected: PASS on unchanged code.
- [ ] **Step 3:** `cpp_tests` builds all `yarf_*.cpp` without R. `test_forest.cpp`: `TEST_CASE("the same seed gives the same forest on 1 and 4 threads")`,
  comparing `serialize()`. Eigen comes from `Rscript -e 'cat(system.file("include", package = "RcppEigen"))'`. Expected: `ctest` passes.
- [ ] **Step 4:** `check_core_no_r.py`, after `../bartMachine/scripts/check_core_no_rcpp.py`. Expected: exit 0; exit 1 when `#include <Rcpp.h>` is put in an engine file.
- [ ] **Step 5:** A CI job for `cpp_tests` and the check in `.github/workflows/R-CMD-check.yaml`. Commit: `test: golden results of the R layer and engine tests without R`.

### Task 2: Preprocessing and imputation

**Files:** Create `yarf_data.{h,cpp}`, `rcpp_data.cpp`, `cpp_tests/test_data.cpp`. Modify `YARF_data_preprocessing.R`, `YARF_builders.R`, `configure*`. Test: `test-r-layer.R`.

**Interfaces:** Produces, in `namespace yarf`:

```cpp
struct DataColumn {
  std::string name;
  std::vector<double> values;       // numbers; of a factor the level, 1, 2, ...; NaN: missing
  bool is_factor = false;
  std::vector<std::string> levels;  // of a factor
};
struct Feature { int column; int level; std::string name; };  // level 0: the column itself; 1, 2, ...: the dummy of a level
struct ModelMatrix { int n = 0; std::vector<double> x; std::vector<Feature> features; };
struct NewData { std::vector<double> x; std::vector<std::string> ignored; };  // ignored: dummies the training data do not have
std::vector<DataColumn> impute(const std::vector<DataColumn>& data);          // drops columns with no values
ModelMatrix model_matrix(const std::vector<DataColumn>& data, int n);
NewData match_new_data(const std::vector<DataColumn>& data, int n, const std::vector<DataColumn>& training,
                       const std::vector<Feature>& features);                 // columns by name, levels by their text
```

- [ ] **Step 1:** Catch2 tests: numeric columns come first, then dummies `<column>_<level>` in the order of the factors; a missing factor value is NaN in all its dummies; an
  unseen level is 0 in all and named in `ignored`; one row gives the same values as within 100; columns `a` (level `b_c`) and `a_b` (level `c`) stay two features;
  the mode is the first of tied levels. Run. Expected: does not compile.
- [ ] **Step 2:** Implement. Run `ctest`. Expected: PASS.
- [ ] **Step 3:** The R functions keep their names and results and call the engine. R makes the levels (`factor()`, so that sorting follows the locale as now), drops unused ones and sends ordered
  factors as their numbers. The dead loops that add missing columns go. Run `scripts/test.sh`. Expected: PASS.
- [ ] **Step 4:** Commit: `feat: preprocessing in the engine`.

### Task 3: Defaults and bootstrap samples

**Files:** Create `yarf_options.{h,cpp}`, `cpp_tests/test_options.cpp`. Modify `rcpp_yarf.cpp`, `YARF_builders.R`, `NEWS.md`. Test: `test-forest.R`.

**Interfaces:** Produces:

```cpp
constexpr int DEFAULT_NUM_TREES = 500, MAX_TREES = 10000;
int default_mtry(int p, bool is_a_regression);      // max(1, floor(p / 3)) or max(1, floor(sqrt(p)))
int default_nodesize(bool is_a_regression);         // 5 or 1
std::vector<std::int64_t> tree_seeds(std::int64_t seed, int num_trees);  // moved from cpp_tree_seeds, same numbers
Random sampling_rng(std::int64_t tree_seed);        // another stream than the one that grows the tree
std::vector<std::vector<int>> bootstrap(int n, int size, const std::vector<std::int64_t>& tree_seeds);
std::vector<std::vector<int>> stratified_bootstrap(const std::vector<int>& positives, const std::vector<int>& negatives, int num_positive,
                                                   int num_negative, const std::vector<std::int64_t>& tree_seeds);
```

- [ ] **Step 1:** Tests. Catch2: tree t has the same rows whatever `num_trees`; all rows are in range; the counts of 10 rows in 100,000 draws pass a chi-squared limit of 33.7.
  testthat, `"a seed fixes the whole forest"`: `expect_identical(fit(X_reg, y_reg, seed = 1)$bootstrap_indices, fit(X_reg, y_reg, seed = 1)$bootstrap_indices)`, the same for
  `all_trees()`, and different rows for `seed = 2`. Expected: FAIL.
- [ ] **Step 2:** Implement; `mod$bootstrap_indices` is filled from the engine, `n_max_per_tree` is `size`. Expected: PASS, with both forest fixtures unchanged.
- [ ] **Step 3:** NEWS: bug 1, and that models without `bootstrap_indices` change. Commit: `feat: bootstrap samples in the engine, fixed by the seed`.

### Task 4: Out-of-bag summaries and nodes

**Files:** Create `yarf_oob.{h,cpp}`, `cpp_tests/test_oob.cpp`. Modify `yarf_forest.{h,cpp}`, `rcpp_yarf.cpp`, `YARF_oob_and_validation.R`, `YARF_node_info.R`, `NEWS.md`. Test: `test-forest.R`.

**Interfaces:** Produces:

```cpp
struct OobSummary {
  int num_missing = 0;                 // rows without an out-of-bag prediction
  std::vector<double> y_hat;           // of the rows asked for; NaN: missing
  std::vector<double> residuals;       // regression
  double l1 = MISSING, l2 = MISSING, pseudo_rsq = MISSING, rmse = MISSING, mae = MISSING;
  std::vector<double> costs;           // custom cost
  double total_cost = MISSING, average_cost = MISSING, median_cost = MISSING;
  int num_classes = 0;
  std::vector<int> confusion;          // actual x predicted, column-major
  std::vector<double> model_errors, use_errors;  // not rounded: R rounds to 3 digits
  double misclassification = MISSING;
};
OobSummary oob_summary(ForestModel& model, int num_classes, const std::vector<int>* rows, int num_threads, const Poll& poll);
double oob_error(const OobSummary& s);          // custom: average_cost; regression: pseudo_rsq; else misclassification
bool larger_error_is_better(const OobSummary& s);  // only for pseudo_rsq
```

and `ForestModel::predict_node_ids(..., bool only_oob, ...)`: -1 also where a row is in the tree's sample.

- [ ] **Step 1:** Tests. Catch2: a class without observations gives zeros; rows never out of bag are only in `num_missing`. testthat: `YARF_update_with_oob_validation_results()` and the
  test version with `y_cls` give `length(y_oob)` 120 and 30, and a confusion matrix that sums to the rows with a prediction. Expected: FAIL (bug 4).
- [ ] **Step 2:** Implement. R sets the same components with the same names. The loops over trees in `prediction_nodes()` and `compute_raw_proximity_info()` use `only_oob`. Expected: `scripts/test.sh` passes.
- [ ] **Step 3:** NEWS: bug 4. Commit: `feat: out-of-bag summaries in the engine`.

### Task 5: Permutation test

**Files:** Create `yarf_studies.{h,cpp}`, `rcpp_studies.cpp`, `cpp_tests/test_studies.cpp`. Modify `yarf_forest.{h,cpp}`, `YARF_hypothesis_tests.R`, `NEWS.md`. Test: `test-studies.R` (new).

**Interfaces:** Consumes `tree_seeds()`, `oob_summary()`, `oob_error()`, `Feature`. Produces:

```cpp
struct Refit {                                                   // empty members: those of the model
  std::vector<double> X, y;
  std::vector<std::vector<int>> bootstrap_indices;
  std::vector<std::int64_t> tree_seeds;
};
std::unique_ptr<ForestModel> ForestModel::refit(const Refit& change, int num_threads, const Poll& poll) const;  // built; all hooks and settings kept
struct PermutationTest { double observed; std::vector<double> permuted; double p_value; };
PermutationTest permutation_test(ForestModel& model, int num_classes, const std::vector<int>& features,  // empty: permute y
                                 int num_permutations, std::int64_t seed, int num_threads,
                                 const std::function<void(int)>& on_step, const Poll& poll);
```

`p_value` = (1 + number of permuted errors at least as good as the observed one) / (1 + `num_permutations`).

- [ ] **Step 1:** testthat, y = 3a + noise, 30 trees, 19 permutations, `seed = 1`: covariate `"a"` and covariate `1` give equal p-values below 0.1; `"zzz"` and `9` are errors that name them;
  with `double oobCost(double y_hat, double y){ return std::abs(y_hat - y); }` p for `"a"` is below 0.1; a factor covariate permutes all its dummies together; the model's `aggregation_script`
  is used in refits; after `set.seed(1)` twice, the results are identical. Expected: FAIL (bugs 2, 3).
- [ ] **Step 2:** Implement. R maps covariates to features, draws the seed with `runif()`, prints the dots from `on_step` and plots. Expected: PASS.
- [ ] **Step 3:** `yarf_duplicate()` passes on the four arguments of bug 5; test that each is kept. NEWS: bugs 2, 3, 5. Commit: `feat: permutation test in the engine`.

### Task 6: ROC, AUC and interactions

**Files:** Modify `yarf_studies.{h,cpp}`, `rcpp_studies.cpp`, `YARF_ROC.R`, `YARF_queries.R`, `YARF_builders.R`, `DESCRIPTION`, `NAMESPACE`. Test: `test-studies.R`, `cpp_tests/test_studies.cpp`.

**Interfaces:** Consumes `ForestModel::refit()`, `stratified_bootstrap()`, `OobSummary::confusion`. Produces:

```cpp
enum class Metric { TPR, FNR, FPR, TNR, PPV, FDR, FOMR, NPV };
double metric(const std::vector<int>& confusion_2x2, Metric m);  // class 1 is the positive one
struct RocPoint { double x, y, p_pos; };
struct RocOptions { Metric x, y; double min_proportion, desired_interval, tolerance; bool fine_y; std::int64_t seed; };
std::vector<RocPoint> roc_search(const ForestModel& model, const RocOptions& options, int num_threads,
                                 const std::function<void(const std::vector<RocPoint>&)>& on_step, const Poll& poll);
double simpson_auc(std::vector<double> x, std::vector<double> y);
struct Interaction { int first, second, count; };
std::vector<Interaction> rank_interactions(const std::vector<int>& counts, int p, bool without_self);  // decreasing, ties in the order of the pairs
```

- [ ] **Step 1:** Tests. All 8 metrics on the confusion matrix (actual x predicted) 30, 10 / 5, 55. `YARFROC()` twice after `set.seed(1)` gives identical data frames with columns `fpr`, `tpr`, `p_pos`, ordered by the
  first; neighboring points differ by at most `desired_interval` or `tolerance`. AUC and interactions: the golden file. Expected: FAIL.
- [ ] **Step 2:** Implement the bisection as in `YARF_OOB_for_proportion_pos_class_recursive()`. `simpson_auc` repeats `Bolstad2::sintegral`: average y at tied x, interpolate linearly at 2m + 1 equally spaced
  points, m = max(256, length(x)), Simpson's rule. In R, split `YARF()` into a private `prepare_YARF()` (all but the building) and the building, so that `...` of `YARFROC()` is handled once.
  Samples are drawn for `num_trees` trees, not 10,000. Expected: PASS.
- [ ] **Step 3:** Remove `Bolstad2` from `DESCRIPTION` and `NAMESPACE`, and `R6` if nothing else uses it. Commit: `feat: ROC, AUC and interaction ranking in the engine`.

### Task 7: Source of custom functions

**Files:** Create `yarf_custom_functions.{h,cpp}`, `cpp_tests/test_custom_functions.cpp`. Modify `rcpp_yarf.cpp`, `YARF_custom_functions.R`. Test: the two `test-custom-functions*.R`, `test-r-layer.R`.

**Interfaces:** Produces:

```cpp
struct CustomFunctionSpec { const char *hook, *argument, *function, *parameters, *body; };  // body: any statements; every %s is the namespace
const std::vector<CustomFunctionSpec>& custom_function_specs();
struct CustomScript { std::string hook, code; };
void check_script(const std::string& code, const char* argument, const char* function);  // JavaScript, or the function is not there
std::string custom_functions_source(const std::vector<CustomScript>& scripts, const std::string& shared, const std::string& header_hash);
```

The result ends after the hooks; `rcpp_yarf.cpp` adds the exported function with the pointers, which is R's.

- [ ] **Step 1:** Catch2: two scripts with a helper of the same name are in different namespaces; `#include` lines are moved out, line numbers kept; a body with two statements and two `%s` is filled in; another
  `header_hash` gives another source; `function f(x) {` throws the message that is in R now. Expected: does not compile.
- [ ] **Step 2:** Implement with plain scanning, not `std::regex`, which overflows the stack on long input. R still reads files and their quoted includes, and compiles. The hash is `tools::md5sum()` of the installed
  `YARF.h`. The golden sources must match apart from the line of the hash. Expected: `scripts/test.sh` passes.
- [ ] **Step 3:** Commit: `feat: the engine writes the source of custom functions`.

### Task 8: Model file

**Files:** Create `yarf_model_file.{h,cpp}`, `rcpp_model_file.cpp`, `YARF/R/YARF_model_file.R`, `YARF/inst/model_file_format.md`, `cpp_tests/test_model_file.cpp`, `test-model-file.R`. Modify `_pkgdown.yml`, `NEWS.md`.

**Interfaces:** Consumes `DataColumn`, `CustomScript`, `ForestModel::serialize()`. Produces:

```cpp
struct ModelFile {
  std::vector<DataColumn> X, Xother;
  std::vector<double> y;
  std::vector<std::string> y_levels;  // empty: regression
  Settings settings;
  std::int64_t seed = 0;
  std::vector<std::int64_t> tree_seeds;
  std::vector<std::vector<int>> bootstrap_indices, other_indices;
  std::vector<CustomScript> scripts;
  std::string shared_scripts;
  std::map<std::string, std::string> r_options;  // arguments that only R needs, as text
  std::vector<unsigned char> trees;              // ForestModel::serialize(), not interpreted here
};
std::vector<unsigned char> write_model(const ModelFile& model);
ModelFile read_model(const unsigned char* bytes, std::size_t size);
```

R: `YARF_export(yarf_mod, file)` and `YARF_import(file, custom_functions = FALSE)`. The file starts with `YARFMOD1`; numbers are little-endian; a checksum (FNV-1a, 64 bits) ends it.

- [ ] **Step 1:** Tests. For regression, 3 classes, missing values and `other_indices`: the imported model gives identical `predict()`, `all_trees()` and `YARF_all_oob_results_matrix()`, in a new R process. A file with
  scripts and the default `custom_functions` is an error that names the argument and compiles nothing; with `TRUE`, predictions are identical. Every cut length, and one changed byte at each of 200
  places, gives an error. A length field larger than the rest of the file throws before anything is allocated. Expected: FAIL.
- [ ] **Step 2:** Implement and write the format down. Expected: PASS.
- [ ] **Step 3:** NEWS and docs of the two functions. Commit: `feat: a model file that holds the whole model`.

### Task 9: Together

- [ ] **Step 1:** Remove `YARFMissForest()`: `R/YARF_missForest_imputation.R`, its export, Rd file, test, `demos/demo_miss_forest.R`, and the mentions in `_pkgdown.yml`, `DESCRIPTION`,
  `codemeta.json`, the READMEs and the vignette. NEWS names the package missForest as the replacement. Then delete private R functions that nothing calls. `python3 scripts/check_core_no_r.py`. Expected: exit 0.
- [ ] **Step 2:** `cpp_tests` with `-fsanitize=address,undefined` and with `-fsanitize=thread`, in two build directories. Expected: no reports.
- [ ] **Step 3:** Run `demos/*.R` and `test_scripts/basic_tests.R` on both 2ae9c1f and now. Expected: no error that is new.
- [ ] **Step 4:** Time 500 trees on `MASS::Boston`, and `predict()` of 1 row, before and now, interleaved, 10 runs each. Expected: neither slower by more than 3%. Report the numbers.
- [ ] **Step 5:** `R CMD build` and `R CMD check --no-manual` in `$TMPDIR`. Expected: no error or warning that 2ae9c1f does not have.
- [ ] **Step 6:** Commit: `docs: the thin R layer`.

## Order

Task 1 comes first. Then 2, 3, 4, 5 and 6 in this order. Task 7 needs only Task 1; Task 8 needs 2 and 7. Task 9 is last.

## Decided by Adam afterwards

`use_prop_data` of `YARFROC()`, which had no effect, is now the size of the samples of the trees. The p-value of the permutation test is
(1 + count) / (1 + permutations), so it is never 0.
