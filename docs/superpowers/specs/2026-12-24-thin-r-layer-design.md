# Moving YARF's R code into the C++ engine: design

Status: approved by Adam on 2026-12-24, except the two points under "Open".

## Intent

R becomes a thin layer: it checks arguments, converts data and shapes results. The statistics are in the C++ engine, as in bartMachine, so
that 13 language packages can later use the engine without writing this logic 13 times.

### Goals

- Preprocessing, imputation, defaults, bootstrap sampling, out-of-bag summaries, the permutation test, ROC and AUC, the ranking of
  interactions, the source of custom functions and the model file are C++ without R.
- The engine is tested without R (`cpp_tests/`, Catch2, as in bartMachine).
- `seed` alone fixes a forest. Now the bootstrap rows come from R's `sample()`, whatever the `seed`.
- A model file that holds all of a model, so that any language can read it.

### Non-goals

- The C and C++ interfaces, the binding contract and the 13 packages. Each is a later project.
- The hooks of `ROADMAP.md`. They come after this, or their session rebases.
- missForest: it stays in R as it is (see Open).

### Anti-goals

- A change of results that `NEWS.md` does not list. New arguments or names for existing functions.

## What stays in R

Argument checks and their messages, turning data frames into columns, S3 methods, printing, plots, the progress messages, reading script files,
compiling custom functions with `sourceCpp()`, `YARFBAG()` and `YARFCART()` (they only pass arguments on), the `lm()` of `model_fit_test()`,
and `YARFMissForest()`. The names of the components of a model do not change.

## Decisions

- **Random numbers.** The bootstrap of tree t uses its own stream, made from the seed of the tree. The stream that grows the tree is untouched,
  so forests with given `bootstrap_indices` are identical to today's and both fixtures pass unchanged. Without `seed`, the seed
  still comes from R, so `set.seed()` works.
- **Refits.** The permutation test and the ROC search refit inside the engine with all settings and custom functions of the model.
- **Custom functions.** The engine writes the source, R compiles it. The source holds a hash of `YARF.h`, so functions kept by
  `rcpp.cache.dir` are not reused with another memory layout. An adapter may have several statements and use its namespace several times.
- **Model file.** A container (`YARFMOD1`) with the original columns, the response, settings, seeds, indices, the text of custom functions and, as one
  section, the present bytes of the trees. `serialize = TRUE` and `saveRDS()` work as now. New exports: `YARF_export()` and `YARF_import()`.
  Importing a file never compiles the code in it unless `custom_functions = TRUE`, because that runs code.
- `yarf_builder.cpp` and `inst/include/YARF.h` are not changed: the hooks will change them.

## Bugs to fix, each in `NEWS.md`

All but the last were confirmed by running commit 2ae9c1f.

1. The same `seed` gives different bootstrap rows.
2. `cov_importance_test()` ignores covariates given by number and names that do not exist. With a `seed` it then reports p = 0.
   Numbers now mean columns of `X`; an unknown name or number is an error.
3. `cov_importance_test()` counts the wrong tail for regression with a custom out-of-bag cost: p = 0.95 for the feature that matters.
4. `YARF_update_with_oob_validation_results()` and the test version stop with an error for classification.
5. `yarf_duplicate()` drops `aggregation_script`, `fit_until_convergence`, `tolerance` and `no_missing_data_split_rule` (from the code).

## Approaches

1. **Move everything but the interface to R (chosen).** Most work now, none repeated later.
2. **Move only the preprocessing.** Quick, but tests, ROC and summaries would be written in every language.
3. **Bind the other languages to the engine as it is.** The same, and preprocessing 13 times too.

## Open (Adam)

- **Order.** This was approved to go before the roadmap hooks, but the session of the hooks was then told to start. One must wait.
- **missForest.** YARF does not need it, as its trees handle missing values. Keep it in R only (the plan's assumption) or deprecate it?
