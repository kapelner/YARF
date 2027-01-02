/* The C interface of YARF's engine, for every language that can call C. It is a layer over bindings/cpp (yarf.hpp, yarf_models.hpp, yarf_plots.hpp) and has the same functions, without any rules of its own.
 *
 * Arguments are set by name, and results are read by name. The names, their meaning and the defaults are those of the R package, whose help pages explain them; the comments here only list them. So a language converts
 * yarf_value to its own types and back once, for all functions, and new arguments need no new functions here.
 *
 *   yarf_value* X = yarf_list_new();
 *   yarf_list_add_numbers(X, "size", size, n);
 *   yarf_options* options = yarf_options_new();
 *   yarf_give_value(options, "X", X);
 *   yarf_set_numbers(options, "y", y, n);
 *   yarf_set_number(options, "mtry", 1);
 *   yarf_model* model = NULL;
 *   if (yarf_model_fit(options, NULL, &model) != YARF_OK) puts(yarf_last_error());
 *
 * Errors. Every function that can fail returns a yarf_status, and yarf_last_error() then says why. *out is then NULL. Functions that make something and return it give NULL instead. NULL where something is needed is
 * YARF_INVALID, never a crash. No C++ exception leaves the library.
 *
 * Memory. What a function writes to *out, or returns as something without const, is the caller's, who frees it with the yarf_..._free() of its type; these accept NULL. Pointers to const that are read out of a value belong to the
 * value, and are good until it is changed or freed. What is given to a function is copied, unless its name says "give".
 *
 * Texts are UTF-8 and end with a 0. Arrays with several dimensions are column-major: element (i, j) of a matrix with n rows is at i + n * j. A missing number is a NaN.
 *
 * Threads. Several threads may use different objects at once, and may read the same one. A model, with all its copies, may be used by one thread at a time, except for yarf_model_status(), yarf_model_progress() and yarf_model_stop(). */
#ifndef YARF_C_H
#define YARF_C_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#if defined(_WIN32) && defined(YARF_BUILD_SHARED)
#define YARF_API __declspec(dllexport)
#elif defined(__GNUC__)
#define YARF_API __attribute__((visibility("default")))
#else
#define YARF_API
#endif

typedef int32_t yarf_status;
enum {
  YARF_OK = 0,
  YARF_INVALID = 1,     /* an argument is wrong, or arguments do not go together */
  YARF_FAILED = 2,      /* something else went wrong, such as a custom function or a lack of memory */
  YARF_INTERRUPTED = 3  /* a function of the caller asked to stop, or the flag of yarf_caller_set_stop() was raised */
};

/* Why the last function that failed on this thread did. Never NULL; good until the next function fails on this thread. (A language that moves its tasks between threads must keep the task on its thread between the two calls.) */
YARF_API const char* yarf_last_error(void);

/* ---- Values: arguments and results ---------------------------------------------------------------------------------------------- */

typedef struct yarf_value yarf_value;

typedef int32_t yarf_kind;
enum {
  YARF_NONE = 0,   /* nothing: an argument that is not given, or a result that does not exist */
  YARF_FLAG = 1,   /* 0 or 1 */
  YARF_NUMBER = 2,
  YARF_WHOLE = 3,  /* numbers without a fraction, for languages that have integers */
  YARF_INDEX = 4,  /* of rows, columns, trees or classes, from 0. A language that counts from 1 adds 1 to those in results. In arguments, all numbers count from yarf_set_first_index() */
  YARF_TEXT = 5,
  YARF_LIST = 6,   /* of values. A table is a list with a column for each element */
  YARF_FACTOR = 7  /* the numbers are the places of the values among the levels, from 0 */
};

/* They return NULL without memory or for wrong arguments. The arrays have n elements; NULL is right for n = 0. */
YARF_API yarf_value* yarf_value_new_none(void);
YARF_API yarf_value* yarf_value_new_flags(const int32_t* flags, size_t n); /* negative: missing */
YARF_API yarf_value* yarf_value_new_numbers(const double* numbers, size_t n);
YARF_API yarf_value* yarf_value_new_whole(const double* numbers, size_t n);
YARF_API yarf_value* yarf_value_new_index(const int32_t* numbers, size_t n);
YARF_API yarf_value* yarf_value_new_texts(const char* const* texts, size_t n);
/* codes: from 0, negative: missing. ordered: 1 if the levels have an order */
YARF_API yarf_value* yarf_value_new_factor(const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered);
YARF_API yarf_value* yarf_list_new(void);
YARF_API yarf_value* yarf_value_copy(const yarf_value* value);
YARF_API void yarf_value_free(yarf_value* value);

/* Names of the elements: as many as there are */
YARF_API yarf_status yarf_value_set_names(yarf_value* value, const char* const* names, size_t n);
YARF_API yarf_status yarf_value_set_dim(yarf_value* value, const int32_t* dim, size_t num_dims);
/* The names along dimension d (from 0) of a value that has dimensions, one for each place */
YARF_API yarf_status yarf_value_set_dim_names(yarf_value* value, size_t d, const char* const* names, size_t n);

/* A new element at the end of a list. name: NULL or "" for none. yarf_list_give() takes the value, which is freed with the list, or at once if the function fails. The others copy the numbers and texts once. */
YARF_API yarf_status yarf_list_add(yarf_value* list, const char* name, const yarf_value* value);
YARF_API yarf_status yarf_list_give(yarf_value* list, const char* name, yarf_value* value);
YARF_API yarf_status yarf_list_add_numbers(yarf_value* list, const char* name, const double* numbers, size_t n);
YARF_API yarf_status yarf_list_add_texts(yarf_value* list, const char* name, const char* const* texts, size_t n);
YARF_API yarf_status yarf_list_add_factor(yarf_value* list, const char* name, const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered);

/* Reading. All accept NULL as YARF_NONE. */
YARF_API yarf_kind yarf_value_kind(const yarf_value* value);
YARF_API size_t yarf_value_size(const yarf_value* value);             /* the number of elements */
YARF_API const double* yarf_value_numbers(const yarf_value* value);   /* of flags, numbers, whole numbers, indices, and the codes of factors; NULL for others, and may be NULL if there are no elements */
YARF_API const char* yarf_value_text(const yarf_value* value, size_t i); /* element i of texts; NULL: there is none */
YARF_API size_t yarf_value_num_levels(const yarf_value* value);       /* of a factor */
YARF_API const char* yarf_value_level(const yarf_value* value, size_t i);
YARF_API int32_t yarf_value_is_ordered(const yarf_value* value);
YARF_API int32_t yarf_value_has_names(const yarf_value* value);
YARF_API const char* yarf_value_name(const yarf_value* value, size_t i); /* of element i, "" if it has none; NULL: there is no such element */
YARF_API size_t yarf_value_num_dims(const yarf_value* value);         /* 0: a vector, or a list */
YARF_API int32_t yarf_value_dim(const yarf_value* value, size_t k);   /* the length of dimension k, -1: there is none */
/* The name of place i along dimension k; NULL: it has none */
YARF_API const char* yarf_value_dim_name(const yarf_value* value, size_t k, size_t i);
/* The elements of a list, by place and by name; NULL: there is none */
YARF_API const yarf_value* yarf_value_item(const yarf_value* list, size_t i);
YARF_API const yarf_value* yarf_value_find(const yarf_value* list, const char* name);
YARF_API int32_t yarf_value_equal(const yarf_value* a, const yarf_value* b); /* NaN is equal to NaN */

/* ---- Options: the arguments of a function by name -------------------------------------------------------------------------------- */

/* An argument that is not set, or is set to none, has its default, which only the engine knows. Whether a name exists and a value is right is checked by the function that gets the options: YARF_INVALID, with the name in
 * yarf_last_error(). Setting a name again replaces its value. The same options can be used for several calls. */
typedef struct yarf_options yarf_options;
YARF_API yarf_options* yarf_options_new(void); /* NULL: out of memory */
YARF_API yarf_options* yarf_options_copy(const yarf_options* options);
YARF_API void yarf_options_free(yarf_options* options);

YARF_API yarf_status yarf_set_none(yarf_options* options, const char* name);
YARF_API yarf_status yarf_set_flag(yarf_options* options, const char* name, int32_t flag);
YARF_API yarf_status yarf_set_number(yarf_options* options, const char* name, double number);
YARF_API yarf_status yarf_set_whole(yarf_options* options, const char* name, int64_t number);
YARF_API yarf_status yarf_set_text(yarf_options* options, const char* name, const char* text);
YARF_API yarf_status yarf_set_numbers(yarf_options* options, const char* name, const double* numbers, size_t n);
YARF_API yarf_status yarf_set_texts(yarf_options* options, const char* name, const char* const* texts, size_t n);
YARF_API yarf_status yarf_set_factor(yarf_options* options, const char* name, const int32_t* codes, size_t n, const char* const* levels, size_t num_levels, int32_t ordered);
YARF_API yarf_status yarf_set_value(yarf_options* options, const char* name, const yarf_value* value);
/* The same without a copy: the options take the value, which is freed with them, or at once if the function fails */
YARF_API yarf_status yarf_give_value(yarf_options* options, const char* name, yarf_value* value);
YARF_API int32_t yarf_is_set(const yarf_options* options, const char* name); /* to something but none */
/* The number that the language gives to the first row, column and tree: 0 (the default), or 1. It is for the numbers in these options, and in the texts of errors. Indices in results always count from 0. */
YARF_API yarf_status yarf_set_first_index(yarf_options* options, int32_t first_index);

/* ---- The caller: what the language does for the engine ----------------------------------------------------------------------------- */

/* A flag that any thread may raise to end the calls whose caller has it, for languages in which C cannot call back safely. It stays raised until yarf_stop_reset(). Free it after the callers that have it. */
typedef struct yarf_stop yarf_stop;
YARF_API yarf_stop* yarf_stop_new(void); /* NULL: out of memory */
YARF_API void yarf_stop_free(yarf_stop* stop);
YARF_API void yarf_stop_request(yarf_stop* stop);
YARF_API void yarf_stop_reset(yarf_stop* stop);

/* All functions of the caller run on the thread that has called the engine. They return 0 to go on and anything else to end the call with YARF_INTERRUPTED. They must return: no exception or jump may leave them. The texts and values
 * that they get are good until they return. */
typedef int (*yarf_poll_function)(void* user);                       /* about every 0.1 seconds */
typedef int (*yarf_text_function)(const char* text, void* user);
typedef int (*yarf_step_function)(const char* what, const yarf_value* results, void* user);
typedef int (*yarf_seed_function)(double* seed, void* user);         /* sets a whole number from 0 to 2^31 - 1 */

/* Wherever a function takes a caller, NULL is one with the defaults: one thread, and nothing is shown. The same caller can be used for many calls, one at a time. */
typedef struct yarf_caller yarf_caller;
YARF_API yarf_caller* yarf_caller_new(void); /* NULL: out of memory */
YARF_API void yarf_caller_free(yarf_caller* caller);
YARF_API yarf_status yarf_caller_set_num_threads(yarf_caller* caller, int32_t num_threads); /* at least 1 */
/* A function of NULL is none */
YARF_API yarf_status yarf_caller_set_poll(yarf_caller* caller, yarf_poll_function poll, void* user);
YARF_API yarf_status yarf_caller_set_stop(yarf_caller* caller, const yarf_stop* stop); /* besides the function; NULL: none */
YARF_API yarf_status yarf_caller_set_print(yarf_caller* caller, yarf_text_function print, void* user); /* text for the user, with its line ends */
YARF_API yarf_status yarf_caller_set_note(yarf_caller* caller, yarf_text_function note, void* user); /* what is no warning but should not be between the printed results. Without it: as print */
YARF_API yarf_status yarf_caller_set_warn(yarf_caller* caller, yarf_text_function warn, void* user);
YARF_API yarf_status yarf_caller_set_on_step(yarf_caller* caller, yarf_step_function on_step, void* user); /* what is known so far, of functions that take long */
YARF_API yarf_status yarf_caller_set_draw_seed(yarf_caller* caller, yarf_seed_function draw_seed, void* user); /* if no seed is given; without it from the system */
/* To compile custom functions in C++. Those in JavaScript need nothing of it. compiler: a command that gets the paths of the source and of the library as its last arguments; NULL: the engine finds a compiler.
 * depends: what the compiled files depend on besides the code. include_dirs: first the one with YARF.h, and that of Eigen. Directories that are NULL are those of the system. */
YARF_API yarf_status yarf_caller_set_compiler(yarf_caller* caller, const char* compiler);
YARF_API yarf_status yarf_caller_set_depends(yarf_caller* caller, const char* const* depends, size_t n);
YARF_API yarf_status yarf_caller_set_include_dirs(yarf_caller* caller, const char* const* include_dirs, size_t n);
YARF_API yarf_status yarf_caller_set_cache_dir(yarf_caller* caller, const char* cache_dir);
YARF_API yarf_status yarf_caller_set_temp_dir(yarf_caller* caller, const char* temp_dir);
YARF_API yarf_status yarf_caller_set_show(yarf_caller* caller, yarf_text_function show, int32_t animate, void* user); /* the progress of the compiler. animate: 1 if a line can be written again and again */

/* ---- Models ------------------------------------------------------------------------------------------------------------------- */

/* A forest with its data. Copies share the trees, so what changes these (yarf_model_prune(), yarf_model_shrink(), yarf_model_set_custom_functions()) changes all copies. Calibration and threshold belong to one copy. */
typedef struct yarf_model yarf_model;

/* X (a table), y (numbers, or a factor for a classification), and all other arguments of YARF(). With wait = 0 it returns when the threads have started. */
/* fit_bag: YARFBAG(), whose trees try all features in each node. fit_tree: YARFCART(), a single tree for all observations */
YARF_API yarf_status yarf_model_fit_bag(const yarf_options* options, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_fit_tree(const yarf_options* options, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_fit(const yarf_options* options, const yarf_caller* caller, yarf_model** out);
/* The same without trees, which yarf_model_build() makes */
YARF_API yarf_status yarf_model_prepare(const yarf_options* options, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_build(yarf_model* model, const yarf_caller* caller);
/* A model with the same arguments, but for X or y if they are set */
YARF_API yarf_status yarf_model_duplicate(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out);
/* num_trees, bootstrap_indices, other_indices */
YARF_API yarf_status yarf_model_add_trees(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out);
/* X_new, y_new, remove and the like: see Model::update() in yarf.hpp */
YARF_API yarf_status yarf_model_update(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_merge(const yarf_model* const* models, size_t num_models, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_copy(const yarf_model* model, yarf_model** out);
/* The trees and data go with the last copy. If they are being built, the threads are stopped. */
YARF_API void yarf_model_free(yarf_model* model);

/* While it is built */
/* building, num_trees_completed, stopped, converged, out_of_time, pruned_by_hand, completion_time, error, gap, num_trees_needed */
YARF_API yarf_status yarf_model_status(const yarf_model* model, yarf_value** out);
/* console_message: print it in words (text). And the time that is left */
YARF_API yarf_status yarf_model_progress(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* What users expect to know of a model once they have it: num_trees_completed, and the out-of-bag results if they are wanted. To be called after every function that gives a model or changes its trees, and after
 * yarf_model_wait(). Options: calculate_oob_error and probabilities, instead of what the model knows itself */
YARF_API yarf_status yarf_model_finish(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_model_wait(const yarf_model* model, const yarf_caller* caller); /* fails if the building did */
YARF_API yarf_status yarf_model_stop(const yarf_model* model); /* returns at once */
YARF_API yarf_status yarf_model_track_oob_costs(const yarf_model* model, int32_t on);
/* trail_pts. The errors after each tree, and the curves to draw */
YARF_API yarf_status yarf_model_convergence(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);

/* What is in it */
/* the arguments as they are used, and what is known of the data */
YARF_API yarf_status yarf_model_describe(const yarf_model* model, yarf_value** out);
/* the table of the features, after imputation */
YARF_API yarf_status yarf_model_data(const yarf_model* model, yarf_value** out);
/* their matrix, as the trees see it */
YARF_API yarf_status yarf_model_features(const yarf_model* model, yarf_value** out);
YARF_API yarf_status yarf_model_responses(const yarf_model* model, yarf_value** out);
/* texts */
YARF_API yarf_status yarf_model_feature_names(const yarf_model* model, yarf_value** out);
/* for each feature its column of the data */
YARF_API yarf_status yarf_model_feature_columns(const yarf_model* model, yarf_value** out);
YARF_API yarf_status yarf_model_bootstrap_indices(const yarf_model* model, int32_t num_trees, yarf_value** out); /* a list with the rows of each tree. num_trees: only of the first ones; -1: of all */
YARF_API yarf_status yarf_model_other_indices(const yarf_model* model, yarf_value** out); /* YARF_NONE without any */
YARF_API yarf_status yarf_model_samples_are_drawn(const yarf_model* model, int32_t* out);

/* Predictions. new_data: a table with the columns of X, in any order */
/* new_data, type, se, se_method, se_calibrate, interval, level, quantiles, extreme_from, extreme_penalty */
YARF_API yarf_status yarf_model_predict(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* new_data, predict_if_script, type */
YARF_API yarf_status yarf_model_predict_if(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* new_data; without it the training data, out of bag */
YARF_API yarf_status yarf_model_predict_all_trees(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* the same: which leaf */
YARF_API yarf_status yarf_model_node_ids(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_model_new_features(const yarf_model* model, const yarf_value* new_data, const yarf_caller* caller, yarf_value** out); /* the matrix that the trees see */

/* Out of bag */
/* indices, probabilities, oob_cost_calculation_script */
YARF_API yarf_status yarf_model_oob_results(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* The out-of-bag results of the rows for validation (validation_proportion, probabilities) and of the others, for the test (n_validation from the first ones, probabilities, test_data_revealed), printed */
YARF_API yarf_status yarf_model_validation_results(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_model_test_results(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* validation_proportion. The rows for validation and for the test */
YARF_API yarf_status yarf_model_validation_rows(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* These two give a new copy of the model, with another way to its predictions. method; threshold */
YARF_API yarf_status yarf_model_calibrate(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_threshold(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_model** out);
YARF_API yarf_status yarf_model_corrections(const yarf_model* model, yarf_value** out); /* what these have set */
YARF_API yarf_status yarf_model_set_corrections(yarf_model* model, const yarf_value* corrections);

/* Changes of the trees, for all copies */
/* lambda */
YARF_API yarf_status yarf_model_shrink(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* prune_if_script and trees_to_prune, or prune = "alpha" and alpha */
YARF_API yarf_status yarf_model_prune(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* The code by the names of the arguments, such as aggregation_script; none removes one */
YARF_API yarf_status yarf_model_set_custom_functions(const yarf_model* model, const yarf_options* scripts, const yarf_caller* caller);

/* Studies, with the arguments of the R function that is named */
/* YARF_importance() */
YARF_API yarf_status yarf_model_importance(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* cov_importance_test() */
YARF_API yarf_status yarf_model_importance_test(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* YARF_interactions() */
YARF_API yarf_status yarf_model_interactions(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* YARF_select() */
/* sets, class: for each set of columns the share of the paths that have all of them */
YARF_API yarf_status yarf_model_prevalence(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_model_select(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* YARF_rules() */
YARF_API yarf_status yarf_model_rules(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* YARF_proximity() */
YARF_API yarf_status yarf_model_proximity(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* YARF_outliers() */
YARF_API yarf_status yarf_model_outliers(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* YARF_map() */
YARF_API yarf_status yarf_model_map(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* query_variable_counts() */
YARF_API yarf_status yarf_model_variable_counts(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* first_order_interaction_investigator() */
YARF_API yarf_status yarf_model_interaction_counts(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* rules: what yarf_model_rules() gave. new_data, type */
YARF_API yarf_status yarf_model_predict_rules(const yarf_model* model, const yarf_value* rules, const yarf_options* options, const yarf_caller* caller, yarf_value** out);

/* Single trees and nodes. The numbers of trees count from yarf_set_first_index() */
/* for each tree the numbers of nodes and leaves, and the depth */
YARF_API yarf_status yarf_model_tree_sizes(const yarf_model* model, yarf_value** out);
/* tree */
YARF_API yarf_status yarf_model_tree_nodes(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* tree */
YARF_API yarf_status yarf_model_tree_samples(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* tree, node */
YARF_API yarf_status yarf_model_node_rows(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* tree, node1, node2: what both nodes have in common */
YARF_API yarf_status yarf_model_compare_nodes(const yarf_model* model, const yarf_options* options, yarf_value** out);
/* new_data */
YARF_API yarf_status yarf_model_paths(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);

/* Files. They hold the whole model, and are the same for all languages. for_language: a list of single texts with names that only this language needs, which come back when the model is read; or NULL. */
/* The bytes are the caller's, to be freed with yarf_bytes_free() */
YARF_API yarf_status yarf_model_export(const yarf_model* model, const yarf_value* for_language, unsigned char** bytes, size_t* size);
YARF_API void yarf_bytes_free(unsigned char* bytes);
YARF_API yarf_status yarf_model_export_file(const yarf_model* model, const yarf_value* for_language, const char* path); /* path: as for fopen() */
/* custom_functions: may the code in the file be run? Only for files that can be trusted. for_language: may be NULL */
YARF_API yarf_status yarf_model_import(const unsigned char* bytes, size_t size, const yarf_options* options, const yarf_caller* caller, yarf_model** out, yarf_value** for_language);
YARF_API yarf_status yarf_model_import_file(const char* path, const yarf_options* options, const yarf_caller* caller, yarf_model** out, yarf_value** for_language);

/* One text: what the language shows for the model. oob_results: of yarf_model_oob_results(), or NULL */
YARF_API yarf_status yarf_model_summary(const yarf_model* model, const yarf_value* oob_results, yarf_value** out);

/* ---- Models of several forests -------------------------------------------------------------------------------------------------- */

/* For each kind: yarf_..._results() has all but the forests, and yarf_..._assemble() makes the model of both again, such as after both were saved. The forests that are given out are copies, which share their trees. */

/* YARF_boost_once(): second (a list of arguments that differ for the second forest), oob_folds, and the arguments of YARF() */
typedef struct yarf_boosted yarf_boosted;
YARF_API yarf_status yarf_boosted_fit(const yarf_options* options, const yarf_caller* caller, yarf_boosted** out);
YARF_API yarf_status yarf_boosted_assemble(const yarf_model* first, const yarf_model* second, const yarf_value* results, yarf_boosted** out);
YARF_API void yarf_boosted_free(yarf_boosted* model);
/* new_data, type, se, interval, level */
YARF_API yarf_status yarf_boosted_predict(const yarf_boosted* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* the honest errors; an empty list without them */
YARF_API yarf_status yarf_boosted_results(const yarf_boosted* model, yarf_value** out);
/* one text */
YARF_API yarf_status yarf_boosted_summary(const yarf_boosted* model, yarf_value** out);
YARF_API yarf_status yarf_boosted_first(const yarf_boosted* model, yarf_model** out);
YARF_API yarf_status yarf_boosted_second(const yarf_boosted* model, yarf_model** out);

/* YARF_offset(): penalty, penalty_trees, and the arguments of YARF() */
typedef struct yarf_offset yarf_offset;
YARF_API yarf_status yarf_offset_fit(const yarf_options* options, const yarf_caller* caller, yarf_offset** out);
YARF_API yarf_status yarf_offset_assemble(const yarf_model* forest, const yarf_value* results, yarf_offset** out);
YARF_API void yarf_offset_free(yarf_offset* model);
/* new_data, type, interval, level */
YARF_API yarf_status yarf_offset_predict(const yarf_offset* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_offset_results(const yarf_offset* model, yarf_value** out);
/* one text */
YARF_API yarf_status yarf_offset_summary(const yarf_offset* model, yarf_value** out);
YARF_API yarf_status yarf_offset_forest(const yarf_offset* model, yarf_model** out);

/* YARF_ordinal(): a regression forest for the scores of ordered classes, whose predictions are cut into classes. y: an ordered factor; scores, classes, measure, folds, and the arguments of YARF() */
typedef struct yarf_ordinal yarf_ordinal;
YARF_API yarf_status yarf_ordinal_fit(const yarf_options* options, const yarf_caller* caller, yarf_ordinal** out);
YARF_API yarf_status yarf_ordinal_assemble(const yarf_model* forest, const yarf_value* results, yarf_ordinal** out);
YARF_API void yarf_ordinal_free(yarf_ordinal* model);
/* new_data, type */
YARF_API yarf_status yarf_ordinal_predict(const yarf_ordinal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_ordinal_results(const yarf_ordinal* model, yarf_value** out);
YARF_API yarf_status yarf_ordinal_summary(const yarf_ordinal* model, yarf_value** out); /* one text */
YARF_API yarf_status yarf_ordinal_forest(const yarf_ordinal* model, yarf_model** out);

/* YARF_local_linear(): a ridge regression at each new observation, with the weights of a forest. Options: features, stepwise, penalty */
typedef struct yarf_local_linear yarf_local_linear;
YARF_API yarf_status yarf_local_linear_fit(const yarf_model* forest, const yarf_options* options, const yarf_caller* caller, yarf_local_linear** out);
YARF_API yarf_status yarf_local_linear_assemble(const yarf_model* forest, const yarf_value* results, yarf_local_linear** out);
YARF_API void yarf_local_linear_free(yarf_local_linear* model);
/* new_data, type, interval, level */
YARF_API yarf_status yarf_local_linear_predict(const yarf_local_linear* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_local_linear_results(const yarf_local_linear* model, yarf_value** out);
YARF_API yarf_status yarf_local_linear_summary(const yarf_local_linear* model, yarf_value** out); /* one text */
YARF_API yarf_status yarf_local_linear_forest(const yarf_local_linear* model, yarf_model** out);

/* YARF_isolation(): outliers without a response. Options: X, num_trees, sample_size, max_depth, seed, verbose, and those of YARF() that have a meaning without a response */
typedef struct yarf_isolation yarf_isolation;
YARF_API yarf_status yarf_isolation_fit(const yarf_options* options, const yarf_caller* caller, yarf_isolation** out);
YARF_API yarf_status yarf_isolation_assemble(const yarf_model* forest, const yarf_value* results, yarf_isolation** out);
YARF_API void yarf_isolation_free(yarf_isolation* model);
/* new_data, type */
YARF_API yarf_status yarf_isolation_predict(const yarf_isolation* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_isolation_results(const yarf_isolation* model, yarf_value** out);
/* num: how many of the highest scores. One text */
YARF_API yarf_status yarf_isolation_summary(const yarf_isolation* model, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_isolation_forest(const yarf_isolation* model, yarf_model** out); /* its predictions mean nothing */

/* YARF_causal(): treatment, y_hat, propensity, outcome_forest and propensity_forest (lists of arguments of YARF() for the first two forests), and the arguments of YARF() */
typedef struct yarf_causal yarf_causal;
YARF_API yarf_status yarf_causal_fit(const yarf_options* options, const yarf_caller* caller, yarf_causal** out);
YARF_API yarf_status yarf_causal_assemble(const yarf_model* forest, const yarf_value* results, yarf_causal** out);
YARF_API void yarf_causal_free(yarf_causal* model);
/* new_data, se, se_calibrate. With se, a list with fit and se.fit */
YARF_API yarf_status yarf_causal_predict(const yarf_causal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* target ("all", "treated", "control" or "overlap"), level: estimate, se, lwr, upr and more */
YARF_API yarf_status yarf_causal_average_effect(const yarf_causal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* features, num_trees: p_value, statistic, table and more */
YARF_API yarf_status yarf_causal_heterogeneity(const yarf_causal* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_causal_results(const yarf_causal* model, yarf_value** out);
YARF_API yarf_status yarf_causal_summary(const yarf_causal* model, yarf_value** out); /* one text */
YARF_API yarf_status yarf_causal_forest(const yarf_causal* model, yarf_model** out);

/* YARF_mixed(): clusters, random, sample_clusters, min_iterations, max_iterations, em_tolerance, em_steps, num_folds, and the arguments of YARF() */
typedef struct yarf_mixed yarf_mixed;
YARF_API yarf_status yarf_mixed_fit(const yarf_options* options, const yarf_caller* caller, yarf_mixed** out);
YARF_API yarf_status yarf_mixed_assemble(const yarf_model* forest, const yarf_value* results, yarf_mixed** out);
YARF_API void yarf_mixed_free(yarf_mixed* model);
/* new_data, clusters, random_effects */
YARF_API yarf_status yarf_mixed_predict(const yarf_mixed* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_mixed_results(const yarf_mixed* model, yarf_value** out);
/* one text */
YARF_API yarf_status yarf_mixed_summary(const yarf_mixed* model, yarf_value** out);
YARF_API yarf_status yarf_mixed_forest(const yarf_mixed* model, yarf_model** out);

/* YARF_counts(): exposure, zero_forest, zero and counts (lists of arguments that differ for one of the two forests), and the arguments of YARF() */
typedef struct yarf_counts yarf_counts;
YARF_API yarf_status yarf_counts_fit(const yarf_options* options, const yarf_caller* caller, yarf_counts** out);
/* zero: NULL for a model with a single forest */
YARF_API yarf_status yarf_counts_assemble(const yarf_model* zero, const yarf_model* counts, const yarf_value* results, yarf_counts** out);
YARF_API void yarf_counts_free(yarf_counts* model);
/* new_data, type, exposure */
YARF_API yarf_status yarf_counts_predict(const yarf_counts* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_counts_results(const yarf_counts* model, yarf_value** out);
YARF_API yarf_status yarf_counts_summary(const yarf_counts* model, yarf_value** out); /* one text */
YARF_API yarf_status yarf_counts_zero_forest(const yarf_counts* model, yarf_model** out); /* an error if there is a single forest */
YARF_API yarf_status yarf_counts_forest(const yarf_counts* model, yarf_model** out); /* for the counts above zero, or the single one */

/* The arguments of YARF_tune() and YARF(). model: the best forest. results: best, results (a table), error, corrected_error, error_type. Either may be NULL if it is not wanted */
YARF_API yarf_status yarf_tune(const yarf_options* options, const yarf_caller* caller, yarf_model** model, yarf_value** results);
YARF_API yarf_status yarf_summary_of_tuning(const yarf_value* results, int32_t num_rows, yarf_value** out); /* one text */

/* YARFROC(): a table with the two metrics and p_pos. The function of yarf_caller_set_on_step() gets the points so far as "points" */
YARF_API yarf_status yarf_roc(const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* model_fit_test(): X, y, fitted (or a linear regression), num_permutation_samples, and the options of yarf_model_fit() */
YARF_API yarf_status yarf_model_fit_test(const yarf_options* options, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_area_under_curve(const yarf_options* options, double* out); /* x, y */

/* ---- Plots: what they show, as named tables, for the graphics of the language ------------------------------------------------------- */

/* plot() of a model: indices, most_points */
YARF_API yarf_status yarf_plot_diagnostics(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* num_points */
YARF_API yarf_status yarf_plot_calibration(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* covariate, num_bins */
YARF_API yarf_status yarf_plot_split_values(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* covariates, num_bars */
YARF_API yarf_status yarf_plot_first_depths(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* plot_boundaries() */
YARF_API yarf_status yarf_plot_boundaries(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* plot_importance_matrix() */
YARF_API yarf_status yarf_plot_importance_matrix(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* num_bars, only_non_self_interactions */
YARF_API yarf_status yarf_plot_interactions(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* illustrate_trees(), for one tree */
YARF_API yarf_status yarf_tree_picture(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* the same as one text, a page of HTML */
YARF_API yarf_status yarf_tree_html(const yarf_model* model, const yarf_options* options, const yarf_caller* caller, yarf_value** out);
/* Of the results of yarf_model_importance() (num_bars), yarf_model_importance_test() and yarf_tune() */
YARF_API yarf_status yarf_plot_importance(const yarf_value* importance, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_plot_importance_test(const yarf_value* test, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_plot_tuning(const yarf_value* results, const yarf_options* options, yarf_value** out);
/* x, y, x_name, y_name: a ROC curve */
YARF_API yarf_status yarf_plot_rates(const yarf_options* options, yarf_value** out);

/* ---- The library --------------------------------------------------------------------------------------------------------------- */

YARF_API const char* yarf_version(void);                      /* of the engine, such as "2.0.0" */
YARF_API yarf_status yarf_build_info(yarf_value** out);       /* how the engine was compiled, and which kernels this processor uses */
/* Compiles custom functions without a model, so that models find them ready: scripts by the names of their arguments, and shared_scripts. Gives the key of the file and the source */
YARF_API yarf_status yarf_compile_custom_functions(const yarf_options* scripts, const yarf_caller* caller, yarf_value** out);
YARF_API yarf_status yarf_forget_custom_functions(void); /* as in a new session, for tests */
/* Marks code as JavaScript, or reads the file it names: js() in R. One text */
YARF_API yarf_status yarf_javascript(const char* code, yarf_value** out);
YARF_API yarf_status yarf_shared_beginning(const char* first, const char* second, yarf_value** out); /* of two paths of yarf_model_paths() */
/* What print() shows of these results, as one text. Options: num_rows and digits */
YARF_API yarf_status yarf_summary_of_importance(const yarf_value* results, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_summary_of_interactions(const yarf_value* results, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_summary_of_selection(const yarf_value* results, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_summary_of_node(const yarf_value* node, yarf_value** out); /* one row of yarf_model_tree_nodes(), with tree */
YARF_API yarf_status yarf_summary_of_rules(const yarf_value* results, const yarf_options* options, yarf_value** out);
YARF_API yarf_status yarf_argument_names(yarf_value** out); /* the names of all options of yarf_model_fit(), as texts */
YARF_API yarf_status yarf_custom_functions(yarf_value** out); /* for each custom function its argument (arg) and the name of the function in the code (fun) */

#ifdef __cplusplus
}
#endif

#endif
