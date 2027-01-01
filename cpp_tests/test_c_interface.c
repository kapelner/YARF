/* The C interface (bindings/c/yarf.h) from C99, as a language would use it. Exit code 1 if a check fails. */
#include "yarf.h"

#include <math.h>
#include <stdio.h>
#include <string.h>

static int failures = 0;
#define CHECK(condition)                                                                             \
  do {                                                                                               \
    if (!(condition)) {                                                                              \
      printf("%s:%d: failed: %s\n    last error: %s\n", __FILE__, __LINE__, #condition, yarf_last_error()); \
      failures++;                                                                                    \
    }                                                                                                \
  } while (0)
#define OK(call) CHECK((call) == YARF_OK)

enum { N = 120 };
static double a[N], b[N], y[N];
static int32_t color[N], label[N];
static const char* const colors[] = {"blue", "gr\xc3\xbcn", "red"};
static const char* const labels[] = {"no", "yes"};

/* numbers that are the same everywhere */
static double uniform(void) {
  static uint32_t state = 1;
  state = (uint32_t)(((uint64_t)state * 48271u) % 2147483647u);
  return (double)state / 2147483647.0;
}

static void make_data(void) {
  int i;
  for (i = 0; i < N; i++) {
    a[i] = uniform();
    b[i] = uniform();
    color[i] = i % 3;
    y[i] = 3 * a[i] + (color[i] == 2 ? 1 : 0) + 0.2 * uniform();
    label[i] = y[i] > 2 ? 1 : 0;
  }
  a[5] = NAN;
  color[7] = -1;
}

static yarf_value* table(void) {
  yarf_value* X = yarf_list_new();
  OK(yarf_list_add_numbers(X, "a", a, N));
  OK(yarf_list_add_numbers(X, "b", b, N));
  OK(yarf_list_add_factor(X, "color", color, N, colors, 3, 0));
  return X;
}

/* X and settings without y */
static yarf_options* fit_options(void) {
  yarf_options* options = yarf_options_new();
  CHECK(options != NULL);
  OK(yarf_give_value(options, "X", table()));
  OK(yarf_set_whole(options, "num_trees", 30));
  OK(yarf_set_number(options, "mtry", 2));
  OK(yarf_set_number(options, "seed", 1));
  OK(yarf_set_flag(options, "verbose", 0));
  return options;
}

static yarf_model* regression(const yarf_caller* caller) {
  yarf_options* options = fit_options();
  yarf_model* model = NULL;
  OK(yarf_set_numbers(options, "y", y, N));
  OK(yarf_model_fit(options, caller, &model));
  CHECK(model != NULL);
  yarf_options_free(options);
  return model;
}

static yarf_value* predictions(const yarf_model* model, const yarf_caller* caller) {
  yarf_options* options = yarf_options_new();
  yarf_value* result = NULL;
  OK(yarf_give_value(options, "new_data", table()));
  OK(yarf_model_predict(model, options, caller, &result));
  yarf_options_free(options);
  return result;
}

static void test_values(void) {
  const double numbers[] = {1, 2, 3, 4, 5, 6};
  const int32_t flags[] = {1, 0, -1}, rows[] = {0, 4}, dim[] = {2, 3}, wrong_dim[] = {2, 2}, codes[] = {1, -1, 0}, wrong_code[] = {3};
  const char* const names[] = {"one", "two", "three"};
  yarf_value *list = yarf_list_new(), *v = yarf_value_new_numbers(numbers, 6), *same;
  OK(yarf_value_set_dim(v, dim, 2));
  CHECK(yarf_value_set_dim(v, wrong_dim, 2) == YARF_INVALID);
  CHECK(yarf_value_num_dims(v) == 2 && yarf_value_dim(v, 0) == 2 && yarf_value_dim(v, 1) == 3 && yarf_value_dim(v, 2) == -1);
  CHECK(yarf_value_dim_name(v, 0, 0) == NULL);
  CHECK(yarf_value_kind(v) == YARF_NUMBER && yarf_value_size(v) == 6 && yarf_value_numbers(v)[4] == 5);
  CHECK(yarf_value_text(v, 0) == NULL);
  same = yarf_value_copy(v);
  CHECK(yarf_value_equal(v, same) == 1);
  yarf_value_free(same);
  OK(yarf_list_add(list, "matrix", v));
  yarf_value_free(v);

  v = yarf_value_new_flags(flags, 3);
  CHECK(yarf_value_numbers(v)[0] == 1 && yarf_value_numbers(v)[1] == 0 && isnan(yarf_value_numbers(v)[2]));
  CHECK(yarf_value_has_names(v) == 0 && strcmp(yarf_value_name(v, 0), "") == 0);
  OK(yarf_value_set_names(v, names, 3));
  CHECK(yarf_value_set_names(v, names, 2) == YARF_INVALID);
  CHECK(yarf_value_has_names(v) == 1 && strcmp(yarf_value_name(v, 2), "three") == 0 && yarf_value_name(v, 3) == NULL);
  OK(yarf_list_give(list, "flags", v));
  OK(yarf_list_give(list, NULL, yarf_value_new_index(rows, 2)));
  OK(yarf_list_add_texts(list, "texts", names, 3));
  OK(yarf_list_add_factor(list, "factor", codes, 3, colors, 3, 1));
  OK(yarf_list_give(list, "whole", yarf_value_new_whole(numbers, 1)));
  OK(yarf_list_add(list, "nothing", NULL));

  CHECK(yarf_value_kind(list) == YARF_LIST && yarf_value_size(list) == 7);
  CHECK(yarf_value_numbers(list) == NULL);
  CHECK(yarf_value_kind(yarf_value_item(list, 2)) == YARF_INDEX && strcmp(yarf_value_name(list, 2), "") == 0);
  CHECK(strcmp(yarf_value_text(yarf_value_find(list, "texts"), 1), "two") == 0 && yarf_value_text(yarf_value_find(list, "texts"), 3) == NULL);
  CHECK(yarf_value_kind(yarf_value_find(list, "whole")) == YARF_WHOLE);
  CHECK(yarf_value_kind(yarf_value_find(list, "nothing")) == YARF_NONE);
  CHECK(yarf_value_find(list, "no such name") == NULL && yarf_value_item(list, 7) == NULL);
  {
    const yarf_value* factor = yarf_value_find(list, "factor");
    CHECK(yarf_value_num_levels(factor) == 3 && strcmp(yarf_value_level(factor, 1), "gr\xc3\xbcn") == 0 && yarf_value_level(factor, 3) == NULL);
    CHECK(yarf_value_is_ordered(factor) == 1 && yarf_value_numbers(factor)[0] == 1 && isnan(yarf_value_numbers(factor)[1]));
  }
  CHECK(yarf_value_new_factor(wrong_code, 1, colors, 3, 0) == NULL);
  CHECK(yarf_value_new_numbers(NULL, 2) == NULL);
  v = yarf_value_new_numbers(NULL, 0);
  CHECK(v != NULL && yarf_value_size(v) == 0);
  CHECK(yarf_list_add_numbers(v, "x", numbers, 1) == YARF_INVALID); /* no list */
  yarf_value_free(v);
  v = yarf_value_new_none();
  CHECK(yarf_value_kind(v) == YARF_NONE);
  yarf_value_free(v);
  yarf_value_free(list);
}

static void test_options(void) {
  yarf_options *options = yarf_options_new(), *copy;
  OK(yarf_set_number(options, "mtry", 3));
  CHECK(yarf_is_set(options, "mtry") == 1 && yarf_is_set(options, "nodesize") == 0);
  copy = yarf_options_copy(options);
  OK(yarf_set_none(options, "mtry"));
  CHECK(yarf_is_set(options, "mtry") == 0 && yarf_is_set(copy, "mtry") == 1);
  OK(yarf_set_first_index(options, 1));
  CHECK(yarf_set_first_index(options, 2) == YARF_INVALID);
  yarf_options_free(options);
  yarf_options_free(copy);
}

static void test_regression(void) {
  yarf_model *model = regression(NULL), *copy = NULL;
  yarf_value *y_hat = predictions(model, NULL), *oob = NULL, *status = NULL, *importance = NULL, *text = NULL, *described = NULL;
  yarf_options* options = yarf_options_new();
  double error = 0;
  int i;
  int32_t drawn = 0;
  CHECK(yarf_value_size(y_hat) == N && yarf_value_numbers(y_hat) != NULL);
  for (i = 0; i < N; i++) {
    error += fabs(yarf_value_numbers(y_hat)[i] - y[i]) / N;
  }
  CHECK(error < 0.4);

  OK(yarf_model_status(model, &status));
  CHECK(yarf_value_numbers(yarf_value_find(status, "num_trees_completed"))[0] == 30);
  CHECK(yarf_value_numbers(yarf_value_find(status, "building"))[0] == 0);
  OK(yarf_model_samples_are_drawn(model, &drawn));
  CHECK(drawn == 1);
  OK(yarf_model_describe(model, &described));
  CHECK(yarf_value_numbers(yarf_value_find(described, "num_trees"))[0] == 30);

  {
    yarf_model* on_line = NULL;
    yarf_value *corrected = NULL, *corrections = NULL;
    const double* line;
    OK(yarf_model_calibrate(model, NULL, NULL, &on_line));
    OK(yarf_model_corrections(on_line, &corrections));
    line = yarf_value_numbers(yarf_value_find(yarf_value_find(corrections, "calibration"), "line"));
    corrected = predictions(on_line, NULL);
    CHECK(line != NULL && fabs(yarf_value_numbers(corrected)[3] - (line[0] + line[1] * yarf_value_numbers(y_hat)[3])) < 1e-12);
    yarf_value_free(corrected);
    yarf_value_free(corrections);
    yarf_model_free(on_line);
  }

  OK(yarf_model_oob_results(model, NULL, NULL, &oob));
  CHECK(yarf_value_find(oob, "pseudo_rsq_oob") != NULL && yarf_value_numbers(yarf_value_find(oob, "pseudo_rsq_oob"))[0] > 0.5);
  OK(yarf_model_summary(model, oob, &text));
  CHECK(yarf_value_kind(text) == YARF_TEXT && strstr(yarf_value_text(text, 0), "regression") != NULL);

  OK(yarf_set_text(options, "type", "permutation"));
  OK(yarf_model_importance(model, options, NULL, &importance));
  CHECK(yarf_value_kind(importance) == YARF_LIST && yarf_value_size(importance) > 0);

  OK(yarf_model_copy(model, &copy));
  yarf_model_free(model); /* the copy keeps the trees */
  {
    yarf_value* again = predictions(copy, NULL);
    CHECK(yarf_value_equal(y_hat, again) == 1);
    yarf_value_free(again);
  }
  yarf_model_free(copy);
  yarf_value_free(y_hat);
  yarf_value_free(oob);
  yarf_value_free(status);
  yarf_value_free(importance);
  yarf_value_free(text);
  yarf_value_free(described);
  yarf_options_free(options);
}

static void test_classification(void) {
  yarf_options *options = fit_options(), *for_new = yarf_options_new();
  yarf_model* model = NULL;
  yarf_value *classes = NULL, *probabilities = NULL;
  int i, right = 0;
  OK(yarf_set_factor(options, "y", label, N, labels, 2, 0));
  OK(yarf_model_fit(options, NULL, &model));
  classes = predictions(model, NULL);
  CHECK(yarf_value_kind(classes) == YARF_FACTOR && yarf_value_size(classes) == N && yarf_value_num_levels(classes) == 2);
  for (i = 0; i < N && yarf_value_size(classes) == N; i++) {
    right += yarf_value_numbers(classes)[i] == label[i];
  }
  CHECK(right > N * 9 / 10);
  OK(yarf_give_value(for_new, "new_data", table()));
  OK(yarf_set_text(for_new, "type", "prob"));
  OK(yarf_model_predict(model, for_new, NULL, &probabilities));
  CHECK(yarf_value_dim(probabilities, 0) == N && yarf_value_dim(probabilities, 1) == 2);
  CHECK(yarf_value_dim_name(probabilities, 1, 1) != NULL && strcmp(yarf_value_dim_name(probabilities, 1, 1), "yes") == 0);
  yarf_value_free(classes);
  yarf_value_free(probabilities);
  yarf_options_free(options);
  yarf_options_free(for_new);
  yarf_model_free(model);
}

/* a[5] and color[7] are missing */
static void test_isolation(void) {
  yarf_options *options = yarf_options_new(), *for_new = yarf_options_new(), *for_summary = yarf_options_new();
  yarf_isolation *model = NULL, *again = NULL;
  yarf_model* forest = NULL;
  yarf_value *results = NULL, *scores = NULL, *same = NULL, *text = NULL;
  OK(yarf_give_value(options, "X", table()));
  OK(yarf_set_whole(options, "num_trees", 50));
  OK(yarf_set_number(options, "seed", 1));
  OK(yarf_set_flag(options, "verbose", 0));
  OK(yarf_isolation_fit(options, NULL, &model));
  OK(yarf_isolation_results(model, &results));
  CHECK(yarf_value_size(yarf_value_find(results, "score_oob")) == N && yarf_value_numbers(yarf_value_find(results, "sample_size"))[0] == N / 2);
  OK(yarf_give_value(for_new, "new_data", table()));
  OK(yarf_isolation_predict(model, for_new, NULL, &scores));
  CHECK(yarf_value_size(scores) == N && yarf_value_numbers(scores)[5] > 0 && yarf_value_numbers(scores)[5] < 1);
  OK(yarf_isolation_forest(model, &forest));
  OK(yarf_isolation_assemble(forest, results, &again));
  OK(yarf_isolation_predict(again, for_new, NULL, &same));
  CHECK(yarf_value_equal(scores, same) == 1);
  OK(yarf_set_whole(for_summary, "num", 2));
  OK(yarf_isolation_summary(again, for_summary, &text));
  CHECK(text != NULL && strstr(yarf_value_text(text, 0), "isolation forest") != NULL);
  yarf_isolation_free(again);
  yarf_isolation_free(model);
  model = NULL;
  OK(yarf_set_flag(options, "honest", 1));
  CHECK(yarf_isolation_fit(options, NULL, &model) == YARF_INVALID && model == NULL && strstr(yarf_last_error(), "honest") != NULL);
  yarf_value_free(results);
  yarf_value_free(scores);
  yarf_value_free(same);
  yarf_value_free(text);
  yarf_model_free(forest);
  yarf_options_free(options);
  yarf_options_free(for_new);
  yarf_options_free(for_summary);
}

static void test_errors(void) {
  yarf_options* options = fit_options();
  yarf_model* model = (yarf_model*)options; /* must become NULL */
  OK(yarf_set_numbers(options, "y", y, N));
  OK(yarf_set_number(options, "nodesise", 3));
  CHECK(yarf_model_fit(options, NULL, &model) == YARF_INVALID);
  CHECK(model == NULL && strstr(yarf_last_error(), "nodesise") != NULL);
  OK(yarf_set_none(options, "nodesise")); /* a name that does not exist is an error whatever its value */
  CHECK(yarf_model_fit(options, NULL, &model) == YARF_INVALID);
  yarf_options_free(options);
  options = fit_options();
  OK(yarf_set_numbers(options, "y", y, N));
  OK(yarf_set_text(options, "nodesize", "large"));
  CHECK(yarf_model_fit(options, NULL, &model) == YARF_INVALID);
  CHECK(strstr(yarf_last_error(), "nodesize") != NULL);
  yarf_options_free(options);
}

static void test_files(void) {
  const char* const path = "test_c_interface.yarf";
  yarf_model *model = regression(NULL), *back = NULL, *from_file = NULL;
  yarf_value *y_hat = predictions(model, NULL), *extra = yarf_list_new(), *extra_back = NULL, *again;
  const char* const note[] = {"for C only"};
  unsigned char* bytes = NULL;
  size_t size = 0;
  OK(yarf_list_add_texts(extra, "note", note, 1));
  OK(yarf_model_export(model, extra, &bytes, &size));
  CHECK(bytes != NULL && size > 0);
  yarf_model_free(model);
  OK(yarf_model_import(bytes, size, NULL, NULL, &back, &extra_back));
  again = predictions(back, NULL);
  CHECK(yarf_value_equal(y_hat, again) == 1);
  CHECK(yarf_value_find(extra_back, "note") != NULL && strcmp(yarf_value_text(yarf_value_find(extra_back, "note"), 0), note[0]) == 0);
  yarf_value_free(again);

  OK(yarf_model_export_file(back, NULL, path));
  OK(yarf_model_import_file(path, NULL, NULL, &from_file, NULL));
  again = predictions(from_file, NULL);
  CHECK(yarf_value_equal(y_hat, again) == 1);
  remove(path);

  yarf_model_free(from_file);
  CHECK(yarf_model_import_file("no such file", NULL, NULL, &from_file, NULL) == YARF_FAILED && from_file == NULL);
  if (size > 100) {
    yarf_model* damaged = NULL;
    bytes[size / 2] = (unsigned char)(bytes[size / 2] ^ 1);
    CHECK(yarf_model_import(bytes, size, NULL, NULL, &damaged, NULL) != YARF_OK && damaged == NULL);
    CHECK(yarf_model_import(bytes, 20, NULL, NULL, &damaged, NULL) != YARF_OK && damaged == NULL);
  }
  yarf_bytes_free(bytes);
  yarf_value_free(again);
  yarf_value_free(y_hat);
  yarf_value_free(extra);
  yarf_value_free(extra_back);
  yarf_model_free(back);
}

static void test_counts(void) {
  yarf_options *options = fit_options(), *for_new = yarf_options_new();
  yarf_counts *model = NULL, *again = NULL, *single = NULL;
  yarf_model *zero = NULL, *above = NULL;
  yarf_value *results = NULL, *text = NULL, *means = NULL, *means_again = NULL, *changes = yarf_list_new();
  double counts[N], exposure[N];
  const double one = 1;
  int i;
  for (i = 0; i < N; i++) {
    counts[i] = b[i] < 0.4 ? 0 : floor(y[i] + 1);
    exposure[i] = 1 + i % 2;
  }
  OK(yarf_set_numbers(options, "y", counts, N));
  OK(yarf_set_numbers(options, "exposure", exposure, N));
  OK(yarf_list_add_numbers(changes, "mtry", &one, 1));
  OK(yarf_give_value(options, "counts", changes));
  OK(yarf_counts_fit(options, NULL, &model));
  OK(yarf_counts_results(model, &results));
  CHECK(yarf_value_size(yarf_value_find(results, "y_oob")) == N && yarf_value_numbers(yarf_value_find(results, "deviance_explained_oob"))[0] > 0);
  OK(yarf_counts_summary(model, &text));
  CHECK(strstr(yarf_value_text(text, 0), "two forests for counts") != NULL);
  OK(yarf_give_value(for_new, "new_data", table()));
  CHECK(yarf_counts_predict(model, for_new, NULL, &means) == YARF_INVALID && strstr(yarf_last_error(), "'exposure'") != NULL);
  OK(yarf_set_number(for_new, "exposure", 2));
  OK(yarf_counts_predict(model, for_new, NULL, &means));
  OK(yarf_counts_zero_forest(model, &zero));
  OK(yarf_counts_forest(model, &above));
  OK(yarf_counts_assemble(zero, above, results, &again));
  OK(yarf_counts_predict(again, for_new, NULL, &means_again));
  CHECK(yarf_value_size(means) == N && yarf_value_equal(means, means_again) == 1);

  OK(yarf_set_flag(options, "zero_forest", 0));
  CHECK(yarf_counts_fit(options, NULL, &single) == YARF_INVALID && single == NULL); /* 'counts' is for two forests */
  OK(yarf_set_none(options, "counts"));
  OK(yarf_counts_fit(options, NULL, &single));
  yarf_model_free(zero);
  CHECK(yarf_counts_zero_forest(single, &zero) == YARF_INVALID && zero == NULL);
  yarf_model_free(above);
  yarf_counts_free(model);
  yarf_counts_free(again);
  yarf_counts_free(single);
  yarf_value_free(results);
  yarf_value_free(text);
  yarf_value_free(means);
  yarf_value_free(means_again);
  yarf_options_free(options);
  yarf_options_free(for_new);
}

static int stop_at_once(void* user) {
  (*(int*)user)++;
  return 1;
}
static int raise_flag(const char* text, void* user) {
  (void)text;
  yarf_stop_request((yarf_stop*)user);
  return 0;
}
static int give_seed(double* seed, void* user) {
  (*(int*)user)++;
  *seed = 7;
  return 0;
}

static void test_caller(void) {
  yarf_caller* caller = yarf_caller_new();
  yarf_stop* stop = yarf_stop_new();
  yarf_options* options = fit_options();
  yarf_model *model = NULL, *fitted;
  yarf_value *many, *one;
  int calls = 0;
  OK(yarf_set_numbers(options, "y", y, N));
  OK(yarf_caller_set_num_threads(caller, 2));
  CHECK(yarf_caller_set_num_threads(caller, 0) == YARF_INVALID);
  fitted = regression(caller);
  many = predictions(fitted, caller);
  one = predictions(fitted, NULL);
  CHECK(yarf_value_equal(many, one) == 1);

  /* a flag that is raised before the call */
  OK(yarf_caller_set_stop(caller, stop));
  yarf_stop_request(stop);
  CHECK(yarf_model_fit(options, caller, &model) == YARF_INTERRUPTED && model == NULL);
  CHECK(strcmp(yarf_last_error(), "interrupted") == 0);
  yarf_stop_reset(stop);
  /* and one that is raised while it runs, here by the function that gets the messages: there is work for many seconds */
  OK(yarf_set_flag(options, "verbose", 1));
  OK(yarf_set_number(options, "num_trees", 200000));
  OK(yarf_caller_set_print(caller, raise_flag, stop));
  CHECK(yarf_model_fit(options, caller, &model) == YARF_INTERRUPTED && model == NULL);
  yarf_stop_reset(stop);
  OK(yarf_caller_set_print(caller, NULL, NULL));
  OK(yarf_set_number(options, "num_trees", 5));

  OK(yarf_caller_set_poll(caller, stop_at_once, &calls));
  CHECK(yarf_model_fit(options, caller, &model) == YARF_INTERRUPTED && calls > 0);
  OK(yarf_caller_set_poll(caller, NULL, NULL));

  calls = 0;
  OK(yarf_set_none(options, "seed"));
  OK(yarf_caller_set_draw_seed(caller, give_seed, &calls));
  OK(yarf_model_fit(options, caller, &model));
  CHECK(calls == 1);
  yarf_model_free(model);

  yarf_model_free(fitted);
  yarf_value_free(many);
  yarf_value_free(one);
  yarf_options_free(options);
  yarf_caller_free(caller);
  yarf_stop_free(stop);
}

static void test_ordinal(void) {
  static const char* const grades[] = {"bad", "fair", "good"};
  int32_t grade[N];
  int i;
  yarf_options* options = fit_options();
  yarf_ordinal *fitted = NULL, *again = NULL;
  yarf_model* forest = NULL;
  yarf_value *results = NULL, *classes = NULL, *same = NULL, *text = NULL;
  for (i = 0; i < N; i++) {
    grade[i] = y[i] > 2.5 ? 2 : y[i] > 1.2 ? 1 : 0;
  }
  OK(yarf_set_factor(options, "y", grade, N, grades, 3, 0));
  CHECK(yarf_ordinal_fit(options, NULL, &fitted) == YARF_INVALID && fitted == NULL); /* no order */
  OK(yarf_set_factor(options, "y", grade, N, grades, 3, 1));
  OK(yarf_set_text(options, "measure", "mae"));
  OK(yarf_ordinal_fit(options, NULL, &fitted));
  yarf_options_free(options);
  OK(yarf_ordinal_results(fitted, &results));
  CHECK(yarf_value_size(yarf_value_find(results, "cuts")) == 2 && yarf_value_numbers(yarf_value_find(results, "measures_oob"))[0] > 0.5);
  OK(yarf_ordinal_forest(fitted, &forest));
  OK(yarf_ordinal_assemble(forest, results, &again));
  options = yarf_options_new();
  OK(yarf_give_value(options, "new_data", table()));
  OK(yarf_ordinal_predict(fitted, options, NULL, &classes));
  OK(yarf_ordinal_predict(again, options, NULL, &same));
  CHECK(yarf_value_kind(classes) == YARF_FACTOR && yarf_value_num_levels(classes) == 3 && yarf_value_size(classes) == N && yarf_value_equal(classes, same) == 1);
  OK(yarf_ordinal_summary(fitted, &text));
  CHECK(strstr(yarf_value_text(text, 0), "3 ordered classes") != NULL);
  yarf_options_free(options);
  yarf_value_free(results);
  yarf_value_free(classes);
  yarf_value_free(same);
  yarf_value_free(text);
  yarf_model_free(forest);
  yarf_ordinal_free(fitted);
  yarf_ordinal_free(again);
}

static void test_causal(void) {
  double treatment[N], response[N];
  yarf_options *options = fit_options(), *ask = yarf_options_new();
  yarf_causal *model = NULL, *again = NULL;
  yarf_model* forest = NULL;
  yarf_value *results = NULL, *v = NULL, *other = NULL;
  int i;
  for (i = 0; i < N; i++) {
    treatment[i] = uniform() < 0.5 ? 1 : 0;
    response[i] = b[i] + 2 * treatment[i] + 0.1 * uniform();
  }
  CHECK(yarf_causal_fit(options, NULL, &model) == YARF_INVALID && model == NULL); /* without y and the treatment */
  OK(yarf_set_numbers(options, "y", response, N));
  OK(yarf_set_numbers(options, "treatment", treatment, N));
  OK(yarf_causal_fit(options, NULL, &model));
  OK(yarf_causal_average_effect(model, ask, NULL, &v));
  CHECK(fabs(yarf_value_numbers(yarf_value_find(v, "estimate"))[0] - 2) < 0.3);
  yarf_value_free(v);
  OK(yarf_causal_heterogeneity(model, ask, NULL, &v));
  CHECK(yarf_value_numbers(yarf_value_find(v, "p_value"))[0] >= 0);
  yarf_value_free(v);
  OK(yarf_causal_summary(model, &v));
  CHECK(strstr(yarf_value_text(v, 0), "Causal forest") != NULL);
  yarf_value_free(v);
  OK(yarf_give_value(ask, "new_data", table()));
  OK(yarf_causal_predict(model, ask, NULL, &v));
  CHECK(yarf_value_size(v) == N);
  OK(yarf_causal_results(model, &results));
  OK(yarf_causal_forest(model, &forest));
  OK(yarf_causal_assemble(forest, results, &again));
  OK(yarf_causal_predict(again, ask, NULL, &other));
  CHECK(yarf_value_equal(v, other) == 1);
  yarf_value_free(v);
  yarf_value_free(other);
  yarf_value_free(results);
  yarf_model_free(forest);
  yarf_causal_free(again);
  yarf_causal_free(model);
  yarf_options_free(ask);
  yarf_options_free(options);
}

static void test_null(void) {
  yarf_value* v = NULL;
  yarf_model* model = NULL;
  yarf_options* options = yarf_options_new();
  size_t size = 0;
  unsigned char* bytes = NULL;
  double area = 0;
  yarf_value_free(NULL);
  yarf_options_free(NULL);
  yarf_caller_free(NULL);
  yarf_stop_free(NULL);
  yarf_model_free(NULL);
  yarf_boosted_free(NULL);
  yarf_offset_free(NULL);
  yarf_ordinal_free(NULL);
  yarf_causal_free(NULL);
  yarf_mixed_free(NULL);
  yarf_counts_free(NULL);
  yarf_isolation_free(NULL);
  yarf_bytes_free(NULL);
  yarf_stop_request(NULL);
  yarf_stop_reset(NULL);
  CHECK(yarf_last_error() != NULL);
  CHECK(yarf_value_kind(NULL) == YARF_NONE && yarf_value_size(NULL) == 0 && yarf_value_find(NULL, "x") == NULL && yarf_value_numbers(NULL) == NULL);
  CHECK(yarf_set_number(NULL, "mtry", 1) == YARF_INVALID && yarf_set_number(options, NULL, 1) == YARF_INVALID && yarf_set_text(options, "type", NULL) == YARF_INVALID);
  CHECK(yarf_set_numbers(options, "y", NULL, 3) == YARF_INVALID && yarf_give_value(options, "X", NULL) == YARF_INVALID);
  CHECK(yarf_list_add(NULL, "x", NULL) == YARF_INVALID);
  CHECK(yarf_model_fit(NULL, NULL, &model) == YARF_INVALID && model == NULL); /* no data */
  CHECK(yarf_model_fit(options, NULL, NULL) == YARF_INVALID);
  CHECK(yarf_model_predict(NULL, options, NULL, &v) == YARF_INVALID && v == NULL);
  CHECK(strstr(yarf_last_error(), "model") != NULL);
  CHECK(yarf_model_status(NULL, &v) == YARF_INVALID && yarf_model_wait(NULL, NULL) == YARF_INVALID && yarf_model_stop(NULL) == YARF_INVALID);
  CHECK(yarf_model_merge(NULL, 2, NULL, &model) == YARF_INVALID);
  CHECK(yarf_model_update(NULL, options, NULL, &model) == YARF_INVALID && model == NULL);
  CHECK(yarf_model_export(NULL, NULL, &bytes, &size) == YARF_INVALID && bytes == NULL);
  CHECK(yarf_model_import(NULL, 10, NULL, NULL, &model, NULL) == YARF_INVALID);
  CHECK(yarf_boosted_predict(NULL, options, NULL, &v) == YARF_INVALID && yarf_offset_results(NULL, &v) == YARF_INVALID && yarf_mixed_forest(NULL, &model) == YARF_INVALID);
  CHECK(yarf_counts_predict(NULL, options, NULL, &v) == YARF_INVALID && yarf_counts_forest(NULL, &model) == YARF_INVALID && yarf_counts_assemble(NULL, NULL, NULL, NULL) == YARF_INVALID);
  CHECK(yarf_plot_importance(NULL, options, &v) == YARF_INVALID && yarf_tree_html(NULL, options, NULL, &v) == YARF_INVALID);
  CHECK(yarf_area_under_curve(NULL, &area) == YARF_INVALID);
  CHECK(yarf_caller_set_num_threads(NULL, 1) == YARF_INVALID);
  yarf_options_free(options);
  OK(yarf_custom_functions(&v));
  CHECK(yarf_value_find(yarf_value_find(v, "aggregation"), "arg") != NULL);
  yarf_value_free(v);
  OK(yarf_build_info(&v));
  yarf_value_free(v);
}

int main(void) {
  make_data();
  test_values();
  test_options();
  test_regression();
  test_classification();
  test_isolation();
  test_errors();
  test_files();
  test_counts();
  test_caller();
  test_ordinal();
  test_causal();
  test_null();
  printf(failures == 0 ? "ok\n" : "%d checks failed\n", failures);
  return failures == 0 ? 0 : 1;
}
