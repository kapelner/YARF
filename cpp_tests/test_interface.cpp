// The C++ interface as a language uses it that counts from 0. What the functions compute is tested through R, and what C adds in test_c_interface.c
#include "yarf_models.hpp"
#include "yarf_plots.hpp"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>
#include <iterator>
#include <limits>
#include <set>

using namespace yarf::api;

namespace {

constexpr int N = 120;

Value table() {
  std::vector<double> a, b, codes;
  for (int i = 0; i < N; i++) {
    a.push_back(std::sin(i * 1.7) * 3);
    b.push_back(i % 11);
    codes.push_back(i % 3);
  }
  return Value::list().add("a", Value::numbers_of(a)).add("b", Value::numbers_of(b)).add("f", Value::factor(codes, {"u", "v", "w"}));
}

Arguments arguments_for(bool classification = false) {
  const std::vector<double> a = table().at("a").numbers();
  std::vector<double> y;
  for (int i = 0; i < N; i++) {
    y.push_back(classification ? (a[static_cast<std::size_t>(i)] > 0 ? 1 : 0) : a[static_cast<std::size_t>(i)] + i % 3);
  }
  Arguments arguments;
  arguments.set("X", table()).set("y", classification ? Value::factor(y, {"no", "yes"}) : Value::numbers_of(y)).set("num_trees", 25).set("seed", 3).set("verbose", false);
  return arguments;
}

Arguments with(const Value& new_data) { return Arguments().set("new_data", new_data); }

}  // namespace

TEST_CASE("arguments that do not exist or have the wrong kind are errors with their names") {
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("num_treez", 5), Caller()), Catch::Matchers::ContainsSubstring("'num_treez'"));
  CHECK_THROWS_AS(Model::fit(arguments_for().set("num_trees", 2.5), Caller()), std::invalid_argument);
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("num_trees", "many"), Caller()), Catch::Matchers::ContainsSubstring("'num_trees'"));
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("honest", 1), Caller()), Catch::Matchers::ContainsSubstring("'honest'"));
  CHECK_THROWS_AS(Model().describe(), std::invalid_argument);
  // NONE is as if it were not given
  CHECK(Model::fit(arguments_for().set("mtry", Value()), Caller()).predict(with(table()), Caller()) == Model::fit(arguments_for(), Caller()).predict(with(table()), Caller()));
}

TEST_CASE("the names of all arguments are known, each once") {
  const std::vector<std::string> names = argument_names();
  CHECK(std::set<std::string>(names.begin(), names.end()).size() == names.size());
  CHECK(std::find(names.begin(), names.end(), "aggregation_script") != names.end());
}

TEST_CASE("a language counts from 0 or from 1, with the same results") {
  std::vector<double> from_0, from_1;
  for (int i = 0; i < N; i++) {
    from_0.push_back((i * 7) % N);
    from_1.push_back((i * 7) % N + 1);
  }
  Arguments zero = arguments_for().set("num_trees", 2).set("bootstrap_indices", Value::list().append(Value::numbers_of(from_0)).append(Value::numbers_of(from_0)));
  zero.set("always_try", Value::numbers_of({0}));
  Arguments one = arguments_for().set("num_trees", 2).set("bootstrap_indices", Value::list().append(Value::numbers_of(from_1)).append(Value::numbers_of(from_1)));
  one.set("always_try", Value::numbers_of({1}));
  one.first_index = 1;
  const Model a = Model::fit(zero, Caller()), b = Model::fit(one, Caller());
  CHECK(a.predict(with(table()), Caller()) == b.predict(with(table()), Caller()));
  CHECK(a.bootstrap_indices() == b.bootstrap_indices());  // results are from 0, and marked as indices
  CHECK(a.bootstrap_indices().items()[0].kind() == Value::Kind::INDEX);
  zero.first_index = 1;
  CHECK_THROWS_WITH(Model::fit(zero, Caller()), Catch::Matchers::ContainsSubstring("from 1 to 120"));
}

TEST_CASE("copies share the trees but not the corrections") {
  Caller quiet;
  quiet.num_threads = 2;
  const Model plain = Model::fit(arguments_for(true), quiet);
  const Value before = plain.predict(with(table()).set("type", "prob"), quiet);
  const Model corrected = plain.calibrate(Arguments(), quiet);
  CHECK(corrected.corrections().has("calibration"));
  CHECK_FALSE(plain.corrections().has("calibration"));
  CHECK(plain.predict(with(table()).set("type", "prob"), quiet) == before);
  CHECK(corrected.predict(with(table()).set("type", "prob"), quiet) != before);
  CHECK(&plain.core() == &corrected.core());
}

TEST_CASE("the line of a regression belongs to a copy, and to the trees that it was fitted to") {
  std::string warned;
  Caller caller;
  caller.warn = [&warned](const std::string& text) { warned += text; };
  const Model plain = Model::fit(arguments_for(), caller);
  const Model corrected = plain.calibrate(Arguments(), caller);
  const std::vector<double> line = corrected.corrections().at("calibration").at("line").numbers();
  REQUIRE(line.size() == 2);
  const std::vector<double> before = plain.predict(with(table()), caller).numbers(), after = corrected.predict(with(table()), caller).numbers();
  for (std::size_t i = 0; i < before.size(); i++) {
    CHECK_THAT(after[i], Catch::Matchers::WithinAbs(line[0] + line[1] * before[i], 1e-12));  // the compiler may round the product here, or not
  }
  CHECK_FALSE(plain.corrections().has("calibration"));
  CHECK(corrected.oob_results(Arguments(), caller).at("rmse_oob") != plain.oob_results(Arguments(), caller).at("rmse_oob"));
  CHECK_THROWS_WITH(plain.calibrate(Arguments().set("method", "logistic"), caller), Catch::Matchers::ContainsSubstring("regression"));
  CHECK_THROWS_WITH(corrected.predict(with(table()).set("interval", "conformal"), caller), Catch::Matchers::ContainsSubstring("conformal"));

  // as a language does it that keeps the corrections
  Model again = plain;
  again.set_corrections(corrected.corrections());
  CHECK(again.predict(with(table()), caller).numbers() == after);
  const std::vector<unsigned char> bytes = corrected.export_bytes();
  CHECK(Model::import_bytes(bytes.data(), bytes.size(), Arguments(), caller).predict(with(table()), caller).numbers() == after);

  const Results shrunk = corrected.shrink(Arguments().set("lambda", 50), caller);
  CHECK_THROWS_WITH(corrected.predict(with(table()), caller), Catch::Matchers::ContainsSubstring("changed after"));
  again.set_corrections(shrunk.at("corrections"));
  CHECK(again.predict(with(table()), caller).numbers() != after);
}

TEST_CASE("missing levels are replaced by the most frequent one, also of ordered factors") {
  Value X = table();
  std::vector<double> codes(N, 2);
  for (int i = 0; i < N / 3; i++) {
    codes[static_cast<std::size_t>(i)] = 0;
  }
  codes[5] = codes[50] = std::nan("");
  for (bool ordered : {false, true}) {
    X.set("f", Value::factor(codes, {"low", "middle", "high"}, ordered));
    const Value filled = Model::fit(arguments_for().set("X", X).set("replace_missing_data_with_x_j_bar", true), Caller()).data().at("f");
    CHECK(filled.is_ordered() == ordered);
    CHECK(filled.levels() == std::vector<std::string>{"low", "high"});
    CHECK(filled.numbers()[5] == 1);
    CHECK(filled.numbers()[50] == 1);
  }
}

TEST_CASE("data without any value are an error, not a crash") {
  const Value none = Value::list().add("a", Value::numbers_of(std::vector<double>(N, std::nan(""))));
  const Value factor = Value::list().add("f", Value::factor(std::vector<double>(N, std::nan("")), {"u", "v"}, false));
  for (const Value& X : {none, factor}) {
    for (const auto& make : {Model::fit, Model::prepare}) {
      CHECK_THROWS_WITH(make(arguments_for().set("X", X).set("replace_missing_data_with_x_j_bar", true), Caller()), Catch::Matchers::ContainsSubstring("nothing to split by"));
    }
  }
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("X", factor), Caller()), Catch::Matchers::ContainsSubstring("nothing to split by"));
}

TEST_CASE("a model in bytes is the same model, with what the language adds") {
  const Model model = Model::fit(arguments_for(true).set("max_depth", 4), Caller()).threshold(Arguments(), Caller());
  const std::vector<unsigned char> bytes = model.export_bytes({{"for_me", "text:1"}});
  std::map<std::string, std::string> mine;
  const Model back = Model::import_bytes(bytes.data(), bytes.size(), Arguments(), Caller(), &mine);
  CHECK(mine.at("for_me") == "text:1");
  CHECK(back.predict(with(table()), Caller()) == model.predict(with(table()), Caller()));
  CHECK(back.describe().at("max_depth") == model.describe().at("max_depth"));
  CHECK(back.corrections() == model.corrections());
  CHECK_THROWS(Model::import_bytes(bytes.data(), bytes.size() - 1, Arguments(), Caller()));
}

TEST_CASE("samples for more trees than there are are kept for those that are added") {
  Value samples = Value::list();
  for (int t = 0; t < 6; t++) {
    std::vector<double> rows;
    for (int i = 0; i < N; i++) {
      rows.push_back((i * (2 * t + 1)) % N);
    }
    samples.append(Value::numbers_of(rows));
  }
  const Model few = Model::fit(arguments_for().set("num_trees", 4).set("bootstrap_indices", samples), Caller());
  const Model all = Model::fit(arguments_for().set("num_trees", 6).set("bootstrap_indices", samples), Caller());
  CHECK(few.add_trees(Arguments().set("num_trees", 2), Caller()).predict(with(table()), Caller()) == all.predict(with(table()), Caller()));
  CHECK_THROWS_AS(few.add_trees(Arguments().set("num_trees", 3), Caller()), std::invalid_argument);
}

TEST_CASE("the user can interrupt, and warnings come once") {
  Caller caller;
  caller.poll = [] { throw std::runtime_error("stopped by the user"); };
  // so many that they take longer than the 0.1 seconds until the first poll, also on fast computers
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("num_trees", 100000), caller), "stopped by the user");
  int warnings = 0;
  Caller warned;
  warned.warn = [&](const std::string&) { warnings++; };
  Model::fit(arguments_for().set("factors", "dummies").set("debug_log", true), warned);
  CHECK(warnings == 1);
}

TEST_CASE("matrices that lack the names a text needs are errors, not crashes") {
  const Model model = Model::fit(arguments_for(true), Caller());
  Results results = model.oob_results(Arguments(), Caller());
  CHECK_THAT(model.summary(results), Catch::Matchers::ContainsSubstring("predicted yes"));
  const std::vector<double> numbers = results.at("confusion_matrix").numbers();
  results.set("confusion_matrix", Value::numbers_of(numbers).set_dim({3, 3}));
  CHECK_THROWS_AS(model.summary(results), std::invalid_argument);
}

TEST_CASE("extreme quantiles come with their tails") {
  const Model model = Model::fit(arguments_for().set("nodesize", 30), Caller());
  int warnings = 0;
  Caller caller;
  caller.warn = [&](const std::string&) { warnings++; };
  const Results found = model.predict(with(table()).set("type", "extreme").set("extreme_penalty", std::numeric_limits<double>::infinity()), caller);
  CHECK(warnings == 1);  // for few responses
  CHECK(found.at("values").dim() == std::vector<int>{N, 3});
  CHECK(found.at("values").names_along(1) == std::vector<std::string>{"99%", "99.5%", "99.9%"});
  CHECK(found.at("tail").names_along(1) == std::vector<std::string>{"threshold", "scale", "shape", "excesses"});
  CHECK(found.at("tail").numbers()[2 * N] == found.at("of_all").numbers()[1]);  // the shape of all
  CHECK_THROWS_WITH(model.predict(with(table()).set("type", "extreme").set("quantiles", 0.5), caller), Catch::Matchers::ContainsSubstring("from 'extreme_from' = 0.8"));
  CHECK_THROWS_WITH(model.predict(with(table()).set("extreme_from", 0.9), caller), Catch::Matchers::ContainsSubstring("no effect"));
  CHECK(warnings == 1);
}

TEST_CASE("an isolation forest finds what is unlike the rest, and takes only what has a meaning without a response") {
  Value X = table();
  std::vector<double> a = X.at("a").numbers();
  a[7] = 50;
  a[20] = std::nan("");
  X.set("a", Value::numbers_of(a));
  Arguments arguments = {{"X", X}, {"num_trees", Value::whole(100)}, {"seed", Value::number(1)}, {"verbose", Value::flag(false)}};
  const IsolationModel model = IsolationModel::fit(arguments, Caller());
  const auto highest = [](const Value& scores) { return std::max_element(scores.numbers().begin(), scores.numbers().end()) - scores.numbers().begin(); };
  CHECK(model.results().at("X") == X);
  CHECK_FALSE(std::isnan(model.forest().data().at("a").numbers()[20]));  // it was filled in
  const Value found = model.predict(with(X), Caller());
  CHECK(highest(found) == 7);  // out of bag, nobody knows how far outside it is
  CHECK(IsolationModel::assemble(model.forest(), model.results()).predict(with(X), Caller()) == found);
  CHECK_THAT(model.summary(), Catch::Matchers::ContainsSubstring("The highest:\n row"));
  // a language that counts from 1 sees another number for the same row
  const auto first = highest(model.results().at("score_oob"));
  CHECK_THAT(model.summary(Arguments().set("num", 1)), Catch::Matchers::ContainsSubstring(" " + std::to_string(first) + " 0."));
  Arguments from_1 = Arguments().set("num", 1);
  from_1.first_index = 1;
  CHECK_THAT(model.summary(from_1), Catch::Matchers::ContainsSubstring(" " + std::to_string(first + 1) + " 0."));
  for (const char* name : {"y", "honest", "oob_gap", "tolerance"}) {
    Arguments wrong = arguments;
    CHECK_THROWS_WITH(IsolationModel::fit(wrong.set(name, 1), Caller()), Catch::Matchers::ContainsSubstring(std::string("does not take '") + name + "'"));
  }
  CHECK_THROWS_WITH(IsolationModel::fit(arguments.set("nodesize", 1), Caller()), Catch::Matchers::ContainsSubstring("at least 2"));
}

TEST_CASE("the texts and tests that languages share") {
  CHECK(shared_beginning("LRT", "LLT") == "L");
  CHECK(shared_beginning("", "L").empty());
  CHECK(javascript(javascript("function f() {}")) == javascript("function f() {}"));
  const Model model = Model::fit(arguments_for(), Caller());
  CHECK_THAT(summary_of_importance(model.importance(Arguments(), Caller()), Arguments().set("num_rows", 1)), Catch::Matchers::ContainsSubstring("2 more"));
  // y is linear in the features, so nothing is left for the forest
  std::vector<double> y = table().at("a").numbers();
  Arguments linear = arguments_for().set("y", Value::numbers_of(y)).set("num_permutation_samples", 9);
  linear.remove("verbose");
  const Results test = model_fit_test(linear, Caller());
  CHECK(test.at("permutation_samples_of_error").size() == 9);
  CHECK(Model::fit_tree(arguments_for().set("num_trees", Value()), Caller()).describe().at("num_trees").as_number() == 1);
}

namespace {

// some rows of the table, with a column of texts
Value some_rows(const std::vector<int>& rows) {
  const Value all = table();
  Value result = Value::list();
  std::vector<std::string> texts;
  for (int row : rows) {
    texts.push_back(row % 7 == 3 ? "b" : row >= 60 && row % 5 == 0 ? "aa" : "c");
  }
  for (const char* name : {"a", "b"}) {
    std::vector<double> values;
    for (int row : rows) {
      values.push_back(all.at(name).numbers()[static_cast<std::size_t>(row)]);
    }
    result.add(name, Value::numbers_of(values));
  }
  return result.add("text", Value::texts_of(texts));
}

Value some_responses(const std::vector<int>& rows) {
  std::vector<double> y;
  for (int row : rows) {
    y.push_back(std::sin(5 * table().at("a").numbers()[static_cast<std::size_t>(row)]) + 0.1 * (row % 3));
  }
  return Value::numbers_of(y);
}

std::vector<int> from_to(int first, int last) {
  std::vector<int> rows;
  for (int i = first; i <= last; i++) {
    rows.push_back(i);
  }
  return rows;
}

}  // namespace

TEST_CASE("a model for other observations is the one that is fitted to them") {
  for (bool poisson : {false, true}) {
    const auto fitted = [&](const std::vector<int>& rows) {
      Arguments arguments;
      arguments.set("X", some_rows(rows)).set("y", some_responses(rows)).set("num_trees", 12).set("seed", 3).set("verbose", false).set("poisson_bootstrap", poisson);
      return Model::fit(arguments, Caller());
    };
    const std::vector<int> all = from_to(0, N - 1), few = from_to(0, 59), others = from_to(60, N - 1);
    const Model model = fitted(few), expected = fitted(all);
    const Model updated = model.update(Arguments().set("X_new", some_rows(others)).set("y_new", some_responses(others)), Caller());
    CHECK(updated.describe().at("n").as_number() == N);
    CHECK(updated.predict(with(some_rows(all)), Caller()) == expected.predict(with(some_rows(all)), Caller()));
    CHECK(updated.oob_results(Arguments(), Caller()) == expected.oob_results(Arguments(), Caller()));
    CHECK(updated.data() == expected.data());  // the texts too are sorted as in a new model
    for (int first : {0, 1}) {  // the numbers of rows are those of the language
      Arguments without;
      without.first_index = first;
      without.set("remove", Value::numbers_of({2.0 + first, 5.0 + first}));
      const Model less = model.update(without, Caller());
      std::vector<int> kept = few;
      kept.erase(kept.begin() + 5);
      kept.erase(kept.begin() + 2);
      CHECK(less.data() == fitted(kept).data());
      CHECK(less.responses() == fitted(kept).responses());
      if (!poisson) {
        CHECK(less.predict(with(some_rows(all)), Caller()) == fitted(kept).predict(with(some_rows(all)), Caller()));
      } else {
        CHECK(less.describe().at("row_numbers").numbers()[2] == 4);
      }
    }
    CHECK_THROWS_AS(model.update(Arguments(), Caller()), std::invalid_argument);
    CHECK_THROWS_AS(model.update(Arguments().set("X_new", some_rows(others)), Caller()), std::invalid_argument);
    CHECK_THROWS_AS(model.update(Arguments().set("remove", 1).set("weights_new", 1), Caller()), std::invalid_argument);
  }
}

TEST_CASE("what users expect to know of a model once they have it") {
  const Model model = Model::fit(arguments_for(true), Caller());
  const Results known = model.finish(Arguments(), Caller());
  CHECK(known.has("y_oob"));
  CHECK_FALSE(known.has("prob_oob"));
  CHECK(known.at("num_trees_completed").as_number() == 25);
  CHECK(model.calibrate(Arguments(), Caller()).finish(Arguments(), Caller()).has("prob_oob"));
  const Model without = Model::fit(arguments_for().set("calculate_oob_error", false), Caller());
  CHECK_FALSE(without.finish(Arguments(), Caller()).has("y_oob"));
  CHECK(without.finish(Arguments().set("calculate_oob_error", true), Caller()).has("y_oob"));
  CHECK(without.add_trees(Arguments().set("num_trees", 2), Caller()).finish(Arguments(), Caller()).has("y_oob"));
  // it tells what it does only if the fit did
  std::string printed;
  Caller caller;
  caller.print = [&](const std::string& text) { printed += text; };
  Model::fit(arguments_for().set("verbose", true), caller).finish(Arguments(), caller);
  CHECK_THAT(printed, Catch::Matchers::ContainsSubstring("Calculating OOB error...done."));
}

TEST_CASE("the test data come after the validation, and are revealed once") {
  const Model model = Model::fit(arguments_for(), Caller());
  CHECK_THROWS_WITH(model.test_results(Arguments(), Caller()), Catch::Matchers::ContainsSubstring("You must first run"));
  std::string printed;
  int warnings = 0;
  Caller caller;
  caller.print = [&](const std::string& text) { printed += text; };
  caller.warn = [&](const std::string&) { warnings++; };
  const Results validation = model.validation_results(Arguments().set("validation_proportion", 0.75), caller);
  CHECK(validation.at("n_validation").as_number() == 90);
  CHECK(validation.at("y_oob").size() == 90);
  CHECK_THAT(printed, Catch::Matchers::ContainsSubstring("Validation Results (75% of the data)"));
  Arguments of_test = Arguments().set("n_validation", validation.at("n_validation"));
  CHECK(model.test_results(of_test, caller).at("y_oob").size() == 30);
  CHECK(warnings == 0);
  model.test_results(of_test.set("test_data_revealed", true), caller);
  CHECK(warnings == 1);
}

TEST_CASE("two nodes of a tree have a beginning of their way in common") {
  const Model model = Model::fit(arguments_for(), Caller());
  const Results nodes = model.tree_nodes(Arguments().set("tree", 0));
  const std::vector<double>&left = nodes.at("left").numbers(), &right = nodes.at("right").numbers();
  const Results both = model.compare_nodes(Arguments().set("tree", 0).set("node1", left[0]).set("node2", right[0]));
  CHECK(both.at("shared_node").as_number() == nodes.at("id").numbers()[0]);
  CHECK(both.at("shared_node_location").as_text().empty());
  CHECK(both.at("node1_location").as_text() == "L");
  CHECK(both.at("node2_depth_diff").as_number() == 1);
  CHECK_FALSE(both.at("same_node").as_flag());
  CHECK_THROWS_AS(model.compare_nodes(Arguments().set("tree", 0).set("node1", 0).set("node2", 99999)), std::invalid_argument);
}

TEST_CASE("two forests for counts, or a single one") {
  const std::vector<double> b = table().at("b").numbers();
  std::vector<double> y, exposure;
  for (int i = 0; i < N; i++) {
    y.push_back(b[static_cast<std::size_t>(i)] < 4 ? 0 : 1 + i % 3);
    exposure.push_back(1 + i % 2);
  }
  const Arguments arguments = arguments_for().set("y", Value::numbers_of(y));
  const CountsModel two = CountsModel::fit(arguments, Caller());
  CHECK(two.zero().describe().at("num_trees").as_number() == 25);
  CHECK(two.counts().responses().size() == static_cast<std::size_t>(std::count_if(y.begin(), y.end(), [](double count) { return count > 0; })));
  CHECK_THAT(two.summary(), Catch::Matchers::ContainsSubstring("counts above zero"));
  Caller three;
  three.num_threads = 3;
  CHECK(CountsModel::fit(arguments, three).results() == two.results());
  CHECK(CountsModel::assemble(two.zero(), two.counts(), two.results()).predict(with(table()), Caller()) == two.predict(with(table()), Caller()));
  // the forest for the counts above zero by itself
  Value X = Value::list();
  std::vector<double> above;
  for (std::size_t j = 0; j < 3; j++) {
    std::vector<double> column;
    for (std::size_t i = 0; i < y.size(); i++) {
      if (y[i] > 0) {
        column.push_back(table().items()[j].numbers()[i]);
      }
    }
    X.add(table().names()[j], j == 2 ? Value::factor(column, {"u", "v", "w"}) : Value::numbers_of(column));
  }
  std::copy_if(y.begin(), y.end(), std::back_inserter(above), [](double count) { return count > 0; });
  const Model alone = Model::fit(arguments_for().set("X", X).set("y", Value::numbers_of(above)).set("seed", 4).set("split_rule", "poisson"), Caller());
  CHECK(alone.predict(with(table()), Caller()) == two.counts().predict(with(table()), Caller()));

  Arguments single = arguments;
  single.set("exposure", Value::numbers_of(exposure)).set("zero_forest", false);
  const CountsModel one = CountsModel::fit(single, Caller());
  CHECK_FALSE(one.zero());
  const std::vector<double> rates = one.counts().predict(with(table()), Caller()).numbers(), means = one.predict(with(table()).set("exposure", 3), Caller()).numbers();
  for (std::size_t i = 0; i < rates.size(); i++) {
    CHECK(means[i] == 3 * rates[i]);
  }
  CHECK_THROWS_WITH(one.predict(with(table()), Caller()), Catch::Matchers::ContainsSubstring("'exposure'"));
  CHECK_THROWS_WITH(one.predict(with(table()).set("se", true), Caller()), Catch::Matchers::ContainsSubstring("no standard errors"));
  CHECK_THROWS_WITH(CountsModel::fit(Arguments(arguments).set("zero", Value::list().add("mtri", Value::whole(1))), Caller()), Catch::Matchers::ContainsSubstring("'mtri'"));
}

TEST_CASE("ordered classes: what is kept of a model is all that predictions need") {
  Value y = arguments_for().all().at("y");
  std::vector<double> codes;
  for (double value : y.numbers()) {
    codes.push_back((value > -1) + (value > 2));
  }
  const auto fit_to = [&](bool ordered, const char* classes) { return OrdinalModel::fit(arguments_for().set("y", Value::factor(codes, {"low", "middle", "high"}, ordered)).set("classes", classes), Caller()); };
  CHECK_THROWS_WITH(fit_to(false, "cuts"), Catch::Matchers::ContainsSubstring("ordered factor"));
  CHECK_THROWS_WITH(fit_to(true, "votes"), Catch::Matchers::ContainsSubstring("'classes'"));
  for (const char* classes : {"cuts", "middle", "median"}) {
    const OrdinalModel model = fit_to(true, classes), again = OrdinalModel::assemble(model.forest(), model.results());
    CHECK(model.results().at("measures_oob").numbers()[0] > 0.5);
    CHECK(model.summary() == again.summary());
    for (const char* type : {"response", "prob", "cumulative", "score"}) {
      CHECK(model.predict(with(table()).set("type", type), Caller()) == again.predict(with(table()).set("type", type), Caller()));
    }
    const Value cumulative = model.predict(with(table()).set("type", "cumulative"), Caller());
    REQUIRE(cumulative.dim() == std::vector<int>{N, 3});
    CHECK(cumulative.numbers().back() == 1);
  }
}

TEST_CASE("a gap in time changes only what is out of bag") {
  std::vector<double> blocks, times;
  for (int i = 0; i < N; i++) {
    blocks.push_back(i / 10);
    times.push_back(i);
  }
  const auto fitted = [&](const Value& gap) { return Model::fit(arguments_for().set("num_trees", 200).set("clusters", Value::numbers_of(blocks)).set("oob_gap", gap), Caller()); };
  const Model none = fitted(Value()), zero = fitted(Value::whole(0)), gap = fitted(Value::whole(9));
  CHECK(none.oob_results(Arguments(), Caller()).at("y_oob") == zero.oob_results(Arguments(), Caller()).at("y_oob"));
  CHECK(none.oob_results(Arguments(), Caller()).at("y_oob") != gap.oob_results(Arguments(), Caller()).at("y_oob"));
  CHECK(none.predict(with(table()), Caller()) == gap.predict(with(table()), Caller()));
  // without blocks there is hardly anything out of bag, and a warning says so
  int warnings = 0;
  Caller caller;
  caller.warn = [&](const std::string&) { warnings++; };
  Model::fit(arguments_for().set("oob_gap", 9), caller).oob_results(Arguments(), caller);
  CHECK(warnings == 1);
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("times", Value::numbers_of(times)), Caller()), Catch::Matchers::ContainsSubstring("no effect"));
  CHECK_NOTHROW(Model::fit(arguments_for().set("times", Value::numbers_of(times)).set("oob_gap", 1), Caller()));
  std::swap(times[3], times[7]);
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("times", Value::numbers_of(times)).set("oob_gap", 1), Caller()), Catch::Matchers::ContainsSubstring("not in the order"));
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("oob_gap", N - 1), Caller()), Catch::Matchers::ContainsSubstring("could be out of bag"));
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("blocks", 5), Caller()), Catch::Matchers::ContainsSubstring("'blocks'"));  // no longer an argument
}
