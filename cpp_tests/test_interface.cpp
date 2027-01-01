// The C++ interface as a language uses it that counts from 0. What the functions compute is tested through R, and what C adds in test_c_interface.c
#include "yarf_models.hpp"
#include "yarf_plots.hpp"

#include "catch_amalgamated.hpp"

#include <cmath>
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
  CHECK_THROWS_WITH(Model::fit(arguments_for().set("num_trees", 5000), caller), "stopped by the user");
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
