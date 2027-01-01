// Model matrices, new data and imputation
#include "yarf_data.h"

#include "catch_amalgamated.hpp"

using yarf::DataColumn;
using yarf::MISSING;

namespace {
DataColumn number(const std::string& name, std::vector<double> values) {
  DataColumn column;
  column.name = name;
  column.values = std::move(values);
  return column;
}
DataColumn factor(const std::string& name, std::vector<double> values, std::vector<std::string> levels) {
  DataColumn column = number(name, std::move(values));
  column.is_factor = true;
  column.levels = std::move(levels);
  return column;
}
std::vector<std::string> names_of(const yarf::ModelMatrix& m) {
  std::vector<std::string> names;
  for (const yarf::Feature& feature : m.features) {
    names.push_back(feature.name);
  }
  return names;
}
// NaN equals NaN here
void check_values(const std::vector<double>& values, const std::vector<double>& expected) {
  REQUIRE(values.size() == expected.size());
  for (std::size_t i = 0; i < values.size(); i++) {
    CAPTURE(i, values[i], expected[i]);
    CHECK((values[i] == expected[i] || (yarf::is_missing(values[i]) && yarf::is_missing(expected[i]))));
  }
}
}  // namespace

TEST_CASE("numbers come first, then a dummy for each level of each factor") {
  const auto m = yarf::model_matrix({factor("f", {1, 2, MISSING}, {"u", "v"}), number("a", {5, MISSING, 7})}, 3);
  CHECK(names_of(m) == std::vector<std::string>{"a", "f_u", "f_v"});
  check_values(m.x, {5, MISSING, 7, 1, 0, MISSING, 0, 1, MISSING});
  CHECK(m.features[1].column == 0);
  CHECK(m.features[1].level == 1);
  CHECK(m.features[0].level == 0);
}

TEST_CASE("new data are matched by the names of columns and the texts of levels") {
  const std::vector<DataColumn> training = {number("a", {}), factor("f", {}, {"u", "v"})};
  const auto features = yarf::model_matrix(training, 0).features;
  // other order of the columns and of the levels, a level that the training data do not have, and one that does not occur
  const auto m = yarf::match_new_data({factor("f", {1, 2, 3, MISSING}, {"new", "v", "u", "absent"}), number("a", {1, 2, 3, 4})}, 4,
                                      training, features);
  check_values(m.x, {1, 2, 3, 4, 0, 0, 1, MISSING, 0, 1, 0, MISSING});
  CHECK(m.ignored == std::vector<std::string>{"f_new"});
}

TEST_CASE("one new row gives the same values as within more rows") {
  const std::vector<DataColumn> training = {factor("f", {}, {"u", "v", "w"})};
  const auto features = yarf::model_matrix(training, 0).features;
  const auto one = yarf::match_new_data({factor("f", {1}, {"v"})}, 1, training, features);
  check_values(one.x, {0, 1, 0});
  CHECK(one.ignored.empty());
}

TEST_CASE("two columns whose dummies have the same name stay two features") {
  const std::vector<DataColumn> data = {factor("a", {1, 1}, {"b_c"}), factor("a_b", {1, 2}, {"c", "d"})};
  const auto m = yarf::model_matrix(data, 2);
  CHECK(names_of(m) == std::vector<std::string>{"a_b_c", "a_b_c", "a_b_d"});
  check_values(m.x, {1, 1, 1, 0, 0, 1});
  check_values(yarf::match_new_data(data, 2, data, m.features).x, m.x);
}

TEST_CASE("columns that new data lack or have in another type are errors") {
  const std::vector<DataColumn> training = {number("a", {}), factor("f", {}, {"u"})};
  const auto features = yarf::model_matrix(training, 0).features;
  CHECK_THROWS_WITH(yarf::match_new_data({number("a", {1})}, 1, training, features), Catch::Matchers::ContainsSubstring("\"f\""));
  CHECK_THROWS_WITH(yarf::match_new_data({factor("a", {1}, {"x"}), factor("f", {1}, {"u"})}, 1, training, features),
                    Catch::Matchers::ContainsSubstring("\"a\""));
  CHECK_THROWS(yarf::model_matrix({number("a", {1, 2})}, 3));
}

TEST_CASE("missing values are replaced by the mean or the most frequent level") {
  const std::vector<DataColumn> data = {number("a", {1, MISSING, 4}), factor("tied", {2, 1, MISSING}, {"p", "q"}),
                                        number("none", {MISSING, MISSING, MISSING}), factor("no value", {MISSING, MISSING, MISSING}, {"p", "q"})};
  const auto imputed = yarf::impute(data, data);
  REQUIRE(imputed.size() == 2);
  check_values(imputed[0].values, {1, 2.5, 4});
  check_values(imputed[1].values, {2, 1, 1});  // the first of the tied levels
}

TEST_CASE("the columns that missing values are taken from must have the same types and levels") {
  const std::vector<DataColumn> numbers = {number("a", {1, MISSING, 3})}, levels = {factor("a", {1, MISSING, 2}, {"p", "q"})};
  CHECK_THROWS(yarf::impute(levels, numbers));
  CHECK_THROWS(yarf::impute(numbers, levels));
  CHECK_THROWS(yarf::impute(levels, {factor("a", {1, 1, 3}, {"p", "q", "r"})}));
  CHECK_THROWS(yarf::impute(levels, {factor("a", {1, 1, 2}, {"q", "p"})}));
  CHECK_NOTHROW(yarf::impute(levels, levels));
}

TEST_CASE("the mean of infinite values is infinite") {
  const double INF = std::numeric_limits<double>::infinity();
  const std::vector<DataColumn> data = {number("a", {1, INF, MISSING})};
  const auto imputed = yarf::impute(data, data);
  REQUIRE(imputed.size() == 1);
  check_values(imputed[0].values, {1, INF, INF});
}

TEST_CASE("a column with both infinities has no mean, but is imputed") {
  const double INF = std::numeric_limits<double>::infinity();
  const auto one = [](const std::vector<double>& values) {
    const std::vector<DataColumn> data = {number("a", values)};
    const auto imputed = yarf::impute(data, data);
    REQUIRE(imputed.size() == 1);
    return imputed[0].values;
  };
  check_values(one({1, -INF, MISSING, INF, 4}), {1, -INF, 2.5, INF, 4});  // the mean of the others
  check_values(one({INF, MISSING, -INF, INF}), {INF, 0, -INF, INF});
}

TEST_CASE("the features are grouped by the columns they come from") {
  CHECK(yarf::feature_groups({0, 2, 1, 1}, 4) == std::vector<std::vector<int>>{{0}, {2, 3}, {1}, {}});
}
