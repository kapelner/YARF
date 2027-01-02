// Writing and reading model files, also damaged ones
#include "yarf_bytes.h"
#include "yarf_model_file.h"

#include "example.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cstring>

using Catch::Matchers::ContainsSubstring;

namespace {

yarf::ModelFile example_file() {
  const yarf::TrainingData data = example_data(30, 2);
  yarf::ModelFile m;
  for (int j = 0; j < 2; j++) {
    yarf::DataColumn column;
    column.name = "x" + std::to_string(j);
    column.values.assign(data.X.col(j).data(), data.X.col(j).data() + 30);
    m.X.push_back(column);
  }
  m.X[1].values[4] = yarf::MISSING;
  yarf::DataColumn factor;
  factor.name = "f";
  factor.is_factor = true;
  factor.levels = {"u", "\xc3\xa9"};
  factor.values.assign(30, 2);
  m.X.push_back(factor);
  m.Xother.push_back(m.X[0]);
  m.y.assign(data.y.data(), data.y.data() + 30);
  m.settings.mtry = 2;
  m.settings.tolerance = 0.125;
  m.settings.missing_by_quantile = true;
  m.settings.max_leaves = 9;
  m.settings.trees_per_round = 4;
  m.settings.max_seconds = 1.5;
  m.settings.trim_alpha = 0.3;
  m.settings.shrink_lambda = 10;
  m.settings.sample_size = 20;
  m.settings.replace = false;
  m.settings.stratify_by_class = true;
  m.settings.stratum_sizes = {3, 4};
  m.strata = {factor};
  m.clusters = {factor};
  m.settings.max_depth = 6;
  m.settings.min_leaf_size = 3;
  m.settings.split_rule = yarf::SplitRule::EXTRATREES;
  m.settings.num_random_splits = 4;
  m.settings.monotone = {0, -1, 1};
  m.settings.interaction_groups = {{0, 1}, {1, 2}};
  m.settings.feature_penalties = {0, 0.5, 0.25};
  m.settings.feature_weights = {1, 0, 2.5, 2.5};
  m.settings.always_try = {1, 3};
  m.weights.assign(30, 0.5);
  m.seed = -5;
  m.tree_seeds = {1, (std::int64_t{1} << 53) - 1};
  m.bootstrap_indices = {{0, 29}, {5}};
  m.scripts = {{"oob_cost", "double oobCost(double, double);"}};
  m.shared_scripts = "int a;\n";
  m.output_names = {"p", "q"};
  m.r_options = {{"seed", "7"}};
  m.trees = {1, 2, 3};
  return m;
}

// a file whose checksum is right, so that only the content can be wrong
std::vector<unsigned char> with_checksum(std::vector<unsigned char> bytes) {
  bytes.resize(bytes.size() - 8);
  const std::uint64_t sum = yarf::fnv1a(bytes.data(), bytes.size());
  for (int i = 0; i < 8; i++) {
    bytes.push_back(static_cast<unsigned char>(sum >> (8 * i)));
  }
  return bytes;
}

}  // namespace

TEST_CASE("a model file gives back what was written") {
  const yarf::ModelFile m = example_file();
  const std::vector<unsigned char> bytes = yarf::write_model(m);
  CHECK(std::string(bytes.begin(), bytes.begin() + 8) == "YARFMOD3");
  const yarf::ModelFile back = yarf::read_model(bytes.data(), bytes.size());
  CHECK(yarf::write_model(back) == bytes);
  REQUIRE(back.X.size() == 3);
  CHECK(back.X[2].levels == m.X[2].levels);
  CHECK(back.X[2].is_factor);
  CHECK(back.X[0].values == m.X[0].values);
  CHECK(yarf::is_missing(back.X[1].values[4]));
  CHECK(back.y == m.y);
  CHECK(back.settings.mtry == 2);
  CHECK(back.settings.tolerance == 0.125);
  CHECK(back.settings.missing_by_quantile);
  CHECK(back.settings.max_leaves == 9);
  CHECK(back.settings.trees_per_round == 4);
  CHECK(back.settings.max_seconds == 1.5);
  CHECK(back.settings.trim_alpha == 0.3);
  CHECK(back.settings.shrink_lambda == 10);
  CHECK(back.settings.sample_size == 20);
  CHECK_FALSE(back.settings.replace);
  CHECK(back.settings.stratify_by_class);
  CHECK(back.settings.stratum_sizes == m.settings.stratum_sizes);
  CHECK(back.strata.at(0).values == m.strata[0].values);
  CHECK(back.clusters.at(0).levels == m.clusters[0].levels);
  CHECK(back.settings.max_depth == 6);
  CHECK(back.settings.min_leaf_size == 3);
  CHECK(back.settings.split_rule == yarf::SplitRule::EXTRATREES);
  CHECK(back.settings.num_random_splits == 4);
  CHECK(back.settings.monotone == m.settings.monotone);
  CHECK(back.settings.interaction_groups == m.settings.interaction_groups);
  CHECK(back.settings.feature_penalties == m.settings.feature_penalties);
  CHECK(back.settings.feature_weights == m.settings.feature_weights);
  CHECK(back.settings.always_try == m.settings.always_try);
  CHECK(back.weights == m.weights);
  CHECK(back.seed == -5);
  CHECK(back.tree_seeds == m.tree_seeds);
  CHECK(back.bootstrap_indices == m.bootstrap_indices);
  CHECK(back.scripts[0].code == m.scripts[0].code);
  CHECK(back.r_options == m.r_options);
  CHECK(back.output_names == m.output_names);
  CHECK(back.trees == m.trees);
}

TEST_CASE("a file of version 2, which had fewer settings, can still be read") {
  yarf::ModelFile m = example_file();
  m.settings.sample_size = 0;
  m.settings.max_seconds = m.settings.trim_alpha = m.settings.shrink_lambda = 0;
  m.settings.replace = true;
  m.settings.stratify_by_class = false;
  m.settings.stratum_sizes.clear();
  m.strata.clear();
  m.clusters.clear();
  m.settings.max_depth = 0;
  m.settings.min_leaf_size = 1;
  m.settings.split_rule = yarf::SplitRule::USUAL;
  m.settings.num_random_splits = 1;
  m.settings.monotone.clear();
  m.settings.interaction_groups.clear();
  m.settings.feature_penalties.clear();
  m.settings.feature_weights.clear();
  m.settings.always_try.clear();
  const std::vector<unsigned char> bytes = yarf::write_model(m);
  // where these settings begin: a file with another size of the samples differs there first
  yarf::ModelFile other = m;
  other.settings.sample_size = 1;
  const std::vector<unsigned char> different = yarf::write_model(other);
  const auto at = std::mismatch(bytes.begin(), bytes.end(), different.begin()).first;
  std::vector<unsigned char> old(bytes.begin(), at);
  old.insert(old.end(), at + (4 + 1 + 1 + 4 + 4 + 4 + 3 * 8) + (2 * 4 + 3 * 4) + 2 * 4 + 3 * 4 + 2 * 4, bytes.end());
  old[7] = '2';
  old = with_checksum(old);
  CHECK(yarf::write_model(yarf::read_model(old.data(), old.size())) == bytes);
}

TEST_CASE("a model file has the weights of the classes") {
  yarf::ModelFile m = example_file();
  m.y_levels = {"a", "b"};
  m.y.assign(m.y.size(), 1);
  m.class_weights = {1, 2};
  const std::vector<unsigned char> weighted = yarf::write_model(m);
  CHECK(yarf::read_model(weighted.data(), weighted.size()).class_weights == m.class_weights);
}

TEST_CASE("a model file has the correction of the probabilities, if it makes sense") {
  yarf::ModelFile m = example_file();
  m.y_levels = {"a", "b"};
  m.y.assign(m.y.size(), 1);
  m.calibration.method = yarf::CalibrationMethod::ISOTONIC;
  m.calibration.curves = {{{0.1, 0.4, 0.9, 0, 0.5, 1}}};
  const std::vector<unsigned char> bytes = yarf::write_model(m);
  const yarf::ModelFile back = yarf::read_model(bytes.data(), bytes.size());
  CHECK(back.calibration.method == yarf::CalibrationMethod::ISOTONIC);
  CHECK(back.calibration.curves.at(0).numbers == m.calibration.curves[0].numbers);
  CHECK(yarf::write_model(back) == bytes);
  for (const std::vector<double>& numbers : std::vector<std::vector<double>>{{}, {0.1}, {0.1, 0.4, 0.9, 0, 0.5}, {0.4, 0.1, 0, 1}, {0.1, 0.4, 1, 0}, {0.1, 1.5}, {0.1, NAN}}) {
    m.calibration.curves = {{numbers}};
    const std::vector<unsigned char> wrong = yarf::write_model(m);
    CHECK_THROWS_WITH(yarf::read_model(wrong.data(), wrong.size()), ContainsSubstring("damaged"));
  }
}

TEST_CASE("the line of a regression is kept, and one that makes no sense is refused") {
  yarf::ModelFile m = example_file();
  m.calibration.method = yarf::CalibrationMethod::LINE;
  m.calibration.curves = {{{-0.5, 1.25}}};
  const std::vector<unsigned char> bytes = yarf::write_model(m);
  const yarf::ModelFile back = yarf::read_model(bytes.data(), bytes.size());
  CHECK(back.calibration.method == yarf::CalibrationMethod::LINE);
  CHECK(back.calibration.curves.at(0).numbers == m.calibration.curves[0].numbers);
  CHECK(yarf::write_model(back) == bytes);
  m.calibration.curves = {{{0, -1}}};
  const std::vector<unsigned char> wrong = yarf::write_model(m);
  CHECK_THROWS_WITH(yarf::read_model(wrong.data(), wrong.size()), ContainsSubstring("damaged"));
}

TEST_CASE("numbers are written with the lowest byte first") {
  yarf::Writer out;
  out.put<std::int32_t>(258);
  out.put<double>(1.0);
  CHECK(out.bytes == std::vector<unsigned char>{2, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0xF0, 0x3F});
}

TEST_CASE("every cut and every changed byte is noticed") {
  const std::vector<unsigned char> bytes = yarf::write_model(example_file());
  for (std::size_t size = 0; size < bytes.size(); size++) {
    CHECK_THROWS_AS(yarf::read_model(bytes.data(), size), std::runtime_error);
  }
  for (std::size_t at = 0; at < bytes.size(); at++) {
    std::vector<unsigned char> changed = bytes;
    changed[at] ^= 0x41;
    CHECK_THROWS_AS(yarf::read_model(changed.data(), changed.size()), std::runtime_error);
  }
}

TEST_CASE("a file with a right checksum and wrong content does no harm") {
  // any 4 bytes set to a huge number: as a length, it must be refused before memory is asked for
  const std::vector<unsigned char> bytes = yarf::write_model(example_file());
  for (std::size_t at = 8; at + 12 < bytes.size(); at++) {
    std::vector<unsigned char> changed = bytes;
    std::memset(changed.data() + at, 0xFF, 4);
    changed = with_checksum(changed);
    try {
      yarf::read_model(changed.data(), changed.size());
    } catch (const std::runtime_error&) {
    }
  }
  for (void (*damage)(yarf::ModelFile&) : {
           +[](yarf::ModelFile& m) { m.y.pop_back(); }, +[](yarf::ModelFile& m) { m.X[0].values.pop_back(); },
           +[](yarf::ModelFile& m) { m.X[2].values[0] = 3; }, +[](yarf::ModelFile& m) { m.bootstrap_indices[0][0] = 30; },
           +[](yarf::ModelFile& m) { m.bootstrap_indices.pop_back(); }, +[](yarf::ModelFile& m) { m.other_indices = {{1}}; },
           +[](yarf::ModelFile& m) { m.settings.mtry = 0; }, +[](yarf::ModelFile& m) { m.y_levels = {"a"}; },
           +[](yarf::ModelFile& m) { m.X.clear(); }, +[](yarf::ModelFile& m) { m.weights.pop_back(); },
           +[](yarf::ModelFile& m) { m.weights[3] = -1; }, +[](yarf::ModelFile& m) { m.settings.max_leaves = -1; },
           +[](yarf::ModelFile& m) { m.clusters[0].values[2] = yarf::MISSING; }, +[](yarf::ModelFile& m) { m.strata[0].is_factor = false; },
           +[](yarf::ModelFile& m) { m.strata.push_back(m.strata[0]); }, +[](yarf::ModelFile& m) { m.settings.sample_size = -1; }, +[](yarf::ModelFile& m) { m.settings.max_seconds = -1; },
           +[](yarf::ModelFile& m) { m.settings.max_depth = -1; }, +[](yarf::ModelFile& m) { m.settings.min_leaf_size = 0; }, +[](yarf::ModelFile& m) { m.settings.num_random_splits = 0; },
           +[](yarf::ModelFile& m) { m.settings.split_rule = static_cast<yarf::SplitRule>(99); },
           +[](yarf::ModelFile& m) { m.class_weights = {1}; }, +[](yarf::ModelFile& m) { m.calibration.method = static_cast<yarf::CalibrationMethod>(3); },
           +[](yarf::ModelFile& m) { m.calibration.method = yarf::CalibrationMethod::LOGISTIC; }, +[](yarf::ModelFile& m) { m.calibration.curves = {{{0, 1}}}; }}) {
    yarf::ModelFile m = example_file();
    damage(m);
    const std::vector<unsigned char> wrong = yarf::write_model(m);
    CHECK_THROWS_WITH(yarf::read_model(wrong.data(), wrong.size()), ContainsSubstring("damaged"));
  }
}
