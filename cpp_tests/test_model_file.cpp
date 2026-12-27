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
  m.settings.max_depth = 6;
  m.settings.min_leaf_size = 3;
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
  CHECK(back.settings.max_depth == 6);
  CHECK(back.settings.min_leaf_size == 3);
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

TEST_CASE("files of version 2, which had fewer settings, are still read") {
  yarf::ModelFile m = example_file();
  m.y_levels = {"a", "b"};
  for (double& y : m.y) {
    y = 1;
  }
  m.settings.max_depth = 0;
  m.settings.min_leaf_size = 1;
  m.settings.feature_weights.clear();
  m.settings.always_try.clear();
  const std::vector<unsigned char> now = yarf::write_model(m);
  // the new settings are two numbers and three empty lists of 4 bytes each, before the weights, which are 30 doubles
  yarf::Writer added, weights;
  added.put<std::int32_t>(0);
  added.put<std::int32_t>(1);
  for (int k = 0; k < 3; k++) {
    added.put<std::uint32_t>(0);
  }
  weights.put_all(m.weights);
  added.bytes.insert(added.bytes.end(), weights.bytes.begin(), weights.bytes.end());
  std::vector<unsigned char> before = now;
  const auto at = std::search(before.begin(), before.end(), added.bytes.begin(), added.bytes.end());
  REQUIRE(at != before.end());
  before.erase(at, at + 20);
  before[7] = '2';
  before = with_checksum(before);
  const yarf::ModelFile back = yarf::read_model(before.data(), before.size());
  CHECK(back.settings.max_depth == 0);
  CHECK(back.settings.min_leaf_size == 1);
  CHECK(yarf::write_model(back) == now);
  m.class_weights = {1, 2};
  const std::vector<unsigned char> weighted = yarf::write_model(m);
  CHECK(yarf::read_model(weighted.data(), weighted.size()).class_weights == m.class_weights);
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
           +[](yarf::ModelFile& m) { m.settings.max_depth = -1; }, +[](yarf::ModelFile& m) { m.settings.min_leaf_size = 0; },
           +[](yarf::ModelFile& m) { m.class_weights = {1}; }}) {
    yarf::ModelFile m = example_file();
    damage(m);
    const std::vector<unsigned char> wrong = yarf::write_model(m);
    CHECK_THROWS_WITH(yarf::read_model(wrong.data(), wrong.size()), ContainsSubstring("damaged"));
  }
}
