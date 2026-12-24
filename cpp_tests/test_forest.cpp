#include "example.h"

#include "catch_amalgamated.hpp"

#include <cstring>

namespace {
// without the time of completion, bytes 14 to 21
std::vector<unsigned char> trees_of(const yarf::ForestModel& model) {
  std::vector<unsigned char> bytes = model.serialize();
  std::memset(bytes.data() + 14, 0, sizeof(double));
  return bytes;
}
}  // namespace

TEST_CASE("the same seed gives the same forest on 1 and 4 threads") {
  for (int num_classes : {0, 3}) {
    const yarf::TrainingData data = example_data(200, 4, num_classes);
    const auto one = example_forest(data, 20, 1), four = example_forest(data, 20, 4);
    CHECK(one->progress() == 20);
    CHECK(trees_of(*one) == trees_of(*four));
  }
}
