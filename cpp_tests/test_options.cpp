// Defaults, seeds and samples
#include "yarf_options.h"

#include "catch_amalgamated.hpp"

TEST_CASE("the defaults are Breiman's") {
  CHECK(yarf::default_mtry(10, true) == 3);
  CHECK(yarf::default_mtry(2, true) == 1);
  CHECK(yarf::default_mtry(10, false) == 3);
  CHECK(yarf::default_mtry(16, false) == 4);
  CHECK(yarf::default_nodesize(true) == 5);
  CHECK(yarf::default_nodesize(false) == 1);
}

TEST_CASE("the sample of a tree depends on its seed and not on the number of trees") {
  const auto many = yarf::bootstrap(50, 40, yarf::tree_seeds(7, 30)), few = yarf::bootstrap(50, 40, yarf::tree_seeds(7, 3));
  REQUIRE(many.size() == 30);
  CHECK(std::equal(few.begin(), few.end(), many.begin()));
  CHECK(many[0] != many[1]);
  CHECK(many != yarf::bootstrap(50, 40, yarf::tree_seeds(8, 30)));
  for (const std::vector<int>& sample : many) {
    CHECK(sample.size() == 40);
    CHECK(std::all_of(sample.begin(), sample.end(), [](int row) { return row >= 0 && row < 50; }));
  }
}

TEST_CASE("all rows are equally likely") {
  std::vector<double> counts(10, 0);
  for (const std::vector<int>& sample : yarf::bootstrap(10, 100, yarf::tree_seeds(1, 1000))) {
    for (int row : sample) {
      counts[row]++;
    }
  }
  double chi_squared = 0;
  for (double count : counts) {
    chi_squared += (count - 10000) * (count - 10000) / 10000;
  }
  CHECK(chi_squared < 33.7);  // the 0.9999 quantile with 9 degrees of freedom
}

TEST_CASE("the sample uses other random numbers than the growth of the tree") {
  yarf::Random growth(123), sampling = yarf::sampling_rng(123);
  int same = 0;
  for (int i = 0; i < 1000; i++) {
    same += growth.rand_int(1000) == sampling.rand_int(1000) ? 1 : 0;
  }
  CHECK(same < 10);
}

TEST_CASE("a stratified sample has the numbers of positives and negatives asked for") {
  const std::vector<int> positives = {1, 4, 6}, negatives = {0, 2, 3, 5};
  for (const std::vector<int>& sample : yarf::stratified_bootstrap(positives, negatives, 5, 2, yarf::tree_seeds(3, 20))) {
    REQUIRE(sample.size() == 7);
    CHECK(std::count_if(sample.begin(), sample.end(), [&](int row) {
            return std::find(positives.begin(), positives.end(), row) != positives.end();
          }) == 5);
  }
  CHECK_THROWS(yarf::stratified_bootstrap({}, negatives, 1, 2, yarf::tree_seeds(3, 20)));
  CHECK_THROWS(yarf::bootstrap(0, 3, yarf::tree_seeds(3, 20)));
}

TEST_CASE("the validation order has each row once, and depends on the seed only") {
  std::vector<int> order = yarf::validation_order(200, 3);
  CHECK(order == yarf::validation_order(200, 3));
  CHECK(order != yarf::validation_order(200, 4));
  CHECK_FALSE(std::is_sorted(order.begin(), order.end()));
  std::sort(order.begin(), order.end());
  for (int i = 0; i < 200; i++) {
    CHECK(order[i] == i);
  }
  CHECK(yarf::validation_order(0, 3).empty());
}

TEST_CASE("the validation order keeps clusters together, and a part of it has whole clusters") {
  std::vector<int> clusters;  // 20 clusters of 1, 2, 3, 4, 1, ... rows, apart in the data
  for (int k = 0; k < 4; k++) {
    for (int c = 0; c < 20; c++) {
      if (c % 4 >= k) {
        clusters.push_back(c);
      }
    }
  }
  const int n = static_cast<int>(clusters.size());
  REQUIRE(n == 50);
  const std::vector<int> order = yarf::validation_order(n, 3, clusters);
  CHECK(order == yarf::validation_order(n, 3, clusters));
  CHECK(order != yarf::validation_order(n, 4, clusters));
  std::vector<int> sorted = order;
  std::sort(sorted.begin(), sorted.end());
  int changes = 0;
  for (int i = 0; i < n; i++) {
    CHECK(sorted[i] == i);
    changes += i > 0 && clusters[order[i]] != clusters[order[i - 1]] ? 1 : 0;
  }
  CHECK(changes == 19);
  for (int wanted = 0; wanted <= n; wanted++) {
    const int size = yarf::validation_size(order, clusters, wanted);
    CHECK(yarf::validation_size(order, {}, wanted) == wanted);
    if (wanted == 0 || wanted == n) {
      CHECK(size == wanted);
      continue;
    }
    REQUIRE((size > 0 && size < n));  // neither part is empty
    CHECK(clusters[order[size - 1]] != clusters[order[size]]);
    CHECK(std::abs(size - wanted) <= 3);
    for (int other = 1; other < n; other++) {  // no other division is closer
      if (clusters[order[other - 1]] != clusters[order[other]]) {
        CHECK(std::abs(other - wanted) >= std::abs(size - wanted));
      }
    }
  }
  CHECK(yarf::validation_size({0, 1, 2}, {0, 0, 0}, 2) == 3);  // one cluster cannot be divided
}

TEST_CASE("the values that tuning tries begin with the default") {
  CHECK(yarf::mtrys_to_try(45, true) == std::vector<int>{15, 4, 6, 9, 22, 33, 45});
  CHECK(yarf::mtrys_to_try(4, false) == std::vector<int>{2, 1, 3, 4});
  CHECK(yarf::mtrys_to_try(1, true) == std::vector<int>{1});
  CHECK(yarf::nodesizes_to_try(1000, true) == std::vector<int>{5, 1, 10, 20, 40, 80});
  CHECK(yarf::nodesizes_to_try(100, false) == std::vector<int>{1, 5, 10, 20});
  CHECK(yarf::sample_fractions_to_try(500) == std::vector<double>{1, 0.2, 0.3, 0.5, 0.7, 1.5, 2});
  CHECK(yarf::sample_fractions_to_try(50) == std::vector<double>{1, 0.2, 0.3, 0.5, 0.7, 1.5});  // rows would be out of bag for too few trees
  CHECK(yarf::sample_fractions_to_try(5) == std::vector<double>{1, 0.2, 0.3, 0.5, 0.7});
  CHECK(yarf::max_leaves_to_try(500) == std::vector<int>{0, 8, 16, 32, 64});
  CHECK(yarf::max_leaves_to_try(20) == std::vector<int>{0});
  for (int p = 1; p < 300; p++) {
    for (bool regression : {true, false}) {
      const std::vector<int> values = yarf::mtrys_to_try(p, regression);
      CHECK(values[0] == yarf::default_mtry(p, regression));
      CHECK(*std::min_element(values.begin(), values.end()) >= 1);
      CHECK(*std::max_element(values.begin(), values.end()) == p);
    }
  }
}
