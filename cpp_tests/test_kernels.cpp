// The innermost loops. engine_test.cpp compares those that use AVX2 with the portable ones.
#include "example.h"

#include "catch_amalgamated.hpp"

#include <set>

TEST_CASE("means at a time are the same numbers as means one by one") {
  yarf::Random rng(5);
  for (int n : {1, 2, 3, 7, 100, 501}) {
    std::vector<double> wide, one(n);
    for (int i = 0; i < n * yarf::MEANS; i++) {
      wide.push_back((rng.rand() - 0.3) * (i % 3 == 0 ? 1e6 : 1));
    }
    for (const yarf::Kernels* kernels : {&yarf::kernels(), &yarf::portable_kernels()}) {
      double means[yarf::MEANS];
      kernels->means(wide.data(), n, means);
      for (int k = 0; k < yarf::MEANS; k++) {
        for (int i = 0; i < n; i++) {
          one[i] = wide[i * yarf::MEANS + k];
        }
        REQUIRE(means[k] == yarf::commons_mean(one.data(), n));
      }
    }
  }
}

TEST_CASE("few keys are sorted as by std::sort") {
  yarf::Random rng(8);
  std::vector<std::uint64_t> keys, buffer;
  const auto check = [&](const char* kind) {
    std::vector<std::uint64_t> expected = keys;
    std::sort(expected.begin(), expected.end());
    buffer.assign(keys.size(), 12345);  // whatever was there
    const std::size_t n = keys.size();
    const std::uint64_t* sorted = yarf::sort_few(keys.data(), buffer.data(), n);
    INFO(kind << ", n = " << n);
    REQUIRE((sorted == keys.data() || sorted == buffer.data()));
    REQUIRE(std::equal(expected.begin(), expected.end(), sorted));
  };
  const auto high = [](std::uint64_t rank, int position) { return (rank << 32) | static_cast<std::uint32_t>(position); };
  for (int n = 0; n <= 200; n++) {
    // key i of n, as the builder makes them: rank in the upper half, position in the lower one
    const std::vector<std::pair<const char*, std::function<std::uint64_t(int)>>> kinds = {
        {"random", [&](int i) { return high(rng.next() >> 33, i); }},
        {"ties", [&](int i) { return high(rng.rand_int(3), i); }},
        {"all ranks equal", [&](int i) { return high(7, i); }},
        {"ascending", [&](int i) { return high(i, i); }},
        {"descending", [&](int i) { return high(n - i, i); }},
        {"up and down", [&](int i) { return high(std::min(i, n - i), i); }},
        {"two interleaved", [&](int i) { return high(i % 2 == 0 ? i : 1000 + i, i); }},
        {"first half larger", [&](int i) { return high((i + n / 2) % std::max(n, 1), i); }},
        {"one out of place", [&](int i) { return high(i == n / 3 ? 0xFFFFFFFFu : i, i); }},
        {"largest numbers", [&](int i) { return ~static_cast<std::uint64_t>(0) - static_cast<std::uint64_t>((i * 7919) % 211); }}};
    for (const auto& kind : kinds) {
      for (int repeat = 0; repeat < 20; repeat++) {
        keys.clear();
        for (int i = 0; i < n; i++) {
          keys.push_back(kind.second(i));
        }
        if (std::set<std::uint64_t>(keys.begin(), keys.end()).size() == keys.size()) {
          check(kind.first);
        }
      }
    }
  }
  // every order of up to 8 keys
  for (int n = 1; n <= 8; n++) {
    std::vector<std::uint64_t> order(n);
    for (int i = 0; i < n; i++) {
      order[i] = static_cast<std::uint64_t>(i) + 1;
    }
    do {
      keys = order;
      check("permutation");
    } while (std::next_permutation(order.begin(), order.end()));
  }
}

TEST_CASE("keys with few ranks are sorted as by std::sort") {
  yarf::Random rng(8);
  for (int num_ranks = 1; num_ranks <= yarf::FEW_RANKS; num_ranks++) {
    for (int n = 0; n <= 150; n++) {
      std::vector<std::uint64_t> keys(n), sorted(n);
      for (int i = 0; i < n; i++) {  // the position is in the lower half, as in a node
        const int rank = n % 3 == 0 ? num_ranks - 1 - i % num_ranks : rng.rand_int(num_ranks);
        keys[i] = static_cast<std::uint64_t>(rank) << 32 | static_cast<std::uint64_t>(i);
      }
      yarf::sort_on_few_ranks(keys.data(), sorted.data(), keys.size());
      std::sort(keys.begin(), keys.end());
      REQUIRE(sorted == keys);
    }
  }
}
