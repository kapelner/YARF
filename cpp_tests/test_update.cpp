// Trees that are updated for other observations must be the trees that are built from them, bit for bit: see "Updates" in yarf_forest.h
#include "example.h"
#include "yarf_conformal.h"
#include "yarf_oob.h"
#include "yarf_oob_intervals.h"
#include "yarf_options.h"

#include "catch_amalgamated.hpp"

#include <numeric>
#include <algorithm>
#include <cmath>
#include <functional>
#include <limits>

using namespace yarf;

namespace {

// Without the time of completion, bytes 14 to 21. All else is there: which nodes are split, the features and values, the predictions and costs of all nodes, and the observations of each leaf in their order
std::vector<unsigned char> bytes_of(const ForestModel& model) {
  std::vector<unsigned char> bytes = model.serialize();
  std::fill_n(bytes.begin() + 14, sizeof(double), static_cast<unsigned char>(0));
  return bytes;
}

void build(ForestModel& model, int num_threads) {
  model.build(num_threads);
  model.wait(no_poll);
}

bool same_numbers(const std::vector<double>& a, const std::vector<double>& b) {
  return a.size() == b.size() && std::equal(a.begin(), a.end(), b.begin(), [](double x, double y) { return x == y || (is_missing(x) && is_missing(y)); });
}

enum Kind { SMOOTH, JUMP, NOISE, TIES, TWINS, WHOLE, LARGE, SPARSE, NUM_KINDS };

// Many rows, of which the forests get some
TrainingData pool_of(int n, int p, int kind, int seed) {
  Random rng(seed);
  TrainingData data = example_data(n, p, 0, seed);
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < p; j++) {
      if (kind == TIES || kind == WHOLE) {
        data.X(i, j) = j % 3 == 0 ? rng.rand_int(2) : j % 3 == 1 ? std::floor(20 * data.X(i, j)) : std::round(data.X(i, j) * 200) / 200;
      }
      if (kind == SPARSE) {  // one feature varies in most nodes, the others are constant in many or all of them
        data.X(i, j) = j == 1 ? data.X(i, j) : j == 2 ? 7 : j == 3 ? data.X(i, j) > 0.998 : j == 4 ? std::floor(1.02 * data.X(i, j)) : rng.rand_int(3) == 0;
      }
      if (kind == TWINS && j % 2 == 1) {
        data.X(i, j) = j % 4 == 1 ? data.X(i, j - 1) : -data.X(i, j - 1);  // the same splits twice, with rows in the same or the opposite order
      }
    }
    const double noise = rng.rand() + rng.rand() + rng.rand() - 1.5, x0 = data.X(i, 0), x1 = data.X(i, 1), x2 = data.X(i, 2);
    double& y = data.y[i];
    y = kind == JUMP ? (x0 > 0.3 ? 4 : 0) + (x1 > 0.6 ? 2 : 0) + noise : kind == NOISE ? noise : std::sin(6 * x0) + 2 * x1 * x2 + 0.5 * noise;
    y = kind == WHOLE ? std::floor(4 * noise) : kind == LARGE ? 1e7 + 1e-3 * y : y;
  }
  return data;
}

TrainingData rows_of(const TrainingData& data, const std::vector<int>& rows) {
  TrainingData part = data;
  part.n = static_cast<int>(rows.size());
  part.X.resize(part.n, data.p);
  part.y.resize(part.n);
  part.Xother.resize(part.n, 0);
  for (int i = 0; i < part.n; i++) {
    part.X.row(i) = data.X.row(rows[i]);
    part.y[i] = data.y[rows[i]];
  }
  return part;
}

Settings plain(int n, int mtry) {
  Settings settings;
  settings.sample_size = n;
  settings.mtry = mtry;
  settings.nodesize = 5;
  settings.poisson_bootstrap = settings.draws_by_node = true;
  return settings;
}

// the change to the rows `kept` of the model and the rows `added` of the pool
Refit change_to(const std::vector<int>& kept, const TrainingData& pool, const std::vector<int>& added) {
  std::shared_ptr<OtherRows> rows(new OtherRows());
  rows->kept = kept;
  rows->num_new = static_cast<int>(added.size());
  const TrainingData extra = rows_of(pool, added);
  rows->X.assign(extra.X.data(), extra.X.data() + extra.X.size());
  rows->y.assign(extra.y.data(), extra.y.data() + extra.n);
  Refit change;
  change.rows = rows;
  return change;
}

std::vector<int> all_but(int n, int num, Random& rng) {
  std::vector<char> gone(static_cast<std::size_t>(n), 0);
  for (int k = 0; k < num; k++) {
    gone[static_cast<std::size_t>(rng.rand_int(n))] = 1;
  }
  std::vector<int> kept;
  for (int i = 0; i < n; i++) {
    if (!gone[static_cast<std::size_t>(i)]) {
      kept.push_back(i);
    }
  }
  return kept;
}

struct Totals {
  long long forests = 0, nodes = 0, confirmed = 0, searched = 0;
};

// The out-of-bag predictions as they are defined: the mean over the trees that have not seen the row, by looking for each leaf from the root on. The mean is that of predict() for a forest of these trees only
std::vector<double> oob_by_hand(ForestModel& model) {
  const std::size_t n = static_cast<std::size_t>(model.n()), num_trees = static_cast<std::size_t>(model.num_trees());
  std::vector<double> of_trees(n * num_trees), result(n, MISSING), y_hats;
  model.predict_all_trees(model.data().X.data(), model.n(), true, of_trees.data(), 1, no_poll);
  for (std::size_t i = 0; i < n; i++) {
    y_hats.clear();
    for (std::size_t t = 0; t < num_trees; t++) {
      if (!is_missing(of_trees[t * n + i])) {
        y_hats.push_back(of_trees[t * n + i]);
      }
    }
    if (!y_hats.empty()) {
      result[i] = commons_mean(y_hats.data(), static_cast<int>(y_hats.size()));
    }
  }
  return result;
}

// Updates a forest several times and compares it each time with one from scratch
void check_stream(const TrainingData& pool, Settings settings, int start, int num_trees, int steps, int most_added, int most_removed, int seed, Totals& totals) {
  Random rng(seed);
  std::vector<int> first(static_cast<std::size_t>(start));
  for (int i = 0; i < start; i++) {
    first[static_cast<std::size_t>(i)] = i;
  }
  int next = start;
  std::unique_ptr<ForestModel> model(new ForestModel(rows_of(pool, first), settings, {}, {}, tree_seeds(seed, num_trees), seed));
  build(*model, 2);
  for (int step = 0; step < steps; step++) {
    const std::vector<int> kept = all_but(model->n(), most_removed > 0 ? rng.rand_int(most_removed + 1) : 0, rng);
    std::vector<int> added;
    for (int num = most_added > 0 ? rng.rand_int(most_added + 1) : 0; num > 0 && next < pool.n; num--) {
      added.push_back(next++);
    }
    const Refit change = change_to(kept, pool, added);
    std::unique_ptr<ForestModel> updated = model->prepare_refit(change);
    const std::unique_ptr<ForestModel> expected = model->prepare_refit(change);
    if (step % 3 == 1) {
      model->tree(0);  // makes the nodes of a tree again
    }
    REQUIRE(updated->update_from(*model, kept));
    build(*updated, 1 + step % 4);
    build(*expected, 3);
    INFO("step " << step << ", " << added.size() << " added, " << model->n() - static_cast<int>(kept.size()) << " removed");
    REQUIRE((bytes_of(*updated) == bytes_of(*expected)));
    FeatureRanks ranks;
    ranks.compute(expected->data());
    REQUIRE((updated->ranks() == ranks));  // also for the next step, which begins with them
    REQUIRE((expected->ranks() == ranks));
    for (int t = 0; t < num_trees; t++) {
      REQUIRE((updated->sample_of(t) == expected->sample_of(t)));
      const ForestModel::TreeShape a = updated->shape_of(t), b = expected->shape_of(t);
      REQUIRE((a.num_nodes == b.num_nodes && a.num_leaves == b.num_leaves && a.max_depth == b.max_depth));
    }
    // With the leaves of the old forest, if it has them, and then again with its own. Every third forest is not asked, so that the next one has nothing to begin with
    if (step % 3 != 2) {
      const std::vector<double> by_hand = oob_by_hand(*expected);
      REQUIRE(same_numbers(updated->predict_out_of_bag(1 + step % 4, no_poll), by_hand));
      REQUIRE(same_numbers(updated->predict_out_of_bag(2, no_poll), by_hand));
      REQUIRE(same_numbers(expected->predict_out_of_bag(3, no_poll), by_hand));
      const OobSummary a = oob_summary(*updated, 0, nullptr, false, 2, no_poll), b = oob_summary(*expected, 0, nullptr, false, 1, no_poll);
      REQUIRE((a.num_missing == b.num_missing && a.l1 == b.l1 && a.l2 == b.l2 && a.pseudo_rsq == b.pseudo_rsq));
      if (step > 0 && step % 3 == 1) {
        REQUIRE(updated->update_counts().walked < static_cast<long long>(updated->n()) * num_trees);
      }
    }
    if (step % 5 == 0) {
      const int num = std::min(200, pool.n);
      const TrainingData some = [&] {
        std::vector<int> rows(static_cast<std::size_t>(num));
        for (int i = 0; i < num; i++) {
          rows[static_cast<std::size_t>(i)] = pool.n - 1 - i;
        }
        return rows_of(pool, rows);
      }();
      REQUIRE(same_numbers(updated->predict(some.X.data(), num, 2, no_poll), expected->predict(some.X.data(), num, 1, no_poll)));
    }
    totals.forests++;
    totals.nodes += updated->update_counts().nodes;
    totals.confirmed += updated->update_counts().confirmed;
    totals.searched += updated->update_counts().searched;
    model = std::move(updated);
  }
}

}  // namespace

TEST_CASE("updated forests are those that are built from scratch") {
  Totals totals;
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    const TrainingData pool = pool_of(2600, 6, kind, 31 + kind);
    for (int variant = 0; variant < 8; variant++) {
      Settings settings = plain(700, variant == 0 || variant == 6 ? 1 : variant == 1 ? 6 : variant == 7 ? 2 : 3);
      settings.redraw_constant = variant >= 6;
      settings.nodesize = variant == 2 ? 1 : 5;
      settings.max_depth = variant == 3 ? 5 : 0;
      settings.sample_size = variant == 4 ? 350 : variant == 5 ? 1400 : 700;
      INFO("kind " << kind << ", variant " << variant);
      check_stream(pool, settings, 700, 4, 12, 3, 0, 100 + variant, totals);     // a few come
      check_stream(pool, settings, 700, 4, 8, 0, 3, 200 + variant, totals);      // a few go
      check_stream(pool, settings, 700, 4, 10, 60, 40, 300 + variant, totals);   // both, in larger numbers
      check_stream(pool, settings, 300, 3, 4, 500, 100, 400 + variant, totals);  // more than there were
    }
  }
  CHECK(totals.forests == 8 * 8 * 34);
  CHECK(totals.confirmed > 0);
}

TEST_CASE("large nodes are updated without searching them, and the forest is still the same") {
  for (int kind : {SMOOTH, JUMP, NOISE, TIES}) {
    const TrainingData pool = pool_of(9000, 10, kind, 5);
    Totals totals;
    check_stream(pool, plain(8000, 3), 8000, 4, 25, 1, 1, 6, totals);
    INFO("kind " << kind << ": " << totals.confirmed << " of " << totals.nodes);
    CHECK(totals.confirmed > 200);
    check_stream(pool, plain(8000, 3), 8000, 4, 6, 100, 50, 7, totals);
  }
}

TEST_CASE("intervals and quantiles of updated forests are those of forests from scratch") {
  const TrainingData pool = pool_of(700, 4, SMOOTH, 14);
  std::vector<int> first(400), asked(50);
  for (int i = 0; i < 400; i++) {
    first[static_cast<std::size_t>(i)] = i;
  }
  for (int i = 0; i < 50; i++) {
    asked[static_cast<std::size_t>(i)] = 650 + i;
  }
  const TrainingData some = rows_of(pool, asked);
  std::unique_ptr<ForestModel> model(new ForestModel(rows_of(pool, first), plain(400, 2), {}, {}, tree_seeds(6, 60), 6));
  build(*model, 2);
  Random rng(6);
  for (int step = 0; step < 6; step++) {
    const std::vector<int> kept = all_but(model->n(), 3, rng);
    const Refit change = change_to(kept, pool, {400 + 2 * step, 401 + 2 * step});
    std::unique_ptr<ForestModel> updated = model->prepare_refit(change);
    const std::unique_ptr<ForestModel> expected = model->prepare_refit(change);
    REQUIRE(updated->update_from(*model, kept));
    build(*updated, 2);
    build(*expected, 2);
    const ConformalIntervals a = conformal_intervals(*updated, some.X.data(), 50, 0.9, 2, no_poll), b = conformal_intervals(*expected, some.X.data(), 50, 0.9, 1, no_poll);
    CHECK((same_numbers(a.lower, b.lower) && same_numbers(a.upper, b.upper) && a.num_units == b.num_units && a.num_never_out == b.num_never_out));
    CHECK(std::isfinite(a.lower[0]));
    CHECK(same_numbers(oob_intervals(*updated, some.X.data(), 50, 0.9, 2, no_poll).values, oob_intervals(*expected, some.X.data(), 50, 0.9, 1, no_poll).values));
    CHECK(same_numbers(updated->quantiles(some.X.data(), 50, {0, 0.1, 0.5, 1}, 2, no_poll), expected->quantiles(some.X.data(), 50, {0, 0.1, 0.5, 1}, 1, no_poll)));
    model = std::move(updated);
  }
}

TEST_CASE("nodes whose features were constant are looked at again when they get observations") {
  // mtry = 1 and one feature of three that varies: many trees are only a root, until an observation comes whose other features are not 0
  TrainingData pool = pool_of(900, 3, SMOOTH, 3);
  for (int i = 0; i < pool.n; i++) {
    pool.X(i, 1) = i >= 600 && i % 5 == 0;
    pool.X(i, 2) = i == 605;
  }
  for (bool redraw : {false, true}) {
    Settings settings = plain(600, 1);
    settings.redraw_constant = redraw;
    std::vector<int> first(600), one(1);
    for (int i = 0; i < 600; i++) {
      first[static_cast<std::size_t>(i)] = i;
    }
    std::unique_ptr<ForestModel> model(new ForestModel(rows_of(pool, first), settings, {}, {}, tree_seeds(4, 12), 4));
    build(*model, 1);
    const auto num_roots = [&] {
      int num = 0;
      for (int t = 0; t < 12; t++) {
        num += model->shape_of(t).num_nodes == 1;
      }
      return num;
    };
    CHECK((num_roots() == 0) == redraw);
    const int before = num_roots();
    int fewest = before;
    // it comes, and goes again
    for (int step = 0; step < 24; step++) {
      std::vector<int> kept, added;
      const bool back = step >= 12;
      for (int i = 0; i < model->n() - (back ? 1 : 0); i++) {
        kept.push_back(i);
      }
      if (!back) {
        added.push_back(600 + step);
      }
      const Refit change = change_to(kept, pool, added);
      std::unique_ptr<ForestModel> updated = model->prepare_refit(change);
      const std::unique_ptr<ForestModel> expected = model->prepare_refit(change);
      REQUIRE(updated->update_from(*model, kept));
      build(*updated, 2);
      build(*expected, 2);
      REQUIRE((bytes_of(*updated) == bytes_of(*expected)));
      model = std::move(updated);
      fewest = std::min(fewest, num_roots());
    }
    CHECK(num_roots() == before);
    CHECK((fewest < before) == !redraw);
  }
}

TEST_CASE("an update never does much more than building, whatever changes and however few trees there are") {
  Totals totals;
  for (int kind : {SMOOTH, NOISE, WHOLE}) {
    const TrainingData pool = pool_of(6000, 6, kind, 8);
    for (int num_trees : {1, 2, 9}) {
      check_stream(pool, plain(1500, 2), 1500, num_trees, 3, 3000, 1500, 10 + num_trees, totals);
      check_stream(pool, plain(1500, 2), 1500, num_trees, 5, 2, 2, 20 + num_trees, totals);
    }
    for (int num_new : {1, 15, 150, 1500}) {
      std::vector<int> first(1500), added(static_cast<std::size_t>(num_new));
      for (int i = 0; i < 1500; i++) {
        first[static_cast<std::size_t>(i)] = i;
      }
      for (int i = 0; i < num_new; i++) {
        added[static_cast<std::size_t>(i)] = 1500 + i;
      }
      std::unique_ptr<ForestModel> model(new ForestModel(rows_of(pool, first), plain(1500, 2), {}, {}, tree_seeds(3, 5), 3));
      build(*model, 1);
      for (int again = 0; again < 2; again++) {  // the second time with bounds
        std::vector<int> kept(static_cast<std::size_t>(model->n()));
        for (int i = 0; i < model->n(); i++) {
          kept[static_cast<std::size_t>(i)] = i;
        }
        for (int& row : added) {
          row += again * num_new;
        }
        std::unique_ptr<ForestModel> updated = model->prepare_refit(change_to(kept, pool, added));
        REQUIRE(updated->update_from(*model, kept));
        build(*updated, 1);
        long long in_all_nodes = 0;
        for (int t = 0; t < 5; t++) {
          updated->with_nodes(t, [&](Node& root) {
            std::vector<const Node*> todo(1, &root);
            while (!todo.empty()) {
              const Node* node = todo.back();
              todo.pop_back();
              in_all_nodes += node->nodeSize();
              if (!node->is_leaf) {
                todo.push_back(node->left);
                todo.push_back(node->right);
              }
            }
          });
        }
        const UpdateCounts& counts = updated->update_counts();
        INFO("kind " << kind << ", " << num_new << " added");
        CHECK(counts.searched <= in_all_nodes);  // no node is searched twice
        CHECK(counts.in_vain <= in_all_nodes / 5);
        CHECK((num_new < 150 || (counts.in_vain == 0 && updated->bytes_of_blocks() == 0)));
        CHECK((num_new > 1 || kind != SMOOTH || counts.searched < in_all_nodes / 3));  // without a signal, one observation can change a split near the root
        model = std::move(updated);
      }
    }
  }
}

TEST_CASE("leaves that were shrunk are the same again when this is undone, so they can be taken over") {
  const TrainingData pool = pool_of(900, 4, SMOOTH, 2);
  std::vector<int> rows(800);
  for (int i = 0; i < 800; i++) {
    rows[static_cast<std::size_t>(i)] = i;
  }
  const Settings settings = plain(800, 2);
  ForestModel old(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 6), 1), back(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 6), 1);
  build(old, 1);
  old.change_all_leaves(0, 5, 1);
  const Refit change = change_to(rows, pool, {800});
  CHECK_FALSE(old.prepare_refit(change)->update_from(old, rows));
  old.change_all_leaves(0, 0, 1);
  const std::vector<unsigned char> bytes = old.serialize();
  back.deserialize(bytes.data(), bytes.size());
  for (const ForestModel* from : {&old, &back}) {
    const std::unique_ptr<ForestModel> now = from->prepare_refit(change), scratch = from->prepare_refit(change);
    CHECK(now->update_from(*from, rows));
    build(*now, 1);
    build(*scratch, 1);
    CHECK((bytes_of(*now) == bytes_of(*scratch)));
  }
}

TEST_CASE("leaves of out-of-bag rows are only looked for where something has changed") {
  for (int kind : {SMOOTH, JUMP, NOISE, SPARSE}) {
    const TrainingData pool = pool_of(4100, 8, kind, 9);
    std::vector<int> rows(4000);
    for (int i = 0; i < 4000; i++) {
      rows[static_cast<std::size_t>(i)] = i;
    }
    std::unique_ptr<ForestModel> model(new ForestModel(rows_of(pool, rows), plain(4000, 3), {}, {}, tree_seeds(5, 10), 5));
    build(*model, 2);
    model->predict_out_of_bag(2, no_poll);
    long long walked = 0, searched = 0;
    for (int step = 0; step < 12; step++) {
      std::vector<int> kept(static_cast<std::size_t>(model->n()));
      for (int i = 0; i < model->n(); i++) {
        kept[static_cast<std::size_t>(i)] = i;
      }
      kept.erase(kept.begin() + 17 * step);
      std::unique_ptr<ForestModel> updated = model->prepare_refit(change_to(kept, pool, {4000 + step}));
      REQUIRE(updated->update_from(*model, kept));
      build(*updated, 1 + step % 3);
      REQUIRE(same_numbers(updated->predict_out_of_bag(2, no_poll), oob_by_hand(*updated)));
      walked += updated->update_counts().walked;
      searched += updated->update_counts().searched;
      model = std::move(updated);
    }
    INFO("kind " << kind << ": " << walked << " of about " << 12 * 10 * 1472);
    CHECK(walked > 0);
    CHECK((walked < 12 * 10 * 1472 / 3 || kind != SMOOTH));
  }
}

TEST_CASE("ranks from those of other rows are the same as after sorting") {
  const double INF = std::numeric_limits<double>::infinity();
  const std::vector<double> extreme = {-INF, -1.7e308, -1, std::nextafter(-1, 0), -5e-324, -0.0, 0.0, 5e-324, 0.25, std::nextafter(0.25, 1), std::nextafter(std::nextafter(0.25, 1), 1), 1e300, 1.7e308, INF};
  Random rng(12);
  int num_touching = 0, num_not = 0;
  for (int round = 0; round < 60; round++) {
    // continuous; ties; constant; extreme values and neighbors; two values, of which one is rare; 7 in all rows but the new ones
    const int p = 6;
    const auto value = [&](int j, bool is_new) {
      return j == 0 ? rng.rand() : j == 1 ? rng.rand_int(12) : j == 2 ? 3 : j == 3 ? extreme[static_cast<std::size_t>(rng.rand_int(round % 2 == 0 ? static_cast<int>(extreme.size()) : 4))] : j == 4 ? rng.rand() > 0.98 : is_new ? rng.rand_int(9) : 7;
    };
    TrainingData old;
    old.n = 1 + rng.rand_int(round % 3 == 0 ? 6000 : 40);  // the large ones use several threads
    if (round % 3 == 0) {
      old.n += 9000;
    }
    old.p = p;
    old.X.resize(old.n, p);
    for (int i = 0; i < old.n; i++) {
      for (int j = 0; j < p; j++) {
        old.X(i, j) = value(j, false);
      }
    }
    FeatureRanks ranks;
    ranks.compute(old, 3);
    for (int step = 0; step < 6; step++) {
      const double share = step == 2 ? 0 : step == 3 ? 1 : 0.9;  // of the rows that stay
      std::vector<int> new_rows;
      int num_kept = 0;
      for (int i = 0; i < old.n; i++) {
        new_rows.push_back(rng.rand() < share ? num_kept++ : -1);
      }
      TrainingData now;
      now.n = num_kept + (num_kept == 0 ? 1 : 0) + rng.rand_int(step == 4 ? 400 : 4);
      now.p = p;
      now.X.resize(now.n, p);
      for (int j = 0; j < p; j++) {
        for (int i = 0; i < old.n; i++) {
          if (new_rows[static_cast<std::size_t>(i)] >= 0) {
            now.X(new_rows[static_cast<std::size_t>(i)], j) = old.X(i, j);
          }
        }
        for (int i = num_kept; i < now.n; i++) {
          now.X(i, j) = value(j, true);
        }
      }
      FeatureRanks expected, found;
      expected.compute(now, 2);
      found.compute_from(ranks, old, new_rows, now, 1 + step % 4);
      INFO("round " << round << ", step " << step);
      REQUIRE((found == expected));
      (expected.any_touching() ? num_touching : num_not)++;
      ranks = found;
      old = now;
    }
  }
  CHECK(num_touching > 20);
  CHECK(num_not > 20);
}

TEST_CASE("only forests that can be updated keep something for it") {
  const TrainingData pool = pool_of(900, 4, SMOOTH, 2);
  std::vector<int> rows(800);
  for (int i = 0; i < 800; i++) {
    rows[static_cast<std::size_t>(i)] = i;
  }
  const auto kept_by = [&](const std::function<void(Settings&, TrainingData&)>& change) {
    Settings settings = plain(800, 2);
    TrainingData data = rows_of(pool, rows);
    change(settings, data);
    std::unique_ptr<ForestModel> model(new ForestModel(data, settings, {}, {}, tree_seeds(1, 3), 1));
    build(*model, 2);
    return model;
  };
  const std::unique_ptr<ForestModel> model = kept_by([](Settings&, TrainingData&) {});
  CHECK(model->ranks().bytes() >= 800 * 4 * sizeof(std::uint32_t));
  CHECK(model->bytes_of_oob_leaves() == 0);  // nobody has asked for out-of-bag results
  const std::vector<double> y_oob = model->predict_out_of_bag(2, no_poll);
  CHECK(model->bytes_of_oob_leaves() > 0);
  CHECK(model->bytes_of_oob_leaves() < 3 * 800 * sizeof(std::uint32_t) / 2);  // only the rows that are out of bag
  CHECK(kept_by([](Settings& s, TrainingData&) { s.poisson_bootstrap = false; })->ranks().empty());
  CHECK(kept_by([](Settings& s, TrainingData&) { s.max_leaves = 9; })->ranks().empty());
  CHECK(kept_by([](Settings&, TrainingData& d) { d.X(5, 1) = MISSING; })->ranks().empty());
  CHECK(kept_by([](Settings&, TrainingData& d) { d.X(3, 0) = std::nextafter(0.25, 1); d.X(4, 0) = std::nextafter(d.X(3, 0), 1); })->ranks().empty());
  // a new row with a missing value: the forest is built, and right
  TrainingData with_missing = pool;
  with_missing.X(800, 1) = MISSING;
  const Refit change = change_to(rows, with_missing, {800});
  const std::unique_ptr<ForestModel> now = model->prepare_refit(change), scratch = model->prepare_refit(change);
  now->update_from(*model, rows);
  build(*now, 1);
  build(*scratch, 1);
  CHECK((bytes_of(*now) == bytes_of(*scratch)));
  CHECK(now->ranks().empty());
  // nothing is in the file
  const std::vector<unsigned char> bytes = model->serialize();
  ForestModel back(rows_of(pool, rows), plain(800, 2), {}, {}, tree_seeds(1, 3), 1);
  back.deserialize(bytes.data(), bytes.size());
  CHECK(back.ranks().empty());
  CHECK(same_numbers(back.predict_out_of_bag(1, no_poll), y_oob));
  CHECK(back.bytes_of_oob_leaves() == 0);
  const std::unique_ptr<ForestModel> constrained = kept_by([](Settings& s, TrainingData&) { s.max_leaves = 9; });
  CHECK(same_numbers(constrained->predict_out_of_bag(2, no_poll), oob_by_hand(*constrained)));
  CHECK(constrained->bytes_of_oob_leaves() == 0);
  // leaves that are changed cannot be taken over
  model->change_all_leaves(0, 2, 1);
  CHECK(model->ranks().empty());
  CHECK(model->bytes_of_oob_leaves() == 0);
  CHECK(same_numbers(model->predict_out_of_bag(2, no_poll), oob_by_hand(*model)));
  model->change_all_leaves(0, 0, 1);
  CHECK(same_numbers(model->predict_out_of_bag(2, no_poll), y_oob));
}

TEST_CASE("a limit for what is kept for the next update changes only what is kept") {
  const int n = 3000, steps = 4;
  const TrainingData pool = pool_of(n + 40 * steps, 5, SMOOTH, 3);
  const double all = std::numeric_limits<double>::infinity();
  // the same chain of updates with this limit. Returns the most that was kept at any time
  const auto run = [&](double limit, int num_threads, std::vector<std::vector<unsigned char>>& forests, std::vector<std::vector<double>>& y_oobs) {
    std::vector<int> rows(n);
    std::iota(rows.begin(), rows.end(), 0);
    Settings settings = plain(n, 2);
    settings.max_bytes_for_updates = limit;
    std::unique_ptr<ForestModel> model(new ForestModel(rows_of(pool, rows), settings, {}, {}, tree_seeds(5, 12), 5));
    build(*model, num_threads);
    std::size_t most = 0;
    const auto look = [&] {
      for (int again = 0; again < 2; again++) {  // the second time with the leaves that were kept, if there are any
        y_oobs.push_back(model->predict_out_of_bag(num_threads, no_poll));
        const std::size_t kept = (model->ranks().empty() ? 0 : model->ranks().bytes()) + model->bytes_of_blocks() + model->bytes_of_oob_leaves();
        CHECK(static_cast<double>(kept) <= limit);
        most = std::max(most, kept);
      }
      forests.push_back(bytes_of(*model));
    };
    look();
    Random rng(7);
    for (int step = 0; step < steps; step++) {
      const std::vector<int> kept = all_but(model->n(), step, rng);
      std::vector<int> added(step == 2 ? 40 : 3);
      std::iota(added.begin(), added.end(), n + 40 * step);
      std::unique_ptr<ForestModel> next = model->prepare_refit(change_to(kept, pool, added));
      CHECK(next->update_from(*model, kept));
      build(*next, num_threads);
      CHECK(next->update_counts().nodes > 0);  // updated, whatever the limit
      model = std::move(next);
      look();
    }
    return most;
  };
  std::vector<std::vector<unsigned char>> forests;
  std::vector<std::vector<double>> y_oobs;
  const double needed = static_cast<double>(run(all, 1, forests, y_oobs));
  for (int num_threads : {1, 4}) {
    std::size_t before = 0;
    for (double limit : {0., 1000., 0.1 * needed, 0.3 * needed, 0.7 * needed, needed, all}) {
      std::vector<std::vector<unsigned char>> others;
      std::vector<std::vector<double>> other_y_oobs;
      const std::size_t kept = run(limit, num_threads, others, other_y_oobs);
      CHECK((others == forests));
      REQUIRE(other_y_oobs.size() == y_oobs.size());
      for (std::size_t k = 0; k < y_oobs.size(); k++) {
        CHECK(same_numbers(other_y_oobs[k], y_oobs[k]));
      }
      CHECK(kept >= before / 2);  // which trees find room depends on the threads
      CHECK((limit < 0.2 * needed || static_cast<double>(kept) > 0.5 * std::min(limit, needed)));  // the room is used
      before = kept;
    }
    CHECK(static_cast<double>(before) == needed);
  }
}

TEST_CASE("what cannot be updated is built") {
  const TrainingData pool = pool_of(300, 4, SMOOTH, 1);
  std::vector<int> rows(200), kept(200);
  for (int i = 0; i < 200; i++) {
    rows[static_cast<std::size_t>(i)] = kept[static_cast<std::size_t>(i)] = i;
  }
  const auto tries = [&](const std::function<void(Settings&, TrainingData&)>& change, bool expected) {
    Settings settings = plain(200, 2);
    TrainingData data = rows_of(pool, rows);
    change(settings, data);
    ForestModel old(data, settings, {}, {}, tree_seeds(1, 3), 1);
    build(old, 1);
    std::shared_ptr<OtherRows> other(new OtherRows());
    other->kept = kept;
    if (!data.weights.empty()) {
      other->weights = {};
    }
    Refit refit;
    refit.rows = other;
    const std::unique_ptr<ForestModel> now = old.prepare_refit(refit), scratch = old.prepare_refit(refit);
    CHECK(now->update_from(old, kept) == expected);
    build(*now, 2);
    build(*scratch, 2);
    CHECK((bytes_of(*now) == bytes_of(*scratch)));
    if (!expected) {
      CHECK(now->update_counts().searched == 0);
    }
  };
  tries([](Settings&, TrainingData&) {}, true);
  tries([](Settings& s, TrainingData&) { s.draws_by_node = false; }, false);
  tries([](Settings& s, TrainingData&) { s.poisson_bootstrap = false; }, false);
  tries([](Settings& s, TrainingData&) { s.max_leaves = 7; }, false);
  tries([](Settings& s, TrainingData&) { s.poisson_bootstrap = false; s.block_length = 10; s.oob_gap = 9; }, false);
  tries([](Settings& s, TrainingData&) { s.oob_gap = 2; }, true);
  tries([](Settings& s, TrainingData&) { s.poisson_bootstrap = s.replace = false; s.sample_size = 100; s.honest = true; }, false);
  tries([](Settings& s, TrainingData&) { s.min_leaf_size = 3; }, false);
  tries([](Settings& s, TrainingData&) { s.split_rule = SplitRule::EXTRATREES; }, false);
  tries([](Settings& s, TrainingData&) { s.split_rule = SplitRule::ABSOLUTE; }, false);
  tries([](Settings& s, TrainingData&) { s.monotone = {1, 0, 0, 0}; }, false);
  tries([](Settings& s, TrainingData&) { s.redraw_constant = true; }, true);
  tries([](Settings& s, TrainingData&) { s.feature_weights = {1, 2, 1, 1}; }, false);
  tries([](Settings& s, TrainingData&) { s.shrink_lambda = 3; }, false);
  tries([](Settings&, TrainingData& d) { d.weights.assign(200, 2.0); }, false);
  tries([](Settings&, TrainingData& d) { d.X(5, 1) = MISSING; }, false);
  tries([](Settings&, TrainingData& d) { d.y[5] = MISSING; }, false);
  tries([](Settings&, TrainingData& d) { d.is_a_regression = false; d.y = d.y.array().round().abs() + 1; }, false);
  // neighbors whose midpoint is rounded to the larger one are found when the forest is built
  CHECK((std::nextafter(0.25, 1) + std::nextafter(std::nextafter(0.25, 1), 1)) / 2 == std::nextafter(std::nextafter(0.25, 1), 1));
  tries([](Settings&, TrainingData& d) { d.X(3, 0) = std::nextafter(0.25, 1); d.X(4, 0) = std::nextafter(d.X(3, 0), 1); }, true);

  // rows that are not those of the old forest, and other seeds
  Settings settings = plain(200, 2);
  ForestModel old(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 3), 1);
  build(old, 1);
  TrainingData other = rows_of(pool, rows);
  other.X(7, 2) += 1;
  CHECK_FALSE(ForestModel(other, settings, {}, {}, tree_seeds(1, 3), 1).update_from(old, kept));
  other = rows_of(pool, rows);
  other.y[7] += 1;
  CHECK_FALSE(ForestModel(other, settings, {}, {}, tree_seeds(1, 3), 1).update_from(old, kept));
  ForestModel seeds(rows_of(pool, rows), settings, {}, {}, tree_seeds(2, 3), 1), expected(rows_of(pool, rows), settings, {}, {}, tree_seeds(2, 3), 1);
  CHECK(seeds.update_from(old, kept));  // but no tree has the same seed, so all are built
  build(seeds, 1);
  build(expected, 1);
  CHECK((bytes_of(seeds) == bytes_of(expected)));
  CHECK_THROWS(old.update_from(old, kept));
  // a custom function that is set at the last moment
  ForestModel hooked(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 3), 1), hooked_before(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 3), 1);
  const auto ones = [](Hooks& hooks) { hooks.make_node_to_leaf = +[](Node& node, bool& result, std::string&) { result = node.depth > 3; }; };
  CHECK(hooked.update_from(old, kept));
  hooked.set_hooks(ones);
  hooked_before.set_hooks(ones);
  build(hooked, 2);
  build(hooked_before, 2);
  CHECK(hooked.update_counts().searched == 0);
  CHECK((bytes_of(hooked) == bytes_of(hooked_before)));
  // more trees than the old forest has
  ForestModel more(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 6), 1), all(rows_of(pool, rows), settings, {}, {}, tree_seeds(1, 6), 1);
  CHECK(more.update_from(old, kept));
  build(more, 2);
  build(all, 2);
  CHECK((bytes_of(more) == bytes_of(all)));
}

TEST_CASE("with a gap around what the trees have seen, other observations are out of bag") {
  Totals totals;
  for (int gap : {1, 4}) {
    Settings settings = plain(300, 3);  // a part of them, or nothing is far from all others
    settings.oob_gap = gap;
    check_stream(pool_of(1500, 5, SMOOTH, 8), settings, 900, 5, 10, 20, 20, 40 + gap, totals);
    settings.sample_size = 500;
    check_stream(pool_of(1500, 5, SMOOTH, 9), settings, 900, 5, 10, 1, 1, 50 + gap, totals);  // few enough that the bounds are tried
  }
  CHECK(totals.forests == 40);
  CHECK(totals.confirmed > 0);
}

TEST_CASE("honest forests for other observations are those that are built from them") {
  const TrainingData pool = pool_of(500, 4, TIES, 3);
  std::vector<int> first(300), now, added;
  std::iota(first.begin(), first.end(), 0);
  std::vector<int> kept;
  for (int i = 0; i < 300; i++) {
    if (i % 7 != 2) {
      kept.push_back(i);
    }
  }
  for (int i = 300; i < 343; i++) {  // as many as are gone, so that the samples keep their size
    added.push_back(i);
  }
  now = kept;
  now.insert(now.end(), added.begin(), added.end());
  for (int variant = 0; variant < 4; variant++) {
    Settings settings = plain(150, 2);
    settings.honest = true;
    settings.replace = settings.poisson_bootstrap = false;
    settings.draws_by_node = variant % 2 == 1;
    TrainingData data = rows_of(pool, first), all = rows_of(pool, now);
    if (variant >= 2) {  // the responses are classes
      for (TrainingData* d : {&data, &all}) {
        d->is_a_regression = false;
        d->y = (d->X.col(1).array() * 0.1).floor() + 1;
      }
    }
    ForestModel old(data, settings, {}, {}, tree_seeds(4, 5), 4);
    build(old, 2);
    Refit change = change_to(kept, pool, added);
    std::shared_ptr<OtherRows> rows(new OtherRows(*change.rows));
    rows->y.assign(all.y.data() + kept.size(), all.y.data() + all.n);
    change.rows = rows;
    REQUIRE(all.n == data.n);
    const std::unique_ptr<ForestModel> changed = old.prepare_refit(change);
    CHECK_FALSE(changed->update_from(old, kept));
    build(*changed, 3);
    ForestModel expected(all, settings, {}, {}, tree_seeds(4, 5), 4);
    build(expected, 1);
    CHECK((bytes_of(*changed) == bytes_of(expected)));
    CHECK(same_numbers(changed->predict_out_of_bag(2, no_poll), expected.predict_out_of_bag(1, no_poll)));
  }
}

TEST_CASE("with draws_by_node, ties in the leaves of an honest tree are broken by where the leaf is, not by what is in the others") {
  const int n = 400, num_trees = 10;
  TrainingData data = example_data(n, 3, 0, 5);
  data.is_a_regression = false;
  Random rng(6);
  for (int i = 0; i < n; i++) {
    data.X(i, 0) = i % 2;
    data.y[i] = 1 + 2 * (i % 2) + rng.rand_int(2);
  }
  TrainingData other = data;
  for (int i = 0; i < n; i += 2) {  // only the classes on one side of the first split
    other.y[i] = 1 + rng.rand_int(2);
  }
  Settings settings = plain(200, 3);
  settings.replace = settings.poisson_bootstrap = false;
  settings.honest = true;
  int num_same = 0, num = 0;
  for (bool by_node : {true, false}) {
    settings.draws_by_node = by_node;
    ForestModel a(data, settings, {}, {}, tree_seeds(7, num_trees), 7), b(other, settings, {}, {}, tree_seeds(7, num_trees), 7);
    build(a, 2);
    build(b, 2);
    std::vector<double> of_a(static_cast<std::size_t>(n * num_trees)), of_b = of_a;
    a.predict_all_trees(data.X.data(), n, false, of_a.data(), 1, no_poll);
    b.predict_all_trees(data.X.data(), n, false, of_b.data(), 1, no_poll);
    num_same = num = 0;
    for (int t = 0; t < num_trees; t++) {
      REQUIRE(a.tree(t).root->split_attribute == 0);
      REQUIRE(b.tree(t).root->split_attribute == 0);
      for (int i = 1; i < n; i += 2) {
        num_same += of_a[static_cast<std::size_t>(t * n + i)] == of_b[static_cast<std::size_t>(t * n + i)];
        num++;
      }
    }
    if (by_node) {
      CHECK(num_same == num);
    } else {
      CHECK(num_same < num);
    }
  }
}
