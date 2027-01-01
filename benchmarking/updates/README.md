# Updating a forest against building it again

`YARF_update()` gives the forest for other observations. For plain regressions with `poisson_bootstrap = TRUE` and `draws_by_node = TRUE`, the engine takes over what stays the same in the old trees (see "Updates" in
`bindings/engine/src/yarf_forest.h`). The result is the same as that of building, bit for bit, so only the time is in question. When is an update faster, and how much slower can it be?

`compare.cpp` updates and builds the same forests on one thread: `mtry` 3 of 10 features, `nodesize` 5, and a response that is a smooth function with noise, has two jumps, or is only noise. The share of an update in the cost of
building is measured by the time of the processor and by the number of instructions. The latter is the same to about one in a thousand whatever else the computer does; the time also depends on the memory. Both include the ranks of
the features, which are computed once for all trees.

## What came out

2026-12-31, medians of 3 repetitions with 30 trees (n = 1,000) or 6 trees (n = 16,000). Instructions of an update as a part of those of building. Before each one but the first, as many others had come. **The times are provisional:** other programs kept the computer
busy (a load of 10 to 14 on 12 cores). In 29 of the 30 settings they were within 16% of these numbers.

| observations | new ones | smooth | jumps | noise |
|---|---|---|---|---|
| 1,000 | 1 | 0.17 | 0.17 | 0.24 |
| 1,000 | 10 | 0.64 | 0.70 | 0.79 |
| 1,000 | 100 | 1.00 | 1.00 | 1.02 |
| 1,000 | 1,000 | 1.03 | 1.03 | 1.02 |
| 16,000 | 1, the first update | 0.21 | 0.16 | 0.28 |
| 16,000 | 1, later | 0.11 | 0.13 | 0.16 |
| 16,000 | 16 | 0.33 | 0.43 | 0.66 |
| 16,000 | 160 | 0.81 | 0.92 | 0.95 |
| 16,000 | 1,600 | 1.00 | 1.00 | 1.00 |
| 16,000 | 16,000 | 1.01 | 1.01 | 1.00 |

- An update is much faster for a few observations, and equal from about 1% of new ones on: the exact tree for so many others really is another tree in most places, and every way to find it must grow these nodes.
- The first update of a forest takes longer, as it computes the bounds that the later ones use. These are not made when a forest is built, nor kept in files.
- At worst an update takes about 4% more than building.

## Why there is no rule for when to build instead

The choice is made in each node: the bounds are only used if at least 200 observations are there for each one that comes or goes. Otherwise the node is searched as in a build. This was compared with two rules for the whole forest, by
drawing forests from the measured costs of single trees (n from 1,000 to 64,000, 1 new observation up to as many as there were):

| rule | trees | mean loss against the better way | at worst against building |
|---|---|---|---|
| always update, choice in each node | 1 | 1.0% | 1.06 |
| | 9 | 0.8% | 1.05 |
| | 500 | 0.7% | 1.04 |
| update the first tree, give up at the cost of building it, and then do the others in the same way | 1 | 40% | 2.00 |
| | 3 | 12% | 1.33 |
| | 9 | 5% | 1.11 |
| update and build trees in turn until the faster way is clear | 30 | 22% | 1.03 |
| | 500 | 1.6% | 1.03 |

The rules for the whole forest spend more on finding out than there is to gain, and the last one also depends on a clock.

## From R

The tables above are for the trees alone. `YARF_update()` also prepares the data, ranks the features, and computes the out-of-bag results. These take over what does not change as well:

- The ranks of the features are merged with the values that come instead of sorted again.
- For each tree the forest keeps in which leaf each of its out-of-bag observations is. After an update, one goes down the tree only until it comes to a part that is as before and has this leaf. The predictions are then added up
  anew, in the same order as always, and not corrected by adding and subtracting, which would change the last digits.

Seconds for the whole call with 4 cores, 10 features and a smooth response with noise; medians of 7 updates (3 for the larger forests). 2026-12-31. **Provisional:** the load was 12 to 17 on 12 cores,
and building has become a little faster since, as the row numbers of growing trees are in arrays now. A later run with a load of 8 to 11 gave 1.4, 0.2, 0.12, 0.34 and 0.85 in the first row, and 23, 3.6, 2.6, 6.2 and 14 in the last one.

| observations | trees | `YARF()` | first update | then 1 new row | 16 rows | 160 rows | the same without these two, 1 row |
|---|---|---|---|---|---|---|---|
| 16,000 | 100 | 1.4 | 0.5 | 0.21 | 0.47 | 1.1 | 0.38 |
| 16,000, 2 of the features are factors | 100 | 1.8 | 0.6 | 0.21 | 0.41 | 1.3 | 0.40 |
| 16,000 | 500 | 6.6 | 1.5 | 0.78 | 1.6 | 4.1 | 1.8 |
| 64,000 | 100 | 4.3 | 0.7 | 0.49 | 1.0 | 2.3 | 1.4 |
| 64,000 | 500 | 22 | 3.3 | 3.1 | 8.6 | 18 | 6.5 |

These times and instructions are from before `YARF_update()` moved into the C++ interface, when only the new rows were made numbers unless the levels of a factor changed. Now all rows are, which is simpler. Compared on one core with
100 trees and one new row at a time, this made no difference that could be told from chance on a busy computer: 0.50 and 0.52 s before, 0.52 s now for 16,000 observations (a fit: 4 to 5 s), 2.0 and 2.2 s before, 2.2 s now for 64,000 (a fit: 19 to 21 s).

By instructions, which do not depend on the load, an update of 100 trees and 16,000 observations takes 42% less than without these two for 1 row, with factors too, 21% less for 16 rows and 9% less for 160.

What a model keeps in memory for the next update, in MB. None of it is in files, and models that cannot be updated in this way have none:

| observations | trees | ranks | leaves of the out-of-bag observations | bounds of the splits |
|---|---|---|---|---|
| 16,000 | 100 | 0.7 | 2.6 | 10 after these updates, up to about 45 |
| 16,000 | 500 | 0.7 | 12 | 38, up to about 230 |
| 64,000 | 100 | 2.6 | 9.5 | 190 |
| 64,000 | 500 | 2.6 | 48 | 970 |
