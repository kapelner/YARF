# YARF: Yet Another Random Forests Package <img src="man/figures/logo.png" align="right" height="139" alt="YARF hex logo" />

[![R-CMD-check](https://github.com/kapelner/YARF/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kapelner/YARF/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/kapelner/YARF/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/kapelner/YARF/actions/workflows/pkgdown.yaml)
[![R-universe](https://kapelner.r-universe.dev/badges/YARF)](https://kapelner.r-universe.dev/YARF)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](../LICENSE)

YARF—Yet Another Random Forests package—is a customizable, asynchronous, and
parallelized random-forest implementation for R. It supports custom C++
splitting and aggregation behavior and missingness incorporated in attributes.

## Highlights

- Classification and regression forests with out-of-bag diagnostics
- Custom split rules, costs and aggregation functions in C++, compiled on the fly
- A fast C++ engine: no Java needed
- Missingness incorporated in attributes (MIA)
- Asynchronous and parallel tree construction
- Standard errors of predictions, from the same forest
- Conformal intervals for new responses, and sets of classes
- Variable-importance, interaction, proximity, and tree-inspection tools

## Installation

YARF is distributed through the kapelner R-universe, not CRAN:

```r
install.packages(
  "YARF",
  repos = c(
    kapelner = "https://kapelner.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)
```

## Quick start

```r
library(YARF)

fit <- YARF(
  X = iris[, 1:4],
  y = iris$Species,
  num_trees = 100
)

predict(fit, iris[, 1:4])
```

See the [package website](https://kapelner.github.io/YARF/) for the [vignette](https://kapelner.github.io/YARF/articles/YARF.html)
and reference, and the
[R-universe package page](https://kapelner.r-universe.dev/YARF) for builds and
binaries.

## Custom functions

The steps of the algorithm can be replaced by C++ functions, given as code or as the path of a text file. YARF compiles
them on the fly, so they run at the speed of the built-in steps, on all cores:

```r
fit <- YARF(
  X, y,
  cost_single_node_calc_script = "my_custom_cost.cpp",
  node_assign_script = "double assignYhatToNode(Node& node) { return median(node.node_ys()); }"
)
```

with, in `my_custom_cost.cpp`:

```cpp
double nodeCost(Node& node) {
  VectorXd ys = node.node_ys();
  return (ys.array() - median(ys)).abs().sum();
}
```

Every step can be replaced: the choice and the shape of splits, the leaves and their predictions, the aggregation, and how trees depend on earlier ones.
The [vignette](https://kapelner.github.io/YARF/articles/YARF.html) has an example for each of them, in both C++ and JavaScript, and
[Custom Functions](https://kapelner.github.io/YARF/articles/custom-functions.html) compares each with the default: which one is better, and why.
See `?YARF_custom_functions` for all functions and what they can use. They need a C++ compiler (Rtools on Windows, the
Xcode command line tools on macOS); everything else in YARF does not once the package is installed. YARF 1.x used Java and
JavaScript.

## Citation and license

Run `citation("YARF")` for citation details. YARF is maintained by Adam Kapelner
with contributions from Matt Olson and Abhinav Patil and is released under
the MIT License. Versions before 2.0.0 are under the GPL-3.
