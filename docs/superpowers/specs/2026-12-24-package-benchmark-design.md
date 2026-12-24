# Benchmark of YARF against other packages: design

**Why:** evidence for the speed claim of a software paper, and a check that YARF's accuracy stays that of established packages.

**Approaches:** (picked) every fit in a fresh process, with an R and a Python runner; one R session for all, rejected as it blurs memory; the Python
packages through reticulate, rejected as it adds overhead to their times.

**Decided:** n = 1k, 10k, 100k; p = 10, 100; 1, 2, 4 threads; regression and classification; 3 repetitions; accuracy of YARF fails the run, speed never does; small grid on
pull requests, full grid weekly and by hand. Not a goal: comparing YARF with its earlier versions (`speed-benchmark.yaml`).

**Changed while building:** 50 instead of 500 trees for n = 100,000, which would not finish on GitHub; H2O below 3.47, as 3.48 needs a commercial license; YDF is in the group
with exact splits, but not a reference of the check.

How it works, and how the settings are matched: `benchmarking/ci/README.md`.
