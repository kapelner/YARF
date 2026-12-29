# License audit

Date: 2026-12-24. This is a technical review of the files and their stated terms, not legal advice.

**YARF is under the MIT License since 2.0.0** (changed on 2026-12-25, after this audit; see "Contributors"). `LICENSE` and `R/LICENSE` hold it, and `DESCRIPTION`,
`CITATION.cff`, `codemeta.json`, `.zenodo.json` and the READMEs agree. Before, it was GPL-3 (version 3 only), under which 1.x and earlier commits stay.

## Data

Six of the nine data sets in `R/data/benchmark_datasets.RData` had no license that allows a free package, GPL-3 or MIT, to distribute them. They are
removed, as in bartMachine (its `datasets/download_data.R` has the sources and terms, from which this table is taken). Earlier commits and
releases still hold them.

| Data | Terms | |
|---|---|---|
| `ankara` | Weather Underground: personal, non-commercial use | removed |
| `compactiv` | Delve: non-commercial purposes | removed |
| `baseball` | Journal of Statistics Education: the contributor's consent is needed | removed |
| `boston`, `ozone`, `pole` | not stated | removed |
| `triazine` | CC BY 4.0, and its README: free distribution with references to two papers. Both were missing and are added | kept |
| `wine.red`, `wine.white`, `automobile` | CC BY 4.0: allowed with attribution, which was missing and is added | kept |

The repository, but not the package, also holds 12 data sets in `benchmarking/Data/`, all from the UCI repository under CC BY 4.0. Their sources,
changes and the authors' requests are in the `README.md` there; the values were compared with the originals. A thirteenth, `pima`, had no
stated license and is removed: `benchmark.R` takes the identical data from the CRAN package mlbench.

## Fixed

* Attribution of the wine, triazine and automobile data in their help pages, and of the benchmark data in a README, with the license and the changes made.
* `pander` (AGPL-3 or OSL-3.0) was imported but never used: removed. The terms were compatible, but the strictest of all dependencies.
* `sample_mode()`, copied from Stack Overflow (CC BY-SA) without attribution and never used: removed.
* `CITATION.cff` used an outdated identifier of the GPL-3.

## Dependencies

All allow use by a package whose source is under the MIT License. A compiled package contains code of Rcpp and RcppEigen, so the terms of the GPL can apply to
that binary as a whole; this is the same for the many other MIT packages that use them.

| Package | License |
|---|---|
| Rcpp, Bolstad2, gridExtra, knitr | GPL (>= 2) or GPL |
| RcppEigen | GPL (>= 2); Eigen itself is mostly MPL 2.0. Its headers are compiled into the package, not distributed in its source |
| ggplot2, R6, readr, rlang, stringr, rmarkdown, testthat | MIT |
| checkmate | BSD 3-clause |

The Java libraries of YARF 1.x (Trove, LGPL; Commons Math, Apache 2.0) are no longer distributed.

## Code

* The engine is written for YARF. `configure`, the workflows and scripts derive from bartMachine and EDI, by the same author.
* xoshiro256++ and SplitMix64 are implemented from their published algorithms, whose reference code is in the public domain (CC0).
* `YARF_select()` (2026-12-29) is the method of Kursa and Rudnicki (2010), the package Boruta. As the article could not be reached, the R source of that package (GPL >= 2) was read to learn the
  method. No code was copied, and a comparison with `Boruta.default()` of version 8.0.0 on the same day found none: `select_features()` in `yarf_studies.cpp` is C++ around YARF's own engine, with
  another structure, other names, seeds of its own, exact binomial sums and groups of features. What agrees is the method, which copyright does not cover: shadows by permutation, at least 5 of them,
  the highest shadow as the threshold, binomial tests with Bonferroni's correction, the level 0.01, at most 100 rounds, and the words confirmed, tentative and rejected.
* No file has a copyright or license header. This is allowed, since `LICENSE` and `DESCRIPTION` cover them.

## Contributors

Git records commits by Adam Kapelner, Matt Olson (38) and Abhinav Patil (15). All three are authors in `DESCRIPTION`; the copyright holder (`cph`) is
Adam Kapelner. As he stated on 2026-12-25, Matt Olson and Abhinav Patil agreed to the change to the MIT License and do not want the copyright;
he keeps their replies.
