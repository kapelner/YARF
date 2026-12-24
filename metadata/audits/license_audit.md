# License audit

Date: 2026-12-24. This is a technical review of the files and their stated terms, not legal advice.

**YARF is licensed under GPL-3** (version 3 only): `LICENSE` has the full text, and `DESCRIPTION`, `CITATION.cff`, `codemeta.json`,
`.zenodo.json` and the READMEs agree.

## Data

Six of the nine data sets in `YARF/data/benchmark_datasets.RData` had no license that allows a GPL-3 package to distribute them. They are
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
* `CITATION.cff` uses the current identifier, `GPL-3.0-only`.

## Dependencies

All allow use by a GPL-3 package.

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
* No file has a copyright or license header. This is allowed, since `LICENSE` and `DESCRIPTION` cover them.

## Contributors

Git records commits by Adam Kapelner, Matt Olson (38) and Abhinav Patil (15). All are authors in `DESCRIPTION`, but only Adam Kapelner is a
copyright holder (`cph`). Unless they assigned their rights, contributors keep the copyright of what they wrote. That matters for a change
of license, say to MIT as bartMachine has: it would need their consent for whatever remains of their code.
