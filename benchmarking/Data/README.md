# Classification data sets for `benchmark.R`

These files are in the repository but not in the R package. They are not covered by YARF's own license (GPL-3): each has the terms below.
The sources and terms were checked on 2026-12-24, and the values compared with the originals.

Each file holds a list with the predictors `X`, a data frame with the columns `x1`, `x2`, ..., and the class `y`, 1 or -1.

## From the UCI Machine Learning Repository, CC BY 4.0

Licensed under [Creative Commons Attribution 4.0 International](https://creativecommons.org/licenses/by/4.0/), as stated on the page of each.

| File | Source | `y = 1` |
|---|---|---|
| `australian_credit.RData` | Quinlan, J. (1987). Credit Approval. https://doi.org/10.24432/C5FS30 | `+` |
| `breast_cancer.RData` | Wolberg, W. (1990). Breast Cancer Wisconsin (Original). https://doi.org/10.24432/C5HP4Z | benign |
| `german_credit.RData` | Hofmann, H. (1994). Statlog (German Credit Data). https://doi.org/10.24432/C5NC77 (the numeric version, by Strathclyde University) | good |
| `haberman.RData` | Haberman, S. (1976). Haberman's Survival. https://doi.org/10.24432/C5XK51 | survived 5 years or longer |
| `ionosphere.RData` | Sigillito, V., Wing, S., Hutton, L. and Baker, K. (1989). Ionosphere. https://doi.org/10.24432/C5W01B | good |
| `liver.RData` | Ramana, B. and Venkateswarlu, N. (2022). ILPD (Indian Liver Patient Dataset). https://doi.org/10.24432/C5D02C | liver patient |
| `musk.RData` | Chapman, D. and Jain, A. (1994). Musk (Version 1). https://doi.org/10.24432/C5ZK5B | musk |
| `parkinsons.RData` | Little, M. (2007). Parkinsons. https://doi.org/10.24432/C59C74 | Parkinson's disease |
| `sonar.RData` | Sejnowski, T. and Gorman, R. (1988). Connectionist Bench (Sonar, Mines vs. Rocks). https://doi.org/10.24432/C5T01Q | rock |
| `tic.RData` | Aha, D. (1991). Tic-Tac-Toe Endgame. https://doi.org/10.24432/C5688J | positive |
| `transfusion.RData` | Yeh, I. (2008). Blood Transfusion Service Center. https://doi.org/10.24432/C5GS39 | donated |
| `voting.RData` | Congressional Voting Records (1987). https://doi.org/10.24432/C5C01P | republican |

### Changes

All: the predictors were renamed and the classes coded as 1 and -1. The names of the molecules (`musk`) and recordings (`parkinsons`) were
left out. Also:

* `australian_credit`: missing values were replaced by the mean or the most frequent value of their column (67 values).
* `breast_cancer`: the 16 missing values of `x7` were replaced by the mean of the column. `x1` is the sample number, not a measurement.
* `voting`: missing votes are a category of their own, `a`.

The other values are those of the originals.

### Requests of the authors

* `breast_cancer`: "This breast cancer databases was obtained from the University of Wisconsin Hospitals, Madison from Dr. William H.
  Wolberg." Publications should say so and cite, for example, W. H. Wolberg and O. L. Mangasarian (1990), Multisurface method of pattern
  separation for medical diagnosis applied to breast cytology, Proceedings of the National Academy of Sciences 87, 9193-9196.
* `parkinsons`: cite M. A. Little, P. E. McSharry, S. J. Roberts, D. A. E. Costello and I. M. Moroz (2007), Exploiting nonlinear recurrence and
  fractal scaling properties for voice disorder detection, BioMedical Engineering OnLine 6:23.
* `transfusion`: "Reuse of this database is unlimited with retention of copyright notice for Prof. I-Cheng Yeh and the following published
  paper": I-C. Yeh, K.-J. Yang and T.-M. Ting (2008), Knowledge discovery on RFM model using Bernoulli sequence, Expert Systems with
  Applications, https://doi.org/10.1016/j.eswa.2008.07.018.

## Not here: Pima Indians Diabetes

`benchmark.R` takes these data from the CRAN package mlbench (`PimaIndiansDiabetes`), since no license for them was found. They were in this folder as
`pima.RData`, with identical values. Original owner: National Institute of Diabetes and Digestive and Kidney Diseases; donor: Vincent
Sigillito (1990).
