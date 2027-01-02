# Causal forests: are the effects right, and what can be said about them?

`YARF_causal()` estimates the effect of a treatment for each observation. Two honest forests predict the response and the treatment out of bag. A third one is fitted to what they leave, y~ / w~ with the weights w~^2, so that its splits look for differences between the slopes of y~ on w~. This is approach A of
[the design](../../docs/superpowers/specs/2027-01-01-causal-forests-design.md). The package grf splits on the gradients of a moment equation instead. The pass mark against it was fixed before anything was built.

**It passed on every item.** 9 simulations, 20 repetitions for the effects, 200 for the averages (400 without differences); standard errors in brackets.

| | pass mark | result | |
|---|---|---|---|
| error of the effects against grf, mean over simulations and sizes | at most 3% higher | 4.4% lower (0.3) | passed |
| the same, the worst of 18 | at most 10% higher | 0.1% lower (0.5), `useless`, n = 500 | passed |
| 95% intervals of the average effect: how often they hold it, where both arms overlap | 92 to 97% | 94.8% (0.5) together, 92.5 to 96.2% in each of 8 simulations | passed |
| the test rejects at 5% without differences | 3 to 7% | 3.4% (0.6) together; 3.8% (0.9) without an effect, 3.0% (0.9) with a constant one | passed, the last one just |

## The simulations

`simulations.R`. The features are uniform on [0, 1], and the noise of the response has the standard deviation 1, so the numbers of effects are in units of it. ς(x) = 1 + 1 / (1 + exp(-20 (x - 1/3))).

| | features | treated | effect |
|---|---|---|---|
| none | 10 | half | 0 |
| constant | 10 | half | 1 |
| smooth | 10 | half | ς(x1) ς(x2), from 1 to 4 (Wager and Athey, 2018). Nothing else matters |
| step | 10 | half | 2 if x1 > 0.5 and x2 > 0.3, otherwise 0 |
| useless | 60 | half | as in `smooth`, with 56 features that do nothing |
| confounding | 10 | (1 + the density of Beta(2, 4) at x3) / 4, so 25 to 78% | as in `smooth`; x3 also moves the response (Athey et al., 2019, table 1) |
| rare | 10 | 5% | 1 + 2 x1 |
| continuous | 10 | a number: x3 plus noise | 1 + x1, and 1 more if x2 > 0.5 |
| binary | 10 | half | the response is 0 or 1; 0.4 more of it if x1 > 0.5 |

Where nothing else is said, 2 x3 + x4 is added to the response.

## Results

YARF 2.0.0 (before the release), grf 2.6.1, 2000 trees and all other defaults for both, on one thread. 2027-01-01.

### Errors of the effects

The root mean squared error of YARF_causal(), and 100 times the logarithm of its ratio to that of each other method, about the difference in %: below 0, YARF_causal() is better. In brackets: standard errors. *: clear after Holm's correction for all simulations.

| data | n | reps | rmse | against average | against grf | against two forests | against one forest |
|---|---|---|---|---|---|---|---|
| none | 500 | 20 | 0.090 | +88.7 (22.9)* | -7.3 (1.8)* | -149.5 (8.7)* | +87.4 (7.8)* |
| constant | 500 | 20 | 0.106 | +85.5 (28.6)* | -3.2 (1.7) | -132.6 (8.3)* | -128.7 (8.6)* |
| smooth | 500 | 20 | 0.404 | -92.4 (4.5)* | -0.7 (1.0) | -15.1 (2.5)* | -46.8 (2.9)* |
| step | 500 | 20 | 0.463 | -74.7 (4.0)* | -5.7 (0.8)* | -36.9 (2.6)* | -55.5 (3.2)* |
| useless | 500 | 20 | 0.645 | -45.0 (3.7)* | -0.1 (0.5) | -5.2 (1.8)* | -26.6 (3.4)* |
| confounding | 500 | 20 | 0.418 | -89.0 (4.1)* | -0.6 (1.0) | -25.0 (2.8)* | -55.5 (3.5)* |
| rare | 500 | 20 | 0.490 | -46.3 (10.7)* | -21.5 (3.9)* | -23.6 (4.1)* | -55.3 (5.8)* |
| continuous | 500 | 20 | 0.247 | -86.0 (2.6)* | -3.1 (0.8)* |  | -68.0 (3.7)* |
| binary | 500 | 20 | 0.116 | -63.5 (9.4)* | -3.1 (1.3) | -49.3 (7.1)* | -53.2 (8.8)* |
| none | 2000 | 20 | 0.065 | +89.4 (13.2)* | -4.7 (0.9)* | -153.2 (4.1)* | +65.3 (4.5)* |
| constant | 2000 | 20 | 0.075 | +117.4 (25.7)* | -3.8 (1.3) | -142.5 (6.7)* | -132.5 (6.1)* |
| smooth | 2000 | 20 | 0.205 | -160.2 (4.9)* | -0.4 (0.9) | -45.3 (4.2)* | -59.4 (3.6)* |
| step | 2000 | 20 | 0.171 | -173.4 (3.8)* | -6.8 (0.9)* | -92.4 (3.2)* | -117.5 (3.5)* |
| useless | 2000 | 20 | 0.288 | -124.6 (3.8)* | -2.9 (0.5)* | -32.3 (2.0)* | -58.1 (2.4)* |
| confounding | 2000 | 20 | 0.209 | -157.3 (3.4)* | -0.5 (0.6) | -54.5 (2.7)* | -76.8 (2.8)* |
| rare | 2000 | 20 | 0.311 | -69.7 (8.0)* | -10.3 (2.0)* | -43.9 (6.8)* | -55.5 (7.6)* |
| continuous | 2000 | 20 | 0.128 | -150.6 (2.1)* | -3.6 (0.7)* |  | -107.1 (3.0)* |
| binary | 2000 | 20 | 0.059 | -126.5 (6.6)* | -3.0 (0.7)* | -88.9 (5.8)* | -86.7 (5.7)* |

* **Never clearly worse than grf**, and clearly better in 10 of 18 cases, most with a rare treatment.
* The errors were 5 to 78% lower than those of two forests. One forest with the treatment as a feature was better in `none` only, as it draws all effects to 0, and much worse elsewhere.
* **Where the effects are all the same, the average was better for everybody**, with less than half of the error. Everywhere else it was much worse.

### Single effects: how often is the truth within 1.96 standard errors, in %

| data | n | YARF_causal | no se, YARF_causal | grf | no se, grf |
|---|---|---|---|---|---|
| none | 500 | 98 (1) | 0.1 | 98 (0) | 0.0 |
| constant | 500 | 96 (2) | 0.1 | 97 (1) | 0.0 |
| smooth | 500 | 69 (4) | 0.0 | 70 (4) | 0.0 |
| step | 500 | 63 (4) | 0.0 | 59 (4) | 0.0 |
| useless | 500 | 29 (3) | 0.0 | 31 (3) | 0.0 |
| confounding | 500 | 68 (4) | 0.0 | 67 (3) | 0.0 |
| rare | 500 | 66 (3) | 0.2 | 45 (2) | 0.0 |
| continuous | 500 | 64 (3) | 0.0 | 63 (2) | 0.0 |
| binary | 500 | 72 (6) | 0.0 | 76 (5) | 0.0 |
| none | 2000 | 93 (1) | 22.0 | 98 (1) | 0.0 |
| constant | 2000 | 92 (1) | 22.4 | 97 (1) | 0.0 |
| smooth | 2000 | 79 (2) | 4.0 | 83 (2) | 0.0 |
| step | 2000 | 91 (1) | 8.5 | 93 (1) | 0.0 |
| useless | 2000 | 56 (2) | 15.0 | 56 (2) | 0.0 |
| confounding | 2000 | 82 (2) | 4.3 | 85 (2) | 0.0 |
| rare | 2000 | 77 (4) | 14.2 | 67 (5) | 0.0 |
| continuous | 2000 | 74 (1) | 1.8 | 76 (1) | 0.0 |
| binary | 2000 | 86 (2) | 10.0 | 91 (2) | 0.0 |

"no se": how often there is none, as its variance was estimated to be negative. These do not count in the columns before.

* **Two standard errors are no confidence interval for a single effect**: the bias is missing. It gets better with more data, and is worst with many useless features.
* **Standard errors are missing** for 2 to 22% of the observations with 2000 trees for 2000 observations, most where nothing varies. `predict()` gives `NA` and a warning with their number. This needs more trees: in `missing_standard_errors.R`, with 3 data sets each, the shares were

  | trees, for 2000 observations | none | step | useless |
  |---|---|---|---|
  | 2000 | 24.7% | 7.7% | 14.7% |
  | 4000 | 7.5% | 1.2% | 1.7% |
  | 8000 | 0.3% | 0.0% | 0.0% |

* **With 2000 observations, grf's intervals held the truth 2 to 5 points more often** in seven of the nine simulations, and none of them was missing, as its estimate cannot be negative. In `rare`, those of YARF held it 10 points more often, and in `useless` both were the same.
* **The standard errors themselves are about right**: 0.93 to 1.09 times the true spread over 50 new data sets at 20 fixed observations, and two of them around an effect held the *mean* estimate in 92 to 94% of the cases (`standard_errors.R`, n = 500, where hardly any is missing). What is missing is the bias, which is larger than the spread:

  | | spread | standard error | bias | truth covered | mean estimate covered |
  |---|---|---|---|---|---|
  | step | 0.235 | 0.220 | 0.406 | 64% | 92% |
  | confounding | 0.247 | 0.233 | 0.407 | 58% | 92% |
  | rare | 0.289 | 0.315 | 0.409 | 71% | 94% |

### Average effects

Target "all". The others are alike: `summarize.R` shows all. bias and sd: of the estimates. se: the mean of the standard errors, which should be the sd.

| data | n | target | method | reps | truth | bias | sd | se | covered, % |
|---|---|---|---|---|---|---|---|---|---|
| none | 500 | all | grf | 50 | 0.000 | -0.004 (0.012) | 0.083 | 0.092 | 100.0 (0.0) |
| none | 500 | all | YARF_causal | 400 | 0.000 | -0.000 (0.004) | 0.089 | 0.093 | 96.2 (0.9) |
| constant | 500 | all | grf | 50 | 1.000 | -0.015 (0.013) | 0.093 | 0.094 | 92.0 (3.8) |
| constant | 500 | all | YARF_causal | 400 | 1.000 | -0.005 (0.005) | 0.091 | 0.094 | 94.2 (1.2) |
| smooth | 500 | all | grf | 50 | 2.777 | +0.008 (0.016) | 0.110 | 0.101 | 94.0 (3.4) |
| smooth | 500 | all | YARF_causal | 200 | 2.777 | +0.001 (0.008) | 0.108 | 0.102 | 92.5 (1.9) |
| step | 500 | all | grf | 50 | 0.700 | +0.014 (0.014) | 0.095 | 0.103 | 96.0 (2.8) |
| step | 500 | all | YARF_causal | 200 | 0.700 | -0.014 (0.007) | 0.101 | 0.103 | 93.5 (1.7) |
| confounding | 500 | all | grf | 50 | 2.777 | -0.031 (0.015) | 0.106 | 0.106 | 90.0 (4.2) |
| confounding | 500 | all | YARF_causal | 200 | 2.777 | -0.041 (0.008) | 0.107 | 0.106 | 93.5 (1.7) |
| continuous | 500 | all | grf | 50 | 1.999 | +0.012 (0.008) | 0.054 | 0.055 | 92.0 (3.8) |
| continuous | 500 | all | YARF_causal | 200 | 1.999 | +0.003 (0.004) | 0.052 | 0.055 | 95.5 (1.5) |
| binary | 500 | all | grf | 50 | 0.200 | +0.009 (0.007) | 0.051 | 0.043 | 92.0 (3.8) |
| binary | 500 | all | YARF_causal | 200 | 0.200 | +0.001 (0.003) | 0.046 | 0.043 | 95.5 (1.5) |
| useless | 500 | all | grf | 50 | 2.777 | -0.017 (0.015) | 0.105 | 0.108 | 94.0 (3.4) |
| useless | 500 | all | YARF_causal | 200 | 2.777 | +0.000 (0.008) | 0.107 | 0.109 | 96.0 (1.4) |

### The test for differences: how often p < 0.05, in %

| data | n | differences | method | reps | rejected |
|---|---|---|---|---|---|
| none | 500 | no | grf | 50 | 0.0 (0.0) |
| none | 500 | no | YARF_causal | 400 | 3.8 (0.9) |
| constant | 500 | no | grf | 50 | 0.0 (0.0) |
| constant | 500 | no | YARF_causal | 400 | 3.0 (0.9) |
| smooth | 500 | yes | grf | 50 | 100.0 (0.0) |
| smooth | 500 | yes | YARF_causal | 200 | 100.0 (0.0) |
| step | 500 | yes | grf | 50 | 100.0 (0.0) |
| step | 500 | yes | YARF_causal | 200 | 100.0 (0.0) |
| confounding | 500 | yes | grf | 50 | 100.0 (0.0) |
| confounding | 500 | yes | YARF_causal | 200 | 100.0 (0.0) |
| continuous | 500 | yes | grf | 50 | 100.0 (0.0) |
| continuous | 500 | yes | YARF_causal | 200 | 100.0 (0.0) |
| binary | 500 | yes | grf | 50 | 84.0 (5.2) |
| binary | 500 | yes | YARF_causal | 200 | 83.0 (2.7) |
| useless | 500 | yes | grf | 50 | 100.0 (0.0) |
| useless | 500 | yes | YARF_causal | 200 | 100.0 (0.0) |

The one-sided test of YARF finds about as much as that of grf where there are differences, and is closer to 5% where there are none. Together with 100 repetitions of a weak difference below.

### Seconds

| method | 500 | 2000 |
|---|---|---|
| average | 7.8 | 37.4 |
| grf | 11.6 | 48.9 |
| one forest | 8.2 | 27.9 |
| two forests | 3.8 | 13.3 |
| YARF_causal | 7.8 | 37.4 |

On a busy machine, so only good for comparisons. `average` comes from the model of YARF_causal().

## Advice

* **Ask for the average first**: `YARF_average_effect()`. Its interval holds what it says where both arms have observations of all kinds. With a rare treatment, take `target = "overlap"`.
* **Then ask whether the effects differ**: `YARF_heterogeneity()`. If it finds nothing, use the average for everybody: it had less than half of the error of single effects where there were no differences.
* **Single effects are drawn towards each other**, by any causal forest. Their standard errors do not know this, so do not make confidence intervals of them. With 500 observations, such an interval held the truth for 29 to 72% of the observations where effects differ.
* Two forests, one for each arm, or one forest with the treatment as a feature, are not good replacements: their differences also show what the first finds in noise, and the second one draws effects to 0.
* Nothing here tests whether all that matters for the treatment is in the data. No forest can.

## How the choices were made

Everything in this list was chosen on runs that were seen, with other seeds than those above. So their numbers are not a part of the pass mark:

* `prototype.R`: five of the simulations (none, smooth, step, confounding, rare), n = 500 and 2000, 8 repetitions, 1000 trees. From it: **leaves with at least 10 observations** in each half, and `nodesize = 20`. With 5, effects were 9 to 11% further from the truth than those of grf where there are no differences, and without a limit 34 to 40%. **Honest forests for the response and the treatment**: with
  ordinary ones, errors were 2 to 12% larger in most cases, and propensities were between 0.13 and 0.86 where the truth is 0.5. Whether the slope has an intercept made no difference; it has one, as in grf. A minimum of treated and untreated observations in each leaf turned out not to be needed, so the tree builder did not change.
* `criterion.R`: for one node, both ways to choose a split. If half of the observations are treated, they choose the same split in 87% of the cases. With 5% treated and 200 observations, grf's criterion put the split among the outer 10% in 24% of the cases, as a side there can count much without any treated observation, and the weighted one in 9%, and it was closer to the true place.
  If the first forests are wrong by a constant in the node, the weighted one is a little further from it (0.099 of the node against 0.081), as its line goes through the origin.
* `test_level.R`: six tests for differences, n = 500, 250 repetitions each of `none` and `constant`, and 100 of a weak difference (0.6 for one half of the observations). How often p < 0.05, in %:

| | none | constant | weak difference |
|---|---|---|---|
| out-of-bag effects, as in grf | 1.6 | 1.6 | 41 |
| `test_calibration()` of grf | 1.2 | 1.2 | 41 |
| **sequential** (Luedtke and van der Laan, 2016; Wager, 2024) | 5.2 | 5.6 | 48 |
| only the last of its four parts | 3.6 | 4.8 | 23 |
| cross-fitted, one regression | 2.4 | 2.4 | 37 |
| cross-fitted, centered in each part | 8.8 | 7.6 | 59 |

  Out of bag, the effect of an observation goes against its own error, as its neighbors know it. So the first two are too cautious. The sequential test was the only one with the right level that used more than a fifth of the data, and was chosen.

The seeds of the pass mark are new, and the simulations useless, continuous, binary and constant were not looked at before for errors.

## Departures from the plan, and what was not compared

* **n = 8000 was not run**, which the design asked for: the machine was too busy. It can be run with `--sizes 8000`.
* **The averages had 200 repetitions and not 400 in six of the eight simulations** (not in `none` and `constant`). Commit 595205c (kept on the branch `archive/causal-forests-steps`) lowered the number, also because the machine was busy, before any of these results were looked at.
* **The test is at the lower edge of its pass mark for a constant effect**: 12 rejections in 400, exactly 3.0%. So it passed, but it may well reject a little less than 3 to 5% there. It is cautious, not too bold.
* The errors with n = 2000 were looked at once after 16 of the 20 repetitions. Nothing was changed then.
* Instruments, several arms and survival times, which `YARF_causal()` does not have.

## Running it

`.github/workflows/causal-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has `YARF_causal()`. Or here, with R, YARF and grf (without grf, only the pass mark is missing):

```sh
Rscript compare.R --design effects --reps 20 --sizes "500;2000" --cores 3 --out effects.csv
Rscript compare.R --design averages --reps 200 --cores 3 --out averages.csv
Rscript summarize.R --out report effects.csv averages.csv
```

`--data "smooth;rare"` chooses simulations. A run that was stopped goes on where it was. On one processor, the first takes about 8 hours and the second 6.
