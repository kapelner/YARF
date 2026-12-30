# What do the ways to predict rare classes cost?

A forest seldom predicts a rare class. `YARF_threshold()` predicts the class whose probability is the largest compared with its share of the data (O'Brien and Ishwaran, 2019), without another fit. Here it is compared with the default
forest and with the two settings that change the trees: balanced samples and class weights. Each differs from what it is compared with in one thing only.

**None of them makes a lower balanced error for free: it is bought with a higher plain error.** More of the rare observations are found, and more of the common ones are taken for rare ones.

## Method

* **Data** (`data.R`): the 9 data sets of `../data_sets.R` whose rarest class has less than 40% of the observations (23 to 39%). All have two classes: the only set there with more is balanced. And 5 simulations with the
  Friedman function, 2,000 observations for training and 10,000 for the test: two classes with a share of the rare one of 20%, 5% and 1%, 5% with 50 columns instead of 10, and three classes with 80, 16 and 4%. There the true probabilities are
  known, so the tables also have what no forest can beat.
* **Forests** (`compare.R`): the values are those of `../settings/settings.R`. Class weights hardly change trees with pure leaves, so they are also measured with `min_leaf_size = 5`, against a forest that has this too. The threshold is also used after
  `YARF_calibrate()`, with larger leaves and with balanced samples, where it should change nothing.
* **Measures**: the G-mean (the geometric mean of the recalls of all classes), the balanced error (the mean of the error rates of the classes), the plain error, recall and precision of the rarest and of the most common class, the AUC of the rarest class
  against all others, and the time of a fit with one thread. A threshold cannot change the AUC, and `compare.R` stops if it does.
* All of this, with the number of repetitions, was fixed before any result was seen. The standard errors are over the repetitions, for these data sets: they do not say how much other data would differ.

## What came out

20 repetitions on 2026-12-31, on a computer that was busy with other work, so the times are rough. Differences in percentage points, with standard errors. **Bold**: different from 0 after Holm's correction for all differences in the report.

| forest | against | data | G-mean | balanced error | plain error | AUC |
|---|---|---|---|---|---|---|
| `YARF_threshold()` | default | simulated | **+48.9 (0.4)** | **-23.1 (0.2)** | **+16.4 (0.2)** | 0 |
| | | real | **+6.7 (0.4)** | **-3.2 (0.3)** | **+4.2 (0.3)** | 0 |
| `sample_sizes = "balanced"` | default | simulated | **+51.1 (0.4)** | **-25.1 (0.2)** | **+4.2 (0.1)** | **+2.3 (0.1)** |
| | | real | **+7.0 (0.4)** | **-3.6 (0.3)** | **+1.8 (0.2)** | **+0.3 (0.1)** |
| `class_weights = "balanced"` | default | simulated | **+1.6 (0.4)** | +0.2 (0.1) | **+0.2 (0.0)** | **+1.5 (0.1)** |
| | | real | **+1.6 (0.3)** | -0.6 (0.2) | +0.4 (0.2) | +0.1 (0.1) |
| `class_weights = "balanced"`, both with `min_leaf_size = 5` | `min_leaf_size = 5` | simulated | **+21.0 (0.6)** | **-8.1 (0.2)** | -0.1 (0.0) | **+1.4 (0.1)** |
| | | real | **+8.5 (0.5)** | **-4.4 (0.3)** | +1.0 (0.3) | +0.1 (0.0) |
| `YARF_calibrate()` and `YARF_threshold()` | default | simulated | **+49.1 (0.5)** | **-23.2 (0.2)** | **+5.8 (0.1)** | 0.0 |
| | | real | **+7.1 (0.4)** | **-3.6 (0.3)** | **+2.2 (0.2)** | 0.0 |
| `YARF_threshold()` | `sample_sizes = "balanced"` | simulated | **-2.2 (0.2)** | **+2.0 (0.2)** | **+12.2 (0.2)** | **-2.3 (0.1)** |
| | | real | -0.3 (0.2) | +0.4 (0.2) | **+2.3 (0.2)** | **-0.3 (0.1)** |

Three of the simulations in full, in % (standard errors in the report; most are below 0.5, those of the recall with 1% up to 2):

| data | forest | G-mean | balanced error | plain error | recall, rare | recall, common | precision, rare | AUC | seconds |
|---|---|---|---|---|---|---|---|---|---|
| 20% rare | default | 75.8 | 21.9 | 10.8 | 59.5 | 96.6 | 81.4 | 94.2 | 2.0 |
| | `YARF_threshold()` | 86.6 | 13.3 | 15.9 | 91.0 | 82.4 | 56.5 | 94.2 | 2.2 |
| | `YARF_calibrate()` and `YARF_threshold()` | 86.2 | 13.8 | 11.8 | 83.0 | 89.5 | 66.3 | 94.2 | 5.0 |
| | `sample_sizes = "balanced"` | 85.8 | 14.1 | 11.7 | 81.9 | 89.8 | 66.9 | 94.2 | 1.1 |
| | *the threshold with the true probabilities* | 90.8 | 9.2 | 10.0 | 92.1 | 89.4 | 68.6 | 97.0 | |
| 5% rare | default | 37.7 | 42.9 | 4.4 | 14.5 | 99.8 | 79.4 | 94.1 | 1.4 |
| | `YARF_threshold()` | 85.3 | 14.3 | 21.7 | 93.9 | 77.5 | 17.9 | 94.1 | 1.5 |
| | `YARF_calibrate()` and `YARF_threshold()` | 85.8 | 14.0 | 9.9 | 81.4 | 90.5 | 31.0 | 94.1 | 3.7 |
| | `sample_sizes = "balanced"` | 87.1 | 12.8 | 9.7 | 83.8 | 90.6 | 31.8 | 95.1 | 0.3 |
| | *the threshold with the true probabilities* | 92.7 | 7.3 | 9.1 | 94.8 | 90.7 | 34.6 | 97.8 | |
| 1% rare | default | 1.0 | 49.9 | 1.0 | 0.1 | 100.0 | 100.0 | 88.1 | 0.9 |
| | `YARF_threshold()` | 80.7 | 19.1 | 21.7 | 83.5 | 78.3 | 3.7 | 88.1 | 1.0 |
| | `YARF_calibrate()` and `YARF_threshold()` | 78.0 | 21.1 | 11.4 | 69.0 | 88.8 | 5.9 | 88.1 | 2.7 |
| | `sample_sizes = "balanced"` | 86.1 | 13.6 | 8.4 | 81.1 | 91.8 | 9.0 | 94.9 | 0.2 |
| | *the threshold with the true probabilities* | 94.3 | 5.7 | 7.3 | 96.0 | 92.6 | 11.4 | 98.4 | |

* **Balanced samples are the better choice if you can fit the forest anew.** Where classes are very rare, they have the lower balanced error, cost less of the plain error, rank the observations better (AUC) and take a fraction of the time. On the real
  data, whose classes are not very rare, the balanced errors do not differ clearly, but the plain error does.
* **The threshold alone goes too far.** With the true probabilities it would take 9% of the common observations for rare ones where the rare class has 5%; with those of the forest it takes 22%. The probabilities of a forest are too close
  to the middle: in one such forest, where the true probability was between 0.1% and 5%, with a mean of 1.2%, that of the forest had a mean of 6.3%, and 40% of these observations were above the threshold.
* **After `YARF_calibrate()` this is mostly repaired**: the same balanced error on average, for about a third (simulated) to a half (real) of the rise of the plain error. With 1% it finds fewer of the rare ones than the threshold alone (69 against 84%): the curve then
  has about 20 rare observations to go by.
* **Class weights need larger leaves**, and with `min_leaf_size = 5` they are as good as the others on the real data. With very rare classes they do too little.
* **Three classes**: the threshold, an extension of the paper here, had the lowest balanced error of all forests by a little (30.6%, against 31.5% with balanced samples and 49.2% for the default), and the highest plain error (26.3, 18.9 and 15.1%).
* **With balanced samples, the threshold changes next to nothing**, as it should: it compares with the shares in the samples. The rest is the difference between votes and probabilities.
* On data where the default forest does well for both classes (breast cancer, ionosphere, tic-tac-toe, voting), there is nothing to gain.

O'Brien and Ishwaran (2019) find the threshold about as good as balanced samples on 143 data sets, and better if there are many columns and a very rare class. With 50 columns, 45 of them noise, that was not so here.

## Running it

`.github/workflows/rare-classes-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has `YARF_threshold()`. Or here, with R and YARF:

```sh
Rscript compare.R --reps 20 --cores 3 --out rare.csv
Rscript summarize.R --out report rare.csv
```

`--data "5% rare;haberman"` chooses data sets. The report has all tables, for each data set too. 20 repetitions take about 40 minutes of processor time together.
