# YARF against other random forests

Fits YARF, ranger, randomForestSRC, scikit-learn, YDF, LightGBM (random forest mode) and H2O on the same simulated data, and reports
the time to fit and predict, memory and accuracy. `.github/workflows/package-benchmark.yaml` runs the `smoke` grid on pull requests
and the `full` grid weekly and by hand.

| file | |
|---|---|
| `config.json` | the grids of n, p and threads, the packages and the tolerance of the check |
| `run.py` | simulates the data and starts every fit in a fresh process; one JSON line per fit |
| `fit.R`, `fit.py` | one fit; the settings of every package are here |
| `report.py` | tables, plots, and the check of YARF's accuracy |

## Running it

Needs Linux, R with YARF, ranger, randomForestSRC and jsonlite, Python with `requirements.txt`, and Java 8 to 17 for H2O.

```sh
python run.py --grid smoke --out results.jsonl
python report.py --grid smoke --out report results.jsonl
```

GitHub's runners have 4 virtual processors that they share with others, so for a paper, run it on an idle machine, with more threads:

```sh
python run.py --grid full --threads 1,2,4,8,12 --out results.jsonl
python report.py --grid full --out report results.jsonl
```

## The check

The RMSE (or misclassification rate) of YARF over the mean of ranger, randomForestSRC and scikit-learn on the same data, averaged over the
repetitions, must be within 5% of 1. Without any fault it varies by 0.3% (regression) and 1.4% (classification) from
one repetition to the next (n = 1,000, p = 10, 200 trees). An error in YARF also fails the run. Speed and memory never do.

## How the settings are matched

Same trees, mtry (p / 3 for regression, the square root of p for classification) and size of the nodes that are split (at least 6 observations for regression, 2 for
classification), unlimited depth, no out-of-bag error and no importance. The full grid has 500 trees, but 50 for n = 100,000, where 500 would
not finish on GitHub. The packages define the node size differently, so the
values were chosen by the number of leaves, which the report shows:

| package | setting | splits | sample of a tree |
|---|---|---|---|
| YARF | `nodesize` = 6 / 2 | exact | bootstrap |
| ranger | `min.node.size` = 5 / 1 (splits *larger* nodes) | exact | bootstrap |
| randomForestSRC | `nodesize` = 3 / 1 (splits nodes twice as large), `nsplit = 0`, `samptype = "swr"` | exact | bootstrap |
| scikit-learn | `min_samples_split` = 4 / 2 (counts distinct observations) | exact | bootstrap |
| YDF | `num_candidate_attributes` = mtry - 1, `min_examples` = 6 / 2, `in_split_min_examples_check=False`, `max_depth=-1` | exact | bootstrap |
| LightGBM | `min_data_in_leaf` = 2, 255 bins | histogram | 63.2% without replacement |
| H2O | `min_rows` = 2, 255 bins | histogram | 63.2% without replacement |

LightGBM and H2O cannot fit the same model, so their rows compare similar, not equal, work.

YDF 0.17.0 tries one feature more in each node than it is asked for ([issue 665](https://github.com/google/yggdrasil-decision-forests/issues/665)), so it is
asked for one less. With the same argument as the others, its RMSE was up to 4% lower only for that reason. So `requirements.txt` has this very version; look at this again before a new one:
once the error is gone, `mtry - 1` would make it try one feature too few. For classification, YDF splits on the entropy and the others on the Gini impurity, so its
trees are smaller and its log loss is somewhat lower. It is not a reference of the check.

## What is measured

* **Fit**: the call that trains, on data already in the form the package wants. This includes the binning of LightGBM, H2O and YDF. H2O's server is started, and the
  data sent to it, before; but its Java code is not warmed up, as every fit has a new server.
* **Fit memory**: the peak of the resident memory while fitting, minus the memory before. For H2O it includes the Java heap.
* **Log loss**: of the predicted probabilities, or the shares of the votes. Outside the timing.
* A fit that takes too long is recorded as `timeout` and not tried again with as many or fewer threads.

H2O is kept below 3.47, as 3.48 does not start without a commercial license.
