# Factors and 0/1 columns: draw features again until one varies?

In a node, `mtry` features are drawn. If all of them are constant there, the node is a leaf, although other features could divide it. This happens often with factors and 0/1 columns, and never with continuous features. With
`redraw_constant = TRUE`, features are drawn until one varies, as in scikit-learn; the default is that of randomForest and ranger. Which is better? And does `YARF_tune()` choose well if it may try both?

`compare.R` fits four forests of 200 trees to the same training rows, with the same seed, and `summarize.R` compares their errors on up to 5,000 test rows:

| | |
|---|---|
| `default` | `YARF(X, y)` |
| `redraw` | with `redraw_constant = TRUE` |
| `tuned` | `YARF_tune()` as it is: `mtry` and `nodesize` |
| `tuned_redraw` | the same, and `redraw_constant` |

Each repetition draws other training rows, 2,000 and, where there are enough, 8,000. The error is the RMSE for a regression and the root of the Brier score for a classification.

## What came out

20 repetitions with 2,000 rows and 5 with 8,000 on 2026-12-29, YARF 2.0.0 (commit `6c0a664`, [run 52600077242](https://github.com/kapelner/YARF/actions/runs/52600077242)). Change of the error in %, the first two columns against the default forest.
Below 0 is better. **Bold**: better, *italic*: worse, by the 95% interval; else no clear difference.

| data | training rows | `redraw_constant = TRUE` | `mtry` and `nodesize` tuned | `redraw_constant` tuned too, against only these two |
|---|---|---|---|---|
| avocado prices | 2,000 | +0.0 | **-0.3** | -0.1 |
| avocado prices | 8,000 | **-0.4** | **-0.9** | -0.2 |
| bike sharing | 2,000 | -0.2 | **-5.2** | +0.0 |
| bike sharing | 8,000 | -0.4 | **-3.8** | -0.2 |
| black friday | 2,000 | *+0.3* | **-4.6** | +0.0 |
| black friday | 8,000 | *+1.0* | **-3.5** | +0.0 |
| student performance | 486 | +0.0 | +0.1 | +0.0 |
| adult | 2,000 | *+3.7* | **-0.2** | +0.0 |
| adult | 8,000 | *+5.4* | -0.1 | -0.1 |
| bank marketing | 2,000 | *+0.2* | +0.1 | +0.0 |
| bank marketing | 8,000 | -0.1 | -0.3 | +0.1 |
| connect-4 | 2,000 | **-0.2** | **-0.8** | +0.0 |
| connect-4 | 8,000 | **-0.7** | **-2.4** | +0.1 |
| nursery | 2,000 | **-3.0** | **-22.0** | +0.3 |
| nursery | 8,000 | **-12.0** | **-55.1** | +2.1 |
| phishing websites | 2,000 | -0.2 | *+0.9* | +0.3 |
| phishing websites | 8,000 | **-4.5** | **-3.1** | -0.6 |

* **Tune `mtry` and `nodesize`, and leave `redraw_constant` out.** With both tuned, it made no clear difference in any of the 17 cases and doubled the time. A larger `mtry` makes nodes without a feature that varies rare, and tuning finds it: for nursery with 2,000
  rows, 23 or 24 of 27 instead of 5.
* **Without tuning it depends on the noise.** It was better in 6 cases and worse in 5, and the effect grows with the number of rows: better where the response nearly follows from the features (nursery, phishing websites, connect-4), worse for noisy responses (adult,
  black friday), whose trees become too large for the small default `nodesize`. So it stays off by default.
* Tuning gains more than this setting, but not everywhere, and takes 13 to 75 times as long as one forest. The errors fell by 6% on average against 0.7%. Much of both comes from nursery; the median is 0.9% against 0.2%.

The repetitions use other rows of the same data, so the intervals are too narrow for new data of the same kind. With 5 repetitions they are wide.

The results of all runs are on the summary page of each run of [factors-benchmark](https://github.com/kapelner/YARF/actions/workflows/factors-benchmark.yaml), and with the plot and all fits in its artifact `factors-benchmark-report`.

Seven of these data sets were also used while the setting was written, with other rows and 100 trees: nursery, phishing websites and connect-4 were better with `redraw_constant = TRUE`, adult and black friday worse, and bank marketing and
avocado prices nearly the same. Bike sharing and student performance were not looked at before. Data without any effect are kept, so that the choice of data does not favor the setting.

## Running it

`.github/workflows/factors-benchmark.yaml` runs it by hand for any branch, tag or commit of the package that has `redraw_constant`, and every three months for master. It fails only if a fit does. That the setting does not help is a result, not an error. Or here, with R, YARF
and ggplot2, and `gzip`:

```sh
Rscript compare.R --reps 20 --cores 8 --cache data --out fits.csv
Rscript summarize.R --out report fits.csv
```

`--data "adult;nursery"` and `--rows 2000` choose. The larger samples get a quarter of the repetitions.

## The data

They are downloaded from their sources when they are needed, and not in this repository. `data.R` has the address and the checksum of each file, so a file that has changed is an error. To add data, add an entry there. Please choose them before you see a result.

| Data | Source | Terms |
|---|---|---|
| bike sharing | Fanaee-T, H. (2013). Bike Sharing. UCI Machine Learning Repository. https://doi.org/10.24432/C5W894 | CC BY 4.0 |
| student performance | Cortez, P. (2008). Student Performance. UCI. https://doi.org/10.24432/C5TG7T | CC BY 4.0 |
| adult | Becker, B. and Kohavi, R. (1996). Adult. UCI. https://doi.org/10.24432/C5XW20 | CC BY 4.0 |
| bank marketing | Moro, S., Rita, P. and Cortez, P. (2014). Bank Marketing. UCI. https://doi.org/10.24432/C5K306 | CC BY 4.0 |
| connect-4 | Tromp, J. (1995). Connect-4. UCI. https://doi.org/10.24432/C59P43 | CC BY 4.0 |
| nursery | Rajkovic, V. (1989). Nursery. UCI. https://doi.org/10.24432/C5P88W | CC BY 4.0 |
| phishing websites | Mohammad, R. and McCluskey, L. (2012). Phishing Websites. UCI. https://doi.org/10.24432/C51W2X | CC BY 4.0 |
| avocado prices | OpenML 41210, https://www.openml.org/d/41210 | Open Database License, as stated there |
| black friday | OpenML 41540, https://www.openml.org/d/41540, from Analytics Vidhya | GPL-1, as stated there |

Left out: the numbers of the rows; the date, the casual and the registered users of bike sharing, which add up to the response; the marks of the terms before for the students; the weight of the census for adult; and the 2 rows of the class `recommend` of nursery.
All columns with categories are factors, also if they are numbers in the file.
