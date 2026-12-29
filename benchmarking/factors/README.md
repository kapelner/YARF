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

The results are on the summary page of each run of [factors-benchmark](https://github.com/kapelner/YARF/actions/workflows/factors-benchmark.yaml), and with the plot and all fits in its artifact `factors-benchmark-report`.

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
