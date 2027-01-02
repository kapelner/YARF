# YARF on crazy data

Looks for bugs: fits forests to data that nobody expects, with settings drawn at random, and uses nearly everything that a model can do.
`.github/workflows/crazy-data.yaml` runs it on pushes and pull requests, and weekly with new random cases.

| file | |
|---|---|
| `data.R` | the shapes of features and responses, and the real data |
| `run.R` | the cases, the calls and what must hold; one row for each call |
| `summarize.R` | the report, and the check |

A case is some data, settings and a seed, all of which follow from its name. Fixed cases have one odd thing each and the default settings
(`X:infinite:numbers:60`, `real:airquality`). Random ones (`random-17`) combine data and settings. Each runs in a process of its own with a time limit.

## What counts as a failure

- `crash`, `timeout`: the process ended, or took too long.
- `internal_error`: an error of R or C++ itself, such as "subscript out of bounds". `internal_warning`: the same for warnings, such as "NaNs produced".
- `broken`: something that must hold does not. Predictions of a regression are in the range of `y` and not missing; probabilities are between 0 and 1 and
  add up to 1; every node has observations; SHAP values add up to the predictions; the same seed, another number of threads, a file, a duplicate and trees that are added later
  give the same forest; the order of the rows, and features multiplied by 2, change nothing; responses times a power of 2 give predictions times it.
- `sanitizer`: AddressSanitizer or UndefinedBehaviorSanitizer found something, in the jobs with these.

`refused` is no failure: YARF said what is wrong with the data or settings. The report lists these messages, so that somebody can see whether they are right.
There is no list of known failures. What is found should be fixed, and become a test in `R/tests`.

## Running it

```sh
Rscript benchmarking/crazy_data/run.R --random 100 --cores 4 --out results.csv
Rscript benchmarking/crazy_data/summarize.R --out report.md results.csv
Rscript benchmarking/crazy_data/run.R --case random-17        # one case again
```

It runs on Linux, macOS and Windows. Each case has a process of its own: a copy of the first one (`--process fork`), or on Windows, which cannot do that, a new one (`--process new`). On GitHub, runs by hand and the weekly
ones use all three systems with the same cases, and pushes and pull requests only Linux. The sanitizers run on Linux only.
