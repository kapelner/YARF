# Two vignettes for every language

`vignette.src.md` is the master: the prose once, and the code blocks of each language. Each language's vignette is made from it, so a change of the text reaches all of them.
The idea and the markup are those of [bartMachine](https://github.com/kapelner/bartMachine/tree/master/bindings/vignette). R is the first language; the 13 others of
`scripts/vignette/vignette_source.py` (Python, Julia, JavaScript, Java, C#, Go, Rust, PHP, Erlang, Ruby, Swift, MATLAB, Stata) join when their packages exist.

| | |
|---|---|
| `vignette.src.md` | the master. The head of `scripts/vignette/vignette_source.py` describes its markup |
| `custom_functions.src.md` | the master of the second vignette, which compares each custom function with the default. Its results are in `r_outputs_custom-functions.txt` |
| `custom_functions/` | its functions, in C++ only |
| `vignette_names.json` | how each language spells the names that the prose uses. A language takes part once it is here |
| `custom/` | the custom functions of the examples, each in C++ and in JavaScript. They are the same for all languages, as the engine gets them as text |
| `data/` | the one data set of all examples as CSV, written by the builder of R: `homes.csv`, and `new_homes.csv` for the year after. An empty field is a missing value |
| `r_outputs.txt` | the code of R's vignette and what it printed: the numbers that the other languages must give |

## Changing the vignette

```sh
R CMD INSTALL R                                                      # the YARF of the working tree; add --library to install it elsewhere
python3 scripts/vignette/vignette_source.py assemble                 # vignette.src.md -> R/vignettes/YARF.Rmd.orig
Rscript scripts/vignette/build_r_vignette.R                          # runs it -> R/vignettes/YARF.Rmd, figures/, data/ and r_outputs.txt
Rscript scripts/vignette/build_r_vignette.R --vignette=custom-functions   # the same for the second vignette, into R/vignettes/custom-functions.Rmd
python3 scripts/vignette/vignette_source.py check
```

All examples of the main vignette use the homes that the part `homes` simulates: a new example should ask another question about them. The builder runs that part's code before every other part.

The builder takes two to three minutes on 12 cores, and needs a C++ compiler. With the names of parts (`build_r_vignette.R offer staging`), it runs only these again, and the
others if they changed. Commit everything that it writes: `R/vignettes/YARF.Rmd` has the outputs in it, so building or checking the package runs none of the code. Never edit
`YARF.Rmd` or `YARF.Rmd.orig`.

In the second vignette, each part has a situation of its own, in which the default lacks something that the custom function knows, and the code of the part `setup` is run before
each. Give the default its best settings (`tuned()`), and first look whether an argument does the same as the function. If the numbers do not show a gain, the text must say so. The part
`together` makes the table of all results at the end.

`check`, which `scripts/check_all.sh` and CI run, fails if a made file does not fit the master, if the vignette leaves out a function that the package exports, an argument of `YARF()`, an argument for custom
functions, or a value of `type` or `interval` that `predict()` for a YARF model accepts (read from `bindings/cpp/yarf_api_predict.cpp`; it must occur as `type = "..."` or `interval = "..."`), or if an example does not define the same functions in both C++ and JavaScript. It does not run the code or compare numbers. The numbers in the prose are not
checked: read them again after a change of the engine or of an example.

## Adding a language

1. Give its spelling of every name in `vignette_names.json`.
2. Put its code blocks next to those of R, in `<!-- only python -->` regions. `vignette_source.py todo python` lists the parts that have none yet. Take the data from `data/` and the
   custom functions from `custom/`, as they are.
3. `assemble` writes the input of its builder, in the file that `LANGUAGES` names. Write the builder, as `build_r_vignette.R` is for R, and let it compare the numbers with `r_outputs.txt`.

The engine and its random numbers are the same in every language, so the same settings and seeds give the same forests. These numbers cannot be compared, as they depend on R's
own random numbers or on time: the samples for the staging, the shuffled
variable, the forest that is stopped by hand, and the bakeoff. Nor can the comparison with other packages: its tables are typed in, from the run of the CI workflow
`package-benchmark` that it names. After a new run, renew all of its numbers together, also those in the text.
