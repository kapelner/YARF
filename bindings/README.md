# The engine and its interfaces, for all languages

All computation of YARF is in `engine/` (C++17 with Eigen, without R), and all rules are in `cpp/`: the checks of arguments, the defaults, the warnings and messages, and what consists of several steps. A
language only converts its values, as `R/src/rcpp_interface.cpp` does for R. Every language gets a folder of its own at the root of the repository, as `R/`.

| | |
|---|---|
| `engine/` | `src/yarf_forest.h` is the forest, `yarf_data.h`, `yarf_oob.h`, `yarf_studies.h` etc. are the rest. `include/YARF.h` has the types that custom functions use. `quickjs*` is QuickJS-ng, almost unchanged (see `R/inst/COPYRIGHTS`), for custom functions in JavaScript |
| `cpp/` | **The C++ interface**, for languages that can bind to C++: R, Python, Ruby, MATLAB, JavaScript. `yarf.hpp` has the model, `yarf_models.hpp` what is made of several forests, `yarf_plots.hpp` what plots show, and `yarf_value.hpp` the one type of all arguments and results. These headers need neither Eigen nor the engine's |
| `c/` | **The C interface**, for those that can only call C: Julia, Java, C#, Rust, Go, PHP, Erlang, Swift, Stata. `yarf.h` has the same functions, with status codes, and options that are set by name. It is a layer over `cpp/` without any rules |
| `vignette/` | the one source of the vignettes of all languages, with examples of all custom functions: see `vignette/README.md` |

```sh
cmake -S bindings/c -B build && cmake --build build -j 4 && cmake --install build --prefix <where>
```

## What a language does

- **Values.** One converter in each direction for `Value`: flags, numbers, whole numbers, indices, texts, factors and lists, with names and dimensions. A data frame is a list of columns. A missing value is NaN.
- **Arguments** by their names, which are R's in every language, and only those that the user gave: the engine knows the defaults. `argument_names()` lists those of `YARF()`, for a test that compares them with the language's own.
- **Counting.** A language that counts from 1 sets `Arguments::first_index` (`yarf_set_first_index()`), and adds 1 to results of the kind `INDEX`. Nothing else depends on it. The ids of nodes are from 0 everywhere.
- **`Caller`** (`yarf_caller`): the number of threads, where to print and warn, how to notice that the user interrupts, and a seed if none is given.
- **Copies of a model** share the trees. The corrections by `calibrate()` and `threshold()` belong to one copy.
- What only the language has: its data frames, formulas, classes and graphics.

- Do not check arguments, choose defaults or write messages in a language. If something is missing, it belongs into `cpp/`, and then into `c/`. For R, `scripts/check_r_is_thin.py` fails if a function there makes errors, warnings or calculations without a reason that only R has.
- **After a function that returns a model or changes its trees**, and after `wait()`, call `Model::finish()`, and show what it returns with the model. It knows whether out-of-bag results are wanted.

## The files

`cpp_tests/` tests the engine and both interfaces without R, `test_c_interface.c` as a program in C99. `scripts/check_core_no_r.py` makes sure that all of it stays free of R, and that `YARF_VERSION` is that of the package.

**R.** An R package can only be built from its own directory, so the files of `engine/` and `cpp/` are symbolic links in `R/src` and `R/inst/include`. `R CMD build` replaces them by the files. After adding, renaming or
removing a file here, run `scripts/link_engine.sh`. Whoever copies `R/` must follow the links (`cp -L`, `tar -h`) or copy `bindings/` too. On Windows, git makes links only with `core.symlinks=true` and developer mode.

One file of R looks behind the interface: `rcpp_proximity.cpp` makes the objects of the class `YARFNode`, which share memory and exist in R only.
