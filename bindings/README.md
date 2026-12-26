# The engine, for all languages

All computation of YARF is in `engine/` (C++17 with Eigen, without R). A language needs only a thin layer that checks arguments and
converts data, as `R/R` and `R/src/rcpp_*.cpp` are for R. Every language gets a folder of its own at the root of the repository, as `R/`.

| | |
|---|---|
| `engine/include/` | `YARF.h`, the public types, which custom functions also use, and `YARF_eigen.h`, which includes Eigen |
| `engine/src/` | the engine: `yarf_forest.h` is the forest, `yarf_data.h`, `yarf_oob.h`, `yarf_studies.h` and `yarf_model_file.h` are the rest. `quickjs.h` and `quickjs-amalgam.h` are QuickJS-ng, almost unchanged (see `R/inst/COPYRIGHTS`), for custom functions in JavaScript, and `yarf_quickjs.c` compiles it |
| `vignette/` | the one source of the vignettes of all languages, with examples of all custom functions: see `vignette/README.md` |

`cpp_tests/` tests it without R. `scripts/check_core_no_r.py` makes sure that it stays free of R.

**R.** An R package can only be built from its own directory, so the engine's files in `R/src` and `R/inst/include` are symbolic links to these files.
`R CMD build` replaces them by the files. After adding, renaming or removing a file here, run `scripts/link_engine.sh`. Whoever copies `R/`
must follow the links (`cp -L`, `tar -h`) or copy `bindings/` too. On Windows, git makes links only with `core.symlinks=true` and developer mode.
