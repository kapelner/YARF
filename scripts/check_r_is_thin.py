#!/usr/bin/env python3
"""R must stay a thin layer over the C++ interface in bindings/cpp, so that no rule has to be written again in the other languages. Fails if a function in R/R makes an error, a warning or a text, or calculates,
and is not in ALLOWED, which says why it may. If the rule is for every language, put it into bindings/cpp. If it is about what only R has, add the function here, with the reason.
Also fails if another file than rcpp_proximity.cpp looks behind the interface, or if a script uses a private function that R/R does not have: nobody runs most of them before they are needed."""
import pathlib
import re
import sys

root = pathlib.Path(__file__).resolve().parent.parent
ALLOWED = {
    # formulas are R's
    "data_from_formula": "formulas", "predictor_columns": "formulas", "features_from_formula": "formulas", "formula_from_options": "formulas", "without_formula": "formulas", "response_from_formula": "formulas",
    # how R calls functions
    "given": "names of arguments in '...'", "no_others": "predict() must accept '...'", "plot.YARF": "plot() must accept '...'",
    "caller_for": "how the engine prints and warns in R, and R's random numbers",
    # models that saveRDS() wrote
    "forest_pointer": "R's classes, and pointers after readRDS()", "check_is_a_forest": "R's classes", "YARF_serialize": "for saveRDS()", "YARF_import": "files", "text_to_option": "the types of R's columns",
    # the session
    "set_YARF_num_cores": "a setting of the session", "YARF_stop": "says that it is done", "YARF_merge": "a list or several arguments",
    # drawing
    "illustrate_trees": "R's devices", "class_colors": "colors", "colors_of": "colors",
    "draw_boxes": "colors and widths of lines", "importance_matrix_picture": "colors", "boundaries_picture": "colors",
}
CALLS = re.compile(r"(?<![\w.$:])(stop|warning|message|cat|lm|quantile|mean|median|sd|var|sum|round|signif|table|sample|runif|rnorm|tapply|order|cumsum|ifelse|pmin|pmax|sqrt|exp|log)\s*\(")
# what the engine has written
PRINTS = re.compile(r"cat\((of_combined\(|engine\(|engine_function\(|x\$text\))")
problems, used = [], set()
for file in sorted((root / "R/R").glob("*.R")):
    if file.name == "RcppExports.R":
        continue
    function = "?"
    for number, line in enumerate(file.read_text(encoding="utf-8").split("\n"), 1):
        start = re.match(r"`?([\w.$\[]+)`? = function\(", line)
        function = start.group(1) if start else function
        code = re.sub(r"#.*", "", re.sub(r'"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'', '""', line))
        found = [call for call in CALLS.findall(PRINTS.sub("", code))]
        if found and function in ALLOWED:
            used.add(function)
        elif found:
            problems.append(f"R/R/{file.name}:{number}: {function}() calls {', '.join(sorted(set(found)))}(): does this belong into bindings/cpp?")
for name in sorted(set(ALLOWED) - used):
    problems.append(f"{name} is in ALLOWED but does not need to be")
for file in sorted((root / "R/src").glob("rcpp_*")):
    if file.name != "rcpp_proximity.cpp" and re.search(r'#include "yarf_(api_|(?!models|plots|value)\w+\.h"(?!pp))', file.read_text(encoding="utf-8").replace('#include "yarf_forest.h"', "")):
        problems.append(f"R/src/{file.name} looks behind the C++ interface")
defined = {"YARF_globals"}  # which .onLoad() makes
for file in (root / "R/R").glob("*.R"):
    defined |= set(re.findall(r"^`?([\w.]+)`? (?:=|<-) ", file.read_text(encoding="utf-8"), re.M))
for folder in ("scripts", "benchmarking", "R/tests", "R/vignettes"):
    for file in sorted(p for p in (root / folder).rglob("*") if p.suffix in (".R", ".Rmd", ".sh")):
        for number, line in enumerate(file.read_text(encoding="utf-8").split("\n"), 1):
            for name in re.findall(r"YARF:::([\w.]+)", line):
                if name not in defined:
                    problems.append(f"{file.relative_to(root)}:{number}: there is no function {name}() in R/R")
print("\n".join(problems) or "check_r_is_thin: ok")
sys.exit(1 if problems else 0)
