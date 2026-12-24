#!/usr/bin/env python3
"""The engine must not use R or Rcpp, so that cpp_tests/ and other languages can compile it: every file of YARF/src but rcpp_*.cpp and
RcppExports.cpp. Every .cpp file of the engine must include yarf_forest.h or yarf_kernels.h first (yarf_forest.h forbids fused multiply-adds,
which would make the results depend on the compiler)."""
import pathlib
import re
import sys

root = pathlib.Path(__file__).resolve().parent.parent / "YARF"
files = sorted((root / "src").glob("yarf_*.cpp")) + sorted((root / "src").glob("yarf_*.h")) + [root / "inst/include/YARF.h"]
uses_r = re.compile(r"#\s*include\s*[<\"](Rcpp|RcppEigen|R|Rinternals|Rmath|Rdefines|R_ext)\b|\bSEXP\b|\bRf_\w+|\bRcpp::(?!depends|plugins|export)"
                    r"|\bRE?printf\b|\bNA_(REAL|INTEGER|LOGICAL)\b|\b(unif|norm|exp)_rand\s*\(")
problems = []
for file in files:
    if file.name == "yarf_build_flags.h":
        continue
    text = file.read_text(encoding="utf-8")
    # comments and strings may name R; the lines stay where they are
    code = re.sub(r"//[^\n]*|/\*.*?\*/", lambda m: "\n" * m.group().count("\n"), text, flags=re.S)
    without_strings = re.sub(r'(?<!include )(?<!include)"(?:\\.|[^"\\\n])*"', '""', code)
    for number, line in enumerate(without_strings.split("\n"), 1):
        if uses_r.search(line):
            problems.append(f"{file.name}:{number}: the engine uses R: {line.strip()}")
    first = re.search(r'#\s*include\s*[<"]([^>"]+)', code)
    if file.suffix == ".cpp" and (first is None or first.group(1) not in ("yarf_forest.h", "yarf_kernels.h")):
        problems.append(f"{file.name}: yarf_forest.h must be the first include")
print("\n".join(problems) or "check_core_no_r: ok")
sys.exit(1 if problems else 0)
