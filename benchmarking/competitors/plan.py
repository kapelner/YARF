# For the workflow: checks what was asked for, and prints the comparisons as a JSON list for the matrix. The input comes from the environment, and nothing of it gets to a shell.
#
#   COMPARISONS="all" REPS="" python3 plan.py
import json
import os
import pathlib
import re
import sys

known = sorted(path.stem for path in (pathlib.Path(__file__).parent / "comparisons").glob("*.R"))
asked = [name.strip() for name in os.environ.get("COMPARISONS", "").split(",") if name.strip()] or ["all"]
reps = os.environ.get("REPS", "")
if asked == ["all"]:
    asked = known
unknown = [name for name in asked if name not in known]
if unknown:
    sys.exit(f"There are no comparisons {unknown}. Known: all, {', '.join(known)}")
if not re.fullmatch(r"([1-9][0-9]{0,2})?", reps):
    sys.exit(f"The repetitions must be a number from 1 to 999, or nothing for the usual ones, not {reps!r}")
print(json.dumps(list(dict.fromkeys(asked))))
