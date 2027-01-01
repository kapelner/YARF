# What was decided about the findings

`REPORT.md` and `results/` are written by `scripts/algorithm_audit.py`, monthly by `.github/workflows/algorithm-audit.yml`. This file is written by hand: one row for each finding that was decided, with its
id from the report. The agents read it, and do not propose again what was rejected, unless there is new evidence. Earlier decisions are in `metadata/audits/engine_audit.md` and
`metadata/compiled_code/DECISIONS.md`, which they read too.

A change is kept only by the rule at the top of `metadata/audits/engine_audit.md`. One that changes results also needs evidence that they are better.

| Finding | Decision | Why |
|---|---|---|
