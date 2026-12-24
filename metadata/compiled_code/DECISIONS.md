# What was done about the candidates

`REPORT.md` is written by `scripts/compiled_code_audit.py`, monthly by `.github/workflows/compiled-code-audit.yml`. This file is written by
hand: what was tried, and kept only by the rule at the top of `metadata/audits/engine_audit.md`. Read both before proposing anything.

## 2026-12-24

Kept, and rejected: see `metadata/audits/engine_audit.md`. In short, rejected were AVX2 gathers for `locate` (slower) and vectorizing the
exact sums of squared errors (changes their rounding, and so the forests).
