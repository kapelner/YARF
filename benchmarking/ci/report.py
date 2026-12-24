#!/usr/bin/env python3
"""Makes the report of the benchmark and checks the accuracy of YARF.

python report.py --grid full --out report results-*.jsonl

Writes summary.md, results.csv (one row per fit), medians.csv and plots to the folder of --out. The exit code is 1 if the accuracy of YARF
is not that of the reference packages in config.json, or if YARF failed. Speed and memory never fail it.
"""
import argparse
import json
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

CONFIG = json.loads((Path(__file__).resolve().parent / "config.json").read_text())
CELL = ["task", "n", "p"]
ORDER = list(CONFIG["packages"])
REFERENCES = [k for k, v in CONFIG["packages"].items() if v.get("reference")]
ACCENT, CONTEXT, INK, MUTED, GRID = "#257de0", "#9c9c9c", "#191919", "#666666", "#e7e7e7"


def read(files):
    rows = [json.loads(line) for f in files for line in Path(f).read_text().splitlines() if line.strip()]
    columns = ["package", *CELL, "threads", "rep", "status", "message", "cpu", "version", "fit_s", "predict_s", "baseline_mb",
               "peak_mb", "metric", "log_loss", "leaves"]
    data = pd.DataFrame(rows)
    data = data.reindex(columns=columns + [c for c in data.columns if c not in columns])
    data["memory_mb"] = data["peak_mb"] - data["baseline_mb"]
    return data


def calibrate(data, expected):
    """YARF's metric over the mean of the references on the same data, averaged over repetitions and threads."""
    rows = []
    for task, n, p in expected:
        cell = data[(data.task == task) & (data.n == n) & (data.p == p)]
        yarf = cell[cell.package == "YARF"]
        ok = cell[cell.status == "ok"]
        wide = ok.pivot_table(index=["rep", "threads"], columns="package", values="metric")
        references = [k for k in REFERENCES if k in wide]
        row = dict(task=task, n=n, p=p, references=", ".join(references), ratio=np.nan, change=np.nan)
        if (yarf.status == "error").any():
            row["verdict"] = "FAIL: YARF stopped with an error"
        elif yarf.empty:
            row["verdict"] = "FAIL: no results"
        elif "YARF" not in wide:
            row["verdict"] = "not checked: YARF was too slow"
        elif not references:
            errors = cell[cell.package.isin(REFERENCES)].status.eq("error").any()
            row["verdict"] = "FAIL: the reference packages failed" if errors else "not checked: the references were too slow"
        else:
            ratio = (wide["YARF"] / wide[references].mean(axis=1)).dropna()
            if ratio.empty:
                row["verdict"] = "not checked: no fits on the same data"
            else:
                row["ratio"], row["change"] = ratio.mean(), 100 * (ratio.mean() - 1)
                row["verdict"] = "ok" if abs(ratio.mean() - 1) <= CONFIG["tolerance"] else "FAIL: accuracy differs"
        rows.append(row)
    result = pd.DataFrame(rows)
    if not result.verdict.eq("ok").any() and not result.verdict.str.startswith("FAIL").any():
        result["verdict"] = "FAIL: nothing could be checked"
    return result


def number(x, digits=3):
    return "–" if pd.isna(x) else f"{x:,.0f}" if abs(x) >= 1000 else f"{x:.{digits}g}"


def table(header, rows):
    return ["| " + " | ".join(header) + " |", "|" + "---|" * len(header), *("| " + " | ".join(map(str, r)) + " |" for r in rows), ""]


def summary(data, medians, verdicts, expected, plots):
    lines = ["# YARF against other random forests", ""]
    failed = verdicts.verdict.str.startswith("FAIL").any()
    lines += [f"**Calibration: {'FAILED' if failed else 'passed'}.** The RMSE or misclassification rate of YARF over the mean of "
              f"{', '.join(REFERENCES)} on the same data must be within {100 * CONFIG['tolerance']:g}% of 1. Speed and memory are only reported.", ""]
    lines += table(["task", "n", "p", "YARF / references", "result"],
                   [(r.task, f"{r.n:,}", r.p, "–" if pd.isna(r.ratio) else f"{r.ratio:.3f}", r.verdict) for r in verdicts.itertuples()])
    for task, n, p in expected:
        cell = medians[(medians.task == task) & (medians.n == n) & (medians.p == p)]
        if cell.empty:
            continue
        threads = cell.threads.max()
        raw = data[(data.task == task) & (data.n == n) & (data.p == p) & (data.threads == threads)]
        cell = cell[cell.threads == threads].set_index("package")
        base = cell.fit_s.get("YARF", np.nan)
        rows = []
        for package in sorted(raw.package.unique(), key=lambda k: (cell.fit_s.get(k, np.inf), ORDER.index(k))):
            splits = CONFIG["packages"][package]["splits"]
            if package not in cell.index:
                rows.append([package, splits, raw[raw.package == package].status.iloc[0]] + ["–"] * 7)
                continue
            r = cell.loc[package]
            rows.append([f"**{package}**" if package == "YARF" else package, splits, number(r.fit_s), number(r.fit_s / base), number(r.predict_s),
                         number(r.memory_mb), number(r.peak_mb), number(r.metric, 4), number(r.log_loss), number(r.leaves)])
        lines += [f"## {task}, n = {n:,}, p = {p}, {threads} thread{'s' if threads > 1 else ''}, {raw.num_trees.iloc[0]} trees", ""]
        lines += table(["package", "splits", "fit (s)", "fit / YARF", "predict (s)", "fit memory (MB)", "peak memory (MB)",
                        "RMSE" if task == "regression" else "error rate", "log loss", "leaves per tree"], rows)
    lines += ["Medians over the repetitions; all thread counts are in `medians.csv`. Fit memory is the peak while fitting minus the memory "
              "before it; for H2O it includes the Java heap, which depends on the garbage collector. Histogram splits "
              "are approximate, and LightGBM and H2O sample without replacement, so these two do not fit the same model.", ""]
    problems = data[data.status == "error"].drop_duplicates(["package", *CELL])
    if len(problems):
        lines += ["## Errors", ""]
        for r in problems.itertuples():
            lines += [f"<details><summary>{r.package}: {r.task}, n = {r.n:,}, p = {r.p}</summary>", "", "```", str(r.message), "```", "</details>", ""]
    counts = data[data.status.isin(["timeout", "skipped"])].groupby(["status", "package"]).size()
    if len(counts):
        lines += ["Fits without a result: " + "; ".join(f"{k} {s} {c}" for (s, k), c in counts.items()) + ".", ""]
    versions = data.dropna(subset=["version"]).drop_duplicates("package").set_index("package").version
    lines += ["Versions: " + ", ".join(f"{k} {versions[k]}" for k in ORDER if k in versions) + ". Processors: " + "; ".join(sorted(set(data.cpu.dropna()))) + ".",
              f"Plots: {', '.join(plots)}." if plots else ""]
    return "\n".join(lines) + "\n"


def style(ax):
    ax.spines[["top", "right", "left"]].set_visible(False)
    ax.spines["bottom"].set_color("#c2c2c2")
    ax.tick_params(which="both", length=0, labelsize=8, labelcolor=MUTED)


def panels(medians, expected, column, title, file, log):
    """One panel per data set, one dot per package at the largest number of threads, with YARF highlighted."""
    top = medians[medians.threads == medians.groupby(CELL).threads.transform("max")]
    present = [c for c in expected if ((top.task == c[0]) & (top.n == c[1]) & (top.p == c[2])).any()]
    columns = min(3, len(present))
    rows = -(-len(present) // columns)
    fig, axes = plt.subplots(rows, columns, figsize=(4.3 * columns, 2.6 * rows + 0.6), squeeze=False, layout="constrained")
    for ax in axes.flat[len(present):]:
        ax.set_visible(False)
    for ax, (task, n, p) in zip(axes.flat, present):
        cell = top[(top.task == task) & (top.n == n) & (top.p == p)].set_index("package")[column].reindex(ORDER[::-1])
        colors = [ACCENT if k == "YARF" else CONTEXT for k in cell.index]
        ax.scatter(cell, range(len(cell)), s=60, c=colors, zorder=3)
        for i, (package, value) in enumerate(cell.items()):
            if np.isnan(value):
                ax.text(0.02, i, "no result", transform=ax.get_yaxis_transform(), va="center", fontsize=8, color=MUTED)
            else:
                ax.annotate(number(value), (value, i), (7, 0), textcoords="offset points", va="center", fontsize=8, color=INK)
        if log:
            ax.set_xscale("log")
            ax.xaxis.set_major_formatter(matplotlib.ticker.FuncFormatter(lambda x, _: f"{x:g}"))
            ax.xaxis.set_minor_formatter(matplotlib.ticker.NullFormatter())
        ax.margins(x=0.2)
        ax.set_ylim(-0.6, len(cell) - 0.4)
        ax.set_yticks(range(len(cell)), cell.index)
        ax.grid(axis="x", color=GRID, linewidth=0.8)
        ax.set_title(f"{task}, n = {n:,}, p = {p}", fontsize=9, color=INK, loc="left")
        style(ax)
    fig.suptitle(title, fontsize=11, color=INK, x=0.01, ha="left")
    fig.savefig(file, dpi=130)
    plt.close(fig)


def scaling(medians, file):
    """Fit time with one thread over that with t threads: one panel per package, YARF's median in each."""
    one = medians[medians.threads == medians.threads.min()].set_index(["package", *CELL]).fit_s
    data = medians.assign(speedup=[one.get((r.package, r.task, r.n, r.p), np.nan) / r.fit_s for r in medians.itertuples()])
    wide = data.pivot_table(index=["package", *CELL], columns="threads", values="speedup").dropna()  # those with all thread counts
    lines = wide.groupby("package").median().T
    if len(lines) < 2 or lines.empty:
        return False
    names = [k for k in ORDER if k in lines]
    fig, axes = plt.subplots(1, len(names), figsize=(1.9 * len(names), 2.8), sharey=True, squeeze=False, layout="constrained")
    for ax, name in zip(axes.flat, names):
        ax.plot(lines.index, lines.index / lines.index.min(), color="#c2c2c2", linewidth=1, linestyle=":")
        ax.plot(lines.index, lines[name], color=ACCENT if name == "YARF" else MUTED, linewidth=2, marker="o", markersize=6)
        if not np.isnan(lines[name].iloc[-1]):
            ax.annotate(f"{lines[name].iloc[-1]:.1f}×", (lines.index[-1], lines[name].iloc[-1]), (0, -14), textcoords="offset points", ha="center", fontsize=8, color=INK)
        ax.set_title(name, fontsize=9, color=INK, loc="left")
        ax.set_xticks(lines.index)
        ax.margins(x=0.15)
        ax.set_ylim(bottom=0)
        ax.grid(axis="y", color=GRID, linewidth=0.8)
        ax.set_xlabel("threads", fontsize=8, color=MUTED)
        style(ax)
    fig.suptitle(f"Speedup of fitting over {lines.index.min()} thread, median over the data sets fitted with all (dotted: ideal)", fontsize=11, color=INK, x=0.01, ha="left")
    fig.savefig(file, dpi=130)
    plt.close(fig)
    return True


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("files", nargs="+")
    parser.add_argument("--grid", choices=CONFIG["grids"], help="data sets that must have results; default: those in the files")
    parser.add_argument("--out", default="report")
    args = parser.parse_args()
    out = Path(args.out)
    out.mkdir(parents=True, exist_ok=True)
    data = read(args.files)
    if args.grid:
        grid = CONFIG["grids"][args.grid]
        expected = [(task, n, p) for task in grid["tasks"] for n in grid["n"] for p in grid["p"]]
    else:
        expected = list(data[CELL].drop_duplicates().itertuples(index=False, name=None))
    if (data.groupby(CELL).num_trees.nunique() > 1).any():
        sys.exit("The files have fits of the same data with different numbers of trees")
    ok = data[data.status == "ok"]
    values = ["fit_s", "predict_s", "memory_mb", "peak_mb", "metric", "log_loss", "leaves"]
    medians = ok.groupby([*CELL, "threads", "package"], as_index=False)[values].median()
    medians["fits"] = ok.groupby([*CELL, "threads", "package"]).size().to_numpy()
    data.to_csv(out / "results.csv", index=False)
    medians.to_csv(out / "medians.csv", index=False)
    plots = []
    if len(medians):
        most = "with the most threads"
        for column, title, log in (("fit_s", f"Seconds to fit, {most} (log scale)", True), ("predict_s", f"Seconds to predict, {most} (log scale)", True),
                                   ("memory_mb", f"Memory to fit in MB, {most} (log scale)", True), ("metric", "RMSE or misclassification rate", False)):
            panels(medians, expected, column, title, out / f"{column}.png", log)
            plots.append(f"{column}.png")
        if scaling(medians, out / "threads.png"):
            plots.append("threads.png")
    verdicts = calibrate(data, expected)
    text = summary(data, medians, verdicts, expected, plots)
    (out / "summary.md").write_text(text)
    print(text)
    sys.exit(int(verdicts.verdict.str.startswith("FAIL").any()))


if __name__ == "__main__":
    main()
