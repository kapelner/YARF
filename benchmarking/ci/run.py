#!/usr/bin/env python3
"""Fits every package on the same simulated data, each fit in a fresh process, and appends one JSON line per fit.

python run.py --grid smoke --out results.jsonl          # the whole grid
python run.py --grid full --cell regression,1000,10 --out results.jsonl
python run.py --grid full --shards                      # the cells as a GitHub Actions matrix

--packages, --threads, --reps and --trees override the grid, e.g. to go past 4 threads on a larger machine.
"""
import argparse
import json
import os
import platform
import random
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
CONFIG = json.loads((HERE / "config.json").read_text())


def cells(grid):
    return [(task, n, p) for task in grid["tasks"] for n in grid["n"] for p in grid["p"]]


def simulate(task, n, p, rng):
    """Friedman's function of the first 5 features; the others are noise. Classes are drawn from its logistic transform."""
    import numpy as np  # not at the top, so that --shards needs only Python
    X = rng.uniform(size=(n, p))
    f = 10 * np.sin(np.pi * X[:, 0] * X[:, 1]) + 20 * (X[:, 2] - 0.5) ** 2 + 10 * X[:, 3] + 5 * X[:, 4]
    if task == "regression":
        return X, f + rng.normal(size=n)
    return X, (rng.uniform(size=n) < 1 / (1 + np.exp(-(f - 14.4)))).astype(float)


def write_data(folder, task, n, p, rep):
    """Column-major doubles, which R and numpy both read without rounding."""
    import numpy as np
    rng = np.random.default_rng([rep, n, p, task == "regression"])
    for part, rows in (("train", n), ("test", CONFIG["n_test"])):
        X, y = simulate(task, rows, p, rng)
        X.ravel(order="F").tofile(folder / f"X_{part}.bin")
        y.tofile(folder / f"y_{part}.bin")


def cpu_model():
    try:
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith("model name"):
                return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return platform.processor()


def fit(job, folder, timeout):
    spec, out = folder / "job.json", folder / "out.json"
    out.unlink(missing_ok=True)
    spec.write_text(json.dumps({**job, "data": str(folder), "out": str(out)}))
    runner = CONFIG["packages"][job["package"]]["runner"]
    command = ["Rscript", str(HERE / "fit.R")] if runner == "R" else [sys.executable, str(HERE / "fit.py")]
    threads = str(job["threads"])
    env = {**os.environ, "OMP_NUM_THREADS": threads, "OPENBLAS_NUM_THREADS": threads, "MKL_NUM_THREADS": threads}
    with open(folder / "log.txt", "w+") as log:
        process = subprocess.Popen(command + [str(spec)], stdout=log, stderr=subprocess.STDOUT, env=env, start_new_session=True)
        try:
            process.wait(timeout)
            status = "ok" if process.returncode == 0 and out.exists() else "error"
        except subprocess.TimeoutExpired:
            status = "timeout"
        finally:  # the process group, as H2O has a server
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.wait()
        log.seek(0)
        tail = log.read()[-1500:]
    result = {**job, "status": status}
    if status == "ok":
        result.update(json.loads(out.read_text()))
    elif status == "error":
        result["message"] = f"exit code {process.returncode}: {tail}"
    return result


def schedule(packages, threads, reps, rng):
    """The first repetition starts with most threads, so that a fit that is too slow is not tried with fewer."""
    for rep in range(1, reps + 1):
        if rep == 1:
            order = [(k, t) for t in sorted(threads, reverse=True) for k in rng.sample(packages, len(packages))]
        else:
            order = [(k, t) for t in threads for k in packages]
            rng.shuffle(order)
        yield rep, order


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--grid", choices=CONFIG["grids"], default="smoke")
    parser.add_argument("--cell", help="task,n,p")
    parser.add_argument("--shards", action="store_true")
    parser.add_argument("--out", default="results.jsonl")
    parser.add_argument("--packages", type=lambda s: s.split(","))
    parser.add_argument("--threads", type=lambda s: [int(t) for t in s.split(",")])
    parser.add_argument("--reps", type=int)
    parser.add_argument("--trees", type=int)
    parser.add_argument("--deadline-min", type=float, default=float("inf"), help="start no fit after this many minutes")
    args = parser.parse_args()
    grid = CONFIG["grids"][args.grid]
    if args.shards:
        names = [""] if grid["one_shard"] else [f"{task},{n},{p}" for task, n, p in cells(grid)]
        print(json.dumps([{"cell": c, "name": c.replace(",", "-") or "all"} for c in names]))
        return

    todo = cells(grid)
    if args.cell:
        task, n, p = args.cell.split(",")
        todo = [(task, int(n), int(p))]
    packages = args.packages or list(CONFIG["packages"])
    threads = args.threads or grid["threads"]
    start, cpu = time.monotonic(), cpu_model()
    rng = random.Random(1)
    with open(args.out, "a") as results, tempfile.TemporaryDirectory() as tmp:
        folder = Path(tmp)
        for task, n, p in todo:
            trees = args.trees or grid.get("num_trees_by_n", {}).get(str(n), grid["num_trees"])
            timed_out = {}  # package -> most threads with which it timed out
            for rep, order in schedule(packages, threads, args.reps or grid["reps"], rng):
                write_data(folder, task, n, p, rep)
                for package, t in order:
                    job = {
                        "package": package, "task": task, "n": n, "p": p, "threads": t, "rep": rep, "num_trees": trees,
                        "mtry": max(1, p // 3 if task == "regression" else int(p ** 0.5)),
                        "min_split": CONFIG["min_split"][task], "n_test": CONFIG["n_test"], "seed": rep,
                    }
                    if t <= timed_out.get(package, 0):
                        result = {**job, "status": "skipped", "message": "timed out before with at least as many threads"}
                    elif time.monotonic() - start > 60 * args.deadline_min:
                        result = {**job, "status": "skipped", "message": "deadline of the job"}
                    else:
                        result = fit(job, folder, grid["timeout_s"])
                    if result["status"] == "timeout":
                        timed_out[package] = max(t, timed_out.get(package, 0))
                    result["cpu"] = cpu
                    results.write(json.dumps(result) + "\n")
                    results.flush()
                    print(f"{task} n={n} p={p} threads={t} rep={rep} {package}: {result['status']}",
                          f"fit {result['fit_s']:.2f} s, {result['metric']:.4f}" if result["status"] == "ok" else result.get("message", ""),
                          flush=True)


if __name__ == "__main__":
    main()
