"""Fits one Python package once, for run.py. Only the calls of the package are timed."""
import json
import re
import subprocess
import sys
import time
from pathlib import Path

import numpy as np

job = json.loads(Path(sys.argv[1]).read_text())
n, p, trees, threads, seed = (job[k] for k in ("n", "p", "num_trees", "threads", "seed"))
mtry, min_split = job["mtry"], job["min_split"]
classification = job["task"] == "classification"


def read_data(part, rows):
    data = Path(job["data"])
    X = np.fromfile(data / f"X_{part}.bin").reshape((rows, p), order="F")
    return X, np.fromfile(data / f"y_{part}.bin")


def status_mb(field, pid="self"):
    text = Path(f"/proc/{pid}/status").read_text()
    return int(re.search(rf"^{field}:\s+(\d+)", text, re.M).group(1)) / 1024


def restart_peak(pid="self"):
    try:
        Path(f"/proc/{pid}/clear_refs").write_text("5")
    except OSError:
        pass


class ScikitLearn:
    """It counts the distinct observations of a node, not the bootstrap copies: splitting nodes with at least 4 gives
    regression trees as large as those of the packages that split nodes with at least 6 copies."""

    def __init__(self):
        import sklearn
        from sklearn.ensemble import RandomForestClassifier, RandomForestRegressor
        self.version = sklearn.__version__
        self.learner = (RandomForestClassifier if classification else RandomForestRegressor)(
            n_estimators=trees, max_features=mtry, min_samples_split=max(2, round(min_split * 0.632)), bootstrap=True, n_jobs=threads, random_state=seed)

    def fit(self):
        self.model = self.learner.fit(X, y.astype(int) if classification else y)

    def predict(self):
        return self.model.predict_proba(X_test)[:, 1] if classification else self.model.predict(X_test)

    def leaves(self):
        return np.mean([tree.get_n_leaves() for tree in self.model.estimators_])


class YDF:
    """Exact splits. YDF 0.17.0 tries one feature more than it is asked for (https://github.com/google/yggdrasil-decision-forests/issues/665), so it is asked
    for one less. Remove this when a version without the error is used. Classification splits on the entropy, not on the Gini impurity as the others."""

    def __init__(self):
        import ydf
        if mtry < 2:
            raise ValueError("YDF cannot try a single feature: 0 means its default")
        self.version = ydf.__version__
        ydf.verbose(0)
        self.data = {"x": X, "y": y.astype(int) if classification else y}
        self.learner = ydf.RandomForestLearner(
            label="y", task=ydf.Task.CLASSIFICATION if classification else ydf.Task.REGRESSION, num_trees=trees,
            num_candidate_attributes=mtry - 1, max_depth=-1, min_examples=min_split, in_split_min_examples_check=False,
            bootstrap_size_ratio=1.0, sampling_with_replacement=True, discretize_numerical_columns=False,
            compute_oob_performances=False, compute_oob_variable_importances=False, num_threads=threads, random_seed=seed)

    def fit(self):
        self.model = self.learner.train(self.data)

    def predict(self):
        return self.model.predict({"x": X_test}, num_threads=threads)

    def leaves(self):
        return (self.model.num_nodes() / trees + 1) / 2


class LightGBM:
    """Histogram splits; each tree has 63.2% of the observations, without replacement. The least size of a leaf, 2, gives
    trees about as large as those of the other packages."""

    def __init__(self):
        import lightgbm
        self.version, self.lgb = lightgbm.__version__, lightgbm
        self.params = {
            "objective": "binary" if classification else "regression", "boosting": "rf", "bagging_freq": 1,
            "bagging_fraction": 0.632, "feature_fraction": 1.0, "feature_fraction_bynode": mtry / p,
            "num_leaves": max(2, min(131072, n)), "max_depth": -1, "min_data_in_leaf": 2,
            "min_sum_hessian_in_leaf": 0.0, "min_gain_to_split": 0.0, "max_bin": 255, "min_data_in_bin": 1,
            "histogram_pool_size": 1024, "num_threads": threads, "seed": seed, "verbose": -1}

    def fit(self):
        self.model = self.lgb.train(self.params, self.lgb.Dataset(X, y), num_boost_round=trees)

    def predict(self):
        return self.model.predict(X_test, num_threads=threads)

    def leaves(self):
        return np.mean([int(k) for k in re.findall(r"^num_leaves=(\d+)", self.model.model_to_string(), re.M)])


class H2O:
    """Histogram splits; each tree has 63.2% of the observations, without replacement. The least size of a leaf, 2, gives
    trees about as large as those of the other packages."""

    def __init__(self):
        import socket

        import h2o
        import pandas as pd
        from h2o.estimators import H2ORandomForestEstimator
        self.version, self.h2o = h2o.__version__, h2o
        with socket.socket() as s:
            s.bind(("127.0.0.1", 0))
            port = s.getsockname()[1]
        jar = Path(h2o.__file__).parent / "backend" / "bin" / "h2o.jar"
        self.server = subprocess.Popen(["java", "-Xmx8g", "-jar", str(jar), "-ip", "127.0.0.1", "-port", str(port),
                                        "-name", f"yarf-benchmark-{port}", "-nthreads", str(threads)])
        for _ in range(600):
            if self.server.poll() is not None:
                raise RuntimeError("H2O's server stopped. Is Java one of the versions it supports (8 to 17)?")
            with socket.socket() as s:
                if s.connect_ex(("127.0.0.1", port)) == 0:
                    break
            time.sleep(0.1)
        for attempt in range(30):  # the port is open before the server is ready
            try:
                h2o.connect(ip="127.0.0.1", port=port, verbose=False)
                break
            except Exception:
                if attempt == 29:
                    raise
                time.sleep(1)
        h2o.no_progress()
        names = [f"x{j}" for j in range(p)]

        def frame(X, y=None):
            data = pd.DataFrame(X, columns=names)
            if y is not None:
                data["y"] = y.astype(int) if classification else y
            return h2o.H2OFrame(data)

        self.train, self.test, self.names = frame(X, y), frame(X_test), names
        if classification:
            self.train["y"] = self.train["y"].asfactor()
        self.train.nrow, self.test.nrow  # H2O is lazy: this makes the frames
        self.learner = H2ORandomForestEstimator(
            ntrees=trees, mtries=mtry, max_depth=0, min_rows=2, sample_rate=0.632, nbins=255, nbins_top_level=1024,
            min_split_improvement=0, score_tree_interval=trees, seed=seed)

    def fit(self):
        self.learner.train(self.names, "y", self.train)

    def predict(self):
        columns = self.learner.predict(self.test).as_data_frame(use_multi_thread=False)
        return columns["p1" if classification else "predict"].to_numpy()

    def leaves(self):
        summary = self.learner._model_json["output"]["model_summary"]
        return float(summary["mean_leaves"][0])


X, y = read_data("train", n)
X_test, y_test = read_data("test", job["n_test"])
model = {"scikit-learn": ScikitLearn, "YDF": YDF, "LightGBM": LightGBM, "H2O": H2O}[job["package"]]()
processes = ["self"] + ([model.server.pid] if job["package"] == "H2O" else [])

out = {"version": model.version, "baseline_mb": sum(status_mb("VmRSS", k) for k in processes)}
for k in processes:
    restart_peak(k)
start = time.perf_counter()
model.fit()
out["fit_s"] = time.perf_counter() - start
out["peak_mb"] = sum(status_mb("VmHWM", k) for k in processes)
start = time.perf_counter()
y_hat = np.asarray(model.predict(), dtype=float)
out["predict_s"] = time.perf_counter() - start

if classification:
    out["metric"] = float(np.mean((y_hat > 0.5) != y_test))
    eps = 0.5 / trees
    p1 = np.clip(y_hat, eps, 1 - eps)
    out["log_loss"] = float(-np.mean(np.where(y_test == 1, np.log(p1), np.log(1 - p1))))
else:
    out["metric"] = float(np.sqrt(np.mean((y_hat - y_test) ** 2)))
if n <= 10000:
    out["leaves"] = float(model.leaves())
assert np.isfinite(out["metric"])
Path(job["out"]).write_text(json.dumps(out))
