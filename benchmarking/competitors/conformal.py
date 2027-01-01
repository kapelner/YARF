# Fits coverforest: called by comparisons/conformal.R, and with --version by packages.R.
#
#   python conformal.py folder
#
# The folder has train.csv and test.csv, whose last column of train.csv is the response (classes are 0, 1, ...), and settings.json: task, level, seed, arguments. Writes result.csv (lower and upper limits, or a column of 0 and 1 for each class) and time.json.
import importlib.metadata
import json
import pathlib
import sys
import time
import warnings

import coverforest

if sys.argv[1] == "--version":
    print(importlib.metadata.version("coverforest"))
    sys.exit()

import numpy as np

warnings.filterwarnings("ignore")
folder = pathlib.Path(sys.argv[1])
settings = json.loads((folder / "settings.json").read_text())
train = np.loadtxt(folder / "train.csv", delimiter=",", ndmin=2)
X_test = np.loadtxt(folder / "test.csv", delimiter=",", ndmin=2)
X, y = train[:, :-1], train[:, -1]
classes = settings["task"] == "classes"
if classes:
    y = y.astype(int)
model = (coverforest.CoverForestClassifier if classes else coverforest.CoverForestRegressor)(n_jobs=1, random_state=settings["seed"], **settings["arguments"])

began, processor = time.perf_counter(), time.process_time()
model.fit(X, y)
more = {"binary_output": True} if classes else {}
_, found = model.predict(X_test, alpha=1 - settings["level"], num_threads=1, **more)
spent = {"seconds": time.process_time() - processor, "elapsed": time.perf_counter() - began}

found = np.asarray(found, dtype=float)
if found.shape[0] != X_test.shape[0]:
    raise ValueError(f"the result has the shape {found.shape}")
np.savetxt(folder / "result.csv", found, delimiter=",", fmt="%.17g")
(folder / "time.json").write_text(json.dumps(spent))
