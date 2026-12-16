"""Run SciPy's bracketing root finders on the test problems.

Writes the number of function evaluations after the end points and the root
for brentq, toms748, ridder and Chandrupatla's algorithm (find_root), with
tolerances that correspond to the common stopping rule of harness/solvers.R:
an absolute tolerance tol and a relative tolerance of 4 * eps.

Usage: python 04-check-solvers.py data/test-problems.csv results/04-scipy.csv
"""

import csv
import sys

import numpy as np
import scipy
from numpy import arctan, cos, exp, floor, log, sin, sqrt  # noqa: F401
from scipy import optimize
from scipy.optimize import elementwise
from scipy.special import erf  # noqa: F401

EPS = float(np.finfo(float).eps)
TOLS = [EPS**0.25, 1e-8, 1e-12]


def step(x):
    return np.where(x < 0, 0.0, 1.0)


def make(expr):
    code = compile(expr, "<problem>", "eval")
    return lambda x: eval(code, globals(), {"x": x})


def main(src, out):
    with open(src, newline="") as fh:
        problems = list(csv.DictReader(line for line in fh if not line.startswith("#")))
    rows = []
    for p in problems:
        f = make(p["expr"])
        a, b = float(p["a"]), float(p["b"])
        for tol in TOLS:
            for name, solver in [
                ("brentq", optimize.brentq),
                ("toms748", optimize.toms748),
                ("ridder", optimize.ridder),
            ]:
                try:
                    kwargs = dict(xtol=tol, rtol=4 * EPS, full_output=True, disp=False)
                    root, res = solver(lambda x: float(f(x)), a, b, **kwargs)
                    rows.append([p["id"], name, repr(tol), res.function_calls - 2,
                                 repr(float(root)), int(res.converged)])
                except Exception as err:  # noqa: BLE001
                    rows.append([p["id"], name, repr(tol), "NA", "NA", type(err).__name__])
            try:
                res = elementwise.find_root(
                    f, (a, b),
                    tolerances=dict(xatol=tol, xrtol=4 * EPS, fatol=0, frtol=0),
                )
                rows.append([p["id"], "chandrupatla", repr(tol), int(res.nfev) - 2,
                             repr(float(res.x)), int(res.success)])
            except Exception as err:  # noqa: BLE001
                rows.append([p["id"], "chandrupatla", repr(tol), "NA", "NA", type(err).__name__])
    with open(out, "w", newline="") as fh:
        fh.write("# Evaluations after the end points (n) and roots of SciPy's bracketing\n")
        fh.write("# root finders on data/test-problems.csv, written by 04-check-solvers.py\n")
        fh.write(f"# with SciPy {scipy.__version__} and NumPy {np.__version__}.\n")
        w = csv.writer(fh, lineterminator="\n")
        w.writerow(["id", "solver", "tol", "n", "root", "status"])
        w.writerows(rows)
    print(len(rows), "rows")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
