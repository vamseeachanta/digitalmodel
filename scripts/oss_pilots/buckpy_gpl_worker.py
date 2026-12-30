"""External BuckPy worker. Send one JSON object to scripts/reusable/buckpy_pilot.py.

    {"op":"probe"}
    {"op":"run","args":{"workbook":"case.xlsx","seed":0}}

Use a trusted local workbook, pipeline A, scenario 1. Deterministic rows give
[KP in m, operation buckle force in N, virtual anchor spacing in m].
Probability is for at least one reported buckle anywhere on the route.
"""

import json
import math
import sys
from contextlib import redirect_stdout
from importlib.metadata import version
from pathlib import Path

import numpy as np

if __name__ == "__main__":
    root = Path(__file__).resolve().parents[2]
    sys.path[:0] = [str(root / "src"), str(root)]

from digitalmodel.common import validate
from scripts.reusable.buckpy_pilot import PINS


def load_solver():
    """Load the optional solver only inside its pinned worker process."""
    if __name__ != "__main__":
        raise RuntimeError("start the worker in a separate process")
    if sys.version_info[:2] != (3, 11) or any(version(k) != v for k, v in PINS.items()):
        raise RuntimeError(f"requires Python 3.11 and {PINS}")
    from buckpy import buckpy_solver
    from buckpy.buckpy_preprocessing import import_scenario
    from numba import njit

    # BuckPy samples in compiled code, which has its own random state.
    return import_scenario, buckpy_solver, njit(lambda seed: np.random.seed(seed))


def run(workbook, seed):
    """Read a local .xlsx path and an unsigned 32-bit integer seed."""
    if not isinstance(workbook, str) or Path(workbook).suffix.lower() != ".xlsx":
        raise ValueError("workbook must be a local .xlsx path")
    if not isinstance(seed, (int, np.integer)):
        raise TypeError("seed must be an integer")
    seed = int(validate.in_range("seed", seed, 0, 2**32 - 1))
    path = Path(workbook).resolve()
    read, solver, seed_compiled = load_solver()
    _, dist, mesh, ends, _, count, sampling, _ = read(str(path.parent), path.name, "A", 1)
    if not validate.positive("Simulations", count).is_integer():
        raise ValueError("Simulations must be a positive integer")
    n_sim = int(count)
    mode = validate.in_range("Friction Sampling", sampling, 0, 1)
    if not mode.is_integer():
        raise ValueError("Friction Sampling must be 0 or 1")
    for name, values in (("distributions", dist), ("mesh", mesh), ("ends", ends)):
        if not validate.finite_values(name, values).size:
            raise ValueError(f"empty {name}")

    # Run serially so every draw uses the seeded stream, including no-buckle cases.
    np.random.seed(seed)
    seed_compiled(seed)
    hits = 0
    columns = [solver.KP_PP, solver.CBF_OP_PP, solver.VAS_PP]
    for draw in range(n_sim + 1):
        sample = solver.sample_randomness_case(int(mode), dist, mesh) if draw else np.empty(0)
        validate.finite_values("sample", sample)
        case = solver.preprocess_case(sample, mesh, ends, bl_det=not draw)
        rows, _, _ = solver.solve_case(mesh, case)
        if rows.ndim != 2 or rows.shape[1] <= max(columns):
            raise ValueError("missing BuckPy result columns")
        buckles = validate.finite_values("buckles", rows[:, columns])
        if draw:
            hits += int(len(buckles) > 0)
        else:
            deterministic = buckles.tolist()
    p = hits / n_sim
    return dict(seed=seed, n_sim=n_sim, deterministic=deterministic,
                probability=p, standard_error=math.sqrt(p * (1 - p) / n_sim))


if __name__ == "__main__":
    try:
        with redirect_stdout(sys.stderr):
            request = json.load(sys.stdin)
            if request["op"] == "probe":
                load_solver()
                result = PINS
            elif request["op"] == "run":
                result = run(**request["args"])
            else:
                raise ValueError("unknown operation")
        print(json.dumps({"ok": True, "result": result}, allow_nan=False))
    except Exception as exc:
        print(json.dumps({"ok": False, "error": f"{type(exc).__name__}: {exc}"}))
