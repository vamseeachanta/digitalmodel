"""Recompute finite-depth, head-sea VolturnUS-S panel solutions in SI units."""

import json
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path
from time import perf_counter

import numpy as np

from digitalmodel.floating_wind.iea15_orcaflex_spec import load_sources
from digitalmodel.floating_wind.volturnus_dynamics import _scalar
from digitalmodel.floating_wind.volturnus_structure import _numeric
from digitalmodel.marine_ops.fowt_quasi_static.hydrodynamics import (
    coefficient_arrays,
    solve_hydrodynamics,
)


def frequencies():
    """Hz, including Table 11 surge and the first WAMIT frequency."""
    return np.unique(
        np.r_[
            0.007,
            0.05 / (2 * np.pi),
            0.01,
            0.015,
            0.036,
            0.049,
            np.arange(8, 51) / 400,
            np.arange(26, 51) / 200,
            np.arange(26, 53) / 100,
        ]
    )


def solve_chunk(inputs):
    step, hz = inputs
    step = _scalar("step", step)
    hz = _numeric("hz", hz)
    if hz.ndim != 1 or hz[0] <= 0 or not np.all(np.diff(hz) > 0):
        raise ValueError("Expected increasing positive hz")
    basis, _ = load_sources()
    dataset, info = solve_hydrodynamics(basis, step, 2 * np.pi * hz, np.array([0.0]))
    added, damping, excitation = coefficient_arrays(dataset)
    np.testing.assert_allclose(dataset.omega, 2 * np.pi * hz)
    return added, damping, excitation[:, 0], info


def save_panels(folder, step, hz, added, damping, force, seconds, **info):
    """Plain SI tables, with a JSON comment for mesh and hydrostatic data."""
    seconds = _scalar("seconds", seconds, allow_zero=True)
    columns = [
        f"{key}{i}{j}" for key in ("A", "B") for i in range(1, 7) for j in range(1, 7)
    ]
    columns += [f"{key}{i}" for key in ("ReF", "ImF") for i in range(1, 7)]
    header = json.dumps(dict(seconds=seconds, **info)) + "\nHz," + ",".join(columns)
    array = np.c_[
        hz, added.reshape(-1, 36), damping.reshape(-1, 36), force.real, force.imag
    ]
    if not np.isfinite(array).all():
        raise ValueError("Invalid panel coefficients")
    np.savetxt(
        folder / f"panels-{step}.csv", array, delimiter=",", fmt="%.12g", header=header
    )


def read_panels(folder, step):
    path = folder / f"panels-{step}.csv"
    with path.open() as stream:
        info = json.loads(stream.readline().removeprefix("# "))
        values = np.loadtxt(stream, delimiter=",")
    if (
        info["panel_size"] != step
        or values.shape != (len(frequencies()), 85)
        or not np.isfinite(values).all()
    ):
        raise ValueError("Invalid panel table")
    if not np.allclose(values[:, 0], frequencies(), rtol=1e-10, atol=0):
        raise ValueError("Invalid panel frequency grid")
    _scalar("seconds", info["seconds"], allow_zero=True)
    _scalar("volume", info["volume"])
    if _numeric("stiffness", info["stiffness"]).shape != (6, 6):
        raise ValueError("Invalid panel stiffness")
    return dict(
        hz=values[:, 0],
        added=values[:, 1:37].reshape(-1, 6, 6),
        damping=values[:, 37:73].reshape(-1, 6, 6),
        force=values[:, 73:79] + 1j * values[:, 79:],
        **info,
    )


def run(folder, workers):
    if (
        isinstance(workers, bool)
        or not isinstance(workers, int)
        or not 1 <= workers <= 32
    ):
        raise ValueError("workers must be an integer from 1 to 32")
    folder.mkdir(parents=True, exist_ok=True)
    hz = frequencies()
    for step in (4, 2):
        start = perf_counter()
        with ProcessPoolExecutor(max_workers=workers) as pool:
            groups = [hz[i::workers] for i in range(workers)]
            results = list(pool.map(solve_chunk, [(step, g) for g in groups]))
        order = np.argsort(np.concatenate(groups))
        added, damping, force = [
            np.concatenate(a)[order] for a in list(zip(*results))[:3]
        ]
        info = results[0][-1]
        elapsed = perf_counter() - start
        save_panels(folder, step, hz, added, damping, force, elapsed, **info)
        print(
            f"{info['panels']} panels, {len(hz)} frequencies, {elapsed:.2f} s",
            flush=True,
        )


if __name__ == "__main__":
    import argparse

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--workers", type=int, default=1, choices=range(1, 33))
    args = parser.parse_args()
    run(args.folder, args.workers)
