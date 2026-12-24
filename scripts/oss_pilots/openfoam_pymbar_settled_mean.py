# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional pymbar (MIT) cross-check of the standard error of a settled
# ABOUTME: CFD force mean against force_cycle_average.central_value.
"""pymbar cross-check of the settled-mean standard error (CFD scout, 24 Dec 2026).

pymbar (https://github.com/choderalab/pymbar, MIT, PyPI ``pymbar``) is used
only from this script and only when installed; it is not a dependency of
digitalmodel. Tested with pymbar 4.0.3:

    pip install pymbar==4.0.3

The calculator stays ``digitalmodel.solvers.openfoam.force_cycle_average.
central_value`` (transient cut and half-period block standard error). pymbar's
``timeseries.statistical_inefficiency`` (Chodera et al. 2007; integrated
autocorrelation time, summed until the autocorrelation first turns negative)
is applied to the *same* window as an independent comparator:

    standard error = s / sqrt(N / g)

The comparison is reported, never averaged. ``compare`` returns AGREE when the
two standard errors are within a factor of 2, otherwise NOT_ESTABLISHED.

pymbar's ``detect_equilibration`` (Chodera 2016) is run on the VS-01 histories
only to record a counterexample: on deterministic vortex-shedding signals it
keeps the start-up transient. It is not used for the transient cut.

Run: PYTHONPATH=src python scripts/oss_pilots/openfoam_pymbar_settled_mean.py [--reps 300]
"""

from __future__ import annotations

import argparse
import contextlib
import io
import json
import math
import sys
import warnings
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
VS01 = ROOT / "docs/domains/cfd/runs/vs-01-cylinder-re100/results"
PYMBAR_VERSION_TESTED = "4.0.3"
AGREEMENT_FACTOR = 2.0

if str(ROOT / "src") not in sys.path:
    sys.path.insert(0, str(ROOT / "src"))


def _central_value():
    from digitalmodel.solvers.openfoam.force_cycle_average import central_value

    return central_value


def _timeseries():
    """pymbar.timeseries, or None when pymbar is absent. Its import banner is suppressed."""
    try:
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()), warnings.catch_warnings():
            warnings.simplefilter("ignore")
            from pymbar import timeseries
    except ImportError:
        return None
    return timeseries


def pymbar_standard_error(window):
    """(statistical inefficiency g, standard error of the mean) from pymbar."""
    ts = _timeseries()
    if ts is None:
        return None
    y = np.asarray(window, dtype=float)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        g = float(ts.statistical_inefficiency(y))
    return g, float(y.std(ddof=1) / math.sqrt(len(y) / g))


def compare(iterations, series, period):
    """Repository central value and pymbar standard error on the same window."""
    t = np.asarray(iterations, dtype=float)
    y = np.asarray(series, dtype=float)
    ours = _central_value()(t, y, period)
    out = {
        "mean": ours["mean"],
        "window_start": ours["window_start"],
        "transient_end": ours["transient_end"],
        "se_repository": ours["standard_error"],
        "se_pymbar": None,
        "g_pymbar": None,
        "ratio": None,
        "verdict": "NOT_ESTABLISHED",
        "reason": None,
    }
    if ours["standard_error"] is None:
        out["reason"] = "repository standard error unavailable: " + str(ours["note"])
        return out
    theirs = pymbar_standard_error(y[t >= ours["window_start"]])
    if theirs is None:
        out["reason"] = "pymbar not installed"
        return out
    out["g_pymbar"], out["se_pymbar"] = theirs
    out["ratio"] = out["se_pymbar"] / ours["standard_error"] if ours["standard_error"] > 0 else math.inf
    if 1 / AGREEMENT_FACTOR <= out["ratio"] <= AGREEMENT_FACTOR:
        out["verdict"] = "AGREE"
    else:
        out["reason"] = (
            f"standard errors differ by a factor of {out['ratio']:.3g}; a deterministic "
            "oscillation or a window short against the correlation time is likely"
        )
    return out


def ar1(phi, n, sigma, seed):
    """AR(1) series x_i = phi x_(i-1) + e_i; exact g = (1 + phi) / (1 - phi)."""
    from scipy.signal import lfilter

    e = np.random.default_rng(seed).normal(scale=sigma, size=n)
    return lfilter([1.0], [1.0, -phi], e)


def vs01_rows():
    """VS-01 mean Cd per grid: repository vs pymbar, plus the detect_equilibration counterexample."""
    runs = json.loads((VS01 / "results.json").read_text())["runs"]
    ts = _timeseries()
    rows = []
    for grid in ("coarse", "medium", "fine"):
        a = np.genfromtxt(VS01 / f"history_{grid}.csv", delimiter=",", names=True)
        t, cd = a["t"], a["Cd"]
        period = 1.0 / runs[grid]["St"]  # lift (shedding) period; Cd oscillates at twice St
        row = {"grid": grid, "period": period, "Cd_mean_run_record": runs[grid]["Cd_mean"]}
        row.update(compare(t, cd, period))
        if ts is not None:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")
                t0, g, neff = ts.detect_equilibration(cd, nskip=10)
            tail = cd[int(t0):]
            row["detect_equilibration"] = {
                "t0": float(t[int(t0)]),
                "mean": float(tail.mean()),
                "se": float(tail.std(ddof=1) / math.sqrt(neff)),
                "keeps_start_up": bool(t[int(t0)] < row["transient_end"]),
            }
        rows.append(row)
    return rows


def monte_carlo(amplitude, phi, sigma, reps, *, period=400, n=8000, tau=600.0, offset=5.0, seed=7):
    """Synthetic hull-force history 1 + offset e^(-t/tau) + A sin(2 pi t / P + random phase) + AR(1).

    Returns the root-mean-square error of each mean about the exact value 1 and the
    fraction of replicates with |error| <= 2 standard errors.
    """
    rng = np.random.default_rng(seed)
    t = np.arange(n, dtype=float)
    err, se_ours, se_theirs = [], [], []
    for _ in range(reps):
        noise = ar1(phi, n, sigma, int(rng.integers(2**31))) if sigma > 0 else 0.0
        y = 1.0 + offset * np.exp(-t / tau) + amplitude * np.sin(2 * np.pi * t / period + rng.uniform(0, 2 * np.pi)) + noise
        c = compare(t, y, period)
        err.append(c["mean"] - 1.0)
        se_ours.append(c["se_repository"])
        se_theirs.append(c["se_pymbar"])
    err = np.array(err)
    result = {"A": amplitude, "phi": phi, "sigma": sigma, "reps": reps, "rms_error": float(np.sqrt(np.mean(err**2)))}
    for key, se in (("repository", se_ours), ("pymbar", se_theirs)):
        if se[0] is None:
            result[key] = None
            continue
        se = np.array(se, dtype=float)
        result[key] = {"mean_se": float(se.mean()), "coverage_2se": float(np.mean(np.abs(err) <= 2 * se))}
    return result


MC_CASES = ((0.0, 0.9, 0.05), (0.0, 0.99, 0.02), (0.2, 0.9, 0.05), (0.2, 0.0, 0.0001))


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--reps", type=int, default=300)
    args = parser.parse_args(argv)
    if _timeseries() is None:
        print("pymbar not installed; cross-check skipped", file=sys.stderr)
    g = pymbar_standard_error(ar1(0.9, 20000, 1.0, 1))
    report = {
        "pymbar_version_tested": PYMBAR_VERSION_TESTED,
        "ar1_phi_0.9": {"g_exact": 19.0, "g_pymbar": None if g is None else g[0]},
        "vs01_mean_cd": vs01_rows(),
        "monte_carlo": [monte_carlo(a, p, s, args.reps) for a, p, s in MC_CASES],
    }
    print(json.dumps(report, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
