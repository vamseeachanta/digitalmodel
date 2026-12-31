# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Matched cases for the SALib pilot (#5770): SALib and digitalmodel
# ABOUTME: against closed-form Sobol and exact Morris-grid values.
"""Matched sensitivity cases: SALib against closed forms and digitalmodel (#5770).

SALib (https://github.com/SALib/SALib, MIT, PyPI ``SALib``) is optional.
Tested with SALib 1.5.1 and 1.6.0. 1.6.0 requires numpy>=2, which conflicts with
digitalmodel's numpy<2 pin; install 1.5.1 into the test environment only:

    pip install SALib==1.5.1

Every case has one reference that needs neither SALib nor sampling:

1. Ishigami (Ishigami and Homma 1990), a = 7, b = 0.1, x_i ~ U(-pi, pi).
   First-order and total Sobol indices in closed form (Saltelli et al. 2008,
   *Global Sensitivity Analysis: The Primer*, sec. 4.10, exercise 5,
   eq. (4.34) and its variance derivation, pp. 179-182; a = 7 and b = 0.1
   from sec. 5.3.4, exercise 2).
2. Sobol g-function (Sobol' 1993; Saltelli et al. 2010, Comput. Phys. Commun.
   181, 259-270), x_i ~ U(0, 1), a = (0, 1, 4.5, 9, 99, 99, 99, 99).
   V_i = 1 / (3 (1 + a_i)^2), V = prod(1 + V_i) - 1,
   S_i = V_i / V, ST_i = V_i prod_{j != i}(1 + V_j) / V.
3. Morris mu* (Campolongo et al. 2007) on both functions. The reference is the
   population mu* over the Morris grid: the mean of |EE_i| over every grid pair
   (x_i = l, x_i = l + Delta) and every grid point of the other inputs, with
   p = 4 levels and Delta = p / (2 (p - 1)) = 2/3 of the unit range. SALib
   scales EE by Delta in unit-hypercube terms, so mu* is per unit range.
4. digitalmodel ``structural.fatigue.fatigue_reliability.sensitivity_analysis``.
   Its limit state g = ln A - m ln S - ln N_d is linear in two independent
   normals (ln S, ln A), so S_stress = m^2 s_S^2 / (m^2 s_S^2 + s_A^2) with
   s^2 = ln(1 + COV^2); S_sn = 1 - S_stress; ST = S1 (additive).
   The in-house estimator (a Jansen variant: centred-variance numerator,
   pooled-variance denominator, clipped at zero, so biased at finite n; see
   ``jansen_variant_mean_sn``) and SALib Sobol (normal inputs) are both
   compared with that value.

Run ``python scripts/oss_pilots/salib_matched_cases.py`` to print the table
used in ``docs/oss-landscape/salib-matched-cases.md``.
"""

from __future__ import annotations

import itertools
import json
import math
import sys
from dataclasses import asdict, dataclass

import numpy as np

SALIB_VERSION_TESTED = ("1.5.1", "1.6.0")

ISHIGAMI_A = 7.0
ISHIGAMI_B = 0.1
G_A = (0.0, 1.0, 4.5, 9.0, 99.0, 99.0, 99.0, 99.0)
MORRIS_LEVELS = 4

# ---------------------------------------------------------------------------
# Test functions on the unit hypercube (SALib scales X to the bounds itself)
# ---------------------------------------------------------------------------


def ishigami(x: np.ndarray, a: float = ISHIGAMI_A, b: float = ISHIGAMI_B) -> np.ndarray:
    """Ishigami function of x in (-pi, pi)^3, rows are samples."""
    x = np.atleast_2d(x)
    return (
        np.sin(x[:, 0]) + a * np.sin(x[:, 1]) ** 2 + b * x[:, 2] ** 4 * np.sin(x[:, 0])
    )


def g_function(x: np.ndarray, a=G_A) -> np.ndarray:
    """Sobol g-function of x in (0, 1)^k, rows are samples."""
    x = np.atleast_2d(x)
    a = np.asarray(a, dtype=float)
    return np.prod((np.abs(4.0 * x - 2.0) + a) / (1.0 + a), axis=1)


# ---------------------------------------------------------------------------
# Closed-form references
# ---------------------------------------------------------------------------


def ishigami_indices(a: float = ISHIGAMI_A, b: float = ISHIGAMI_B):
    """Analytic (S1, ST) of the Ishigami function."""
    v1 = (1 + b * math.pi**4 / 5) ** 2 / 2
    v2 = a**2 / 8
    v13 = b**2 * math.pi**8 * (1 / 18 - 1 / 50)
    v = v1 + v2 + v13
    return np.array([v1 / v, v2 / v, 0.0]), np.array([(v1 + v13) / v, v2 / v, v13 / v])


def g_function_indices(a=G_A):
    """Analytic (S1, ST) of the Sobol g-function."""
    a = np.asarray(a, dtype=float)
    vi = 1.0 / (3.0 * (1.0 + a) ** 2)
    prod = np.prod(1.0 + vi)
    v = prod - 1.0
    return vi / v, vi * (prod / (1.0 + vi)) / v


def jansen_variant_mean_sn(n, stress_share: float) -> float:
    """Exact finite-n mean of the in-house S_sn estimate before clipping.

    The in-house estimator divides a centred difference variance by the
    pooled variance of the 2n outputs, so it is biased at finite n:
    E[S_sn] = 1 - 2 (n - 1) [q^2 / (2n - 1) + q (1 - q) / (2n - 3)],
    with q = S_stress, for the Gaussian (linear) fatigue limit state. Clipping
    negative estimates to zero can only raise the mean further.
    """
    from digitalmodel.common.validate import finite

    # np.timedelta64 subclasses np.signedinteger, so refuse it by name.
    if isinstance(n, (bool, np.bool_, np.timedelta64)) or not isinstance(
        n, (int, np.integer)
    ):
        raise TypeError("n shall be an integer")
    n = int(n)
    if n < 2:
        raise ValueError("n shall be at least 2")
    # finite() refuses bool, str, bytes, timedelta and complex (TypeError)
    # and NaN or inf (ValueError).
    q = finite("stress_share", stress_share)
    if not 0.0 <= q <= 1.0:
        raise ValueError("stress_share shall lie in [0, 1]")
    return 1.0 - 2.0 * (n - 1) * (q**2 / (2 * n - 1) + q * (1 - q) / (2 * n - 3))


def fatigue_indices(m: float, cov_stress: float, cov_sn: float):
    """Analytic first-order indices (stress, sn) of g = ln A - m ln S - ln N_d."""
    vs = m**2 * math.log(1 + cov_stress**2)
    va = math.log(1 + cov_sn**2)
    return np.array([vs / (vs + va), va / (vs + va)])


def morris_grid_mu_star(func, bounds, levels: int = MORRIS_LEVELS) -> np.ndarray:
    """Exact population mu* over the Morris grid (EE per unit range, as SALib).

    Each input steps from grid level l to l + Delta (Delta = p / (2 (p - 1)));
    all other inputs run over every grid level. The mean of |dY| / Delta is
    the value that Morris sampling estimates.
    """
    k = len(bounds)
    lo = np.array([b[0] for b in bounds], dtype=float)
    span = np.array([b[1] - b[0] for b in bounds], dtype=float)
    grid = np.arange(levels) / (levels - 1)
    delta = levels / (2.0 * (levels - 1))
    starts = grid[grid + delta <= 1.0 + 1e-12]
    pts = np.array(list(itertools.product(grid, repeat=k - 1)))
    mu = np.zeros(k)
    for i in range(k):
        total, count = 0.0, 0
        for s in starts:
            base = np.insert(pts, i, s, axis=1)
            step = base.copy()
            step[:, i] += delta
            dy = func(lo + step * span) - func(lo + base * span)
            total += np.abs(dy).sum() / delta
            count += len(dy)
        mu[i] = total / count
    return mu


# ---------------------------------------------------------------------------
# SALib and digitalmodel estimates
# ---------------------------------------------------------------------------


def salib_sobol(func, bounds, n: int, seed: int, dists=None):
    from SALib.analyze import sobol as sobol_analyze  # optional
    from SALib.sample import sobol as sobol_sample

    problem = {
        "num_vars": len(bounds),
        "names": [f"x{i + 1}" for i in range(len(bounds))],
        "bounds": [list(b) for b in bounds],
    }
    if dists is not None:
        problem["dists"] = list(dists)
    X = sobol_sample.sample(problem, n, calc_second_order=False, seed=seed)
    res = sobol_analyze.analyze(problem, func(X), calc_second_order=False, seed=seed)
    return np.asarray(res["S1"]), np.asarray(res["ST"]), len(X)


def salib_morris(
    func, bounds, trajectories: int, seed: int, levels: int = MORRIS_LEVELS
):
    from SALib.analyze import morris as morris_analyze  # optional
    from SALib.sample import morris as morris_sample

    problem = {
        "num_vars": len(bounds),
        "names": [f"x{i + 1}" for i in range(len(bounds))],
        "bounds": [list(b) for b in bounds],
    }
    X = morris_sample.sample(problem, trajectories, num_levels=levels, seed=seed)
    res = morris_analyze.analyze(problem, X, func(X), num_levels=levels, seed=seed)
    return np.asarray(res["mu_star"]), len(X)


def fatigue_case(
    m: float = 3.0,
    a: float = 1.0e12,
    stress: float = 50.0,
    life: float = 1.0e6,
    cov_stress: float = 0.1,
    cov_sn: float = 0.1,
):
    """Inputs of the digitalmodel matched case (illustrative, not a design case)."""
    return {
        "m": m,
        "A": a,
        "stress": stress,
        "life": life,
        "cov_stress": cov_stress,
        "cov_sn": cov_sn,
    }


def digitalmodel_fatigue_sobol(case, n: int, seed: int):
    from digitalmodel.structural.fatigue.fatigue_reliability import sensitivity_analysis
    from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve

    curve = PowerLawSNCurve(name="matched", A=case["A"], m=case["m"])
    res = sensitivity_analysis(
        curve,
        case["stress"],
        case["life"],
        case["cov_stress"],
        case["cov_sn"],
        n_samples=n,
        seed=seed,
    )
    fo = res["first_order"]
    return np.array([fo["stress"], fo["sn"]]), res["n_evaluations"]


def salib_fatigue_sobol(case, n: int, seed: int):
    """SALib Sobol on the same limit state, normal inputs ln S and ln A."""
    ss = math.sqrt(math.log(1 + case["cov_stress"] ** 2))
    sa = math.sqrt(math.log(1 + case["cov_sn"] ** 2))
    mu_s = math.log(case["stress"]) - 0.5 * ss**2
    mu_a = math.log(case["A"]) - 0.5 * sa**2
    m, ln_nd = case["m"], math.log(case["life"])

    def limit_state(x):
        return x[:, 1] - m * x[:, 0] - ln_nd

    return salib_sobol(
        limit_state, [(mu_s, ss), (mu_a, sa)], n, seed, dists=["norm", "norm"]
    )


# ---------------------------------------------------------------------------
# Table
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Row:
    case: str
    quantity: str
    tool: str
    reference: tuple
    estimate: tuple
    max_abs_error: float
    evaluations: int


def _row(case, quantity, tool, ref, est, n):
    ref = np.asarray(ref, dtype=float)
    est = np.asarray(est, dtype=float)
    return Row(
        case,
        quantity,
        tool,
        tuple(np.round(ref, 4)),
        tuple(np.round(est, 4)),
        float(np.round(np.max(np.abs(est - ref)), 4)),
        int(n),
    )


ISHIGAMI_BOUNDS = [(-math.pi, math.pi)] * 3
G_BOUNDS = [(0.0, 1.0)] * len(G_A)


def matched_table(
    sobol_n: int = 2**13, morris_r: int = 500, seed: int = 1
) -> list[Row]:
    rows = []
    s1, st = ishigami_indices()
    e1, et, n = salib_sobol(ishigami, ISHIGAMI_BOUNDS, sobol_n, seed)
    rows += [
        _row("Ishigami", "S1", "SALib sobol", s1, e1, n),
        _row("Ishigami", "ST", "SALib sobol", st, et, n),
    ]
    s1, st = g_function_indices()
    e1, et, n = salib_sobol(g_function, G_BOUNDS, sobol_n, seed)
    rows += [
        _row("g-function", "S1", "SALib sobol", s1, e1, n),
        _row("g-function", "ST", "SALib sobol", st, et, n),
    ]
    for name, f, b in (
        ("Ishigami", ishigami, ISHIGAMI_BOUNDS),
        ("g-function", g_function, G_BOUNDS),
    ):
        mu, n = salib_morris(f, b, morris_r, seed)
        rows.append(
            _row(name, "Morris mu*", "SALib morris", morris_grid_mu_star(f, b), mu, n)
        )
    case = fatigue_case()
    ref = fatigue_indices(case["m"], case["cov_stress"], case["cov_sn"])
    est, n = digitalmodel_fatigue_sobol(case, 5000, seed)
    rows.append(_row("fatigue limit state", "S1", "digitalmodel Jansen variant", ref, est, n))
    e1, et, n = salib_fatigue_sobol(case, 2**12, seed)
    rows += [
        _row("fatigue limit state", "S1", "SALib sobol", ref, e1, n),
        _row("fatigue limit state", "ST", "SALib sobol", ref, et, n),
    ]
    return rows


def main() -> int:
    try:
        import SALib  # noqa: F401
    except ImportError:
        print("SALib is not installed; this pilot is optional.", file=sys.stderr)
        return 2
    print(json.dumps([asdict(r) for r in matched_table()], indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
