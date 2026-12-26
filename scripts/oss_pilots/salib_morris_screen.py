# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional SALib (MIT) Morris screening of set-up inputs, demonstrated
# ABOUTME: on the closed-form rectangular sloshing period. Ranks inputs only.
"""SALib Morris screening pilot (#5770).

SALib (https://github.com/SALib/SALib, MIT, PyPI ``SALib``) is an optional
adapter, not a dependency of digitalmodel. Tested with SALib 1.5.1 and 1.6.0.
1.6.0 requires numpy>=2, which conflicts with digitalmodel's numpy<2 pin; install
1.5.1 into the test environment only:

    pip install SALib==1.5.1

:func:`morris_screen` runs Morris elementary-effects screening of any model
``f(row) -> float`` over named inputs with bounds and returns the inputs ranked
by mu* (mean absolute elementary effect). The result ranks inputs only; it is
not an uncertainty and does not transfer from a cheap case to a production grid
without confirmation on the grid triplet.

Demonstration: the first antisymmetric sloshing period of a rectangular tank,
``hydrodynamics.sloshing.rectangular_tank_periods`` (linear potential flow),
over tank length and fill depth. The CFD runner is not called here; screening
the 2-D OpenFOAM sloshing case needs that runner and its run time.

SALib's own correctness is checked separately in the test against the
analytic Sobol indices of the Ishigami function.
"""

from __future__ import annotations

import json
import sys
from dataclasses import dataclass
from typing import Callable, Mapping, Sequence

import numpy as np

SALIB_VERSION_TESTED = ("1.5.1", "1.6.0")


@dataclass(frozen=True)
class Effect:
    name: str
    mu_star: float
    mu_star_conf: float
    sigma: float


def morris_screen(
    model: Callable[[Mapping[str, float]], float],
    bounds: Mapping[str, Sequence[float]],
    *,
    trajectories: int,
    levels: int = 4,
    seed: int,
) -> list[Effect]:
    """Morris screening of ``model`` over ``bounds``; inputs ranked by mu*, largest first.

    The number of trajectories, the grid levels and the seed are required
    inputs: the ranking depends on them and is reproducible only with them.
    """
    from SALib.analyze import morris as morris_analyze  # optional
    from SALib.sample import morris as morris_sample

    if trajectories < 2 or levels < 2:
        raise ValueError("need at least 2 trajectories and 2 levels")
    names = list(bounds)
    if not names:
        raise ValueError("no inputs to screen")
    for name, (low, high) in bounds.items():
        if not (np.isfinite(low) and np.isfinite(high) and high > low):
            raise ValueError(f"bounds of {name} must be finite with high > low")
    problem = {"num_vars": len(names), "names": names, "bounds": [list(bounds[n]) for n in names]}
    X = morris_sample.sample(problem, trajectories, num_levels=levels, seed=seed)
    Y = np.array([model(dict(zip(names, row))) for row in X], dtype=float)
    if not np.isfinite(Y).all():
        raise ValueError("the model returned a non-finite result inside the bounds")
    res = morris_analyze.analyze(problem, X, Y, num_levels=levels, seed=seed)
    effects = [
        Effect(n, float(res["mu_star"][i]), float(res["mu_star_conf"][i]), float(res["sigma"][i]))
        for i, n in enumerate(names)
    ]
    return sorted(effects, key=lambda e: e.mu_star, reverse=True)


def sloshing_first_period(row: Mapping[str, float]) -> float:
    from digitalmodel.hydrodynamics.sloshing import rectangular_tank_periods

    return rectangular_tank_periods(row["length_m"], row["fill_depth_m"], n_modes=1)[0]


#: Demonstration bounds (illustrative, not a design case), m.
DEMO_BOUNDS = {"length_m": (30.0, 50.0), "fill_depth_m": (2.0, 20.0)}


def main() -> int:
    try:
        import SALib  # noqa: F401
    except ImportError:
        print("SALib is not installed; this pilot is optional.", file=sys.stderr)
        return 2
    effects = morris_screen(sloshing_first_period, DEMO_BOUNDS, trajectories=50, seed=1)
    print(json.dumps([e.__dict__ for e in effects], indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
