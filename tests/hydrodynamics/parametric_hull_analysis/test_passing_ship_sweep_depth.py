"""The passing-ship sweep does not evaluate a finite depth by default (#4979 PS-04)."""

import math
from types import SimpleNamespace

from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    PassingShipSweepConfig,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.passing_ship_sweep import (
    run_passing_ship_sweep,
)
from digitalmodel.hydrodynamics.passing_ship import VesselConfig

HULL = {"length": 200.0, "beam": 30.0, "draft": 12.0, "block_coefficient": 0.8}


def test_sweep_reports_finite_depth_as_not_evaluated():
    profile = SimpleNamespace(
        name="box", length_bp=200.0, beam=30.0, draft=12.0, block_coefficient=0.8
    )
    config = {"separations_m": [60.0], "speeds_ms": [3.0], "water_depths_m": [30.0, math.inf]}
    finite, deep = run_passing_ship_sweep(
        [("box", profile)], VesselConfig(**HULL), PassingShipSweepConfig(**config)
    )
    assert math.isnan(finite.peak_sway_N)
    assert deep.peak_sway_N > 0
    accepted, _ = run_passing_ship_sweep(
        [("box", profile)],
        VesselConfig(**HULL),
        PassingShipSweepConfig(**config, accept_placeholder_depth_factor=True),
    )
    assert accepted.peak_sway_N > 0
