"""MEDIUM findings HL-09 to HL-11, HL-21 and HL-23 of the fail-open audit #4979.

HL-09 (factor) and HL-20 are in test_shallow_water.py and test_passing_ship_sweep.py,
where they replace tests that pinned the old fallback.
"""

from __future__ import annotations

import math
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis import sweep
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    encounter_frequency,
    strip_theory_speed_correction,
    wave_number,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    BankSlopeType,
    DepthClassification,
    SweepResultEntry,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.shallow_water import (
    pianc_bank_clearance_width,
    validate_shallow_water_results,
)

NAN = math.nan


@pytest.mark.parametrize("draft, depth", [(0.0, 12.0), (NAN, 12.0), (10.0, NAN), (10.0, 9.0)])
def test_hl09_validation_refuses_depth_and_draft(draft, depth):
    result = SimpleNamespace(added_mass=np.ones((2, 6, 6)))
    with pytest.raises(ValueError):
        validate_shallow_water_results(result, result, draft, depth)


@pytest.mark.parametrize(
    "beam, speed, name",
    [(40, NAN, "speed_knots"), (40, -20, "speed_knots"), (-40, 10, "beam"), (NAN, 10, "beam")],
)
def test_hl10_bank_clearance_inputs(beam, speed, name):
    with pytest.raises(ValueError, match=name):
        pianc_bank_clearance_width(beam, 12, 15, speed, BankSlopeType.STEEP)


def test_hl11_wave_number_reports_non_convergence():
    k = wave_number([0.5], water_depth=10.0)
    assert 9.81 * k * np.tanh(k * 10.0) == pytest.approx(0.25, rel=1e-9)
    with pytest.raises(ArithmeticError, match="did not converge"):
        wave_number([0.5], water_depth=10.0, max_iter=1)


@pytest.mark.parametrize("depth", [np.inf, 10.0])
def test_hl11_frequency_must_be_finite(depth):
    with pytest.raises(ValueError, match="omega"):
        encounter_frequency([0.5, NAN], 5.0, [0.0], water_depth=depth)


def test_hl21_assumed_mass_is_recorded():
    pytest.importorskip("digitalmodel.hydrodynamics.capytaine")
    profile = SimpleNamespace(name="box", length_bp=100.0, draft=5.0)
    basis = sweep._mass_basis(sweep._profile_to_body_config(profile, Path("box.gdf")))
    assert basis["center_of_mass_m"] == [50.0, 0.0, -2.5]
    assert basis["center_of_mass_source"].startswith("assumed")
    assert basis["rotational_raos_qualified"] is False
    entry = SweepResultEntry(
        "v", {}, 100.0, 20.0, 5.0, None, None, None, DepthClassification.DEEP,
        metadata=basis,
    )
    assert not sweep.sweep_to_dataframe([entry])["rotational_raos_qualified"].any()


def _correct(omegas=(0.5, 1.0), speed=5.0, length=100.0, added=1.0):
    return strip_theory_speed_correction(
        np.full((2, 6, 6), added), np.ones((2, 6, 6)), list(omegas), speed, length
    )


@pytest.mark.parametrize(
    "changes, name",
    [
        ({"length": NAN}, "length_bp"), ({"length": 0.0}, "length_bp"),
        ({"omegas": (0.0, 1.0)}, "omegas"), ({"omegas": (NAN, 1.0)}, "omegas"),
        ({"omegas": (1.0,)}, "added_mass must have shape"),
        ({"speed": NAN}, "forward_speed"), ({"added": NAN}, "added_mass"),
    ],
)
def test_hl23_speed_correction_inputs(changes, name):
    assert _correct()[0][1, 2, 4] == 1.0 - 5.0
    with pytest.raises(ValueError, match=name):
        _correct(**changes)
