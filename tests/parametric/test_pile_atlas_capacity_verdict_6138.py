# ABOUTME: PR #6138 review r2 — a pile pass from the default capacity atlas must hold
# ABOUTME: against the direct alpha-method kernel; near-limit points escalate instead.
"""The default pile atlas cannot pass a pile the direct calculation fails.

The handler widens the local hold-out error to the atlas's publish-gate
threshold (``_verdict_error``), so a verdict closer to 1.0 than that threshold
escalates. These tests pin the reviewer's case and check, on off-knot points,
that the atlas never overstates the direct capacity by more than that threshold.
"""

import itertools

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.parametric import refresh
from digitalmodel.parametric.atlas import Atlas
from digitalmodel.parametric.query import _handle_capacity_demand

TIP = "open_lower_bound"  # the atlas's response_kwargs


@pytest.fixture(scope="module")
def atlas():
    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "pile_capacity")
    assert atlas.provenance["response_kwargs"]["tip_condition"] == TIP
    return atlas


def _direct(d, length, su, sigma_v):
    return alpha_method_capacity(d, length, su, sigma_v, tip_condition=TIP).total_capacity_kn


REVIEW_POINT = dict(diameter_m=0.75, embedded_length_m=10, Su_kpa=150, sigma_v_kpa=150)


def test_review_case_escalates_not_passes(atlas):
    """r2 point 1: direct utilisation 2380 / 2363.558 = 1.00696 fails."""
    direct = _direct(0.75, 10, 150, 150)
    # alpha = 0.5; shaft 75 pi 0.75 10 = 1767.146; tip 9 150 pi 0.75^2 / 4 = 596.412
    assert direct == pytest.approx(1767.1459 + 596.4117, rel=1e-6)
    assert 2380 / direct == pytest.approx(1.006957, rel=1e-6)

    result = _handle_capacity_demand(
        atlas, {**REVIEW_POINT, "demand_kN": 1190, "factor_of_safety": 2})
    assert result.get("screening_status") != "pass"
    assert result["action"] == "escalate"
    assert "straddles 1.0" in result["reason"]


@pytest.mark.parametrize("demand", [1093, np.int32(1093), 1093.0])
def test_review_point_pass_well_below_limit_holds_directly(atlas, demand):
    """A pass the atlas does give at this point is a pass directly too."""
    result = _handle_capacity_demand(
        atlas, {**REVIEW_POINT, "demand_kN": demand, "factor_of_safety": 2})
    assert result["screening_status"] == "pass"
    assert result["confidence"]["band"][1] <= 1.0
    assert 2 * 1093 / _direct(0.75, 10, 150, 150) <= 1.0


def test_atlas_overstatement_stays_below_verdict_floor(atlas):
    """Off-knot points in the first diameter interval and the shortest piles,
    where the tip share and the alpha kink at Su = sigma_v' make linear
    interpolation overstate most (dense scan: 5.56 % at 0.6875 m, 10 m,
    90 kPa, 90 kPa). The verdict floor is the 10 % gate threshold."""
    floor = atlas.validation["threshold"]
    assert floor == pytest.approx(0.1)
    worst = 0.0
    for d, length, su, sv in itertools.product(
            np.linspace(0.5, 1.0, 9), (10.0, 15.0),
            np.linspace(30, 150, 9), np.linspace(50, 250, 9)):
        predicted = atlas.predict(dict(diameter_m=d, embedded_length_m=length,
                                       Su_kpa=su, sigma_v_kpa=sv)).value
        direct = _direct(d, length, su, sv)
        worst = max(worst, (predicted - direct) / direct)
    assert 0.04 < worst < floor
    known = dict(diameter_m=0.7, embedded_length_m=10.0, Su_kpa=90.0, sigma_v_kpa=90.0)
    over = atlas.predict(known).value / _direct(0.7, 10.0, 90.0, 90.0) - 1
    assert over == pytest.approx(0.0555, abs=5e-4)
    assert over < floor


def test_near_limit_passes_are_confirmed_directly(atlas):
    """Every pass on a grid of off-knot points, with demand set so the atlas
    utilisation sits just inside the pass band, also passes directly."""
    passes = 0
    for d, length, su, sv in itertools.product(
            (0.6875, 0.75, 1.25), (10.0, 25.0), (45.0, 90.0, 150.0), (90.0, 150.0, 300.0)):
        point = dict(diameter_m=d, embedded_length_m=length, Su_kpa=su, sigma_v_kpa=sv)
        capacity = atlas.predict(point).value
        demand = 0.999 * capacity / 1.1  # u (1 + 0.1) just below 1.0
        result = _handle_capacity_demand(atlas, {**point, "demand_kN": demand})
        if result.get("screening_status") == "pass":
            passes += 1
            assert demand / _direct(d, length, su, sv) <= 1.0
    assert passes == 54


@pytest.mark.parametrize("missing", list(REVIEW_POINT))
def test_missing_axis_escalates(atlas, missing):
    point = {k: v for k, v in REVIEW_POINT.items() if k != missing}
    result = _handle_capacity_demand(atlas, {**point, "demand_kN": 1000})
    assert result["action"] == "escalate"
