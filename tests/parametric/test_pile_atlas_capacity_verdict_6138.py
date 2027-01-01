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
from digitalmodel.parametric.atlas import Atlas, Prediction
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
        result = _handle_capacity_demand(
            atlas, {**point, "demand_kN": demand, "factor_of_safety": 1.0})
        if result.get("screening_status") == "pass":
            passes += 1
            assert demand / _direct(d, length, su, sv) <= 1.0
    assert passes == 54


@pytest.mark.parametrize("missing", list(REVIEW_POINT))
def test_missing_axis_escalates(atlas, missing):
    point = {k: v for k, v in REVIEW_POINT.items() if k != missing}
    result = _handle_capacity_demand(atlas, {**point, "demand_kN": 1000, "factor_of_safety": 2})
    assert result["action"] == "escalate"


# -- r3 point 1: an atlas fail must hold directly -------------------------------

FAIL_POINT = dict(diameter_m=0.5, embedded_length_m=50, Su_kpa=30, sigma_v_kpa=120)


def test_r3_atlas_understatement_cannot_give_a_wrong_fail(atlas):
    """r3 point 1: Su / sigma_v' = 30 / 120 = 0.25, so alpha is capped at 1.
    Shaft 30 pi 0.5 50 = 2356.194 kN, tip 9 30 pi 0.5^2 / 4 = 53.014 kN,
    direct 2409.209 kN; 2400 / 2409.209 = 0.996178 passes. The atlas gives
    0.3 x 1573.931 + 0.7 x 2409.209 = 2158.626 kN (10.40 % low), so
    u = 1.111819 with band [1.000637, 1.223000]: a provisional fail that the
    direct kernel does not confirm. It must escalate, not fail."""
    direct = _direct(0.5, 50, 30, 120)
    assert direct == pytest.approx(2356.1945 + 53.0144, rel=1e-6)
    assert 2400 / direct == pytest.approx(0.996178, rel=1e-6)
    assert atlas.predict(FAIL_POINT).value == pytest.approx(2158.625620, rel=1e-6)

    for demand in (1200, np.int32(1200), 1200.0):
        result = _handle_capacity_demand(
            atlas, {**FAIL_POINT, "demand_kN": demand, "factor_of_safety": 2})
        assert result.get("screening_status") != "fail"
        assert result["action"] == "escalate"
        assert "direct" in result["reason"]


def test_r3_fail_confirmed_by_direct_kernel_stays_fail(atlas):
    """At 1,300 kN x 2 the direct utilisation is 2600 / 2409.209 = 1.079192,
    so the atlas fail (u = 2600 / 2158.626 = 1.204470) is confirmed."""
    result = _handle_capacity_demand(
        atlas, {**FAIL_POINT, "demand_kN": np.int32(1300), "factor_of_safety": 2})
    assert result["screening_status"] == "fail"
    assert result["direct_check"]["utilisation"] == pytest.approx(1.079192, rel=1e-6)
    low, high = result["confidence"]["band"]
    assert low <= result["direct_check"]["utilisation"] <= high
    assert result["direct_check"]["capacity_kN"] == pytest.approx(2409.208866, rel=1e-6)


def test_r3_every_atlas_fail_holds_directly(atlas):
    """Every fail on an off-knot grid, demand set just past the fail band
    edge (u (1 - 0.1) = 1.001), also fails directly; none is a wrong fail."""
    fails = escalated = 0
    for d, length, su, sv in itertools.product(
            (0.5, 0.75, 1.25), (25.0, 50.0), (30.0, 45.0, 90.0), (100.0, 120.0, 300.0)):
        point = dict(diameter_m=d, embedded_length_m=length, Su_kpa=su, sigma_v_kpa=sv)
        demand = 1.001 * atlas.predict(point).value / 0.9
        result = _handle_capacity_demand(
            atlas, {**point, "demand_kN": demand, "factor_of_safety": 1.0})
        if result.get("screening_status") == "fail":
            fails += 1
            assert demand / _direct(d, length, su, sv) > 1.0
        else:
            escalated += 1
            assert result["action"] == "escalate"
    assert fails + escalated == 54 and fails > 0 and escalated > 0


@pytest.mark.parametrize("field, value", [
    ("demand_kN", float("nan")), ("demand_kN", float("inf")), ("demand_kN", -1.0),
    ("factor_of_safety", float("nan")), ("factor_of_safety", 0.0),
    ("factor_of_safety", np.float32("inf")),
])
def test_r3_non_finite_load_is_refused(atlas, field, value):
    """NaN demand used to read as a fail and infinite demand as a definite fail."""
    point = {**FAIL_POINT, "demand_kN": 1200, "factor_of_safety": 2, field: value}
    with pytest.raises(ValueError, match=field):
        _handle_capacity_demand(atlas, point)


@pytest.mark.parametrize("extra", [{"Nc": 6}, {"Nc": 6, "alpha": 0.3}])
def test_r4_direct_recheck_reads_only_axis_keys(atlas, extra):
    """The atlas ignores non-axis keys, so the recheck must too (round 4
    note). With Nc = 6 read, the direct capacity would be
    2356.194 + 53.014 x 6 / 9 = 2391.537 kN; on the axis keys alone it is
    2409.208866 kN, the calculation the atlas was built from."""
    result = _handle_capacity_demand(
        atlas, {**FAIL_POINT, **extra, "demand_kN": 1300, "factor_of_safety": 2})
    assert result["screening_status"] == "fail"
    assert result["direct_check"]["capacity_kN"] == pytest.approx(2409.208866, rel=1e-6)


@pytest.mark.parametrize("diameter", [True, np.bool_(True), "1", np.complex128(1 + 1j),
                                      None, "", [], 10**400])
@pytest.mark.parametrize("demand", [1, 100000])
def test_invalid_axis_cannot_decide_capacity(atlas, diameter, demand):
    result = _handle_capacity_demand(
        atlas, {**FAIL_POINT, "diameter_m": diameter, "demand_kN": demand, "factor_of_safety": 1})
    assert result["action"] == "escalate"
    assert "diameter_m" in result["reason"]


@pytest.mark.parametrize("capacity", [True, "1", np.complex128(1 + 1j), 5e-324,
                                      None, float("nan"), float("inf"), 0, -1])
def test_unusable_direct_result_withholds_failure(atlas, monkeypatch, capacity):
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    monkeypatch.setitem(RESPONSE_FUNCS, atlas.basename, lambda point, **kwargs: capacity)
    result = _handle_capacity_demand(
        atlas, {**FAIL_POINT, "demand_kN": 1300, "factor_of_safety": 2})
    assert result["action"] == "escalate"
    assert result["in_range"] and result["value"] is None


@pytest.mark.parametrize("basename", ["pile_capacity", "anchor_capacity"])
def test_factored_load_overflow_cannot_confirm_failure(basename):
    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, basename)
    point = {ax.name: ax.grid[0] for ax in atlas.axes}
    result = _handle_capacity_demand(
        atlas, {**point, "demand_kN": 1e308, "factor_of_safety": 2})
    assert result["action"] == "escalate"
    assert result["value"] is None


def test_exact_direct_limit_withholds_the_atlas_failure(atlas):
    # API RP 2GEO (2011), 8.1.3. At psi = 0.25 the shaft mobilises all of Su.
    limit = np.pi * (30 * 0.5 * 50 + 9 * 30 * 0.5**2 / 4)
    result = _handle_capacity_demand(
        atlas, {**FAIL_POINT, "demand_kN": limit, "factor_of_safety": 1})
    assert result["action"] == "escalate"
    assert "direct" in result["reason"]


def test_infinite_interpolation_cannot_pass(atlas, monkeypatch):
    monkeypatch.setattr(atlas, "predict", lambda point: Prediction(float("inf"), True))
    result = _handle_capacity_demand(
        atlas, {**FAIL_POINT, "demand_kN": 1300, "factor_of_safety": 2})
    assert result["action"] == "escalate"
    assert result["value"] is None
