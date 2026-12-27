"""Gaps left in the HIGH naval findings of #4979: NA-03, NA-09, NA-13 and NB-08."""

import math

import pytest

from digitalmodel.naval_architecture.damage_stability_screening import (
    Citation,
    DamageCriteria,
    evaluate_damage_case,
)
from digitalmodel.naval_architecture.hull_girder_strength import (
    combined_bending_moment,
    wave_bending_moment,
)
from digitalmodel.naval_architecture.loading_computer import (
    BoxHull,
    WeightItem,
    longitudinal_strength,
    run_loading_computer,
    solve_equilibrium,
)
from digitalmodel.naval_architecture.propeller import (
    FourQuadrantPropeller,
    four_quadrant_thrust,
    four_quadrant_torque,
)

HULL = BoxHull(100.0, 20.0, 6.0)
LIGHT = WeightItem("light", 6000.0, 50.0, 4.0, 100.0)


# NA-03: weight outside the hull -------------------------------------------------


def _strength(cargo):
    items = [LIGHT, cargo]
    return longitudinal_strength(
        HULL, items, solve_equilibrium(HULL, items), allowable_bending_t_m=5000.0
    )


def test_na03_cargo_on_the_hull_matches_hand_value():
    """400 t spread over the last 10 m of a 100 m box, uniform lightship.

    The lightship and its buoyancy cancel. The added buoyancy is linear,
    b = a + c (x - 50), with a = 400 / 100 = 4 t/m and
    c = 12 * 400 * 45 / 100^3 = 0.216 t/m2. Forward of the cargo the moment is
    M(x) = integral of b(s) (x - s) ds = -6.8 x^2 / 2 + 0.216 x^3 / 6,
    since b(0) = 4 - 10.8 = -6.8 t/m. It is extreme where
    -6.8 x + 0.108 x^2 = 0, so x = 62.96 m and M = -4492.9 t m.
    """
    x = 6.8 / 0.108
    hand = -3.4 * x**2 + 0.036 * x**3
    assert hand == pytest.approx(-4492.9, abs=0.05)
    result = _strength(WeightItem("cargo", 400.0, 95.0, 4.0, 10.0))
    assert result.max_bending_t_m == pytest.approx(hand, rel=0.03)


@pytest.mark.parametrize(
    "lcg, length",
    [(150.0, 10.0), (-30.0, 10.0), (1000.0, None), (98.0, 10.0), (90.0, 400.0)],
)
def test_na03_weight_outside_the_hull_is_refused(lcg, length):
    cargo = WeightItem("cargo", 400.0, lcg, 4.0, length)
    with pytest.raises(ValueError, match="outside the hull length"):
        solve_equilibrium(HULL, [LIGHT, cargo])
    with pytest.raises(ValueError, match="outside the hull length"):
        longitudinal_strength(HULL, [LIGHT, cargo], solve_equilibrium(HULL, [LIGHT]))


def test_na03_weight_at_the_ends_is_accepted():
    for lcg, length in ((0.0, None), (100.0, None), (95.0, 10.0), (5.0, 10.0)):
        solve_equilibrium(HULL, [LIGHT, WeightItem("w", 10.0, lcg, 4.0, length)])


def test_na03_router_refuses():
    settings = {
        "hull": {"length_m": 100, "beam_m": 20, "depth_m": 6},
        "weight_items": [
            {"name": "light", "weight_t": 6000, "lcg_m": 50, "vcg_m": 4, "length_m": 100},
            {"name": "cargo", "weight_t": 400, "lcg_m": 150, "vcg_m": 4, "length_m": 10},
        ],
        "longitudinal_strength": {"allowable_bending_t_m": 5000},
    }
    with pytest.raises(ValueError, match="cargo"):
        run_loading_computer(settings)


# NA-09: rule wave moment outside 90-500 m ---------------------------------------


@pytest.mark.parametrize("length", [30.0, 89.0, 501.0, 600.0])
def test_na09_envelope_refuses_an_extrapolated_wave_moment(length):
    wave = wave_bending_moment(length, 40.0, 0.8)
    assert wave.length_applicable is False
    with pytest.raises(ValueError, match="rule length range"):
        combined_bending_moment(1e5, -1e5, wave)


def test_na09_envelope_inside_the_range_is_the_sum():
    wave = wave_bending_moment(200.0, 32.0, 0.8)
    envelope = combined_bending_moment(1e5, -2e5, wave)
    # UR S11: C = 10.75 - ((300 - 200) / 100)^1.5 = 9.75;
    # M(+) = 190 C L^2 B Cb 1e-3 = 190 * 9.75 * 40000 * 32 * 0.8 / 1000 kN m.
    assert envelope.hogging_kn_m == pytest.approx(1e5 + 1896960.0)
    # M(-) = -110 C L^2 B (Cb + 0.7) 1e-3 = -2059200 kN m.
    assert envelope.sagging_kn_m == pytest.approx(-2e5 - 2059200.0)


# NA-13: heel is a magnitude -----------------------------------------------------


def _criteria():
    return DamageCriteria(
        citation=Citation("test input", "none", "none"), max_equilibrium_heel_deg=15.0, min_downflooding_margin_deg=5.0
    )


def _evaluate(heel, limit=40.0):
    return evaluate_damage_case(
        "c", "added_weight", 10000.0, 0.5, _criteria(), heel_deg=heel, limit_angle_deg=limit
    )


def test_na13_negative_heel_is_refused():
    with pytest.raises(ValueError, match="heel_deg must be >= 0"):
        _evaluate(-20.0, limit=10.0)


def test_na13_heel_magnitude_decides():
    # 20 > 15 deg fails; 10 <= 15 deg with a margin of 40 - 10 = 30 >= 5 deg passes.
    assert _evaluate(20.0).status == "fail"
    passed = _evaluate(10.0)
    assert passed.status == "pass"
    assert passed.downflooding_margin_deg == pytest.approx(30.0)
    assert _evaluate(0.0).status == "pass"


# NB-08: quadrants 2 to 4 have no sourced data -----------------------------------

PROP = {"Z": 4, "AE_A0": 0.55, "PD": 0.8}


@pytest.mark.parametrize("beta", [90.0, 135.0, 180.0, 270.0, 359.0, -1.0])
def test_nb08_quadrants_2_to_4_are_refused(beta):
    prop = FourQuadrantPropeller(**PROP)
    with pytest.raises(NotImplementedError, match="load_fourier"):
        prop.ct_star(beta)
    with pytest.raises(NotImplementedError, match="load_fourier"):
        prop.cq_star(beta)


@pytest.mark.parametrize("speed, n", [(5.0, -2.0), (-5.0, -2.0), (-5.0, 2.0), (0.0, -2.0)])
def test_nb08_reversing_loads_are_refused(speed, n):
    for load in (four_quadrant_thrust, four_quadrant_torque):
        with pytest.raises(NotImplementedError):
            load(speed, n, 5.0, 1025.0, **PROP)
        if n < 0 and load is four_quadrant_torque:
            with pytest.raises(NotImplementedError, match="signed torque"):
                load(speed, n, 5.0, 1025.0, **PROP, allow_unsourced_estimate=True)
            continue
        assert math.isfinite(
            load(speed, n, 5.0, 1025.0, **PROP, allow_unsourced_estimate=True)
        )


def test_nb08_fourier_data_need_no_acceptance():
    prop = FourQuadrantPropeller(**PROP)
    prop.load_fourier([0.2, 0.5], [0.0, -0.3], [0.1, 0.2], [0.0, 0.1])
    # A0/2 + A1 cos(180) + B1 sin(180) = 0.1 - 0.5
    assert prop.ct_star(180.0) == pytest.approx(-0.4)
    # C0/2 + C1 cos(270) + D1 sin(270) = 0.05 - 0.1
    assert prop.cq_star(270.0) == pytest.approx(-0.05)
