"""Tests for S-lay pipelay installation integrity calculations.

All expected values are computed by hand from generic round-number inputs and
the closed-form formulas (no client data used as an oracle).
"""

import math

import pytest

from digitalmodel.installation.pipelay import (
    bending_strain_from_radius,
    concrete_crushing_check,
    concrete_crushing_strain,
    displaced_weight_per_length,
    horizontal_lay_tension,
    is_weld_repair_acceptable,
    minimum_route_radius,
    route_radius_factor_of_safety,
    submerged_weight_per_length,
    top_lay_tension,
    weld_repair_allowable_length,
)
from digitalmodel.installation.pipelay.integrity import G_STANDARD


# --- 1. Concrete-coating crushing (Verley & Ness limiting strain) -----------


def test_bending_strain_from_radius():
    # eps = (OD/2)/R = (0.5/2)/250 = 0.25/250 = 0.001
    assert bending_strain_from_radius(0.5, 250.0) == pytest.approx(0.001)


def test_bending_strain_invalid_radius():
    with pytest.raises(ValueError):
        bending_strain_from_radius(0.5, 0.0)


def test_concrete_crushing_strain_scf():
    # SCF * eps = 2.0 * 0.001 = 0.002
    assert concrete_crushing_strain(0.001, 2.0) == pytest.approx(0.002)


def test_concrete_crushing_strain_invalid_scf():
    with pytest.raises(ValueError):
        concrete_crushing_strain(0.001, 0.9)


def test_concrete_crushing_check_passes():
    # OD=0.5, R=250 -> eps_bend=0.001; SCF=1 -> eps_conc=0.001
    # crush limit 0.002, FoS=1 -> allowable=0.002; util=0.5 -> passes
    res = concrete_crushing_check(
        outer_diameter=0.5,
        bend_radius=250.0,
        crushing_strain_limit=0.002,
        strain_concentration_factor=1.0,
        factor_of_safety=1.0,
    )
    assert res.bending_strain == pytest.approx(0.001)
    assert res.concrete_strain == pytest.approx(0.001)
    assert res.allowable_strain == pytest.approx(0.002)
    assert res.utilisation == pytest.approx(0.5)
    assert res.passes is True


def test_concrete_crushing_check_fails_with_fos():
    # Same geometry but FoS=2 -> allowable=0.001, util=1.0 -> NOT < 1 -> fails
    res = concrete_crushing_check(
        outer_diameter=0.5,
        bend_radius=250.0,
        crushing_strain_limit=0.002,
        strain_concentration_factor=1.0,
        factor_of_safety=2.0,
    )
    assert res.allowable_strain == pytest.approx(0.001)
    assert res.utilisation == pytest.approx(1.0)
    assert res.passes is False


def test_concrete_crushing_check_scf_drives_failure():
    # SCF=3 -> eps_conc=0.003 > allowable 0.002 -> util=1.5 -> fails
    res = concrete_crushing_check(
        outer_diameter=0.5,
        bend_radius=250.0,
        crushing_strain_limit=0.002,
        strain_concentration_factor=3.0,
    )
    assert res.concrete_strain == pytest.approx(0.003)
    assert res.utilisation == pytest.approx(1.5)
    assert res.passes is False


# --- 2. Minimum route / lay radius:  R = F / (S * W) ------------------------


def test_minimum_route_radius():
    # R = F/(S*W) = 100000/(0.5*2000) = 100000/1000 = 100
    assert minimum_route_radius(100_000.0, 0.5, 2000.0) == pytest.approx(100.0)


def test_minimum_route_radius_invalid():
    with pytest.raises(ValueError):
        minimum_route_radius(100_000.0, 0.0, 2000.0)
    with pytest.raises(ValueError):
        minimum_route_radius(100_000.0, 0.5, 0.0)


# Issue #7834 golden cases: (F [N], S, W [N/m], F_R [N/m], gamma, R_min, R_min with 2W).
CURVED_LAY_CASES = [
    (100_000.0, 0.5, 1000.0, 0.0, 1.0, 200.0, 100.0),
    (80_000.0, 0.6, 500.0, 200.0, 1.3, 208.0, 130.0),
    (250_000.0, 0.4, 2000.0, 100.0, 1.2, 333.333333, 176.470588),
    (40_000.0, 0.8, 300.0, 50.0, 1.5, 206.896552, 113.207547),
]


@pytest.mark.parametrize("f, s, w, f_r, gamma, r_min, r_min_2w", CURVED_LAY_CASES)
def test_minimum_route_radius_passive_resistance_and_safety_factor(
    f, s, w, f_r, gamma, r_min, r_min_2w
):
    # R_min = gamma * F / (S * W + F_R)
    kwargs = {"passive_resistance_per_length": f_r, "safety_factor": gamma}
    assert minimum_route_radius(f, s, w, **kwargs) == pytest.approx(r_min, rel=1e-6)
    assert minimum_route_radius(f, s, 2 * w, **kwargs) == pytest.approx(r_min_2w, rel=1e-6)


def test_minimum_route_radius_defaults_unchanged():
    assert minimum_route_radius(100_000.0, 0.5, 1000.0) == 200.0
    assert minimum_route_radius(
        100_000.0, 0.5, 1000.0, passive_resistance_per_length=0.0, safety_factor=1.0
    ) == minimum_route_radius(100_000.0, 0.5, 1000.0)


@pytest.mark.parametrize(
    "kwargs, name",
    [
        ({"passive_resistance_per_length": -1.0}, "passive_resistance_per_length"),
        ({"passive_resistance_per_length": math.inf}, "passive_resistance_per_length"),
        ({"passive_resistance_per_length": math.nan}, "passive_resistance_per_length"),
        ({"safety_factor": 0.99}, "safety_factor"),
        ({"safety_factor": math.inf}, "safety_factor"),
        ({"safety_factor": math.nan}, "safety_factor"),
    ],
)
def test_minimum_route_radius_rejects_bad_resistance_and_factor(kwargs, name):
    with pytest.raises(ValueError, match=name):
        minimum_route_radius(100_000.0, 0.5, 1000.0, **kwargs)


def test_route_radius_factor_of_safety():
    # planned 150 / min 100 = 1.5
    assert route_radius_factor_of_safety(150.0, 100.0) == pytest.approx(1.5)


# --- 3. Weld-repair allowable length (DNV-ST-F101 limits) -------------------


def test_weld_repair_fraction_governs():
    # total 1.0 m, partial 30% -> 0.30 m (> 50 mm minimum)
    assert weld_repair_allowable_length(1.0, 0.30) == pytest.approx(0.30)


def test_weld_repair_minimum_governs():
    # total 0.1 m, full 20% -> 0.02 m < 50 mm minimum -> floor at 0.05
    assert weld_repair_allowable_length(0.1, 0.20) == pytest.approx(0.05)


def test_weld_repair_invalid_fraction():
    with pytest.raises(ValueError):
        weld_repair_allowable_length(1.0, 0.0)
    with pytest.raises(ValueError):
        weld_repair_allowable_length(1.0, 1.5)


def test_is_weld_repair_acceptable():
    # total 1.0, fraction 0.30 -> limit 0.30, min 0.05
    assert is_weld_repair_acceptable(0.20, 1.0, 0.30) is True  # within band
    assert is_weld_repair_acceptable(0.40, 1.0, 0.30) is False  # over fractional
    assert is_weld_repair_acceptable(0.04, 1.0, 0.30) is False  # under minimum


@pytest.mark.xfail(
    strict=True,
    reason="governing interpretation not established",
    raises=pytest.fail.Exception,
)
def test_weld_repair_minimum_fraction_interpretation_unresolved():
    """Record conflicting contracts without selecting an engineering criterion."""
    # Synthetic lengths put the fractional limit below the minimum repair.
    total_length, fraction, minimum = 1.0, 0.1, 0.2
    allowable = weld_repair_allowable_length(total_length, fraction, minimum)
    accepted = is_weld_repair_acceptable(
        allowable, total_length, fraction, minimum
    )
    pytest.fail(
        f"Returned allowable length {allowable:g} gives acceptance {accepted}; "
        "governing interpretation not established"
    )


# --- 4. S-lay submerged weight and lay tension ------------------------------


def test_displaced_weight_per_length():
    # b = rho*g*(pi/4)*OD^2 = 1025*9.80665*(pi/4)*0.5^2
    expected = 1025.0 * G_STANDARD * (math.pi / 4.0) * 0.5**2
    assert displaced_weight_per_length(0.5, 1025.0) == pytest.approx(expected)
    # sanity: ~1973.7 N/m
    assert displaced_weight_per_length(0.5, 1025.0) == pytest.approx(1973.67, abs=0.5)


def test_submerged_weight_per_length():
    # w_sub = w_dry - buoyancy = 3000 - rho*g*(pi/4)*OD^2
    buoyancy = 1025.0 * G_STANDARD * (math.pi / 4.0) * 0.5**2
    expected = 3000.0 - buoyancy
    assert submerged_weight_per_length(3000.0, 0.5, 1025.0) == pytest.approx(expected)


def test_horizontal_lay_tension():
    # H = w_sub * R = 1000 * 300 = 300000
    assert horizontal_lay_tension(1000.0, 300.0) == pytest.approx(300_000.0)


def test_top_lay_tension():
    # T_top = H + w_sub*d = 1000*300 + 1000*100 = 300000 + 100000 = 400000
    assert top_lay_tension(1000.0, 100.0, 300.0) == pytest.approx(400_000.0)


def test_top_lay_tension_equals_wsub_times_R_plus_d():
    w_sub, d, r = 1500.0, 80.0, 220.0
    assert top_lay_tension(w_sub, d, r) == pytest.approx(w_sub * (r + d))


def test_route_radius_unsigned_tension_product():
    import numpy as np

    radius = minimum_route_radius(
        np.array(40000, dtype=np.uint16), 0.8, 300,
        passive_resistance_per_length=50, safety_factor=np.array(2, dtype=np.uint16),
    )
    assert radius == pytest.approx(80000 / 290)
    assert route_radius_factor_of_safety(100, radius) == pytest.approx(0.3625)
