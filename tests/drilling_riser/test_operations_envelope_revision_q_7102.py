"""Report revision Q of the drilling_riser module report: operations_envelope (#7102).

Hand values: the ABS 2017 Eqs. (3.1) and (3.2) tension budget of one synthetic
foam-joint string and the St U / D shedding frequency. Refusals: F42 (a riser
string with a NaN, infinite or boolean length, or a NaN or negative depth or
height, was accepted and gave NaN tensions) and F43 (a tension budget that
overflowed returned inf).
"""

import math

import pytest

from digitalmodel.drilling_riser.operations_envelope import (
    G,
    JointType,
    RiserString,
    minimum_tension,
    shedding_frequency_hz,
)

FOAM = JointType("foam", 0.5334, 0.022225, 480.0, 1.2446, 1.0, 0.9, 0.0286)


def string(**overrides):
    kwargs = {"joints": ((FOAM, 1000.0),), "water_depth_m": 1017.0,
              "lower_flex_joint_height_m": 18.0, "drill_floor_height_m": 25.0}
    kwargs.update(overrides)
    return RiserString(**kwargs)


def test_tension_budget_by_hand():
    got = minimum_tension(string(), 1440.0, tensioners=6, failed=1, reduction_factor=0.95)
    # waterline at 1017 - 18 = 999 m above the lower flex joint; 1 m of the 1000 m is dry
    sub = 480.0 * G * (1.0 - 1025.0 / 7850.0)
    steel = sub * 999.0 + 480.0 * G * 1.0
    lift = 0.9 * sub * 999.0
    bore = math.pi / 4.0 * (0.5334 - 2 * 0.022225) ** 2 + 0.0286
    mud = bore * G * (1440.0 * (999.0 + 25.0) - 1025.0 * 999.0)
    ring = 1.05 * steel - 0.96 * lift + mud
    assert got.steel_weight_n == pytest.approx(steel, rel=1e-12)
    assert got.foam_lift_n == pytest.approx(lift, rel=1e-12)
    assert got.mud_term_n == pytest.approx(mud, rel=1e-12)
    assert got.slip_ring_minimum_n == pytest.approx(ring, rel=1e-12)
    assert got.vertical_minimum_n == pytest.approx(ring * 6 / 5, rel=1e-12)
    assert got.setting_minimum_n == pytest.approx(ring * 6 / 5 / 0.95, rel=1e-12)
    # the values the report prints, in kN to three decimals
    assert round(got.slip_ring_minimum_n / 1e3, 3) == 1721.464
    assert round(got.setting_minimum_n / 1e3, 3) == 2174.480


def test_shedding_frequency_by_hand():
    assert shedding_frequency_hz(1.0, 0.5) == pytest.approx(0.4, rel=1e-15)
    assert shedding_frequency_hz(0.5, 1.2446) == pytest.approx(0.2 * 0.5 / 1.2446, rel=1e-15)


@pytest.mark.parametrize("overrides", [
    {"joints": ((FOAM, float("nan")),)},
    {"joints": ((FOAM, float("inf")),)},
    {"joints": ((FOAM, True), (FOAM, 1500.0))},
    {"joints": ((FOAM, "1000"),)},
    {"water_depth_m": float("nan")},
    {"water_depth_m": float("inf")},
    {"water_depth_m": 0.0},
    {"lower_flex_joint_height_m": -50.0},
    {"lower_flex_joint_height_m": float("nan")},
    {"drill_floor_height_m": -2000.0},
    {"drill_floor_height_m": float("nan")},
    {"seawater_density_kg_m3": float("nan")},
    {"seawater_density_kg_m3": 0.0},
    {"lower_flex_joint_stiffness_nm_rad": -1.0},
    {"upper_flex_joint_stiffness_nm_rad": float("nan")},
], ids=lambda o: f"{next(iter(o))}={next(iter(o.values()))!r}"[:60])
def test_f42_riser_string_refuses_non_physical_geometry(overrides):
    with pytest.raises(ValueError):
        string(**overrides)


def test_f42_lower_flex_joint_at_the_mudline_is_still_accepted():
    assert string(joints=((FOAM, 1020.0),), lower_flex_joint_height_m=0).waterline_z_m == 1017.0


def test_f43_overflowing_budget_raises():
    with pytest.raises(ValueError, match="not finite"):
        minimum_tension(string(), 1e308, tensioners=6, failed=1, reduction_factor=0.95)
