"""Unified CPT-based pile axial capacity in sand, Lehane et al. (2020) Tables 4 and 5 (#7316)."""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_cpt import (
    effective_area_ratio, unified_axial_capacity, unified_shaft_friction_kpa)

TAN29 = math.tan(math.radians(29.0))


def _uniform(qc=10000.0, gamma=10.0, bottom=21.5, step=0.005):
    depth = np.linspace(0.0, bottom, round(bottom / step) + 1)
    return depth, np.full_like(depth, qc), gamma * depth


def test_point_friction_worked_by_hand():
    # qc 20 MPa, s_v 100 kPa, h 10 m, D 1.0 m, Di 0.95 m. By hand:
    # PLR = tanh(0.3 (0.95/0.0357)^0.5) = 0.913383, Are = 1 - PLR 0.95^2 = 0.175672,
    # s_rc = 20000/44 Are^0.3 10^-0.4 = 107.396, ds_rd = 2000 200^-0.33 0.0357 = 12.4268,
    # tau_f = 119.823 tan 29 = 66.4188 kPa (49.8141 kPa in tension, ft/fc = 0.75).
    plr, are = effective_area_ratio(1.0, 0.95)
    assert plr == pytest.approx(0.913383, rel=1e-6)
    assert are == pytest.approx(0.175672, rel=1e-5)
    tau = unified_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, are)
    assert tau[0] == pytest.approx(66.4188, rel=1e-5)
    tension = unified_shaft_friction_kpa([20000.0], [100.0], [10.0], 1.0, are, tension=True)
    assert tension[0] == pytest.approx(49.8141, rel=1e-5)


def test_fully_coring_pipe_retains_the_area_factor():
    # Table 4 at h = 0 without dilation. tan(29 deg)/44 is about 1/80,
    # multiplied by Are^0.3 for a fully coring pipe (PLR = 1).
    _, are = effective_area_ratio(2.0, 1.9, plug_length_ratio=1.0)
    assert are == pytest.approx(0.0975)
    tau = unified_shaft_friction_kpa([8000.0], [0.0], [0.0], 2.0, are)
    assert tau[0] == pytest.approx(50.1291875)
    assert tau[0] == pytest.approx(8000.0 / 80.0 * are ** 0.3, rel=0.01)


@pytest.mark.parametrize("step", [0.005, 21.5])
def test_closed_ended_pile_in_uniform_sand_matches_the_closed_form_integral(step):
    # qc 10 MPa, s_v = 10 z, D 1 m, L 20 m, Are = 1. Closed form of Table 4:
    # pi D tan29 [qc/44 (D + D((L/D)^0.6 - 1)/0.6) + 0.1 qc^0.67 10^0.33 (dCPT/D) L^1.33/1.33]
    # = 3973.54 kN; base (0.12 + 0.38) qc pi D^2/4 = 3926.99 kN.
    profile = _uniform(step=step)
    result = unified_axial_capacity(*profile, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                    penetration_m=20.0)
    assert (result.plug_length_ratio, result.effective_area_ratio) == (0.0, 1.0)
    assert result.shaft_kn == pytest.approx(3973.54, rel=2e-4)
    assert result.base_kn == pytest.approx(3926.99, rel=1e-6)
    assert result.total_kn == result.shaft_kn + result.base_kn
    tension = unified_axial_capacity(*profile, outer_diameter_m=1.0, inner_diameter_m=0.0,
                                     penetration_m=20.0, load_direction="tension")
    assert tension.base_kn == 0.0
    assert tension.shaft_kn == pytest.approx(0.75 * result.shaft_kn, rel=1e-12)


def test_qp_is_the_mean_qc_within_one_and_a_half_diameters_of_the_tip():
    # Linear qc = 1000 + 500 z on a coarse 0.7 m grid: the window mean is qc at the tip.
    depth = np.arange(0.0, 30.0, 0.7)
    qc = 1000.0 + 500.0 * depth
    result = unified_axial_capacity(depth, qc, 10.0 * depth, outer_diameter_m=1.0,
                                    inner_diameter_m=0.95, penetration_m=20.0)
    assert result.qp_kpa == pytest.approx(11000.0, rel=1e-12)
    are = result.effective_area_ratio
    assert result.base_kn == pytest.approx((0.12 + 0.38 * are) * 11000.0 * math.pi / 4, rel=1e-12)


def test_cpt_ending_on_l_plus_one_and_a_half_d_built_from_decimals_is_accepted():
    diameter, length = 3 * 0.1, 5 * 0.1  # 0.30000000000000004 and 0.5
    assert length + 1.5 * diameter > 0.95  # 0.9500000000000001, past the last CPT point
    depth = np.linspace(0.0, 0.95, 20)
    args = (depth, np.full_like(depth, 5000.0), 9.0 * depth)
    unified_axial_capacity(*args, outer_diameter_m=diameter, inner_diameter_m=0.0,
                           penetration_m=length)
    with pytest.raises(ValueError, match="CPT ends"):
        unified_axial_capacity(*args, outer_diameter_m=diameter, inner_diameter_m=0.0,
                               penetration_m=0.51)


def test_tip_on_a_cpt_point_and_just_off_it_agree():
    on = unified_axial_capacity(*_uniform(step=0.5), outer_diameter_m=1.0, inner_diameter_m=0.9,
                                penetration_m=20.0)
    off = unified_axial_capacity(*_uniform(step=0.5), outer_diameter_m=1.0, inner_diameter_m=0.9,
                                 penetration_m=20.0 + 1e-9)
    assert off.total_kn == pytest.approx(on.total_kn, rel=1e-8)


def test_area_ratio_limits():
    assert effective_area_ratio(1.0, 0.5, 1.0) == (1.0, 0.75)
    assert effective_area_ratio(1.0, 0.5, 0.0) == (0.0, 1.0)
    with pytest.raises(ValueError):
        effective_area_ratio(1.0, 1.0)  # Di = D: no wall
    with pytest.raises(ValueError):
        effective_area_ratio(1.0, 0.5, 1.0 + 1e-9)
    unified_shaft_friction_kpa([1.0], [1.0], [0.0], 1.0, 1.0)
    with pytest.raises(ValueError):
        unified_shaft_friction_kpa([1.0], [1.0], [0.0], 1.0, 0.0)


def test_numpy_integer_profiles_give_the_float_result():
    depth = np.arange(0, 31, dtype=np.int32)
    as_int = unified_axial_capacity(depth, np.full(31, 8000, dtype=np.int32), 9 * depth,
                                    outer_diameter_m=np.int64(1), inner_diameter_m=0,
                                    penetration_m=np.int32(20))
    as_float = unified_axial_capacity(depth.astype(float), np.full(31, 8000.0), 9.0 * depth,
                                      outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0)
    assert as_int == as_float


@pytest.mark.parametrize("bad", [
    {"depth_m": [1.0, 2.0, 30.0]},  # first point below the mudline
    {"depth_m": [0.0, 2.0, 2.0]},  # not strictly increasing
    {"qc_kpa": [8000.0, 8000.0, float("nan")]},  # last element NaN
    {"qc_kpa": [float("nan")] * 3},  # fully missing column
    {"qc_kpa": [8000.0, -1.0, 8000.0]},
    {"qc_kpa": [8000.0, 8000.0]},  # unpaired element
    {"qc_kpa": [8000.0, True, 8000.0]},
    {"qc_kpa": np.ma.masked_array([8000.0] * 3, mask=[0, 1, 0])},
    {"qc_kpa": [8000.0 + 1j] * 3},
    {"qc_kpa": ["8000"] * 3},
    {"qc_kpa": None},
    {"sigma_v_kpa": np.array([0, 1, 2], dtype="timedelta64[s]")},
    {"outer_diameter_m": True},
    {"outer_diameter_m": np.bool_(True)},
    {"outer_diameter_m": float("nan")},
    {"outer_diameter_m": None},
    {"outer_diameter_m": "1.0"},
    {"outer_diameter_m": 1.0 + 0j},
    {"outer_diameter_m": datetime.timedelta(1)},
    {"outer_diameter_m": datetime.datetime(2020, 1, 1)},
    {"inner_diameter_m": -0.1},
    {"inner_diameter_m": False},
    {"penetration_m": 0.0},
    {"penetration_m": float("inf")},
    {"plug_length_ratio": np.nan},
    {"plug_length_ratio": True},
    {"load_direction": "uplift"},
    {"load_direction": None},
])
def test_refuses_bad_inputs(bad):
    kwargs = {"depth_m": [0.0, 10.0, 30.0], "qc_kpa": [8000.0] * 3, "sigma_v_kpa": [0.0, 90.0, 270.0],
              "outer_diameter_m": 1.0, "inner_diameter_m": 0.9, "penetration_m": 20.0,
              "load_direction": "compression", "plug_length_ratio": None, **bad}
    with pytest.raises((TypeError, ValueError)):
        unified_axial_capacity(kwargs.pop("depth_m"), kwargs.pop("qc_kpa"), kwargs.pop("sigma_v_kpa"),
                               **kwargs)


def test_shaft_friction_refuses_a_non_bool_tension_flag():
    with pytest.raises(TypeError):
        unified_shaft_friction_kpa([1.0], [1.0], [0.0], 1.0, 1.0, tension=1)
