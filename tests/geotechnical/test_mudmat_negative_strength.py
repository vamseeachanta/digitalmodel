# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Sign and range checks on mudmat soil strength inputs (issue #5990).

Inputs are the synthetic reproduction cases in issue #5990. A negative
undrained shear strength or effective cohesion has no physical meaning; an
interface friction angle outside [0, 90) deg and a friction angle >= 90 deg
make tan() negative or unbounded.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity


def _undrained(**overrides):
    kwargs = dict(
        width_b_m=5.0,
        length_l_m=10.0,
        embedment_depth_m=0.0,
        condition="undrained",
        submerged_unit_weight_kn_m3=6.0,
        vertical_load_kn=500.0,
        undrained_shear_strength_kpa=10.0,
    )
    kwargs.update(overrides)
    return mudmat_bearing_capacity(**kwargs)


def _drained(**overrides):
    kwargs = dict(
        width_b_m=4.0,
        length_l_m=4.0,
        embedment_depth_m=0.0,
        condition="drained",
        submerged_unit_weight_kn_m3=9.0,
        vertical_load_kn=500.0,
        friction_angle_deg=30.0,
        effective_cohesion_kpa=0.0,
    )
    kwargs.update(overrides)
    return mudmat_bearing_capacity(**kwargs)


@pytest.mark.parametrize("su", [-10.0, -1e-9, np.int32(-10), np.float64(-10.0)])
def test_negative_undrained_shear_strength_is_refused(su):
    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        _undrained(undrained_shear_strength_kpa=su)


@pytest.mark.parametrize("c", [-50.0, np.int32(-50)])
def test_negative_effective_cohesion_is_refused(c):
    with pytest.raises(ValueError, match="effective_cohesion_kpa"):
        _drained(effective_cohesion_kpa=c)


@pytest.mark.parametrize("delta", [-20.0, 90.0, 120.0, np.int32(-20)])
def test_interface_friction_angle_outside_range_is_refused(delta):
    with pytest.raises(ValueError, match="interface_friction_angle_deg"):
        _drained(interface_friction_angle_deg=delta)


@pytest.mark.parametrize("phi", [90.0, 120.0, np.float64(90.0), np.int32(90)])
def test_friction_angle_at_or_above_90_deg_is_refused(phi):
    with pytest.raises(ValueError, match="friction_angle_deg"):
        _drained(friction_angle_deg=phi)


def test_nan_strength_still_refused():
    with pytest.raises(ValueError):
        _undrained(undrained_shear_strength_kpa=float("nan"))


def test_valid_boundary_values_still_accepted():
    # su = 0 and delta = 0 are physical limits; they give zero sliding resistance.
    assert _undrained(undrained_shear_strength_kpa=0.0).sliding_capacity_kn == 0.0
    r = _drained(interface_friction_angle_deg=0.0)
    assert r.sliding_capacity_kn == 0.0
    assert math.isfinite(r.vertical_capacity_kn) and r.vertical_capacity_kn > 0.0
    assert _undrained(undrained_shear_strength_kpa=np.int32(10)).vertical_capacity_kn > 0.0
    assert _drained(friction_angle_deg=np.int32(30)).vertical_capacity_kn > 0.0


# Second-reader round 2: binary64 products overflow to inf without raising.
# 89.745 deg: exp(pi*tan(phi)) = 3.62065e306 times tan(45 + phi/2)**2 = 201940.5
#   overflows Nq. 89.74 deg: Nq = 8.94754e305 is finite, Ngamma ~ 2.958e308 is not.
# 89.738 deg: all factors finite; q_ult ~ 1.582e307 kPa times A' = 16 m2 is not.
# Before the fix the workflow gave inf and "pass" at 89.74 and 89.738 deg, and at
# 89.745 deg 0 * inf = NaN in c' * Nc gave NaN and "fail".
# 89.9 deg (issue #5990): pi * tan(phi) = 1799.998 > ln(max float) = 709.783.
@pytest.mark.parametrize("phi", [89.9, 89.745, np.float64(89.745)])
def test_bearing_factor_product_overflow_is_refused(phi):
    from digitalmodel.geotechnical.mudmat import bearing_capacity_factors

    with pytest.raises(ValueError, match="friction_angle_deg"):
        bearing_capacity_factors(phi)


@pytest.mark.parametrize(
    "phi", [89.745, 89.74, 89.738, np.float64(89.745), np.float64(89.74), np.float64(89.738)]
)
def test_overflowing_drained_capacity_is_refused(phi):
    with pytest.raises(ValueError):
        _drained(friction_angle_deg=phi)


def test_large_finite_angle_below_overflow_still_returns_finite_capacity():
    r = _drained(friction_angle_deg=89.0)
    assert math.isfinite(r.vertical_capacity_kn) and r.vertical_capacity_kn > 0.0


def test_overflowing_bearing_pressure_is_refused():
    # c' * Nc = 1e307 * 30.13963 = 3.01396e308 kPa > 1.797693e308, so q_ult is
    # inf; c' * A' = 1e307 * 16 = 1.6e308 kN (the sliding term) is still finite.
    with pytest.raises(ValueError, match="q_ult_kpa is not finite"):
        _drained(effective_cohesion_kpa=1e307)


def test_overflowing_sliding_capacity_alone_is_refused():
    # V tan(75 deg) = 1e308 * 3.7320508 = 3.73205e308 kN overflows, while the
    # vertical capacity stays finite. Both angles must permit 75 degrees.
    with pytest.raises(ValueError, match="sliding_capacity_kn is not finite"):
        _drained(vertical_load_kn=1e308, friction_angle_deg=75.0, interface_friction_angle_deg=75.0)


@pytest.mark.parametrize("phi", [120.0, np.float64(120.0), np.int32(120)])
def test_undrained_ignores_out_of_range_soil_angle(phi):
    # Undrained mode uses phi = 0 and ignores friction_angle_deg (documented).
    # 5 m x 10 m, su = 10: 10 * 50 * (2 + pi) * (1 + 0.2 * 5/10) = 2827.876 kN.
    r = mudmat_bearing_capacity(
        5.0, 10.0, 0.0, "undrained", 6.0, 500.0,
        undrained_shear_strength_kpa=10.0, friction_angle_deg=phi,
    )
    assert r.vertical_capacity_kn == pytest.approx(500.0 * (2.0 + math.pi) * 1.1)


def _workflow_cfg(tmp_path, phi, design=None):
    cfg = {
        "_config_dir_path": str(tmp_path),
        "mudmat_bearing_capacity": {
            "foundation": {"width_B_m": 4, "length_L_m": 4},
            "soil": {
                "condition": "drained",
                "submerged_unit_weight_kN_m3": 9,
                "friction_angle_deg": phi,
            },
            "loads": {"vertical_kN": 500},
        },
    }
    if design is not None:
        cfg["mudmat_bearing_capacity"]["design"] = design
    return cfg


@pytest.mark.parametrize("phi", [89.74, 89.738, 89.745])
def test_workflow_refuses_overflow_and_writes_no_summary(tmp_path, phi):
    from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow

    with pytest.raises(ValueError):
        MudmatBearingCapacityWorkflow().router(_workflow_cfg(tmp_path, phi))
    assert not any(p.is_file() for p in tmp_path.rglob("*"))


def test_workflow_refuses_tiny_factor_of_safety(tmp_path):
    from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow

    cfg = _workflow_cfg(tmp_path, 30, design={"factor_of_safety": 1e-320})
    with pytest.raises(ValueError, match="allowable capacity"):
        MudmatBearingCapacityWorkflow().router(cfg)
    assert not any(p.is_file() for p in tmp_path.rglob("*"))


def test_workflow_ordinary_drained_case_still_passes(tmp_path):
    from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow

    out = MudmatBearingCapacityWorkflow().router(_workflow_cfg(tmp_path, 30))
    d = out["mudmat_bearing_capacity"]["design"]
    # (Nc, Nq, Ngamma) = (30.13963, 18.40112, 15.06981); q_ult = 0.5*9*4*15.06981*0.6
    # = 162.754 kPa; V_ult = 16 * 162.754 = 2604.064 kN; allowable = 1302.032 kN.
    assert d["allowable_vertical_capacity_kn"] == pytest.approx(1302.032, abs=1e-3)
    assert d["screening_status"] == "pass"


# Values that are not real numbers. ``np.timedelta64`` passes an isinstance test
# on ``np.integer`` subclasses' parents and ``np.bool_`` is not a Python bool, so
# both reached the arithmetic before the shared validator was used.
_NOT_REAL = [
    np.bool_(True),
    np.bool_(False),
    np.timedelta64(5, "s"),
    np.datetime64("2026-12-24"),
    1 + 0j,
    np.complex128(1.0),
    "10",
    np.ma.masked,
]
_MUDMAT_NUMERIC = (
    "width_b_m", "length_l_m", "embedment_depth_m", "submerged_unit_weight_kn_m3",
    "vertical_load_kn", "moment_knm", "moment_other_axis_knm",
    "undrained_shear_strength_kpa", "friction_angle_deg", "effective_cohesion_kpa",
    "interface_friction_angle_deg", "horizontal_load_kn",
)


@pytest.mark.filterwarnings("ignore:Warning. converting a masked element")
@pytest.mark.parametrize("value", _NOT_REAL, ids=repr)
@pytest.mark.parametrize("argument", _MUDMAT_NUMERIC)
@pytest.mark.parametrize("build", [_undrained, _drained], ids=["undrained", "drained"])
def test_non_real_input_is_refused(build, argument, value):
    with pytest.raises(ValueError, match=argument):
        build(**{argument: value})


@pytest.mark.filterwarnings("ignore:Warning. converting a masked element")
@pytest.mark.parametrize("value", _NOT_REAL, ids=repr)
def test_non_real_bearing_factor_angle_is_refused(value):
    from digitalmodel.geotechnical.mudmat import bearing_capacity_factors

    with pytest.raises(ValueError, match="phi_deg"):
        bearing_capacity_factors(value)


@pytest.mark.parametrize("argument", sorted(set(_MUDMAT_NUMERIC) - {
    "undrained_shear_strength_kpa", "friction_angle_deg", "interface_friction_angle_deg",
}))
def test_explicit_none_is_not_a_numeric_default(argument):
    with pytest.raises(ValueError, match=argument):
        _drained(**{argument: None})


def test_missing_factor_angle():
    from digitalmodel.geotechnical.mudmat import bearing_capacity_factors

    with pytest.raises(ValueError, match="phi_deg"):
        bearing_capacity_factors(None)


def test_invalid_condition():
    with pytest.raises(ValueError, match="condition"):
        _drained(condition=None)


@pytest.mark.parametrize("axis", ["moment_knm", "moment_other_axis_knm"])
def test_minimum_integer_moment_is_outside_base(axis):
    # |M| / 500 exceeds half the 4 m side, even for a signed NumPy integer.
    with pytest.raises(ValueError, match="overturns"):
        _drained(**{axis: np.int64(-(2**63))})


def test_integer_overburden_does_not_wrap():
    # At su = 0, only the surcharge 16 kN/m3 x 16 m contributes to pressure.
    r = _undrained(undrained_shear_strength_kpa=0, embedment_depth_m=np.int8(16),
                   submerged_unit_weight_kn_m3=np.int8(16))
    assert r.q_ult_kpa == 256.0


@pytest.mark.parametrize("phi", [1e-16, 1e-309, 1e-321])
def test_small_positive_phi_preserves_drained_limit(phi):
    # Hansen (1970) factors as phi approaches zero from above. With B/L = 1,
    # k = 1/4 and H/(A c) = 1/4, use the positive-angle limits of sc, dc and ic.
    r = _drained(friction_angle_deg=phi, effective_cohesion_kpa=1.0,
                 embedment_depth_m=1.0, horizontal_load_kn=4.0)
    nc = 2 + math.pi
    assert r.Nc == pytest.approx(nc)
    assert r.shape_factors["sc"] == pytest.approx(1 + 1 / nc)
    # dc = 1 + 0.4 k = 1 + 0.4 x 1/4 = 1.1 for every phi (#6300, combined PR); the
    # dq - (1 - dq)/(Nc tan phi) form gave 1 + 2k/Nc = 1.097246 here.
    assert r.depth_factors["dc"] == pytest.approx(1.1)
    assert r.inclination_factors["ic"] == pytest.approx(1 - 0.625 / nc)


def test_unrepresentable_angle_is_refused():
    with pytest.raises(ValueError, match="friction_angle_deg"):
        _drained(friction_angle_deg=math.ulp(0.0))


def test_unrepresentable_area_is_refused():
    with pytest.raises(ValueError, match="area"):
        _drained(width_b_m=1e-300, length_l_m=1e-300)


@pytest.mark.parametrize("section,key", [
    ("loads", "horizontal_kN"), ("loads", "vertical_kN"), ("loads", "moment_kNm"),
    ("foundation", "width_B_m"), ("soil", "friction_angle_deg"),
    ("design", "factor_of_safety"),
])
@pytest.mark.parametrize("value", [True, np.bool_(True), None, [], "bad", 10**400])
def test_workflow_refuses_invalid_scalars_before_writing(tmp_path, section, key, value):
    from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow

    cfg = _workflow_cfg(tmp_path, 30, design={})
    cfg["mudmat_bearing_capacity"][section][key] = value
    with pytest.raises(ValueError, match=key):
        MudmatBearingCapacityWorkflow().router(cfg)
    assert not list(tmp_path.iterdir())


def test_workflow_respects_second_axis_overturning_limit(tmp_path):
    from digitalmodel.geotechnical.cfg_workflows import MudmatBearingCapacityWorkflow

    cfg = _workflow_cfg(tmp_path, 30)
    # 1000 / 500 = 2 m eccentricity leaves zero effective length.
    cfg["mudmat_bearing_capacity"]["loads"]["moment_other_axis_kNm"] = 1000
    with pytest.raises(ValueError, match="overturns"):
        MudmatBearingCapacityWorkflow().router(cfg)
    assert not list(tmp_path.iterdir())
