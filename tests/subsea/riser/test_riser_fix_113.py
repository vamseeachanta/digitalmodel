"""Synthetic geometry, reaction and Archimedes checks in SI."""
import math

import numpy as np
import pytest

from digitalmodel.subsea.riser import tlp, ttr_cases
from digitalmodel.subsea.riser.buoyancy_supported_riser import AttachmentLoad, tether_reaction
from digitalmodel.subsea.riser.ttr_keel import screen_ttr_keel_guide
from digitalmodel.subsea.riser.ttr_screening import submerged_weight_n_per_m
from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint


def test_positive_downward():
    assert tlp.riser_tensioner_stroke(1000, -2, 60) == pytest.approx(math.hypot(1002, 60) - 1000)


def test_integer_damping():
    # Critical damping 2 sqrt(K M) = 200000 N s/m.
    assert tlp.critical_damping_ratio(10000, np.int32(100000), np.int32(100000)) == .05


def test_slack_reaction():
    r = tether_reaction(100000, [AttachmentLoad("SCR", 30000, -120000)])
    assert r.slack and (r.tether_fx_n, r.tether_fz_n) == (0, 0)
    assert r.closure_residual == pytest.approx(math.hypot(30, 20) / 250)


@pytest.mark.parametrize("x,z", [(0, False), (np.bool_(True), 0)])
def test_boolean_attachment(x, z):
    with pytest.raises((ValueError, TypeError)):
        tether_reaction(100000, [AttachmentLoad("SCR", x, z)])


RISER = dict(outer_diameter_m=.27305, wall_thickness_m=.020244, inner_strings=[],
             steel_density_kg_m3=7850, youngs_modulus_pa=207e9, contents_density_kg_m3=800)
COMMON = dict(seawater_density_kg_m3=1025, top_offset_m=0, current_load_n_per_m=0)


def test_zero_base():
    with pytest.raises(ValueError, match="base"):
        screen_ttr_keel_guide(length_m=1020, keel_elevation_m=865, tension_factor=1,
                              minimum_tension_factor=1, stroke_capacity_m=7.5, **COMMON, **RISER)


def test_overlapping_strings():
    riser = dict(RISER, inner_strings=[(.2, .015), (.19, .01)])
    with pytest.raises(ValueError, match="bore"):
        screen_ttr_keel_guide(length_m=1020, keel_elevation_m=800, tension_factor=1.5,
                              minimum_tension_factor=1.3, stroke_capacity_m=7.5, **COMMON, **riser)


def test_dry_top():
    case = ttr_cases.ttr_case(
        host_type="spar", water_depth_m=500, top_elevation_m=20, tension_factor=1.3,
        riser=RISER, criteria=dict(minimum_tension_factor=1.3, stroke_capacity_m=7.5),
        basis="synthetic", **COMMON)
    out = ttr_cases.run_ttr_case(case)
    # Buoyancy on only 500 m of 520 m.
    weight = 982.382335 * 520 + 1025 * 9.80665 * math.pi / 4 * .27305**2 * 20
    assert out["top_tension_n"] == pytest.approx(1.3 * weight, abs=.01)
    assert out["base_tension_n"] == pytest.approx(.3 * weight, abs=.01)


@pytest.mark.parametrize("gas_spring", [False, True])
def test_dry_top_cannot_hide_buoyant_immersed_section(gas_spring):
    riser = dict(RISER, outer_diameter_m=.3239, wall_thickness_m=.010,
                 contents_density_kg_m3=40)
    options = {}
    if gas_spring:
        options = dict(host_set_down_m=0, tensioner=dict(
            arrangement="push_up", nominal_gas_pressure_pa=10e6,
            gas_volume_m3=2, polytropic_exponent=1))
    case = ttr_cases.ttr_case(
        host_type="spar", water_depth_m=np.int32(200), top_elevation_m=20, tension_factor=1.3,
        riser=riser, criteria=dict(minimum_tension_factor=1.3, stroke_capacity_m=7.5),
        basis="synthetic", **COMMON, **options)
    # Steel replaces contents over pi * t * (D - t). The wet weight is negative
    # even though removing 20 m of displacement makes the total weight positive.
    wet = 9.80665 * math.pi * ((7850 - 40) * .010 * .3139 + (40 - 1025) * .3239**2 / 4)
    with pytest.raises(ValueError, match=rf"submerged weight {wet:.3f} N/m"):
        ttr_cases.run_ttr_case(case)


def test_nested_strings_in_either_order():
    strings = [(.1143, .00688), (.19, .01)]
    steel = math.pi * sum(t * (d - t) for d, t in [(.27305, .020244), *strings])
    wet = 9.80665 * ((7850 - 800) * steel + (800 - 1025) * math.pi * .27305**2 / 4)
    for order in (strings, strings[::-1]):
        case = ttr_cases.ttr_case(
            host_type="spar", water_depth_m=500, top_elevation_m=20, tension_factor=1.3,
            riser=dict(RISER, inner_strings=order),
            criteria=dict(minimum_tension_factor=1.3, stroke_capacity_m=7.5),
            basis="synthetic", **COMMON)
        assert ttr_cases.run_ttr_case(case)["submerged_weight_n_per_m"] == pytest.approx(wet)
        assert case["structure"]["riser"]["inner_strings"] == np.array(order).tolist()


@pytest.mark.parametrize("invalid", [
    True, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad",
])
def test_weight_rejects_invalid_fields(invalid):
    args = dict(RISER, seawater_density_kg_m3=np.int32(1025))
    args.pop("youngs_modulus_pa")
    for key in args:
        value = [(.1, invalid)] if key == "inner_strings" else invalid
        with pytest.raises((TypeError, ValueError), match=key):
            submerged_weight_n_per_m(**{**args, key: value})


def test_joint_refuses_missing_string_dimensions():
    with pytest.raises(ValueError, match="inner_strings"):
        screen_ttr_tapered_stress_joint(
            length_m=30, stress_joint_length_m=20, stress_joint_base_wall_thickness_m=.05,
            tension_factor=1.5, minimum_tension_factor=1.3, stroke_capacity_m=7.5,
            **COMMON, **dict(RISER, inner_strings=np.empty((1, 0))))


@pytest.mark.parametrize("allowable", [None, 200e6])
def test_joint_pressure_qualification(allowable):
    result = screen_ttr_tapered_stress_joint(
        length_m=30, water_depth_m=np.int32(10), stress_joint_length_m=20,
        stress_joint_base_wall_thickness_m=.05, n_joint_points=np.int32(3),
        tension_factor=1.5, minimum_tension_factor=1.3, stroke_capacity_m=7.5,
        top_internal_pressure_pa=0, allowable_stress_pa=allowable, **COMMON, **RISER)
    assert result.joint_radial_stress_outer_pa == pytest.approx(
        [-1025 * 9.80665 * 10, 0, 0], abs=1e-8)
    gaps = " ".join(result.not_established)
    assert "10 m above the wellhead" in gaps
    assert "no in-air length" not in gaps
