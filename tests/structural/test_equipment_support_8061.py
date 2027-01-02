"""Equipment seismic force and pad bearing screens (#8061).

Hand checks: ASCE 7-16 Eq. 13.3-1 to 13.3-3 for Fp, statics for bearing,
overturning and sliding, IBC 2021 Table 1806.2 for presumptive values.
"""

import math

import pytest

from digitalmodel.structural.equipment_support import (
    PSF_TO_KPA,
    equipment_pad_bearing_check,
    nonstructural_seismic_force,
    presumptive_soil_values,
)


def test_fp_equation_governs_between_bounds():
    # 0.4 * 2.5 * 1.0 * 100 / (6 / 1.5) * (1 + 2 * 0.5) = 50 kN
    r = nonstructural_seismic_force(100.0, sds=1.0, ap=2.5, rp=6.0, ip=1.5, z_m=5.0, h_m=10.0)
    assert r["fp_equation_kn"] == pytest.approx(50.0, rel=1e-12)
    assert r["fp_min_kn"] == pytest.approx(45.0, rel=1e-12)
    assert r["fp_max_kn"] == pytest.approx(240.0, rel=1e-12)
    assert r["fp_kn"] == pytest.approx(50.0, rel=1e-12)
    assert r["governing"] == "Eq. 13.3-1"
    assert r["fv_kn"] == pytest.approx(20.0, rel=1e-12)  # 0.2 SDS Wp


def test_fp_lower_bound_at_grade():
    # 0.4 * 1.0 * 1.0 * 100 / 2.5 = 16 kN < 0.3 * 1.0 * 1.0 * 100 = 30 kN
    r = nonstructural_seismic_force(100.0, sds=1.0, ap=1.0, rp=2.5, ip=1.0, z_m=0.0, h_m=10.0)
    assert r["fp_equation_kn"] == pytest.approx(16.0)
    assert r["fp_kn"] == pytest.approx(30.0)
    assert r["governing"] == "Eq. 13.3-3 (lower bound)"


def test_fp_upper_bound_at_roof_and_z_over_h_capped():
    # 0.4 * 2.5 * 100 / (1.5 / 1.5) * 3 = 300 kN > 1.6 * 1.5 * 100 = 240 kN
    r = nonstructural_seismic_force(100.0, sds=1.0, ap=2.5, rp=1.5, ip=1.5, z_m=12.0, h_m=10.0)
    assert r["z_over_h"] == 1.0
    assert r["fp_equation_kn"] == pytest.approx(300.0)
    assert r["fp_kn"] == pytest.approx(240.0)
    assert r["governing"] == "Eq. 13.3-2 (upper bound)"


def test_fp_below_base_uses_z_zero():
    r = nonstructural_seismic_force(100.0, sds=1.0, ap=1.0, rp=1.0, ip=1.0, z_m=-3.0, h_m=10.0)
    assert r["z_over_h"] == 0.0
    assert r["fp_equation_kn"] == pytest.approx(40.0)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"wp_kn": 0.0},
        {"wp_kn": float("nan")},
        {"ip": 1.25},
        {"ap": 0.0},
        {"h_m": 0.0},
        {"sds": True},
    ],
)
def test_fp_rejects_bad_inputs(kwargs):
    base = dict(wp_kn=100.0, sds=1.0, ap=1.0, rp=2.5, ip=1.0, z_m=0.0, h_m=10.0)
    base.update(kwargs)
    with pytest.raises((ValueError, TypeError)):
        nonstructural_seismic_force(**base)


def test_presumptive_values_ibc_2021_table_1806_2():
    c4 = presumptive_soil_values(4)
    assert c4["vertical_psf"] == 2000.0
    assert c4["vertical_kpa"] == pytest.approx(2000.0 * 0.04788025898, rel=1e-9)
    assert c4["friction_coefficient"] == 0.25
    c5 = presumptive_soil_values(5)
    assert c5["vertical_psf"] == 1500.0
    assert c5["friction_coefficient"] is None
    assert c5["cohesion_psf"] == 130.0
    assert presumptive_soil_values(1)["vertical_psf"] == 12000.0
    assert PSF_TO_KPA == pytest.approx(0.04788025898, rel=1e-9)
    with pytest.raises(ValueError):
        presumptive_soil_values(6)


def test_pad_seismic_full_contact_hand_check():
    # W = 100 kN, pad 3 m x 2 m, Fp = 50 kN at 1.0 m above the pad base, SDS = 1.0.
    # D + 0.7E: P = (1 + 0.14) 100 = 114 kN, M = 0.7 * 50 * 1.0 = 35 kN m.
    # e = 0.307 m <= L / 6 = 0.5 m; q_max = 114 / 6 + 6 * 35 / (2 * 3^2) = 30.667 kPa.
    # 0.6D + 0.7E: P = 46 kN; resisting 46 * 1.5 = 69 kN m; overturning ratio 69 / 35.
    r = equipment_pad_bearing_check(
        equipment_weight_kn=100.0,
        pad_dims_m=(3.0, 2.0),
        soil_class=4,
        lateral_force_kn=50.0,
        lateral_load="seismic",
        sds=1.0,
        force_height_m=1.0,
    )
    b = r["bearing"]
    assert b["q_max_kpa"] == pytest.approx(19.0 + 35.0 / 3.0, rel=1e-12)
    assert b["full_contact"] is True
    assert b["allowable_kpa"] == pytest.approx(2000.0 * PSF_TO_KPA, rel=1e-12)
    assert b["utilisation"] == pytest.approx(b["q_max_kpa"] / b["allowable_kpa"])
    o = r["overturning"]
    assert o["ratio"] == pytest.approx(69.0 / 35.0, rel=1e-12)
    s = r["sliding"]
    # Class 4: 0.25 x dead load in 0.6D + 0.7E (46 kN) = 11.5 kN against 35 kN
    assert s["resistance_kn"] == pytest.approx(11.5)
    assert s["ratio"] == pytest.approx(11.5 / 35.0)
    assert r["passes"] is False
    assert "sliding" in r["failed_checks"]


def test_pad_partial_contact_triangular_pressure():
    # Wind: D + 0.6W, W = 60 kN, P = 100 kN, M = 0.6 * 60 * 2.0 = 72 kN m.
    # e = 0.72 m > L / 6 = 0.5 m; q_max = 2 P / (3 B (L / 2 - e)) = 200 / (6 * 0.78).
    r = equipment_pad_bearing_check(
        equipment_weight_kn=100.0,
        pad_dims_m=(3.0, 2.0),
        soil_allowable_bearing_kpa=150.0,
        lateral_force_kn=60.0,
        lateral_load="wind",
        force_height_m=2.0,
    )
    b = r["bearing"]
    assert b["full_contact"] is False
    assert b["q_max_kpa"] == pytest.approx(200.0 / (6.0 * 0.78), rel=1e-12)
    assert b["contact_length_m"] == pytest.approx(3.0 * 0.78, rel=1e-12)
    # 0.6D + 0.6W: 60 * 1.5 = 90 kN m against 72 kN m
    assert r["overturning"]["ratio"] == pytest.approx(90.0 / 72.0, rel=1e-12)
    # sliding not established without a soil class
    assert r["sliding"]["ratio"] is None


def test_pad_overturns_when_resultant_leaves_base():
    r = equipment_pad_bearing_check(
        equipment_weight_kn=10.0,
        pad_dims_m=(1.0, 1.0),
        soil_allowable_bearing_kpa=100.0,
        lateral_force_kn=50.0,
        lateral_load="wind",
        force_height_m=2.0,
    )
    assert r["bearing"]["q_max_kpa"] is None
    assert r["bearing"]["full_contact"] is False
    assert r["passes"] is False
    assert "bearing" in r["failed_checks"]


def test_pad_cohesive_sliding_limited_to_half_dead_load():
    # Class 5: 130 psf x area, not more than half the dead load (IBC 1806.3.2).
    r = equipment_pad_bearing_check(
        equipment_weight_kn=20.0,
        pad_dims_m=(3.0, 2.0),
        soil_class=5,
        lateral_force_kn=1.0,
        lateral_load="wind",
        force_height_m=1.0,
    )
    dead = 0.6 * 20.0
    cohesion = 130.0 * PSF_TO_KPA * 6.0
    assert r["sliding"]["resistance_kn"] == pytest.approx(min(cohesion, 0.5 * dead))


def test_pad_anchorage_demand():
    # 0.6D + 0.7E on anchors 1.0 m apart: T = 0.7 * 50 * 1.0 / 1.0 - 46 / 2 = 12 kN per side.
    r = equipment_pad_bearing_check(
        equipment_weight_kn=100.0,
        pad_dims_m=(3.0, 2.0),
        soil_class=4,
        lateral_force_kn=50.0,
        lateral_load="seismic",
        sds=1.0,
        force_height_m=1.0,
        anchor_spacing_m=1.0,
    )
    a = r["anchorage"]
    assert a["tension_per_side_kn"] == pytest.approx(12.0)
    assert a["shear_kn"] == pytest.approx(35.0)


def test_pad_needs_one_allowable_source():
    with pytest.raises(ValueError):
        equipment_pad_bearing_check(100.0, (3.0, 2.0), lateral_force_kn=1.0, lateral_load="wind", force_height_m=1.0)
    with pytest.raises(ValueError):
        equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_class=4, lateral_force_kn=1.0, lateral_load="seismic", force_height_m=1.0)


def test_result_is_json_serialisable():
    import json

    r = equipment_pad_bearing_check(
        100.0, (3.0, 2.0), soil_class=4, lateral_force_kn=50.0, lateral_load="seismic", sds=1.0, force_height_m=1.0
    )
    json.dumps(r)
    assert r["edition_basis"]
    assert math.isfinite(r["bearing"]["q_max_kpa"])


# --- rack_floor_load_screen ---------------------------------------------------

from digitalmodel.structural.equipment_support import rack_floor_load_screen  # noqa: E402


def test_rack_floor_uniform_and_footprint_pressure():
    # 12 kN rack on 0.6 m x 1.2 m; rows at 3.0 m pitch: 12 / (0.6 x 3.0) = 6.667 kPa over the bay,
    # 12 / 0.72 = 16.667 kPa under the footprint; allowance 12 kPa.
    r = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, aisle_pitch_m=3.0, slab_span_m=6.0, live_load_allowance_kpa=12.0)
    assert r["uniform_load_kpa"] == pytest.approx(12.0 / 1.8, rel=1e-12)
    assert r["uniform_utilisation"] == pytest.approx(12.0 / 1.8 / 12.0, rel=1e-12)
    assert r["footprint_pressure_kpa"] == pytest.approx(12.0 / 0.72, rel=1e-12)
    assert r["leg_load_kn"] == pytest.approx(3.0)
    assert r["leg_load_utilisation"] is None
    assert "leg load" in " ".join(r["not_established"])


def test_rack_floor_aci_minimum_thickness():
    # ACI 318-19 Table 7.3.1.1: l/20 simply supported, l/24 one end continuous, l/28 both ends, l/10 cantilever.
    for support, denom in [("simply_supported", 20), ("one_end_continuous", 24),
                           ("both_ends_continuous", 28), ("cantilever", 10)]:
        r = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 12.0, slab_thickness_m=0.25, support=support)
        assert r["minimum_thickness_m"] == pytest.approx(6.0 / denom, rel=1e-12)
    # fy other than 60,000 psi: times (0.4 + fy / 100,000)
    r = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 12.0, slab_thickness_m=0.25, fy_psi=40000.0)
    assert r["minimum_thickness_m"] == pytest.approx(0.3 * 0.8, rel=1e-12)
    assert r["deflection_check_needed"] is False  # 0.25 m given >= 0.24 m minimum
    r = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 12.0, slab_thickness_m=0.25)
    assert r["deflection_check_needed"] is True  # 0.30 m > 0.25 m


def test_rack_floor_pitch_equal_to_calculated_depth():
    r = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 12 * 0.1}, 1.2, 6.0, 20.0)
    assert r["uniform_load_kpa"] == pytest.approx(12 / 0.72)
    assert r["footprint_pressure_kpa"] == pytest.approx(12 / 0.72)
    with pytest.raises(ValueError, match="aisle_pitch_m"):
        rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 1.199, 6.0, 20.0)


def test_rack_floor_flags_detailed_analysis():
    local = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 12.0, slab_thickness_m=0.35,
                                  concentrated_load_allowance_kn=4.45)
    assert local["footprint_utilisation"] == pytest.approx(1 / 0.72)
    assert local["detailed_analysis_needed"] is True
    ok = rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 20.0, slab_thickness_m=0.35,
                                concentrated_load_allowance_kn=4.45)
    assert ok["detailed_analysis_needed"] is False
    assert ok["leg_load_utilisation"] == pytest.approx(3.0 / 4.45)
    heavy = rack_floor_load_screen(30.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 12.0, slab_thickness_m=0.35)
    assert heavy["uniform_utilisation"] > 1.0
    assert heavy["detailed_analysis_needed"] is True


def test_rack_floor_rejects_bad_inputs():
    with pytest.raises(ValueError):
        rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 0.5, 6.0, 12.0)  # pitch below rack depth
    with pytest.raises(ValueError):
        rack_floor_load_screen(12.0, {"width": 0.6, "depth": 1.2}, 3.0, 6.0, 12.0, support="fixed")
