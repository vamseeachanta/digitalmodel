"""Follow-up to #7808 (after-merge read): sand uplift factors and the cover screen (#7717).

Comparators are worked by hand or with 40-digit mpmath from the closed forms:

- Schaminee lower bound 1.4 (tan phi - 0.5) is negative below
  arctan(0.5) = 26.565051177 deg; at 25 deg it is 1.4 (0.466307658 - 0.5)
  = -0.047169279, outside the model's range.
- K0 model f = (1 - sin phi) tan phi = sin phi cos phi / (1 + sin phi). For the
  float input 89.9999999 deg the exact value is 8.7266457418865755e-10.
- KP model at 35 deg: r = -1, -0.5, 0 give 0.469846310, 1.329745973 and
  2.583886484; at 89.9999999 deg and r = -1 the exact value is
  1.7453291483773151e-09.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.cover_screen import buried_pipe_cover_screen
from digitalmodel.subsea.pipeline import uplift_resistance
from digitalmodel.subsea.pipeline.uplift_resistance import (
    MOBILISATION_FRACTION,
    jetted_clay_uplift,
    sand_uplift_factors,
    sand_uplift_resistance,
    sand_uplift_spread,
)

#: Values every numeric input refuses (bool, NumPy bool, masked, NaN, None,
#: timedelta, datetime, complex and malformed text).
BAD = [True, np.bool_(False), np.ma.masked, float("nan"), None,
       np.timedelta64(30, "D"), datetime.timedelta(days=1), datetime.datetime(2026, 1, 1),
       np.datetime64("2026-01-01"), 1 + 0j, np.complex128(35.0), "35", "35 deg", float("inf")]


# --- point 1: a negative Schaminee factor is not established -----------------

@pytest.mark.parametrize("phi", [25.0, 26.5650511])
def test_negative_schaminee_factor_not_established(phi):
    s = sand_uplift_factors(phi)["schaminee_lower_bound"]
    assert s["status"] == "not established"
    assert "value" not in s
    assert "26.565" in s["reason"]


def test_schaminee_factor_just_above_zero_crossing():
    s = sand_uplift_factors(26.6)["schaminee_lower_bound"]
    assert s["status"] == "established"
    # 1.4 (tan 26.6 deg - 0.5) = 1.4 (0.500762698 - 0.5) = 0.001067777
    assert s["value"] == pytest.approx(0.001067777, abs=5e-9)


def test_spread_at_25_deg_omits_schaminee():
    s = sand_uplift_spread(pipe_outer_diameter_m=0.5, cover_height_m=1.4,
                           submerged_unit_weight_n_per_m3=9000.0, friction_angle_deg=25.0)
    assert s["models"]["schaminee_lower_bound"]["status"] == "not established"
    assert s["governing"]["model"] == "lower_bound"


# --- point 5: stable expressions near 90 deg ---------------------------------

def test_k0_near_90_deg_is_not_zero():
    k0 = sand_uplift_factors(89.9999999)["k0"]["value"]
    assert k0 == pytest.approx(8.7266457418865755e-10, rel=1e-9)


def test_kp_near_90_deg_rough_is_stable():
    kp = sand_uplift_factors(89.9999999, roughness=-1.0)["kp"]["value"]
    assert kp == pytest.approx(1.7453291483773151e-09, rel=1e-6)


@pytest.mark.parametrize("r, expected", [(-1.0, 0.469846310), (-0.5, 1.329745973),
                                         (0.0, 2.583886484)])
def test_kp_values_at_35_deg(r, expected):
    assert sand_uplift_factors(35.0, roughness=r)["kp"]["value"] == pytest.approx(expected, abs=5e-9)


def test_smooth_pipe_near_90_deg_does_not_crash():
    f = sand_uplift_factors(89.9999999, roughness=0.0)
    assert math.isfinite(f["kp"]["value"]) and f["kp"]["value"] > 0.0
    s = sand_uplift_spread(pipe_outer_diameter_m=0.5, cover_height_m=1.4,
                           submerged_unit_weight_n_per_m3=9000.0,
                           friction_angle_deg=89.9999999, roughness=0.0)
    assert s["governing"]["model"] == "k0"
    out = _screen(uplift_friction_angle_deg=89.9999999, uplift_roughness=0.0)
    assert out["uplift_shear_resistance"]["status"] == "established"


# --- points 3 and 4: unconfirmed provisions are marked ---------------------------

def test_mobilisation_range_cites_both_f110_statements():
    # DNV-RP-F110 (Oct 2007) p. 44, App. B.3.3: "0.005-0.010 times the height H";
    # p. 46, App. B.3.5, Table B-2: delta_f in [0.5 %, 0.8 %] H, loose and
    # medium/dense sand. H = 1.2 m: 0.005 x 1.2 = 0.006 m, 0.010 x 1.2 = 0.012 m.
    r = sand_uplift_resistance(pipe_outer_diameter_m=0.5, cover_height_m=1.2,
                               submerged_unit_weight_n_per_m3=9000.0, uplift_factor=0.47)
    assert MOBILISATION_FRACTION == (0.005, 0.010)
    assert r["mobilisation_displacement_m"] == pytest.approx([0.006, 0.012], rel=1e-12)
    note = r["mobilisation_note"]
    assert "B.3.3" in note and "p. 44" in note and "0.005 to 0.010 H" in note
    assert "Table B-2" in note and "B.3.5" in note and "p. 46" in note
    assert "0.005 to 0.008 H" in note
    for word in ("assumed", "TO CONFIRM", "published reviews"):
        assert word not in note
    doc = uplift_resistance.__doc__
    assert "Table B-2" in doc and "upper limit is assumed" not in doc


def test_unconfirmed_provisions_marked_in_results():
    s = sand_uplift_spread(pipe_outer_diameter_m=0.5, cover_height_m=1.4,
                           submerged_unit_weight_n_per_m3=9000.0,
                           friction_angle_deg=35.0, roughness=-1.0)
    assert "TO CONFIRM" in s["source_status"]
    for key in ("B.2", "0.38", "0.19", "Schaminee"):
        assert key in s["source_status"]
    assert "TO CONFIRM" in sand_uplift_factors(35.0)["source_status"]


# --- point 2: the sand must start below the springline ---------------------

def _screen(**kw):
    base = dict(
        pipe_outer_diameter_m=0.5, pipe_submerged_weight_n_per_m=1184.202,
        pipe_specific_gravity=1.6, trench_depth_m=2.5, trench_bottom_width_m=1.5,
        trench_side_slope_h_per_v=1.0, bedding_thickness_m=0.2,
        layers=[{"name": "backfill", "material": "sand", "thickness_m": 1.9,
                 "submerged_unit_weight_n_per_m3": 9000.0}],
    )
    base.update(kw)
    return buried_pipe_cover_screen(**base)


def _two(rock, material="sand"):
    # Bedding 0.2 m, D = 0.5 m: the springline is at 0.45 m and the top at 2.1 m.
    return [{"name": "rock", "material": "rock", "thickness_m": rock,
             "submerged_unit_weight_n_per_m3": 11000.0},
            {"name": "fill", "material": material, "thickness_m": 1.9 - rock,
             "submerged_unit_weight_n_per_m3": 9000.0}]


def test_sand_starting_exactly_at_springline_not_established():
    out = _screen(layers=_two(0.25), uplift_friction_angle_deg=35.0,
                  uplift_roughness=-1.0)["uplift_shear_resistance"]
    assert out["status"] == "not established"
    assert "governing" not in out


def test_sand_starting_below_springline_still_established():
    out = _screen(layers=_two(0.24), uplift_friction_angle_deg=35.0,
                  uplift_roughness=-1.0)["uplift_shear_resistance"]
    assert out["status"] == "established"


def test_clay_starting_exactly_at_springline_not_established():
    out = _screen(layers=_two(0.25, "clay"), trench_depth_m=2.5,
                  uplift_remoulded_shear_strength_n_per_m2=5000.0,
                  uplift_clay_roughness=0.0)["uplift_shear_resistance"]
    assert out["status"] == "not established"
    assert "governing" not in out


# --- input domains ---------------------------------------------------------

@pytest.mark.parametrize("bad", BAD)
def test_factors_refuse_bad_angle(bad):
    with pytest.raises((TypeError, ValueError), match="friction_angle_deg must"):
        sand_uplift_factors(bad)


@pytest.mark.parametrize("bad", [b for b in BAD if b is not None])
def test_factors_refuse_bad_roughness(bad):
    with pytest.raises((TypeError, ValueError), match="roughness must"):
        sand_uplift_factors(35.0, roughness=bad)


@pytest.mark.parametrize("name", ["pipe_outer_diameter_m", "cover_height_m",
                                  "submerged_unit_weight_n_per_m3", "uplift_factor"])
@pytest.mark.parametrize("bad", BAD + [-1.0])
def test_resistance_refuses_bad_inputs(name, bad):
    kw = dict(pipe_outer_diameter_m=0.5, cover_height_m=1.2,
              submerged_unit_weight_n_per_m3=9000.0, uplift_factor=0.47)
    kw[name] = bad
    with pytest.raises((TypeError, ValueError), match=f"{name} must"):
        sand_uplift_resistance(**kw)


def test_numpy_integer_inputs_accepted():
    s = sand_uplift_spread(pipe_outer_diameter_m=np.float32(0.5), cover_height_m=np.int64(1),
                           submerged_unit_weight_n_per_m3=np.int32(9000),
                           friction_angle_deg=np.int16(35), roughness=np.int8(-1))
    ref = sand_uplift_spread(pipe_outer_diameter_m=0.5, cover_height_m=1.0,
                             submerged_unit_weight_n_per_m3=9000.0,
                             friction_angle_deg=35.0, roughness=-1.0)
    assert s["governing"]["eq_b1_n_per_m"] == pytest.approx(ref["governing"]["eq_b1_n_per_m"])
    out = _screen(pipe_outer_diameter_m=np.int64(1), bedding_thickness_m=np.int64(0),
                  pipe_submerged_weight_n_per_m=np.int64(4737),
                  layers=[{"name": "backfill", "material": "sand", "thickness_m": np.int64(2),
                           "submerged_unit_weight_n_per_m3": np.int32(9000)}],
                  uplift_friction_angle_deg=np.int64(35), uplift_roughness=np.int64(-1))
    assert out["uplift_shear_resistance"]["status"] == "established"


def test_resistance_overflow_refused():
    with pytest.raises(ValueError, match="overflows"):
        sand_uplift_resistance(pipe_outer_diameter_m=1e300, cover_height_m=1e300,
                               submerged_unit_weight_n_per_m3=1e300, uplift_factor=1.0)


@pytest.mark.parametrize("name", ["uplift_friction_angle_deg", "uplift_roughness"])
@pytest.mark.parametrize("bad", [b for b in BAD if b is not None])
def test_screen_refuses_bad_sand_inputs_even_on_layered_cover(name, bad):
    kw = {"uplift_friction_angle_deg": 35.0, "uplift_roughness": -1.0, name: bad}
    with pytest.raises((TypeError, ValueError), match=f"{name} must"):
        _screen(layers=_two(0.25), **kw)


@pytest.mark.parametrize("name", ["pipe_outer_diameter_m", "pipe_submerged_weight_n_per_m",
                                  "pipe_specific_gravity", "trench_depth_m",
                                  "trench_bottom_width_m", "trench_side_slope_h_per_v",
                                  "bedding_thickness_m", "seawater_density_kg_per_m3",
                                  "flotation_safety_factor", "required_download_n_per_m"])
@pytest.mark.parametrize("bad", [b for b in BAD if b is not None])
def test_screen_refuses_bad_geometry_inputs(name, bad):
    with pytest.raises((TypeError, ValueError), match=f"{name} must"):
        _screen(**{name: bad})


@pytest.mark.parametrize("key", ["thickness_m", "submerged_unit_weight_n_per_m3"])
@pytest.mark.parametrize("bad", BAD)
def test_screen_refuses_bad_layer_values(key, bad):
    layer = {"name": "backfill", "material": "sand", "thickness_m": 1.9,
             "submerged_unit_weight_n_per_m3": 9000.0}
    layer[key] = bad
    with pytest.raises((TypeError, ValueError), match=f"{key} must"):
        _screen(layers=[layer])


@pytest.mark.parametrize("key", ["thickness_m", "submerged_unit_weight_n_per_m3", "material"])
def test_screen_refuses_missing_layer_field(key):
    layer = {"name": "backfill", "material": "sand", "thickness_m": 1.9,
             "submerged_unit_weight_n_per_m3": 9000.0}
    del layer[key]
    with pytest.raises((TypeError, ValueError), match=key if key != "material" else "material"):
        _screen(layers=[layer])


@pytest.mark.parametrize("bad", ["sand", [1.9], 1.9])
def test_screen_refuses_non_mapping_layer(bad):
    with pytest.raises((TypeError, ValueError), match="layer"):
        _screen(layers=[bad])


@pytest.mark.parametrize("bad", [b for b in BAD if b is not None])
def test_screen_refuses_bad_clay_roughness_without_clay(bad):
    with pytest.raises((TypeError, ValueError), match="uplift_clay_roughness must"):
        _screen(uplift_clay_roughness=bad)


@pytest.mark.parametrize("bad", [b for b in BAD if b is not None])
def test_screen_refuses_bad_jetted_value_on_sand(bad):
    jet = dict(roughness=0.0, trench_width_m=1.5, fluidised_height_m=1.9,
               consolidation_coefficient_m2_per_year=2.0, time_years=1.0,
               wall_friction_angle_deg=bad)
    with pytest.raises((TypeError, ValueError), match="wall_friction_angle_deg must"):
        _screen(uplift_jetted_clay=jet)


@pytest.mark.parametrize("bad", BAD + [0.0, 90.0])
def test_jetted_clay_refuses_bad_wall_angle(bad):
    with pytest.raises((TypeError, ValueError), match="wall_friction_angle_deg must"):
        jetted_clay_uplift(pipe_outer_diameter_m=0.5, cover_height_m=1.5,
                           submerged_unit_weight_n_per_m3=6000.0, roughness=0.0,
                           trench_width_m=1.5, fluidised_height_m=2.0,
                           consolidation_coefficient_m2_per_year=2.0, time_years=1.0,
                           wall_friction_angle_deg=bad)


def test_flotation_floor_refuses_numpy_and_bool_factors():
    # Main's floor (#8652) after the merge: 1.0 is accepted, anything below or
    # not a real number is refused whatever its NumPy type.
    assert _screen(flotation_safety_factor=np.int32(1))["liquefied_backfill"]["required_ratio"] == 1.0
    for bad in (0.5, np.float32(0.99), np.int32(0)):
        with pytest.raises(ValueError, match="flotation_safety_factor"):
            _screen(flotation_safety_factor=bad)
    for bad in (True, np.bool_(True), np.timedelta64(2, "s"), "2"):
        with pytest.raises((TypeError, ValueError), match="flotation_safety_factor"):
            _screen(flotation_safety_factor=bad)


def test_bedding_thicker_than_trench_refused_after_merge():
    with pytest.raises(ValueError, match="must not exceed trench_depth_m"):
        _screen(bedding_thickness_m=10.0)
