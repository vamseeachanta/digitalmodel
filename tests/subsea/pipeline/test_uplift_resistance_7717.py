"""Sand uplift resistance of a buried pipe, DNV-RP-F110 (October 2007) App. B.3 (#7717).

Comparators: Table B-1 of DNV-RP-F110 (October 2007) is read as giving E[f] =
0.29, 0.47 and 0.62 for loose (30 deg, K0), medium (35 deg, KP, r = -1.00) and
dense (40 deg, KP, r = -0.97) sand. That they are PROBAN means with
COV(tan phi) = 0.10, and the table and equation numbers, are assumed and TO
CONFIRM against the edition; the deterministic Eq. (B.5)/(B.6) values at the
mean angle are compared to 0.005.
The resistance comparators are hand expansions of Eq. (B.1) and (B.3).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline.cover_screen import buried_pipe_cover_screen
from digitalmodel.subsea.pipeline.uplift_resistance import (
    sand_uplift_factors,
    sand_uplift_resistance,
    sand_uplift_spread,
)


# --- uplift factor f, Eq. (B.5) to (B.10) -----------------------------------

@pytest.mark.parametrize(
    "phi, r, model, expected",
    [
        (30.0, None, "k0", 0.29),    # Table B-1, loose
        (35.0, -1.00, "kp", 0.47),   # Table B-1, medium
        (40.0, -0.97, "kp", 0.62),   # Table B-1, dense
    ],
)
def test_f_matches_table_b1(phi, r, model, expected):
    f = sand_uplift_factors(phi, roughness=r)
    assert f[model]["value"] == pytest.approx(expected, abs=0.005)


def test_f_closed_forms():
    phi = 35.0
    t = math.tan(math.radians(phi))
    f = sand_uplift_factors(phi, roughness=-0.5)
    assert f["k0"]["value"] == pytest.approx((1 - math.sin(math.radians(phi))) * t, rel=1e-12)
    kp = t / (math.sqrt(1 + t * t) - t * math.sqrt(0.5)) ** 2
    assert f["kp"]["value"] == pytest.approx(kp, rel=1e-12)
    assert f["lower_bound"]["value"] == pytest.approx(0.1 + 5.0 / 30.0, rel=1e-12)
    assert f["upper_bound"]["value"] == pytest.approx(0.1 + 5.0 / 30.0 + 0.38, rel=1e-12)
    assert f["mean"]["value"] == pytest.approx(0.1 + 5.0 / 30.0 + 0.19, rel=1e-12)
    assert f["schaminee_lower_bound"]["value"] == pytest.approx(1.4 * (t - 0.5), rel=1e-12)
    assert f["mean"]["basis"].endswith("Eq. (B.9)")


@pytest.mark.parametrize("phi, flb", [(25.0, 0.1), (30.0, 0.1), (45.0, 0.6), (50.0, 0.6)])
def test_lower_bound_branches(phi, flb):
    assert sand_uplift_factors(phi)["lower_bound"]["value"] == pytest.approx(flb, rel=1e-12)


def test_mean_outside_b9_range_not_established():
    f = sand_uplift_factors(28.0)
    assert f["mean"]["status"] == "not established"
    assert "value" not in f["mean"]


def test_kp_without_roughness_not_established():
    f = sand_uplift_factors(35.0)
    assert f["kp"]["status"] == "not established"


@pytest.mark.parametrize("bad", [0.0, -5.0, 90.0, float("nan"), True])
def test_bad_friction_angle_rejected(bad):
    # digitalmodel.common.validate refuses a boolean with TypeError (#7808 read).
    with pytest.raises((TypeError, ValueError)):
        sand_uplift_factors(bad)


@pytest.mark.parametrize("bad", [-1.5, 0.2])
def test_bad_roughness_rejected(bad):
    with pytest.raises(ValueError):
        sand_uplift_factors(35.0, roughness=bad)


# --- resistance, Eq. (B.1) and (B.3) ----------------------------------------

def test_resistance_b1_and_b3_hand_values():
    d, h, g, f = 0.5, 1.2, 9000.0, 0.47
    r = sand_uplift_resistance(pipe_outer_diameter_m=d, cover_height_m=h,
                               submerged_unit_weight_n_per_m3=g, uplift_factor=f)
    b1 = g * h * d + g * d * d * (0.5 - math.pi / 8) + f * g * (h + d / 2) ** 2
    hc = h + d / 2
    b3 = (1 + f * hc / d) * g * hc * d
    assert r["eq_b1_n_per_m"] == pytest.approx(b1, rel=1e-12)
    assert r["eq_b3_n_per_m"] == pytest.approx(b3, rel=1e-12)
    # B.3 also counts the soil displaced by the pipe: the difference is g D^2 pi/8.
    assert r["eq_b3_n_per_m"] - r["eq_b1_n_per_m"] == pytest.approx(g * d * d * math.pi / 8, rel=1e-9)
    assert r["shear_term_n_per_m"] == pytest.approx(f * g * (h + d / 2) ** 2, rel=1e-12)
    assert r["mobilisation_displacement_m"] == pytest.approx([0.005 * h, 0.010 * h], rel=1e-12)


def test_spread_governed_by_lowest_f():
    s = sand_uplift_spread(pipe_outer_diameter_m=0.5, cover_height_m=1.2,
                           submerged_unit_weight_n_per_m3=9000.0,
                           friction_angle_deg=35.0, roughness=-1.0)
    values = {k: v["eq_b1_n_per_m"] for k, v in s["models"].items() if v["status"] == "established"}
    assert set(values) == {"k0", "kp", "lower_bound", "upper_bound", "mean", "schaminee_lower_bound"}
    assert s["governing"]["model"] == min(values, key=values.get)
    assert s["governing"]["eq_b1_n_per_m"] == pytest.approx(min(values.values()), rel=1e-12)
    assert s["max_over_min"] == pytest.approx(max(values.values()) / min(values.values()), rel=1e-12)


# --- cover screen wiring ------------------------------------------------------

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


def test_cover_screen_reports_f110_shear_term():
    out = _screen(uplift_friction_angle_deg=35.0, uplift_roughness=-1.0)["uplift_shear_resistance"]
    direct = sand_uplift_spread(pipe_outer_diameter_m=0.5, cover_height_m=1.9 - 0.5,
                                submerged_unit_weight_n_per_m3=9000.0,
                                friction_angle_deg=35.0, roughness=-1.0)
    assert out["status"] == "established"
    assert out["governing"] == direct["governing"]


def test_cover_screen_shear_term_default_unchanged():
    out = _screen()["uplift_shear_resistance"]
    assert out["status"] == "not established"


def test_cover_screen_two_layers_not_established():
    layers = [
        {"name": "sand", "material": "sand", "thickness_m": 1.0, "submerged_unit_weight_n_per_m3": 9000.0},
        {"name": "rock", "material": "rock", "thickness_m": 0.9, "submerged_unit_weight_n_per_m3": 11000.0},
    ]
    out = _screen(layers=layers, uplift_friction_angle_deg=35.0)["uplift_shear_resistance"]
    assert out["status"] == "not established"
    assert "one sand layer" in out["reason"]


# --- ploughed clay, App. B.4.3 Eq. (B.22) to (B.24) and Table B-8 -----------------
# Hand expansions: Nc = 2 pi [1 + arctan((H + D/2)/D) (1 + r)/3], Eq. (B.23).

def _hand_clay(d, h, g, su, r, eta, f):
    nc = 2 * math.pi * (1 + math.atan(min((h + d / 2) / d, 4.5)) * (1 + r) / 3)
    return {"local": eta * nc * su * d, "global": g * h * d + 2 * su * (h + d / 2),
            "drained": g * h * d + f * g * (h + d / 2) ** 2}


@pytest.mark.parametrize("r, text_value, tol", [(0.0, 9.0, 0.15), (1.0, 12.0, 0.1)])
def test_clay_nc_deep_matches_f110_text(r, text_value, tol):
    from digitalmodel.subsea.pipeline.uplift_resistance import clay_bearing_factor
    # F110 B.4.3.1: about 9 (smooth) and 12 (rough) where the deep value holds.
    assert clay_bearing_factor(4.5, roughness=r) == pytest.approx(text_value, abs=tol)
    assert clay_bearing_factor(4.5, roughness=r) == clay_bearing_factor(7.5, roughness=r)
    assert clay_bearing_factor(0.0, roughness=r) == pytest.approx(2 * math.pi, rel=1e-12)


def _clay(**kw):
    from digitalmodel.subsea.pipeline.uplift_resistance import ploughed_clay_uplift
    base = dict(pipe_outer_diameter_m=0.5, cover_height_m=1.5,
                submerged_unit_weight_n_per_m3=7000.0,
                remoulded_shear_strength_n_per_m2=5000.0, roughness=0.0)
    base.update(kw)
    return ploughed_clay_uplift(**base)


@pytest.mark.parametrize("su, low_model", [(5000.0, "drained"), (2000.0, "local")])
def test_ploughed_clay_hand_values_and_table_b8_minimum(su, low_model):
    out = _clay(remoulded_shear_strength_n_per_m2=su)
    lo = _hand_clay(0.5, 1.5, 7000.0, su, 0.0, 0.55, 0.25)
    hi = _hand_clay(0.5, 1.5, 7000.0, su, 0.0, 0.80, 0.40)
    best = _hand_clay(0.5, 1.5, 7000.0, su, 0.0, 0.65, 0.25)
    assert out["status"] == "established"
    assert out["local_n_per_m"]["low"] == pytest.approx(lo["local"], rel=1e-12)
    assert out["local_n_per_m"]["best_estimate"] == pytest.approx(best["local"], rel=1e-12)
    assert out["local_n_per_m"]["high"] == pytest.approx(hi["local"], rel=1e-12)
    assert out["global_n_per_m"] == pytest.approx(lo["global"], rel=1e-12)
    assert out["drained_n_per_m"]["low"] == pytest.approx(lo["drained"], rel=1e-12)
    assert out["drained_n_per_m"]["high"] == pytest.approx(hi["drained"], rel=1e-12)
    assert out["governing"]["low"]["model"] == low_model
    assert out["governing"]["low"]["n_per_m"] == pytest.approx(min(lo.values()), rel=1e-12)
    assert out["governing"]["high"]["n_per_m"] == pytest.approx(min(hi.values()), rel=1e-12)
    assert out["max_over_min"] == pytest.approx(min(hi.values()) / min(lo.values()), rel=1e-12)
    assert out["mobilisation_displacement_m"] == pytest.approx([0.1, 0.2], rel=1e-12)


@pytest.mark.parametrize("d, h", [
    (0.5, 0.5), (0.3, 0.1 * 3), (0.5, 4.0), (0.1, sum([0.1] * 8)), (0.5, 0.3), (0.5, 4.5),
    (0.5, 0.0)])
def test_ploughed_clay_outside_table_b8_cover_range(d, h):
    # Table B-8: valid for 1 < H/D < 8; a ratio on an edge (to 1e-9) counts as outside.
    out = _clay(pipe_outer_diameter_m=d, cover_height_m=h)
    assert out["status"] == "not established"
    assert "local_n_per_m" not in out


@pytest.mark.parametrize("d, h", [(0.3, 0.3 * 1.01), (0.3, 0.3 * 7.99)])
def test_ploughed_clay_just_inside_cover_range(d, h):
    assert _clay(pipe_outer_diameter_m=d, cover_height_m=h)["status"] == "established"


def test_ploughed_clay_parameters_outside_table_b8_warn():
    out = _clay(remoulded_shear_strength_n_per_m2=25000.0, submerged_unit_weight_n_per_m3=9000.0)
    assert out["status"] == "established"
    assert len(out["warnings"]) == 2


@pytest.mark.parametrize("name", ["pipe_outer_diameter_m", "cover_height_m",
                                  "submerged_unit_weight_n_per_m3",
                                  "remoulded_shear_strength_n_per_m2", "roughness"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, "1.0", 1 + 0j,
                                 -1.0, 2.0])
def test_ploughed_clay_refuses_bad_inputs(name, bad):
    import numpy as np
    if bad == 2.0 and name != "roughness":
        bad = np.bool_(True)
    if bad == -1.0 and name == "cover_height_m":
        bad = np.ma.masked
    with pytest.raises((TypeError, ValueError), match=rf"\b{name} must"):
        _clay(**{name: bad})


def test_ploughed_clay_accepts_numpy_integers():
    import numpy as np
    out = _clay(remoulded_shear_strength_n_per_m2=np.int32(5000), roughness=np.int64(0))
    assert out["governing"]["low"]["n_per_m"] == pytest.approx(_clay()["governing"]["low"]["n_per_m"])


def test_cover_screen_reports_ploughed_clay():
    layers = [{"name": "backfill", "material": "clay", "thickness_m": 2.25,
               "submerged_unit_weight_n_per_m3": 7000.0}]
    full = _screen(layers=layers, trench_depth_m=2.5, uplift_remoulded_shear_strength_n_per_m2=5000.0,
                   uplift_clay_roughness=0.0)
    out = full["uplift_shear_resistance"]
    assert [w for w in full["warnings"] if "clay" in w] == [
        "layer 'backfill' is clay: its liquefaction behaviour differs from sand and is not "
        "established in this screen; its uplift is the DNV-RP-F110 Table B-8 ploughed-clay value"]
    assert "uplift and liquefaction" in _screen(layers=layers)["warnings"][0]
    assert out["status"] == "established"
    assert out["layer"] == "backfill"
    # Stack top 0.2 + 2.25 m, crown 0.2 + 0.5 m: cover 1.75 m.
    assert out["governing"] == _clay(cover_height_m=0.2 + 2.25 - (0.2 + 0.5))["governing"]
    sand = _screen(uplift_remoulded_shear_strength_n_per_m2=5000.0, uplift_clay_roughness=0.0)
    assert sand["uplift_shear_resistance"]["status"] == "not established"


@pytest.mark.parametrize("kw, pattern", [
    (dict(uplift_remoulded_shear_strength_n_per_m2=float("nan"), uplift_clay_roughness=0.0),
     r"^uplift_remoulded_shear_strength_n_per_m2 must"),
    (dict(uplift_remoulded_shear_strength_n_per_m2=True, uplift_clay_roughness=0.0),
     r"^uplift_remoulded_shear_strength_n_per_m2 must"),
    (dict(uplift_remoulded_shear_strength_n_per_m2=5000.0, uplift_clay_roughness=None),
     r"^uplift_clay_roughness must"),
    (dict(uplift_remoulded_shear_strength_n_per_m2=5000.0, uplift_clay_roughness=-0.5),
     r"^uplift_clay_roughness must"),
    (dict(uplift_remoulded_shear_strength_n_per_m2=5000.0, uplift_clay_roughness=0.0,
          uplift_friction_angle_deg=35.0), r"\(clay\), not both"),
])
def test_cover_screen_refuses_bad_clay_inputs(kw, pattern):
    # Refused even when the layer is sand, so a bad input never passes silently.
    # The patterns do not match the unfixed code's "unexpected keyword" TypeError.
    with pytest.raises((TypeError, ValueError), match=pattern):
        _screen(**kw)
