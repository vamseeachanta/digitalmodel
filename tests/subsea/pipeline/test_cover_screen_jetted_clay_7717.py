"""Jetted clay backfill in the buried pipe cover screen (#7717).

The screen hands one clay layer, from below the springline to the top of the
cover, to the assumed DNV-RP-F110 (October 2007) Table B-8 jetting model
(TO CONFIRM against a second public source). The comparator
is the hand expansion of Eq. (B.23), (B.31) to (B.33) and Table B-8 (jetting):
Rlocal = eta Nc (su/s'v) g Hcons D, Rglobal = g Hcons (D + (su/s'v) Hcons),
R = min, eta in [0.55, 0.80], su/s'v in [0.22, 0.26]. Inputs are synthetic.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline import cover_screen as cs

CLAY = [{"name": "jetted clay", "material": "clay", "thickness_m": 1.5,
         "submerged_unit_weight_n_per_m3": 6000.0}]
CASE = {
    "pipe_outer_diameter_m": 0.5,
    "pipe_submerged_weight_n_per_m": 2368.403,
    "pipe_specific_gravity": 2.2,
    "trench_depth_m": 2.0,
    "trench_bottom_width_m": 1.0,
    "trench_side_slope_h_per_v": 1.5,
    "bedding_thickness_m": 0.2,
    "layers": CLAY,
}
JET = {"roughness": 0.0, "trench_width_m": 1.5, "fluidised_height_m": 1.5,
       "consolidation_coefficient_m2_per_year": 0.75, "time_years": 1.0,
       "wall_friction_angle_deg": 25.0}


def screen(**overrides):
    return cs.buried_pipe_cover_screen(**{**CASE, **overrides})


def test_jetted_clay_layer_matches_hand_expansion():
    res = screen(uplift_jetted_clay=JET)
    up = res["uplift_shear_resistance"]
    # Bedding 0.2 m, D 0.5 m: crown at 0.7 m, cover top at 1.7 m, so H = 1.0 m.
    d, h, g, b, ht, cv, phi = 0.5, 1.0, 6000.0, 1.5, 1.5, 0.75, math.radians(25.0)
    h_prime = min(math.sqrt(2.0 * cv * 1.0), ht)                      # Eq. (B.31)
    hcons = (1.0 - (1.0 - math.sin(phi)) * math.tan(phi) * (ht - d / 2) / b) * h_prime  # (B.33)
    nc = 2.0 * math.pi * (1.0 + math.atan((h + d / 2) / d) / 3.0)      # Eq. (B.23), r = 0
    low = min(0.55 * nc * 0.22 * g * hcons * d, g * hcons * (d + 0.22 * hcons))
    high = min(0.80 * nc * 0.26 * g * hcons * d, g * hcons * (d + 0.26 * hcons))
    assert res["cover_over_crown_m"] == pytest.approx(1.0, abs=1e-12)
    assert up["status"] == "established"
    assert up["model"] == "jetted clay"
    assert up["layer"] == "jetted clay"
    assert up["consolidation_stress_height_m"] == pytest.approx(0.949955, abs=1e-6)
    assert up["governing"]["low"]["n_per_m"] == pytest.approx(low, rel=1e-12)
    assert up["governing"]["high"]["n_per_m"] == pytest.approx(high, rel=1e-12)
    assert "jetting" in up["basis"]
    assert "TO CONFIRM" in up["basis"]
    assert any("Table B-8 jetted-clay value" in w for w in res["warnings"])


def test_jetted_clay_keeps_the_zero_shear_download():
    plain = screen(required_download_n_per_m=2000.0)
    jetted = screen(required_download_n_per_m=2000.0, uplift_jetted_clay=JET)
    assert jetted["download"] == plain["download"]


@pytest.mark.parametrize("base,status", [(0.249, "established"), (0.250, "not established"),
                                         (0.251, "not established")])
def test_jetted_clay_must_start_below_springline(base, status):
    layers = [dict(material="sand", thickness_m=base, submerged_unit_weight_n_per_m3=9000),
              dict(CLAY[0], thickness_m=1.5 - base)]
    up = screen(layers=layers, uplift_jetted_clay=dict(JET, fluidised_height_m=1.25))
    assert up["uplift_shear_resistance"]["status"] == status


def test_split_sand_below_clay_still_ends_at_springline():
    # 0.2 + 0.15 + 0.10 rounds just below the springline at 0.45 m.
    layers = [dict(material="sand", thickness_m=t, submerged_unit_weight_n_per_m3=9000)
              for t in (0.15, 0.10)]
    layers.append(dict(CLAY[0], thickness_m=1.25))
    result = screen(layers=layers, uplift_jetted_clay=dict(JET, fluidised_height_m=1.25))
    assert result["uplift_shear_resistance"]["status"] == "not established"


def test_jetted_clay_on_a_sand_layer_is_not_established():
    sand = [dict(CLAY[0], material="sand", name="sand")]
    up = screen(layers=sand, uplift_jetted_clay=JET)["uplift_shear_resistance"]
    assert up["status"] == "not established"
    assert "jetting" in up["reason"]


def test_jetted_clay_with_a_berm_is_not_established():
    tall = [dict(CLAY[0], thickness_m=2.3)]
    up = screen(layers=tall, berm_crest_width_m=2.0, berm_side_slope_h_per_v=2.0,
                uplift_jetted_clay=JET)["uplift_shear_resistance"]
    assert up["status"] == "not established"


@pytest.mark.parametrize("other", [{"uplift_friction_angle_deg": 30.0},
                                   {"uplift_remoulded_shear_strength_n_per_m2": 5000.0,
                                    "uplift_clay_roughness": 0.5}])
def test_jetted_clay_with_another_uplift_model_is_refused(other):
    with pytest.raises(ValueError, match="uplift_jetted_clay"):
        screen(uplift_jetted_clay=JET, **other)


@pytest.mark.parametrize("bad", [{**JET, "pipe_outer_diameter_m": 0.5},
                                 {k: v for k, v in JET.items() if k != "time_years"},
                                 "not a mapping"])
def test_jetted_clay_inputs_must_be_the_named_keys(bad):
    with pytest.raises(ValueError, match="uplift_jetted_clay"):
        screen(uplift_jetted_clay=bad)


def test_jetted_clay_k_gamma_is_passed_through():
    one = screen(uplift_jetted_clay={**JET, "k_gamma": 1.0})["uplift_shear_resistance"]
    assert one["consolidated_height_m"] == pytest.approx(math.sqrt(0.75), rel=1e-12)


@pytest.mark.parametrize("material", ["clay", "sand"])
def test_jetted_clay_rejects_null_wall_value_even_without_a_wall_check(material):
    with pytest.raises((TypeError, ValueError), match="wall_shear_strength_pa"):
        screen(layers=[dict(CLAY[0], material=material)],
               uplift_jetted_clay=dict(JET, wall_shear_strength_pa=None))


def test_jetted_clay_wall_condition_is_passed_through():
    wall = {"wall_shear_strength_pa": 10e3, "wall_adhesion_factor": 0.5,
            "wall_vertical_effective_stress_pa": 7.5e3}
    met = screen(uplift_jetted_clay={**JET, **wall})["uplift_shear_resistance"]
    assert met["status"] == "established"
    assert met["hcons_condition"]["satisfied"] is True
    failed = screen(uplift_jetted_clay={**JET, **wall, "wall_shear_strength_pa": 3e3})
    up = failed["uplift_shear_resistance"]
    assert up["status"] == "not established"
    assert up["hcons_condition"]["satisfied"] is False
    near = dict(JET, wall_shear_strength_pa=3000.0, wall_adhesion_factor=0.5,
                wall_vertical_effective_stress_pa=5571.288746440574)
    assert screen(uplift_jetted_clay=near)["uplift_shear_resistance"]["status"] == "not established"
