"""Buried pipe cover screen, first slice (issue 7717).

Comparators are closed-form geometry and Archimedes, worked by hand below:
- trapezoid trench area between heights a and b above the trench bottom,
  w (b - a) + s (b^2 - a^2), with w the bottom width and s the side slope (H:V);
- the soil in a vertical block of pipe width D above the springline,
  gamma' H D + gamma' D^2 (1/2 - pi/8) for one layer, H the cover over the crown;
- specific gravity of saturated soil, (gamma' + rho_w g) / (rho_w g).
"""

import inspect
import math

import pytest

from digitalmodel.subsea.pipeline import cover_screen as cs

G = 9.80665
RHO_W = 1025.0
LAYERS = [
    {"name": "sand backfill", "material": "sand", "thickness_m": 0.8,
     "submerged_unit_weight_n_per_m3": 9000.0},
    {"name": "rock cover", "material": "rock", "thickness_m": 1.0,
     "submerged_unit_weight_n_per_m3": 11000.0},
]
CASE = {
    "pipe_outer_diameter_m": 0.5,
    "pipe_submerged_weight_n_per_m": 1500.0,
    "pipe_specific_gravity": 2.2,
    "trench_depth_m": 2.0,
    "trench_bottom_width_m": 1.0,
    "trench_side_slope_h_per_v": 1.5,
    "bedding_thickness_m": 0.2,
    "layers": LAYERS,
}


def screen(**overrides):
    return cs.buried_pipe_cover_screen(**{**CASE, **overrides})


def test_overburden_of_vertical_block_matches_closed_form():
    # Sand from the springline to 0.3 m over the crown, then 1.0 m of rock.
    expected = (
        9000.0 * 0.3 * 0.5 + 9000.0 * 0.5**2 * (0.5 - math.pi / 8)
        + 11000.0 * 1.0 * 0.5
    )
    result = screen()
    assert expected == pytest.approx(7091.427, abs=1e-3)
    assert result["cover_over_crown_m"] == pytest.approx(1.3, abs=1e-12)
    assert result["overburden_block_n_per_m"] == pytest.approx(expected, rel=1e-12)


def test_quantities_per_km_from_trapezoid_trench():
    q = screen()["quantities_per_km_m3"]
    pipe = math.pi * 0.25**2
    assert q["trench"] == pytest.approx(1000 * (1.0 * 2.0 + 1.5 * 4.0), rel=1e-12)
    assert q["bedding"] == pytest.approx(1000 * (0.2 + 1.5 * 0.04), rel=1e-12)
    assert q["sand backfill"] == pytest.approx(
        1000 * (0.8 + 1.5 * (1.0 - 0.04) - pipe), rel=1e-12
    )
    assert q["rock cover"] == pytest.approx(1000 * (1.0 + 1.5 * 3.0), rel=1e-12)
    assert q["open trench"] == pytest.approx(0.0, abs=1e-9)
    assert q["pipe"] + q["bedding"] + q["sand backfill"] + q["rock cover"] == (
        pytest.approx(q["trench"], rel=1e-12)
    )


def test_pipe_split_across_layers_conserves_area():
    layers = [dict(LAYERS[0], thickness_m=0.45), dict(LAYERS[1], thickness_m=1.35)]
    q = screen(layers=layers)["quantities_per_km_m3"]
    pipe = math.pi * 0.25**2
    # Layer boundary at 0.65 m: 0.2 m above the pipe centre (0.45 m).
    seg = (0.2 * math.sqrt(0.25**2 - 0.2**2) + 0.25**2 * math.asin(0.2 / 0.25))
    upper_cap = pipe / 2 - seg
    assert q["rock cover"] == pytest.approx(
        1000 * (1.35 + 1.5 * (4.0 - 0.65**2) - upper_cap), rel=1e-12
    )
    assert sum(v for k, v in q.items() if k not in ("trench", "open trench")) == (
        pytest.approx(q["trench"], rel=1e-12)
    )


def test_liquefied_backfill_flotation_check():
    sg_soil = (9000.0 + RHO_W * G) / (RHO_W * G)
    result = screen(flotation_safety_factor=1.1)
    flot = result["liquefied_backfill"]
    assert flot["soil_specific_gravity"] == pytest.approx(sg_soil, rel=1e-12)
    assert flot["ratio"] == pytest.approx(2.2 / sg_soil, rel=1e-12)
    assert flot["status"] == "pass"
    light = screen(pipe_specific_gravity=1.5, flotation_safety_factor=1.1)
    assert light["liquefied_backfill"]["status"] == "fail"
    assert screen()["liquefied_backfill"]["status"] == "not established"


def test_sinking_is_reported_not_excluded_for_heavy_pipe():
    sink = screen()["sinking"]
    assert sink["status"] == "not established"
    assert "bearing" in sink["reason"]


def test_download_margin_against_required_value():
    result = screen(required_download_n_per_m=8000.0)
    d = result["download"]
    available = 1500.0 + result["overburden_block_n_per_m"]
    assert d["available_n_per_m"] == pytest.approx(available, rel=1e-12)
    assert d["margin_n_per_m"] == pytest.approx(available - 8000.0, rel=1e-12)
    assert d["status"] == "pass"
    assert screen(required_download_n_per_m=9000.0)["download"]["status"] == "fail"


def test_uplift_shear_term_not_established_for_mixed_cover():
    # Sand then rock above the springline: one uplift factor cannot represent both.
    gap = screen()["uplift_shear_resistance"]
    assert gap["status"] == "not established"
    assert "F110" in gap["basis"]


SAND_ONLY = [{"name": "sand backfill", "material": "sand", "thickness_m": 1.8,
              "submerged_unit_weight_n_per_m3": 9000.0}]


def test_uplift_shear_term_matches_vertical_slip_closed_form():
    # Vertical slip model as reported from DNV-RP-F110 by Thusyanthan et al. (2010),
    # Eq. (2), and Wang et al. (2010), Equation 2, with the exact wedge term:
    # R = gamma' H D [1 + (1/2 - pi/8) D/H + f (D/H) (H/D + 1/2)^2].
    # D = 0.5 m, crown at 0.7 m, cover top at 2.0 m: H = 1.3 m, H/D = 2.6.
    # By hand: 5850 + 241.427 + 0.4 * 9000 * 1.55^2 = 14740.427 N/m.
    gam, h, d = 9000.0, 1.3, 0.5
    up = screen(layers=SAND_ONLY)["uplift_shear_resistance"]
    assert up["status"] == "screened"
    assert up["cover_ratio_h_over_d"] == pytest.approx(2.6, rel=1e-12)
    assert up["shear_integral_n_per_m"] == pytest.approx(gam * 1.55**2, rel=1e-12)
    cases = {c["backfill"]: c for c in up["cases"]}
    assert set(cases) == {"loose sand", "medium or dense sand"}
    loose, dense = cases["loose sand"], cases["medium or dense sand"]
    assert (loose["uplift_factor_min"], loose["uplift_factor_max"]) == (0.1, 0.3)
    assert loose["h_over_d_range"] == (3.5, 7.5) and loose["within_h_over_d_range"] is False
    assert (dense["uplift_factor_min"], dense["uplift_factor_max"]) == (0.4, 0.6)
    assert dense["within_h_over_d_range"] is True

    def r(f):
        return gam * h * d * (1 + (0.5 - math.pi / 8) * d / h + f * (d / h) * (h / d + 0.5) ** 2)

    assert r(0.4) == pytest.approx(14740.427, abs=1e-3)
    assert dense["resistance_min_n_per_m"] == pytest.approx(r(0.4), rel=1e-12)
    assert dense["resistance_max_n_per_m"] == pytest.approx(r(0.6), rel=1e-12)
    assert loose["resistance_min_n_per_m"] == pytest.approx(r(0.1), rel=1e-12)
    assert up["spread_max_over_min"] == pytest.approx(r(0.6) / r(0.1), rel=1e-12)


def test_uplift_shear_integral_through_two_sand_layers():
    # Lower sand 9000 N/m^3 to 1.0 m over the crown (0.75 m above the springline),
    # upper sand 10000 N/m^3, 0.8 m thick. Vertical effective stress is linear in
    # each layer: 2 * integral of sigma_v' from the cover top to the springline.
    layers = [
        {"name": "lower sand", "material": "sand", "thickness_m": 1.0,
         "submerged_unit_weight_n_per_m3": 9000.0},
        {"name": "upper sand", "material": "sand", "thickness_m": 0.8,
         "submerged_unit_weight_n_per_m3": 10000.0},
    ]
    s_int = 10000.0 * 0.8 * 0.8 / 2 + (10000.0 * 0.8 + 9000.0 * 0.75 / 2) * 0.75
    up = screen(layers=layers)["uplift_shear_resistance"]
    assert up["shear_integral_n_per_m"] == pytest.approx(2 * s_int, rel=1e-12)


def test_uplift_shear_term_for_rock_cover():
    rock = [{"name": "rock", "material": "rock", "thickness_m": 1.8,
             "submerged_unit_weight_n_per_m3": 11000.0}]
    up = screen(layers=rock)["uplift_shear_resistance"]
    (case,) = up["cases"]
    assert case["backfill"] == "rock"
    assert (case["uplift_factor_min"], case["uplift_factor_max"]) == (0.5, 0.8)
    assert case["resistance_max_n_per_m"] == pytest.approx(
        up["overburden_block_n_per_m"] + 0.8 * 11000.0 * 1.55**2, rel=1e-12)


@pytest.mark.parametrize("material", ["clay", "silt", "gravel"])
def test_uplift_shear_term_not_established_without_two_public_sources(material):
    layers = [{**SAND_ONLY[0], "material": material}]
    up = screen(layers=layers)["uplift_shear_resistance"]
    assert up["status"] == "not established"
    assert material in up["reason"]


def test_warnings_for_thin_cover_and_fine_backfill():
    thin = screen(layers=[dict(LAYERS[0], thickness_m=0.8)])  # 0.3 m < D
    assert any("thinner than the pipe diameter" in w for w in thin["warnings"])
    clay = screen(layers=[dict(LAYERS[0], material="clay"), LAYERS[1]])
    assert any("clay" in w for w in clay["warnings"])
    assert not screen()["warnings"]


@pytest.mark.parametrize(
    "overrides",
    [
        {"layers": [dict(LAYERS[0], thickness_m=0.2)]},  # crown above the stack
        {"layers": LAYERS + [dict(LAYERS[1], thickness_m=0.5)]},  # above seabed
        {"pipe_outer_diameter_m": -0.5},
        {"trench_side_slope_h_per_v": float("nan")},
        {"layers": [dict(LAYERS[0], material="peat")]},
    ],
)
def test_invalid_inputs_are_refused(overrides):
    with pytest.raises(ValueError):
        screen(**overrides)


def test_signature_is_keyword_only_for_the_tool():
    params = inspect.signature(cs.buried_pipe_cover_screen).parameters
    assert all(p.kind is inspect.Parameter.KEYWORD_ONLY for p in params.values())


# Berm above the seabed. A symmetric trapezoid of crest width c and side slope
# s (H:V), height Hb, centred over the pipe. The horizontal slice between
# heights h1 and h2 above the seabed has area c (h2 - h1) + s [2 Hb (h2 - h1)
# - (h2^2 - h1^2)]; for the whole berm it is (c + c + 2 s Hb) / 2 x Hb.
BERM = {"berm_crest_width_m": 2.0, "berm_side_slope_h_per_v": 2.0}
BERM_LAYERS = [LAYERS[0], dict(LAYERS[1], thickness_m=1.5)]  # rock 1.0 to 2.5 m


def test_berm_quantities_and_overburden_match_closed_form():
    result = screen(layers=BERM_LAYERS, **BERM)
    q = result["quantities_per_km_m3"]
    berm_area = (2.0 + (2.0 + 2 * 2.0 * 0.5)) / 2 * 0.5
    assert berm_area == pytest.approx(1.5, abs=1e-12)
    # In the trench the rock fills 1.0 m to 2.0 m: 1.0 x 1.0 + 1.5 x (4 - 1).
    assert q["rock cover"] == pytest.approx(1000 * (5.5 + berm_area), rel=1e-12)
    assert q["open trench"] == pytest.approx(0.0, abs=1e-9)
    assert result["berm"]["height_m"] == pytest.approx(0.5, abs=1e-12)
    assert result["berm"]["area_per_km_m3"] == pytest.approx(1000 * berm_area, rel=1e-12)
    assert result["cover_over_crown_m"] == pytest.approx(1.8, abs=1e-12)
    flush = screen()["overburden_block_n_per_m"]
    assert result["overburden_block_n_per_m"] == pytest.approx(
        flush + 11000.0 * 0.5 * 0.5, rel=1e-12
    )


def test_berm_split_between_two_layers_above_seabed():
    layers = LAYERS + [
        {"name": "armour", "material": "rock", "thickness_m": 0.3,
         "submerged_unit_weight_n_per_m3": 12000.0},
        {"name": "top", "material": "rock", "thickness_m": 0.2,
         "submerged_unit_weight_n_per_m3": 11500.0},
    ]
    q = screen(layers=layers, **BERM)["quantities_per_km_m3"]
    lower = 2.0 * 0.3 + 2.0 * (2 * 0.5 * 0.3 - 0.3**2)
    upper = 2.0 * 0.2 + 2.0 * (2 * 0.5 * 0.2 - (0.5**2 - 0.3**2))
    assert q["armour"] == pytest.approx(1000 * lower, rel=1e-12)
    assert q["top"] == pytest.approx(1000 * upper, rel=1e-12)
    assert q["armour"] + q["top"] == pytest.approx(1000 * 1.5, rel=1e-12)


def test_flush_cover_reports_no_berm():
    assert screen()["berm"] == {"status": "none", "height_m": 0.0}
    assert screen(**BERM)["berm"]["height_m"] == 0.0


@pytest.mark.parametrize(
    "overrides",
    [
        {"layers": BERM_LAYERS, "berm_crest_width_m": 0.4,
         "berm_side_slope_h_per_v": 2.0},  # crest narrower than the pipe
        {"layers": BERM_LAYERS, "berm_crest_width_m": 2.0},  # slope missing
        {"layers": BERM_LAYERS, "berm_crest_width_m": 2.0,
         "berm_side_slope_h_per_v": -1.0},
    ],
)
def test_invalid_berm_inputs_are_refused(overrides):
    with pytest.raises(ValueError):
        screen(**overrides)


# Required download in the same form as upheaval_buckling.py's
# pipeline.required_download: {value, unit}, unit N/m or lbf/in. The comparator
# is the exact conversion 1 lbf/in = 4.4482216152605 N / 0.0254 m.
LBF_PER_IN = 4.4482216152605 / 0.0254


def test_required_download_with_unit_matches_n_per_m_value():
    result = screen(required_download={"value": 40.0, "unit": "lbf/in"})
    d = result["download"]
    assert d["required_n_per_m"] == pytest.approx(40.0 * LBF_PER_IN, rel=1e-12)
    assert d["required_input"] == {"value": 40.0, "unit": "lbf/in"}
    same = screen(required_download_n_per_m=40.0 * LBF_PER_IN)["download"]
    assert d["margin_n_per_m"] == pytest.approx(same["margin_n_per_m"], rel=1e-12)
    assert d["status"] == same["status"]


def test_required_download_is_read_as_upheaval_buckling_reads_it():
    from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling

    for demand in ({"value": 8000.0, "unit": "N/m"}, {"value": 40.0, "unit": "lbf/in"}):
        upheaval = UpheavalBuckling().get_required_download({"required_download": demand})
        cover = screen(required_download=demand)["download"]["required_n_per_m"]
        assert cover == upheaval


@pytest.mark.parametrize(
    "overrides",
    [
        {"required_download": {"value": 40.0, "unit": "kN/m"}},
        {"required_download": {"value": 0.0, "unit": "N/m"}},
        {"required_download": {"value": 40.0}},
        {"required_download": 8000.0},
        {"required_download": {"value": 8000.0, "unit": "N/m"},
         "required_download_n_per_m": 8000.0},
    ],
)
def test_invalid_required_download_is_refused(overrides):
    with pytest.raises(ValueError, match="required_download"):
        screen(**overrides)


# DNV-RP-F109 (October 2010), free DNV edition read 25 Dec 2026; values and clause
# numbers only. Sec. 3.2, Eq. (3.1): gamma_W b / (w_s + b) = gamma_W / s_g <= 1.00,
# gamma_W = 1.1 when a low probability of negative buoyancy is not documented.
# Sec. 3.3: a pipe lighter than the soil needs no further sinking analysis; in soil
# that is or may be liquefied the pipe should not be lighter than the soil.
F109 = "DNV-RP-F109 (October 2010)"


def test_f109_flotation_in_water_eq_3_1():
    water = screen()["vertical_stability_in_water"]
    assert water["safety_factor"] == 1.1
    assert water["utilisation"] == pytest.approx(1.1 / 2.2, rel=1e-12)
    assert water["status"] == "pass"
    assert water["basis"] == f"{F109} Sec. 3.2, Eq. (3.1)"
    light = screen(pipe_specific_gravity=1.05)["vertical_stability_in_water"]
    assert light["utilisation"] == pytest.approx(1.1 / 1.05, rel=1e-12)
    assert light["status"] == "fail"


def test_f109_sinking_light_pipe_needs_no_further_analysis():
    sg_soil = (9000.0 + RHO_W * G) / (RHO_W * G)  # 1.8954
    sink = screen(pipe_specific_gravity=1.5)["sinking"]
    assert sink["status"] == "pass"
    assert sink["soil_specific_gravity"] == pytest.approx(sg_soil, rel=1e-12)
    assert sink["basis"] == f"{F109} Sec. 3.3"
    heavy = screen()["sinking"]  # 2.2 > 1.8954: depth of sinking not established
    assert heavy["status"] == "not established"
    assert heavy["basis"] == f"{F109} Sec. 3.3"


def test_f109_liquefied_backfill_minimum_ratio():
    flot = screen()["liquefied_backfill"]
    assert flot["f109_minimum_ratio"] == 1.0
    assert flot["f109_status"] == "pass"
    assert flot["basis"] == f"{F109} Sec. 3.3"
    assert screen(pipe_specific_gravity=1.5)["liquefied_backfill"]["f109_status"] == "fail"
