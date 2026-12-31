"""Follow-up to #7332: slice convention, slice bound, pinned worked matrix, input domain.

Hand checks use API RP 2GEO (2011) Sec. 8.1.3 Eq. 17, 18 and 20 (clay alpha,
Nc = 9) and Sec. 8.1.4 Eq. 21 and 22 with Table 1 dense sand (beta 0.46,
f_lim 96 kPa, Nq 40, q_lim 10 MPa), as values and locators only. Profiles are
generic examples, not site data. The references below are computed here
independently of ``axial_capacity``: closed form for sand, adaptive quadrature
for clay.
"""
import math
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases

DIRECTORY = Path(__file__).resolve().parents[2] / "data/pile_axial_capacity"

SAND = {"name": "uniform-dense-sand", "status": "synthetic",
        "basis": "generic example, not a site", "submerged_unit_weight_kn_m3": 10.0,
        "type": "sand", "relative_density": "dense", "soil": "sand"}
CLAY = {"name": "nc-clay", "status": "synthetic", "basis": "generic example, not a site",
        "submerged_unit_weight_kn_m3": 6.0, "type": "clay",
        "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}


def _sand_shaft(diameter, length, gamma=10.0, beta=0.46, f_lim=96.0):
    """Exact Eq. 21 integral: f = min(beta gamma z, f_lim) over 0..L."""
    z_cap = f_lim / (beta * gamma)
    if length <= z_cap:
        return math.pi * diameter * beta * gamma * length**2 / 2.0
    return math.pi * diameter * (beta * gamma * z_cap**2 / 2.0 + f_lim * (length - z_cap))


def _clay_f(z):
    su, sigma = 5.0 + 1.5 * z, 6.0 * z
    psi = su / sigma
    return min(1.0, 0.5 * psi ** (-0.5) if psi <= 1.0 else 0.5 * psi ** (-0.25)) * su


def _clay_shaft(diameter, length):
    # psi = 1 at 5 + 1.5 z = 6 z, z = 10/9 m: the kink of the alpha law.
    value, _ = quad(_clay_f, 0.0, length, points=[10.0 / 9.0], limit=500,
                    epsabs=1e-12, epsrel=1e-13)
    return math.pi * diameter * value


def _tip(q, diameter, shaft, inner_ratio=0.95):
    """Sec. 8.1.2: lesser of plugged and unplugged (annulus + internal friction)."""
    plugged = q * math.pi * diameter**2 / 4.0
    return min(plugged, plugged * (1.0 - inner_ratio**2) + shaft * inner_ratio)


def _sand_case(slice_m, penetration=20.0):
    return expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[penetration],
                        soil_profiles=[SAND], tip_condition="plugged", slice_m=slice_m)[0]


# --- Point 1: the coarse-slice shaft overstatement --------------------------------


def test_slice_equal_to_penetration_is_refused():
    # On main this gave shaft 5780.530 kN, twice the Eq. 21 integral 2890.265 kN.
    with pytest.raises(ValueError, match="slice_m"):
        _sand_case(20.0)


def test_slice_bound_is_a_tenth_of_the_shortest_penetration():
    expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0, 40.0],
                 soil_profiles=[SAND], tip_condition="plugged", slice_m=2.0)
    with pytest.raises(ValueError, match="slice_m"):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0, 40.0],
                     soil_profiles=[SAND], tip_condition="plugged", slice_m=2.0000001)


def test_hand_built_case_with_a_coarse_slice_is_refused_at_evaluation():
    case = _sand_case(1.0)
    case["soil"]["slice_m"] = 20.0
    with pytest.raises(ValueError, match="slice_m"):
        evaluate_case(case, catalogue_directory=DIRECTORY)


@pytest.mark.parametrize("slice_m", [0.5, 1.0, 2.0])
def test_linear_sand_shaft_is_the_exact_integral(slice_m):
    # beta gamma' z is linear below the cap (4.6 x 20 = 92 < 96 kPa), so mid-depth
    # friction integrates it exactly: 0.46 x 10 x pi x 20^2 / 2 = 2890.265 kN.
    # Main gave 2897.491 kN at 1 m (+0.25 %): the last slice took the tip stress.
    result = evaluate_case(_sand_case(slice_m), catalogue_directory=DIRECTORY)
    assert result["skin_friction_kn"] == pytest.approx(0.46 * 10.0 * math.pi * 200.0, rel=1e-12)
    assert result["skin_friction_kn"] == pytest.approx(2890.265, abs=5e-4)
    # The tip still takes sigma'v(L) = 200 kPa: 40 x 200 x pi / 4 = 6283.185 kN.
    assert result["end_bearing_kn"] == pytest.approx(8000.0 * math.pi / 4.0, rel=1e-12)
    assert result["end_bearing_kn"] == pytest.approx(6283.185, abs=5e-4)


def test_coarsest_allowed_slice_error_at_the_friction_cap():
    # Worst case for the cap: one 2.087 m slice centred on z_cap = 96 / 4.6 m, L = 20.87 m
    # would put it in the last slice. Take L = 10 slices of h with the cap at the
    # middle of slice 10: L = z_cap + h/2 and h = L/10, so L = z_cap / 0.95.
    z_cap = 96.0 / 4.6
    length = z_cap / 0.95
    case = _sand_case(length / 10.0, penetration=length)
    result = evaluate_case(case, catalogue_directory=DIRECTORY)
    exact = _sand_shaft(1.0, length)
    assert result["skin_friction_kn"] == pytest.approx(exact, rel=1e-12)


def test_clay_tip_keeps_su_at_the_tip_and_shaft_follows_the_integral():
    case = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[10.0],
                        soil_profiles=[CLAY], tip_condition="closed", slice_m=0.1)[0]
    result = evaluate_case(case, catalogue_directory=DIRECTORY)
    # 9 x (5 + 1.5 x 10) x pi / 4 = 141.372 kN.
    assert result["end_bearing_kn"] == pytest.approx(9.0 * 20.0 * math.pi / 4.0, rel=1e-12)
    assert result["skin_friction_kn"] == pytest.approx(_clay_shaft(1.0, 10.0), rel=2e-4)


def test_layered_tip_is_in_the_bottom_stratum_and_slices_stay_mid_depth():
    profile = {"name": "clay-over-dense-sand", "status": "synthetic", "basis": "generic example",
               "type": "layered", "layers": [
                   {"type": "clay", "thickness_m": 8.0, "submerged_unit_weight_kn_m3": 6.0,
                    "su_top_kpa": 20.0, "su_gradient_kpa_per_m": 0.0},
                   {"type": "sand", "thickness_m": 22.0, "submerged_unit_weight_kn_m3": 9.0,
                    "relative_density": "dense", "soil": "sand"}]}
    case = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[profile], tip_condition="closed", slice_m=1.0)[0]
    result = evaluate_case(case, catalogue_directory=DIRECTORY)
    # Sand 8-20 m: sigma' = 48 + 9 (z - 8) is linear and below the cap (0.46 x 156 = 71.8),
    # so the sand shaft is exact: 0.46 x pi x 12 x (48 + 156) / 2 = 1769.4 kN.
    clay = math.fsum(min(1.0, 0.5 * (20.0 / (6.0 * 0.8 * (i + 0.5))) ** -0.5
                         if 20.0 <= 6.0 * 0.8 * (i + 0.5) else 0.5 * (20.0 / (6.0 * 0.8 * (i + 0.5))) ** -0.25)
                     * 20.0 * 0.8 for i in range(10)) * math.pi
    sand = 0.46 * math.pi * 12.0 * (48.0 + 156.0) / 2.0
    assert result["skin_friction_kn"] == pytest.approx(clay + sand, rel=1e-12)
    assert result["end_bearing_kn"] == pytest.approx(40.0 * 156.0 * math.pi / 4.0, rel=1e-12)


# --- Point 2: the worked matrix, evaluated and pinned ---------------------------

# (diameter m, penetration m, profile) -> (shaft kN, tip kN, tip basis), 1 m slices, t/D = 1/40.
WORKED_MATRIX = {
    (0.914, 30.0, "uniform-dense-sand"): (5393.2677, 5763.3199, "unplugged"),
    (0.914, 30.0, "nc-clay"): (2136.1667, 295.2533, "plugged"),
    (0.914, 60.0, "uniform-dense-sand"): (13662.9449, 6561.1848, "plugged"),
    (0.914, 60.0, "nc-clay"): (8162.1513, 560.9813, "plugged"),
    (0.914, 90.0, "uniform-dense-sand"): (21932.6221, 6561.1848, "plugged"),
    (0.914, 90.0, "nc-clay"): (18066.1638, 826.7093, "plugged"),
    (1.829, 30.0, "uniform-dense-sand"): (10792.4362, 12814.4769, "unplugged"),
    (1.829, 30.0, "nc-clay"): (4274.6706, 1182.3058, "plugged"),
    (1.829, 60.0, "uniform-dense-sand"): (27340.8383, 26273.4614, "plugged"),
    (1.829, 60.0, "nc-clay"): (16333.2328, 2246.3809, "plugged"),
    (1.829, 90.0, "uniform-dense-sand"): (43889.2404, 26273.4614, "plugged"),
    (1.829, 90.0, "nc-clay"): (36152.0936, 3310.4561, "plugged"),
}


def _worked_matrix():
    return expand_cases(water_depths_m=[100.0, 500.0, 1500.0], diameters_m=[0.914, 1.829],
                        penetrations_m=[30.0, 60.0, 90.0], soil_profiles=[SAND, CLAY],
                        wall_thickness_ratio=1 / 40.0)


def test_worked_matrix_is_evaluated_and_pinned():
    cases = _worked_matrix()
    assert len(cases) == 36
    for case in cases:
        key = (case["geometry"]["outer_diameter_m"], case["geometry"]["penetration_m"],
               case["soil"]["name"])
        shaft, tip, basis = WORKED_MATRIX[key]
        result = evaluate_case(case, catalogue_directory=DIRECTORY)
        assert result["skin_friction_kn"] == pytest.approx(shaft, abs=1e-4), case["case_id"]
        assert result["end_bearing_kn"] == pytest.approx(tip, abs=1e-4), case["case_id"]
        assert result["total_capacity_kn"] == pytest.approx(shaft + tip, abs=2e-4)
        assert result["tip_basis"] == basis


def test_worked_matrix_pins_agree_with_independent_integrals():
    for (diameter, length, name), (shaft, tip, _) in WORKED_MATRIX.items():
        if name == "uniform-dense-sand":
            exact = _sand_shaft(diameter, length)
            q = min(40.0 * 10.0 * length, 10000.0)
            assert shaft == pytest.approx(exact, abs=5e-5)
        else:
            exact = _clay_shaft(diameter, length)
            q = 9.0 * (5.0 + 1.5 * length)
            # The concave alpha law near the mudline (psi > 1 above z = 10/9 m) is
            # over-read by the top slices: 0.310 kN at D = 0.914 m for every L, 0.015 %
            # of the shortest shaft. The old tip-slice convention gave +0.115 %.
            assert 0.0 < shaft - exact < 0.34 * diameter
            assert shaft == pytest.approx(exact, rel=1.5e-4)
        assert tip == pytest.approx(_tip(q, diameter, shaft), abs=1e-4)


def test_review_spot_values():
    # Dense sand reaches the cap at 96 / 4.6 m. The unplugged tip governs.
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[0.914], penetrations_m=[30.0],
                           soil_profiles=[CLAY], wall_thickness_ratio=1 / 40.0)
    result = evaluate_case(case, catalogue_directory=DIRECTORY)
    assert _clay_shaft(0.914, 30.0) == pytest.approx(2135.9, abs=0.05)
    assert result["skin_friction_kn"] == pytest.approx(2136.167, abs=5e-4)  # main: 2138.323
    assert result["end_bearing_kn"] == pytest.approx(295.3, abs=0.05)
    shaft = _sand_shaft(0.914, 30.0)
    assert shaft == pytest.approx(5393.3, abs=0.05)
    assert _tip(10000, 0.914, shaft) == pytest.approx(5763.3, abs=0.05)


# --- Input domain ----------------------------------------------------------------

BAD_SCALARS = [True, np.bool_(True), None, float("nan"), float("inf"), 0.0, -1.0,
               np.timedelta64(1, "s"), timedelta(seconds=1), datetime(2026, 1, 1), 1 + 0j,
               "1.0", np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS)
@pytest.mark.parametrize("name", ["water_depths_m", "diameters_m", "penetrations_m"])
def test_range_entries_are_refused(name, bad):
    kwargs = dict(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                  soil_profiles=[SAND], tip_condition="plugged")
    kwargs[name] = [bad]
    with pytest.raises((ValueError, TypeError)):
        expand_cases(**kwargs)


@pytest.mark.parametrize("bad", [None, 20.0, "20", [], [[20.0]],
                                 np.ma.array([20.0, 30.0], mask=[False, True])])
def test_malformed_ranges_are_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=bad,
                     soil_profiles=[SAND], tip_condition="plugged")


def test_numpy_integer_ranges_are_accepted():
    a = expand_cases(water_depths_m=np.array([100]), diameters_m=[1.0],
                     penetrations_m=np.array([20], dtype=np.int64), soil_profiles=[SAND],
                     tip_condition="plugged")
    b = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[SAND], tip_condition="plugged")
    assert evaluate_case(a[0]) == evaluate_case(b[0])
    assert type(a[0]["geometry"]["penetration_m"]) is float


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_slice_and_wall_ratio_scalars_are_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        _sand_case(bad)
    with pytest.raises((ValueError, TypeError)):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[SAND], wall_thickness_ratio=bad)


@pytest.mark.parametrize("ratio", [0.5, 0.6])
def test_wall_ratio_at_or_above_half_is_refused(ratio):
    with pytest.raises(ValueError):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[SAND], wall_thickness_ratio=ratio)


@pytest.mark.parametrize("bad", BAD_SCALARS)
@pytest.mark.parametrize("key", ["submerged_unit_weight_kn_m3", "su_mudline_kpa"])
def test_profile_scalars_are_refused(key, bad):
    if key == "su_mudline_kpa" and isinstance(bad, float) and bad == 0.0:
        return  # Su = 0 at the mudline is in the domain (non-negative)
    profile = {**CLAY, key: bad}
    with pytest.raises((ValueError, TypeError)):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[profile], tip_condition="closed")


@pytest.mark.parametrize("bad", [None, 1.0, float("nan"), "", "loose"])
def test_bad_relative_density_is_refused(bad):
    profile = {**SAND, "relative_density": bad}
    with pytest.raises((ValueError, TypeError)):
        evaluate_case(_with_profile(profile), catalogue_directory=DIRECTORY)


def _with_profile(profile):
    return expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[profile], tip_condition="plugged")[0]


@pytest.mark.parametrize("bad", ["bogus", "", None, 1])
def test_unknown_tip_condition_is_refused_at_expansion(bad):
    if bad is None:
        bad_kwargs = {}  # neither basis given
    else:
        bad_kwargs = {"tip_condition": bad}
    with pytest.raises(ValueError):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[SAND], **bad_kwargs)


def test_duplicate_case_ids_are_refused():
    with pytest.raises(ValueError, match="case_id"):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0000001, 1.0000002],
                     penetrations_m=[20.0], soil_profiles=[SAND], tip_condition="plugged")
    with pytest.raises(ValueError, match="case_id"):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[SAND, {**SAND}], tip_condition="plugged")


def test_cpt_column_with_nan_or_missing_is_refused():
    base = {"name": "cpt", "status": "synthetic", "basis": "generic example", "type": "cpt",
            "depth_m": [0.0, 10.0, 20.0, 30.0], "qc_kpa": [1000.0, 5000.0, 10000.0, 15000.0],
            "submerged_unit_weight_kn_m3": 10.0}
    for bad in ({**base, "qc_kpa": [1000.0, float("nan"), 10000.0, 15000.0]},
                {**base, "qc_kpa": [1000.0, True, 10000.0, 15000.0]},
                {key: value for key, value in base.items() if key != "qc_kpa"}):
        with pytest.raises(ValueError):
            expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                         soil_profiles=[bad], tip_condition="closed")


def _clay_layer(thickness, su):
    return {"type": "clay", "thickness_m": thickness, "submerged_unit_weight_kn_m3": 6.0,
            "su_top_kpa": su, "su_gradient_kpa_per_m": 0.0}


@pytest.mark.parametrize("penetration", [7.2, 7.20001])
def test_tip_at_decimal_interface_or_just_inside_sand(penetration):
    profile = {"name": "split", "status": "synthetic", "basis": "assumed", "type": "layered",
               "layers": [_clay_layer(3.1, 10), _clay_layer(4.1, 10), {**SAND, "thickness_m": 5}]}
    case, = expand_cases(water_depths_m=[100], diameters_m=[1], penetrations_m=[penetration],
                         soil_profiles=[profile], tip_condition="closed", slice_m=0.1)
    # Eq. 20 on the interface, Eq. 22 after entering the sand.
    q = 9 * 10 if penetration == 7.2 else 40 * (6 * 7.2 + 10 * (penetration - 7.2))
    assert evaluate_case(case)["end_bearing_kn"] == pytest.approx(q * math.pi / 4)


def test_thin_clay_crust_agrees_with_integrated_alpha_law():
    profile = {"name": "crust", "status": "synthetic", "basis": "assumed", "type": "layered",
               "layers": [_clay_layer(2, 500), _clay_layer(18, 10)]}
    case, = expand_cases(water_depths_m=[100], diameters_m=[1], penetrations_m=[20],
                         soil_profiles=[profile], tip_condition="closed", slice_m=2)
    # Eq. 17 and 18: integrate z**0.25 to 2 m, then sqrt(z) until alpha reaches 1.
    cap = 40 / 6
    crust = 500 * (12 / 500)**0.25 / 1.25
    lower = math.sqrt(60) * (cap**1.5 - 2**1.5) / 3 + 10 * (20 - cap)
    expected = math.pi * (crust + lower + 9 * 10 / 4)
    assert evaluate_case(case)["total_capacity_kn"] == pytest.approx(expected, rel=0.01)


def test_layered_sand_crosses_friction_cap():
    clay = {"type": "clay", "submerged_unit_weight_kn_m3": 6.0}
    profile = {"name": "sand-lens", "type": "layered", "status": "synthetic",
               "basis": "hand check", "layers": [
                   dict(clay, thickness_m=30, su_top_kpa=0, su_gradient_kpa_per_m=1),
                   {"type": "sand", "thickness_m": 6, "relative_density": "dense",
                    "submerged_unit_weight_kn_m3": 10.0},
                   dict(clay, thickness_m=24, su_top_kpa=20, su_gradient_kpa_per_m=0)]}
    case = expand_cases(water_depths_m=[100], diameters_m=[1], penetrations_m=[60],
                        soil_profiles=[profile], tip_condition="closed", slice_m=6)[0]
    # alpha = 1 in both clays. Table 1 sand starts at 0.46 * 180 = 82.8 kPa.
    sand = 6 * 96 - (96 - 82.8)**2 / (2 * 4.6)
    expected = math.pi * (30**2 / 2 + sand + 24 * 20 + 9 * 20 / 4)
    assert evaluate_case(case)["total_capacity_kn"] == pytest.approx(expected, rel=1e-12)
