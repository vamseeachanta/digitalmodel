"""Layered soil profiles in the pile axial case generator (#7316).

Hand checks use API RP 2GEO (2011) Sec. 8.1.3 Eq. 17 and 18 (clay alpha),
Sec. 8.1.4 Eq. 21 and 22 with Table 1 dense sand (beta 0.46, f_lim 96 kPa,
Nq 40, q_lim 10 MPa), as values and locators only. Profiles are generic
examples, not site data.
"""
import math
from pathlib import Path

import pytest

from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases

DIRECTORY = Path(__file__).resolve().parents[2] / "data/pile_axial_capacity"

CLAY_OVER_SAND = {
    "name": "clay-over-dense-sand", "status": "synthetic", "basis": "generic example, not a site",
    "type": "layered",
    "layers": [
        {"type": "clay", "thickness_m": 8.0, "submerged_unit_weight_kn_m3": 6.0,
         "su_top_kpa": 20.0, "su_gradient_kpa_per_m": 0.0},
        {"type": "sand", "thickness_m": 22.0, "submerged_unit_weight_kn_m3": 9.0,
         "relative_density": "dense", "soil": "sand"},
    ],
}


def _alpha(su, sigma):
    psi = su / sigma
    return min(1.0, 0.5 * psi ** (-0.5) if psi <= 1.0 else 0.5 * psi ** (-0.25))


def _case(profile, penetration=20.0, tip="closed"):
    return expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[penetration],
                        soil_profiles=[profile], tip_condition=tip, slice_m=1.0)[0]


def test_clay_over_sand_hand_check():
    result = evaluate_case(_case(CLAY_OVER_SAND), catalogue_directory=DIRECTORY)
    # Clay 0-8 m: sigma' = 6 z at slice mid-depths; f = alpha su.
    clay = math.fsum(_alpha(20.0, 6.0 * 0.8 * (i + 0.5)) * 20.0 * 0.8 for i in range(10))
    # Sand 8-20 m: sigma' = 48 + 9 (z - 8) at every slice mid-depth (#7332 read);
    # the tip takes 156 kPa.
    sigmas = [48.0 + 9.0 * (i + 0.5) for i in range(12)]
    sand = math.fsum(min(0.46 * s, 96.0) for s in sigmas)
    shaft = (clay + sand) * math.pi * 1.0
    tip = min(40.0 * 156.0, 10000.0) * math.pi / 4.0
    assert result["skin_friction_kn"] == pytest.approx(shaft, rel=1e-12)
    assert result["end_bearing_kn"] == pytest.approx(tip, rel=1e-12)
    assert any("Table 1" in s for s in result["sources"])


def test_single_layer_equals_the_uniform_profile():
    uniform = {"name": "nc-clay", "status": "synthetic", "basis": "generic example, not a site",
               "submerged_unit_weight_kn_m3": 6.0, "type": "clay",
               "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}
    layered = {"name": "nc-clay-layered", "status": "synthetic", "basis": "generic example",
               "type": "layered", "layers": [
                   {"type": "clay", "thickness_m": 40.0, "submerged_unit_weight_kn_m3": 6.0,
                    "su_top_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}]}
    a = evaluate_case(_case(uniform, 30.0), catalogue_directory=DIRECTORY)
    b = evaluate_case(_case(layered, 30.0), catalogue_directory=DIRECTORY)
    for key in ("skin_friction_kn", "end_bearing_kn", "total_capacity_kn"):
        assert b[key] == pytest.approx(a[key], rel=1e-12)


def test_clay_su_restarts_at_each_layer_top():
    profile = {"name": "two-clays", "status": "synthetic", "basis": "generic example",
               "type": "layered", "layers": [
                   {"type": "clay", "thickness_m": 5.0, "submerged_unit_weight_kn_m3": 6.0,
                    "su_top_kpa": 10.0, "su_gradient_kpa_per_m": 1.0},
                   {"type": "clay", "thickness_m": 10.0, "submerged_unit_weight_kn_m3": 8.0,
                    "su_top_kpa": 50.0, "su_gradient_kpa_per_m": 2.0}]}
    result = evaluate_case(_case(profile, 10.0), catalogue_directory=DIRECTORY)
    # Tip at 10 m: 5 m into layer 2, su = 50 + 2 * 5 = 60 kPa; 9 su on the full area.
    assert result["end_bearing_kn"] == pytest.approx(9.0 * 60.0 * math.pi / 4.0, rel=1e-12)


@pytest.mark.parametrize("change, match", [
    ({"layers": []}, "layers"),
    ({"layers": [{"type": "clay", "thickness_m": 5.0, "submerged_unit_weight_kn_m3": 6.0,
                  "su_top_kpa": 10.0, "su_gradient_kpa_per_m": 0.0}]}, "does not reach"),
    ({"layers": [{"type": "rock", "thickness_m": 50.0, "submerged_unit_weight_kn_m3": 6.0}]},
     "type"),
    ({"layers": [{"type": "sand", "thickness_m": 50.0, "submerged_unit_weight_kn_m3": 9.0}]},
     "relative_density"),
    ({"layers": [{"type": "clay", "thickness_m": -1.0, "submerged_unit_weight_kn_m3": 6.0,
                  "su_top_kpa": 10.0, "su_gradient_kpa_per_m": 0.0}]}, "thickness_m"),
])
def test_layered_profile_is_refused_when_incomplete(change, match):
    profile = {**CLAY_OVER_SAND, **change}
    with pytest.raises(ValueError, match=match):
        evaluate_case(_case(profile, 20.0), catalogue_directory=DIRECTORY)
