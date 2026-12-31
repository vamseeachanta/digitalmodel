"""Mudmat V-H-M envelope and case matrix with su increasing with depth (#7319).

The soil dict carries ``su_mudline_kpa`` and ``su_gradient_kpa_per_m``; the
capacity is the API RP 2GEO linear-su form of
:func:`digitalmodel.geotechnical.mudmat_linear_su.undrained_capacity_linear_su`
on the Meyerhof effective area. The hand checks call that function directly.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.mudmat_linear_su import (
    REFERENCE,
    undrained_capacity_linear_su,
)
from digitalmodel.geotechnical.mudmat_soil import mudmat_soil
from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, expand_cases, vh_envelope

BASE = {"width_b_m": 4.0, "length_l_m": 8.0, "embedment_depth_m": 0.5}
LINEAR = {"name": "linear-clay", "status": "synthetic", "basis": "generic example, not a site",
          "condition": "undrained", "su_mudline_kpa": 1.25, "su_gradient_kpa_per_m": 1.5}
# su at base level = 1.25 + 1.5 * 0.5 = 2.0 kPa; average su above it = 1.625 kPa.
SU_BASE, SU_ABOVE = 2.0, 1.625
# Caller input for these tests only; not a sourced value of the module.
GAMMA_W = 10.0


def _direct(b_eff, l_eff, horizontal=0.0):
    small, large = sorted((b_eff, l_eff))
    return undrained_capacity_linear_su(
        effective_width_m=small, effective_length_m=large, su_base_kpa=SU_BASE,
        su_gradient_kpa_per_m=1.5, su_above_base_kpa=SU_ABOVE, base_depth_m=0.5,
        horizontal_load_kn=horizontal)["vertical_capacity_kn"]


def test_case_with_moment_uses_linear_su_on_the_effective_area():
    load = {"name": "l1", "vertical_kn": 200.0, "horizontal_kn": 10.0, "moment_knm": 100.0}
    case = expand_cases(widths_m=[4.0], lengths_m=[8.0], embedments_m=[0.5],
                        soil_profiles=[LINEAR], load_cases=[load])[0]
    result = evaluate_case(case)
    # e = M / V = 0.5 m, B' = 4 - 2 * 0.5 = 3.0 m, L' = 8 m.
    assert result["bearing_utilisation"] == pytest.approx(200.0 / _direct(3.0, 8.0, 10.0),
                                                          rel=1e-12)
    assert result["sliding_utilisation"] == pytest.approx(10.0 / (3.0 * 8.0 * SU_BASE), rel=1e-12)
    assert case["method"] == REFERENCE
    assert result["method"] == REFERENCE


def test_case_without_embedment_needs_no_su_above_base():
    soil = {**LINEAR, "su_mudline_kpa": 2.0}
    case = expand_cases(widths_m=[4.0], lengths_m=[8.0], embedments_m=[0.0],
                        soil_profiles=[soil],
                        load_cases=[{"name": "v", "vertical_kn": 100.0, "horizontal_kn": 0.0,
                                     "moment_knm": 0.0}])[0]
    direct = undrained_capacity_linear_su(
        effective_width_m=4.0, effective_length_m=8.0, su_base_kpa=2.0,
        su_gradient_kpa_per_m=1.5, su_above_base_kpa=None)["vertical_capacity_kn"]
    assert evaluate_case(case)["bearing_utilisation"] == pytest.approx(100.0 / direct, rel=1e-12)


def test_envelope_at_zero_moment_matches_the_linear_su_capacity():
    points = vh_envelope(BASE, LINEAR, moment_knm=0.0, n_points=5)
    h_max = 4.0 * 8.0 * SU_BASE  # A' su_base, the base sliding resistance
    assert points[-1]["horizontal_kn"] == pytest.approx(h_max, rel=1e-9)
    for point in points[:-1]:
        assert point["vertical_kn"] == pytest.approx(
            _direct(4.0, 8.0, point["horizontal_kn"]), rel=1e-9)


def test_envelope_with_moment_lies_on_the_failure_surface():
    for point in vh_envelope(BASE, LINEAR, moment_knm=150.0, n_points=4)[:-1]:
        v = point["vertical_kn"]
        b_eff = 4.0 - 2.0 * 150.0 / v
        assert v == pytest.approx(_direct(b_eff, 8.0, point["horizontal_kn"]), rel=1e-6)


def test_overturning_case_reports_fail():
    load = {"name": "big-m", "vertical_kn": 100.0, "horizontal_kn": 0.0, "moment_knm": 250.0}
    case = expand_cases(widths_m=[4.0], lengths_m=[8.0], embedments_m=[0.5],
                        soil_profiles=[LINEAR], load_cases=[load])[0]
    result = evaluate_case(case)  # e = 2.5 m, B - 2e = -1 m
    assert result["status"] == "fail"
    assert result["governing"] == "overturning: B - 2e <= 0"


def test_gradient_outside_the_fit_range_is_not_established():
    soil = {**LINEAR, "su_mudline_kpa": 1.0, "su_gradient_kpa_per_m": 30.0}  # x = 30*4/1 = 120
    case = expand_cases(widths_m=[4.0], lengths_m=[8.0], embedments_m=[0.0],
                        soil_profiles=[soil],
                        load_cases=[{"name": "v", "vertical_kn": 100.0, "horizontal_kn": 0.0,
                                     "moment_knm": 0.0}])[0]
    with pytest.raises(ValueError, match="not established"):
        evaluate_case(case)
    with pytest.raises(ValueError, match="not established"):
        vh_envelope(case["geometry"], soil)


def test_gom_profile_resolves_to_a_linear_su_soil_from_its_rows():
    soil = mudmat_soil("gom_generic_nc_clay", water_unit_weight_kn_m3=GAMMA_W,
                       water_unit_weight_source="test input")
    # S03 Fig. 3: 80 psf at the mudline and 10 psf/ft (1 psf = 0.04788026 kPa, 1 ft = 0.3048 m).
    assert soil["su_mudline_kpa"] == pytest.approx(80 * 0.0478802589803, rel=1e-6)
    assert soil["su_gradient_kpa_per_m"] == pytest.approx(10 * 0.0478802589803 / 0.3048,
                                                          rel=1e-6)
    assert soil["provenance"]["su_mudline_kpa"]["row_id"] == "P30"
    assert soil["provenance"]["su_gradient_kpa_per_m"]["row_id"] == "P31"
    assert "submerged_unit_weight_kn_m3" not in soil
    assert "water_unit_weight_kn_m3" not in soil["provenance"]


def test_worked_matrix_with_the_gom_profile():
    soil = mudmat_soil("gom_generic_nc_clay", water_unit_weight_kn_m3=GAMMA_W,
                       water_unit_weight_source="test input")
    loads = [
        {"name": "v100", "vertical_kn": 100.0, "horizontal_kn": 10.0, "moment_knm": 25.0},
        {"name": "v300", "vertical_kn": 300.0, "horizontal_kn": 30.0, "moment_knm": 75.0},
    ]
    cases = expand_cases(widths_m=[4.0, 6.0], lengths_m=[6.0, 8.0], embedments_m=[0.0, 0.5],
                         soil_profiles=[soil], load_cases=loads)
    assert len(cases) == 2 * 2 * 2 * 1 * 2
    results = [evaluate_case(c) for c in cases]
    assert all(r["status"] in {"pass", "fail"} for r in results)
    assert all(math.isfinite(r["bearing_utilisation"]) for r in results)
    assert {r["method"] for r in results} == {REFERENCE}
