# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""KCS Holtrop-Mennen prediction against the Tokyo 2015 Case 2.1 tank CT (#7715).

Comparators:
- the six (Fr, CT) points of ``kcs_resistance_efd.yaml`` row
  ``kcs_t2015_case_2_1_free_with_rudder`` (Tokyo 2015 Case 2.1, stated rho,
  nu and S0), read here independently of the module;
- the ITTC-57 line computed with ``math`` only at the model Reynolds number;
- the stated bare-hull wetted area 9.4379 m^2 (Gothenburg 2000 EFD table)
  against the H82 wetted-surface estimate at model scale;
- Froude scaling: the wave coefficient RW / (0.5 rho V^2 S) of the model
  equals that of the full-scale tool at the same Froude number.
The Holtrop CT values themselves are pinned as derived values of this
method, not as validation; the percentage difference is the reported result.
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import kcs_tank_comparison as kt
from digitalmodel.naval_architecture.holtrop_mennen import hull_resistance_holtrop
from digitalmodel.naval_architecture.kcs_holtrop_inputs import kcs_holtrop_inputs

FIXTURE = (Path(__file__).resolve().parents[1] / "fixtures" / "test_vectors" /
           "marine" / "kcs_resistance_efd.yaml")


def _case_2_1():
    data = yaml.safe_load(FIXTURE.read_text())
    (row,) = [r for r in data["reference_rows"]
              if r["id"] == "kcs_t2015_case_2_1_free_with_rudder"]
    return row


@pytest.fixture(scope="module")
def result():
    return kt.kcs_tank_comparison()


def test_comparator_points_are_the_case_2_1_series(result):
    row = _case_2_1()
    pts = row["series"]["points"]
    assert result["tank"]["rho_kg_m3"] == row["values"]["rho"]["value"] == 999.5
    assert result["tank"]["nu_m2_s"] == row["values"]["nu"]["value"] == 1.27e-6
    assert result["tank"]["wetted_surface_m2"] == 9.5531
    assert result["tank"]["lpp_m"] == 7.2786
    for case in result["cases"]:
        assert [p["froude_lpp"] for p in case["points"]] == [p["froude"] for p in pts]
        assert [p["ct_efd"] for p in case["points"]] == [p["ct"] for p in pts]


def test_cstern_sensitivity_values(result):
    assert [c["stern_shape_cstern"] for c in result["cases"]] == [-10, 0, 10]
    k = [c["form_factor_1_plus_k1"] for c in result["cases"]]
    # c13 = 1 + 0.003 Cstern (H82 p. 166): ratios 0.97 : 1 : 1.03.
    assert k[0] / k[1] == pytest.approx(0.97, rel=1e-12)
    assert k[2] / k[1] == pytest.approx(1.03, rel=1e-12)


def test_model_friction_is_the_ittc57_line(result):
    lam = 230.0 / 7.2786
    lwl_m = kcs_holtrop_inputs()["hull_inputs"]["length_waterline_m"] / lam
    for p in result["cases"][1]["points"]:
        v = p["froude_lpp"] * math.sqrt(9.80665 * 7.2786)
        re = v * lwl_m / 1.27e-6
        assert p["speed_m_s"] == pytest.approx(v, rel=1e-12)
        assert p["reynolds_lwl"] == pytest.approx(re, rel=1e-12)
        assert p["cf_ittc57"] == pytest.approx(0.075 / (math.log10(re) - 2) ** 2,
                                               rel=1e-12)


def test_wave_coefficient_obeys_froude_scaling(result):
    hull = kcs_holtrop_inputs()["hull_inputs"]
    lpp_full = 230.0
    for p in result["cases"][1]["points"]:
        v_full = p["froude_lpp"] * math.sqrt(9.80665 * lpp_full)
        full = hull_resistance_holtrop(
            **hull, stern_shape_cstern=0, appendage_areas_m2=[],
            appendage_form_factors=[], speeds_knots=[v_full / (1852.0 / 3600.0)])
        s_full = full["derived"]["wetted_surface_m2"]
        cw_full = full["rows"][0]["rw_n"] / (0.5 * 1025.0 * v_full ** 2 * s_full)
        assert p["cw_holtrop_s"] == pytest.approx(cw_full, rel=1e-9)


def test_percentage_difference_and_pinned_values(result):
    for case in result["cases"]:
        for p in case["points"]:
            assert p["percent_difference"] == pytest.approx(
                100.0 * (p["ct_holtrop"] - p["ct_efd"]) / p["ct_efd"], rel=1e-12)
    # Derived values of this method at Fr 0.260 (pinned, not validation).
    fr26 = {c["stern_shape_cstern"]: c["points"][4] for c in result["cases"]}
    assert fr26[0]["ct_efd"] == 3.711e-3
    assert fr26[-10]["percent_difference"] == pytest.approx(3.373959, abs=1e-6)
    assert fr26[0]["percent_difference"] == pytest.approx(5.968367, abs=1e-6)
    assert fr26[10]["percent_difference"] == pytest.approx(8.562775, abs=1e-6)


def test_holtrop_wetted_surface_against_stated_bare_hull_area(result):
    # Gothenburg 2000 EFD table: 9.4379 m^2, hull only, static, no rudder.
    s = result["wetted_surface_holtrop_m2"]
    assert s == pytest.approx(9.422904, abs=1e-6)
    assert abs(s - 9.4379) / 9.4379 < 0.002


def test_gaps_are_named(result):
    text = " ".join(result["not_established"])
    assert "rudder" in text
    assert "sinkage and trim" in text
    # The Case 2.1 workbook readback is on record (fixture, 25 Dec 2026)
    assert "readback" not in text
    assert result["tank"]["readback_status"] == "verified"


def test_unverified_readback_is_named_as_a_gap():
    text = " ".join(kt._not_established("pending"))
    assert "comparator readback" in text and "pending" in text
