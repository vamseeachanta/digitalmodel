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

import hashlib
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import kcs_tank_comparison as kt
from digitalmodel.naval_architecture.holtrop_mennen import hull_resistance_holtrop
from digitalmodel.naval_architecture.kcs_geometry import workshop_grid_dir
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


# --- Rudder resistance RAPP (H82 p. 167), #7715 rudder item ------------------
# Comparators: SIMMAN 2008 KCS geometry page, "S of rudder" 0.1152 m^2 at
# scale 31.599 (MOERI model, Lpp 7.2786 m); H82 p. 167 table "Approximate
# 1+k2 values": rudder behind stern 1.3-1.5, rudder behind skeg 1.5-2.0.
# RAPP = 0.5 rho V^2 S_APP (1+k2) CF, computed here with math only.


# Derived CT difference [%] at Fr 0.260 for 1+k2 = 1.3, 1.5, 2.0.
PINNED_RUDDER_FR26 = [7.184253, 7.371312, 7.838961]


@pytest.fixture(scope="module")
def rudder():
    return kt.kcs_rudder_sensitivity()


def test_workshop_grid_ct_at_all_six_speeds(result, rudder):
    # Derived 1000 CT from kcs_bow2.dat and kcs_stn2.dat. Columns are the
    # Case 2.1 speeds. The tank measurements are checked separately above.
    speeds = [0.108, 0.152, 0.195, 0.227, 0.260, 0.282]
    bare = {
        -10: [3.659773369, 3.473059145, 3.459531623, 3.598916445, 3.836207617, 4.238341292],
        0: [3.772235697, 3.578773097, 3.560701900, 3.697457667, 3.932486103, 4.333302774],
        10: [3.884698026, 3.684487049, 3.661872178, 3.795998889, 4.028764589, 4.428264255],
    }
    with_rudder = {
        1.3: [3.824941878, 3.628316608, 3.608115990, 3.743639633, 3.977607624, 4.377807072],
        1.5: [3.833050521, 3.635938687, 3.615410465, 3.750744551, 3.984549396, 4.384653887],
        2.0: [3.853322129, 3.654993884, 3.633646654, 3.768506846, 4.001903827, 4.401770925],
    }
    for series, key, expected in ((result, "stern_shape_cstern", bare),
                                  (rudder, "rudder_1_plus_k2", with_rudder)):
        for case in series["cases"]:
            points = case["points"]
            assert [p["froude_lpp"] for p in points] == speeds
            assert [1000 * p["ct_holtrop"] for p in points] == pytest.approx(
                expected[case[key]], abs=1e-9)


def test_rudder_inputs_are_the_sourced_values(rudder):
    assert rudder["rudder_wetted_area_m2"] == 0.1152
    assert [c["rudder_1_plus_k2"] for c in rudder["cases"]] == [1.3, 1.5, 2.0]
    assert rudder["stern_shape_cstern"] == 0
    assert "simman2008.dk/KCS/kcs_geometry.htm" in rudder["rudder_source"]


def test_rudder_rapp_is_the_h82_appendage_formula(rudder, result):
    bare = {p["froude_lpp"]: p for p in result["cases"][1]["points"]}
    for case in rudder["cases"]:
        k2 = case["rudder_1_plus_k2"]
        for p in case["points"]:
            b = bare[p["froude_lpp"]]
            v, cf = b["speed_m_s"], b["cf_ittc57"]
            rapp = 0.5 * 999.5 * v ** 2 * 0.1152 * k2 * cf
            assert p["rapp_n"] == pytest.approx(rapp, rel=1e-12)
            assert p["rt_n"] == pytest.approx(b["rt_n"] + rapp, rel=1e-12)
            ct = p["rt_n"] / (0.5 * 999.5 * v ** 2 * 9.5531)
            assert p["ct_holtrop"] == pytest.approx(ct, rel=1e-12)
            assert p["percent_difference"] == pytest.approx(
                100.0 * (ct - b["ct_efd"]) / b["ct_efd"], rel=1e-12)


def test_rudder_raises_the_difference_at_service_speed(rudder, result):
    base = result["cases"][1]["points"][4]["percent_difference"]
    fr26 = [c["points"][4] for c in rudder["cases"]]
    assert all(p["percent_difference"] > base for p in fr26)
    # Derived values of this method at Fr 0.260, Cstern 0 (pinned, not validation).
    assert [round(p["percent_difference"], 6) for p in fr26] == pytest.approx(
        PINNED_RUDDER_FR26, abs=1e-6)


def test_rudder_gap_names_the_rudder_class(rudder):
    text = " ".join(rudder["not_established"])
    assert "horn rudder" in text
    assert "rudder area" not in text


@pytest.mark.parametrize("bad", [[], [True], [0.9], [float("nan")], ["1.5"]])
def test_rudder_k2_refuses_bad_values(bad):
    with pytest.raises(ValueError):
        kt.kcs_rudder_sensitivity(rudder_k2_values=bad)


def test_rudder_summary_distinguishes_signed_and_absolute_differences(rudder, result):
    bare = result["cases"][1]["points"]
    increases = []
    for case in rudder["cases"]:
        closer = []
        for b, p in zip(bare, case["points"], strict=True):
            initial, final = b["percent_difference"], p["percent_difference"]
            increases.append(final - initial)
            if abs(final) < abs(initial):
                closer.append(p["froude_lpp"])
        assert closer == [0.152, 0.282]
    summary = kt.kcs_rudder_sensitivity.__doc__
    assert f"{min(increases):.3f} to {max(increases):.3f} percentage points" in summary
    assert "smaller only at Fr 0.152 and 0.282" in summary


def test_workshop_grid_to_tank_at_lower_cstern_limit():
    grid = workshop_grid_dir()
    for name, digest in {
        "kcs_bow2.dat": "4c667c7ed350aa81563953ee9550cc55c487c37b2b779b728a3dcab8e08f2404",
        "kcs_stn2.dat": "93379367cd76aa655bf1a3478e24045871ef514f0230e624903e37fdd15816f0",
    }.items():
        assert hashlib.sha256((grid / name).read_bytes()).hexdigest() == digest, name

    result = kt.kcs_tank_comparison(cstern_values=(-10,))
    assert result["model_hull"]["lwl"] == pytest.approx(7.356632823, abs=1e-9)
    (case,) = result["cases"]
    (point,) = [p for p in case["points"] if p["froude_lpp"] == 0.260]
    # Bare-hull prediction on the Case 2.1 reference area including rudder.
    # The solver derives speed from Fr using standard gravity.
    speed_squared = 0.260**2 * 9.80665 * 7.2786
    resistance_n = 88.371953345
    ct = resistance_n / (0.5 * 999.5 * speed_squared * 9.5531)
    assert point["rt_n"] == pytest.approx(resistance_n, abs=1e-8)
    assert point["ct_holtrop"] == pytest.approx(ct, abs=1e-12)
    assert point["ct_efd"] == 0.003711
    assert point["percent_difference"] == pytest.approx(
        100 * (ct - 0.003711) / 0.003711, abs=1e-8)


@pytest.mark.parametrize("cstern", [-25, -11, 11])
def test_tank_refuses_stern_shape_extrapolation(cstern):
    with pytest.raises(ValueError, match="Cstern"):
        kt.kcs_tank_comparison((0, cstern))
