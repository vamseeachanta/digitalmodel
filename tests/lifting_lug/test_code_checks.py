# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Padeye checks by code on one reference case (#5102).

50 t on one padeye, offshore: 40 mm plate, 100 mm radius, 60 mm hole, 58 mm pin,
345 MPa yield. Hand values: static load 50 x 9.81 = 490.5 kN; N001 dynamic factor
1 + 0.25 sqrt(100/50) = 1.3536.
"""

import json
import math
from copy import deepcopy
from pathlib import Path

import pytest

from digitalmodel.lifting_lug.code_checks import (
    Padeye, dnv_273_checks, dnv_273_load_factors, n001_checks, n001_dynamic_factor,
)
from digitalmodel.lifting_lug.workflow import router

DAF = 1.0 + 0.25 * math.sqrt(2.0)
LUG = {"plate_thickness_mm": 40.0, "pin_diameter_mm": 58.0, "hole_diameter_mm": 60.0,
       "outer_radius_mm": 100.0, "yield_strength_mpa": 345.0, "padeye_use": "single_lift"}
AISC_LOAD = {"static_load_kN": 490.5, "dynamic_amplification_factor": DAF,
             "skew_load_factor": 1.0}
N001_LOAD = {"static_load_kN": 490.5, "static_hook_load_t": 50.0, "location": "offshore",
             "skew_load_factor": 1.0}
DNV_LOAD = {"gross_mass_t": 50.0, "operational_class": "R45"}


def _run(tmp_path, standard, load, **lug):
    return router({"lifting_lug": {
        "lug": {**LUG, **lug}, "load": deepcopy(load), "design": {"standard": standard},
        "outputs": {"directory": str(tmp_path)}}})["lifting_lug"]


@pytest.mark.parametrize("standard, load, design_load, governing, utilization, status", [
    # AISC ASD (1989) D3: 2 x 48 x 40 mm² at 0.45 x 345 MPa.
    ("AISC ASD", {**AISC_LOAD, "consequence_factor": 1.0}, 664, "net_tension", 1.114, "fail"),
    ("AISC ASD", {**AISC_LOAD, "consequence_factor": 1.3}, 863, "net_tension", 1.448, "fail"),
    ("DNVGL-ST-N001", N001_LOAD, 1122, "shear_tearout", 1.14, "fail"),
    ("DNV 2.7-3", DNV_LOAD, 1373, "pin_bearing", 2.83, "fail"),
])
def test_reference_case(tmp_path, standard, load, design_load, governing, utilization, status):
    result = _run(tmp_path, standard, load)
    assert result["design_load_kN"] == pytest.approx(design_load, abs=0.6)
    assert result["governing_check"] == governing
    assert result["governing_utilization"] == pytest.approx(utilization, abs=0.005)
    assert result["screening_status"] == status
    # The result states every factor: static load times their product is the design load.
    product = math.prod(factor["value"] for factor in result["load_factors"])
    assert 490.5 * product == pytest.approx(result["design_load_kN"])
    assert all(factor["source"] for factor in result["load_factors"])
    assert result["standard"].startswith(standard)
    summary = json.loads(Path(result["summary_json"]).read_text(encoding="utf-8"))
    assert summary["standard"] == result["standard"]


@pytest.mark.parametrize("factor", ["1.0", "1.30"])
def test_readme_aisc_rows_match_reference_case(tmp_path, factor):
    result = _run(tmp_path, "AISC ASD", {**AISC_LOAD, "consequence_factor": float(factor)})
    readme = Path(__file__).resolve().parents[2] / "examples/workflows/lifting-lug-design/README.md"
    text = readme.read_text(encoding="utf-8")
    # D3.2 limits each ligament to 0.8 × 60 = 48 mm. Use the unrounded force.
    stress = 490_500 * DAF * float(factor) / (2 * 48 * 40)
    net = next(check for check in result["checks"] if check["name"] == "net_tension")
    assert net["demand_mpa"] == pytest.approx(stress)
    assert net["allowable_mpa"] == 155.25
    row = (f"| AISC ASD, consequence factor {factor} | {result['design_load_kN']:.0f} | "
           f"{result['governing_utilization']:.3f} ({result['governing_check'].replace('_', ' ')}) "
           f"{result['screening_status'].upper()} |")
    assert row in text.splitlines()
    assert f"{stress:.3f} MPa at {factor}" in text


def test_other_hand_values():
    lug = Padeye(40.0, 58.0, 60.0, 100.0, 345.0)
    load = 490.5 * DAF * 1.69
    bearing = {use: n001_checks(lug, load, use)[0]["utilization"]
               for use in ("single_lift", "multiple_lifts", "pin_rotates")}
    assert bearing == pytest.approx(
        {"single_lift": 0.707, "multiple_lifts": 0.990, "pin_rotates": 1.414}, abs=0.001)
    # 2 x 1373.4e3 / (140 x 40) = 490.5 MPa over 293.25 MPa
    assert dnv_273_checks(lug, 1373.4)[1]["utilization"] == pytest.approx(490.5 / 293.25)


def test_utilization_is_on_load():
    lug = Padeye(40.0, 58.0, 60.0, 100.0, 345.0)
    for check in (lambda p: n001_checks(lug, p, "single_lift"), lambda p: dnv_273_checks(lug, p)):
        for index in (0, 1):
            limit_load = 1000.0 / check(1000.0)[index]["utilization"]
            at_limit = check(limit_load)[index]
            assert at_limit["demand_mpa"] == pytest.approx(at_limit["allowable_mpa"])


def test_loose_pin_uses_the_other_bearing_formula():
    # 57/60 = 0.95 is below N001's 0.96 and above 2.7-3's 0.94.
    loose = Padeye(40.0, 57.0, 60.0, 100.0, 345.0)
    close = Padeye(40.0, 58.0, 60.0, 100.0, 345.0)
    stress = 0.18 * math.sqrt(1.0e6 * (1 / 57 - 1 / 60) * 210000 * 0.5 / 40)
    assert n001_checks(loose, 1000.0, "single_lift")[0]["demand_mpa"] == pytest.approx(stress)
    assert dnv_273_checks(loose, 1000.0)[0] == dnv_273_checks(close, 1000.0)[0]
    very_loose = Padeye(40.0, 55.0, 60.0, 100.0, 345.0)
    stress = 0.18 * math.sqrt(1.0e6 * (1 / 55 - 1 / 60) * 210000 / 40)
    assert dnv_273_checks(very_loose, 1000.0)[0]["demand_mpa"] == pytest.approx(stress)


def test_cheek_plates_use_the_weighted_radius():
    lug = Padeye(40.0, 58.0, 60.0, 100.0, 345.0, cheek_thickness_mm=10.0, cheek_radius_mm=70.0)
    assert (lug.thickness_mm, lug.effective_radius_mm) == (60.0, 90.0)
    assert dnv_273_checks(lug, 1000.0)[1]["demand_mpa"] == pytest.approx(2.0e6 / (120 * 60))
    with pytest.raises(ValueError, match="cheek_plate_radius_mm is required"):
        Padeye(40.0, 58.0, 60.0, 100.0, 345.0, cheek_thickness_mm=10.0)


@pytest.mark.parametrize("load_t, location, expected", [
    (1.0, "offshore", 1 + 0.25 * math.sqrt(100 / 3)), (100.0, "offshore", 1.25),
    (100.1, "offshore", 1.25), (300.1, "offshore", 1.20), (1000.1, "offshore", 1.15),
    (2500.1, "offshore", 1.10), (25.0, "inshore", 1.17), (300.0, "inshore", 1.12),
    (50.0, "onshore", 1.10), (2500.0, "onshore", 1.03),
])
def test_n001_dynamic_factor(load_t, location, expected):
    assert n001_dynamic_factor(load_t, location) == pytest.approx(expected)


@pytest.mark.parametrize("mass, cls, expected", [
    (50.0, "R60", 2.2), (50.0, "R45", 2.0), (50.0, "R30", 1.8), (12.5, "R60", 3.0),
    (12.5, "R45", 2.6), (12.5, "R30", 2.2),
])
def test_dnv_273_design_factor(mass, cls, expected):
    assert dnv_273_load_factors(mass, cls)[0].value == pytest.approx(expected)


def test_dnv_273_four_legs(tmp_path):
    load = {**DNV_LOAD, "num_slings": 4, "skew_load_factor": 1.25,
            "most_loaded_share": 0.25, "sling_angle_deg": 30.0}
    result = _run(tmp_path, "DNV 2.7-3", load)
    assert result["design_load_kN"] == pytest.approx(1.2 * 1.25 * 0.25 * 981 / math.cos(math.pi / 6))
    assert result["governing_utilization"] == pytest.approx(0.87, abs=0.01)
    for change, message in [({"skew_load_factor": 1.1}, "at least 1.25"),
                            ({"most_loaded_share": 0.2}, "most_loaded_share"),
                            ({"sling_angle_deg": 61.0}, "sling_angle_deg"),
                            ({"sling_angle_deg": None}, "requires")]:
        with pytest.raises(ValueError, match=message):
            _run(tmp_path, "DNV 2.7-3", {**load, **change})


@pytest.mark.parametrize("standard, load, message", [
    ("AISC ASD", AISC_LOAD, "consequence_factor is required"),
    ("AISC ASD", {**AISC_LOAD, "consequence_factor": 0.9}, "consequence_factor"),
    ("AISC ASD", {**AISC_LOAD, "consequence_factor": math.nan}, "consequence_factor"),
    ("DNVGL-ST-N001", {**N001_LOAD, "dynamic_amplification_factor": 1.1}, "not an input"),
    ("DNVGL-ST-N001", {**N001_LOAD, "consequence_factor": 1.3}, "not an input"),
    ("DNVGL-ST-N001", {**N001_LOAD, "skew_load_factor": None}, "skew_load_factor is required"),
    ("DNVGL-ST-N001", {**N001_LOAD, "location": "subsea"}, "location"),
    ("DNV 2.7-3", {**DNV_LOAD, "static_load_kN": 490.5}, "not an input"),
    ("DNV 2.7-3", {**DNV_LOAD, "operational_class": "R90"}, "operational_class"),
    ("DNV 2.7-3", {**DNV_LOAD, "skew_load_factor": 1.25}, "single lift point"),
    ("ASME BTH-1", AISC_LOAD, "design.standard"),
])
def test_bad_input_gives_no_verdict(tmp_path, standard, load, message):
    with pytest.raises(ValueError, match=message):
        _run(tmp_path, standard, load)
    assert not list(tmp_path.iterdir())


def test_missing_allowances_are_reported(tmp_path):
    load = {"static_load_kN": 100.0, "skew_load_factor": 1.0, "consequence_factor": 1.0}
    result = _run(tmp_path, "AISC ASD", load)
    assert len(result["warnings"]) == 2
    assert result["load_factors"][0]["source"] == "not given"
