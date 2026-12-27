# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fix F1 of the flange_analysis module report (#7990).

Before the fix ``temperature_F: True`` passed as a reported temperature of
1 degF, an integer too large for a float raised OverflowError, and a
non-mapping input raised AttributeError, not the documented ValueError.
"""
from copy import deepcopy
from pathlib import Path

import pytest

from digitalmodel.structural.flange_analysis.calculations import analyze

CASE = {  # PVEng, Loads on Flanges - The ASME Way (2008), pp. 12-14.
    "flange_type": "integral", "units": "US_customary",
    "geometry": {"A": 22.0, "B": 16.0, "C": 20.25, "t": 1.75, "g0": 0.75, "g1": 0.75, "h": 0.375},
    "bolts": {"count": 16, "diameter": 1.0, "root_area": 0.566, "Sa": 20000.0, "Sb": 20000.0},
    "gasket": {"m": 3.0, "y": 10000.0, "b0": 0.375, "outer_diameter": 17.75, "inner_diameter": 16.25},
    "design": {"P": 100.0, "temperature_F": None, "Sf_operating": 20000.0, "Sf_seating": 20000.0,
               "Sn_operating": 20000.0, "Sn_seating": 20000.0, "hub_stress_multiplier": 1.5,
               "E_operating": 27900000.0, "E_seating": 27900000.0,
               "apply_bolt_spacing_correction": False},
}


@pytest.fixture(autouse=True)
def _tracked_citation_registry(monkeypatch):
    monkeypatch.setenv("LLM_WIKI_PATH", str(Path(__file__).resolve().parents[2]))


@pytest.mark.parametrize("value", [True, False, "hot", float("nan"), 10**400])
def test_temperature_must_be_a_finite_number_or_null(value):
    case = deepcopy(CASE)
    case["design"]["temperature_F"] = value
    with pytest.raises(ValueError, match="temperature_F"):
        analyze(case)


def test_reported_temperature_is_accepted():
    case = deepcopy(CASE)
    case["design"]["temperature_F"] = 300
    assert analyze(case)["screening_status"] == "pass"


def test_number_too_large_for_a_float_is_a_value_error():
    case = deepcopy(CASE)
    case["design"]["P"] = 10**400
    with pytest.raises(ValueError, match="design.P"):
        analyze(case)


@pytest.mark.parametrize("settings", [[], None, "integral"])
def test_non_mapping_input_is_a_value_error(settings):
    with pytest.raises(ValueError, match="mapping"):
        analyze(settings)


def test_bolt_interference():
    case = deepcopy(CASE)
    case["geometry"]["t"] = 4
    case["bolts"]["count"] = 72  # 20.25 sin(pi/72) = 0.883 in < 1 in
    with pytest.raises(ValueError, match="spacing"):
        analyze(case)


@pytest.mark.parametrize("missing", [None, []])
def test_missing_hub_thickness(missing):
    from digitalmodel.structural.flange_analysis.factors import hub_factors
    with pytest.raises(ValueError, match="g0"):
        hub_factors(g0=missing, g1=missing, h=0.375, h0=12**0.5)


def test_boolean_pressure():
    import numpy as np
    case = deepcopy(CASE)
    case["design"]["P"] = np.bool_(True)
    with pytest.raises(ValueError, match="design.P"):
        analyze(case)


@pytest.mark.parametrize("names", [
    {"report_html": "./input.yml"}, {"summary_json": "shared", "checks_csv": "./shared"},
])
def test_output_collision(tmp_path, names):
    from digitalmodel.structural.flange_analysis.workflow import router
    source = tmp_path / "input.yml"
    source.write_text("preserve")
    case = {**CASE, "outputs": {"directory": ".", **names}}
    with pytest.raises(ValueError, match="distinct"):
        router({"flange_analysis": case, "_config_file_path": source, "_config_dir_path": tmp_path})
    assert source.read_text() == "preserve"
    assert list(tmp_path.iterdir()) == [source]
