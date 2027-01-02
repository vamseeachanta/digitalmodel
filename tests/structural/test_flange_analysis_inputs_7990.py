# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fix F1 of the flange_analysis module report (#7990).

Before the fix the finiteness check converted True to 1.0 and the input
table echoed True. Oversized integers in temperature or fields converted
by _number raised OverflowError. Non-mapping settings raised AttributeError.
The separate bolts.count overflow remains open under F2.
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
