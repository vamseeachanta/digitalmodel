"""Synthetic mooring screens and independent cantilever checks."""

from dataclasses import replace
import math

import numpy as np
import pytest

from digitalmodel.subsea.mooring_analysis import models, screening, spud_pile as spud
from digitalmodel.subsea.mooring_analysis.fpso_workflow import FPSOMooringWorkflow
from digitalmodel.subsea.mooring_analysis.hull_contact import line_hull_contact
from digitalmodel.subsea.mooring_analysis.line_strength import head_stern_breast_lines
from digitalmodel.subsea.mooring_analysis.line_utilisation import LineInput, mooring_line_utilisation


@pytest.mark.parametrize("speed", [True, np.bool_(True), math.nan, -1])
def test_bad_wind(speed):
    env = dict(wind_speed=speed, wind_direction=0, wave_hs=0, wave_tp=10, wave_direction=0,
               current_speed=0, current_direction=0)
    with pytest.raises((TypeError, ValueError), match="wind_speed"):
        FPSOMooringWorkflow()._build_environment({"environment": env})


def test_missing_id_cannot_hide_governing_line():
    lines = [LineInput(name, (0, 0, 0), (sign * 588.826414087123, 0, -100), 600, 100, strength)
             for name, sign, strength in [("A", 1, 5000), (None, -1, 3000)]]
    with pytest.raises(ValueError, match="line_id"):
        mooring_line_utilisation(lines=lines, water_depth_m=100, condition="intact",
                                 code="api-rp-2sk-2005", analysis="quasi-static")


def test_survey_origin():
    offset = np.array([500000, 3000000])
    outline = offset + [(0, 0), (100, 0), (100, 20), (0, 20)]
    result = line_hull_contact(outline, offset + (0, 10), offset + (20, 40), (-1, 0))
    assert result.contact
    assert result.inside_length_m == pytest.approx(math.hypot(20, 30) / 3)


def test_condition_factor():
    # ABS Position Mooring Systems, April 2022, Section 3 Table 3.
    case = models.DesignLoadCase("storm", "intact", None)
    assert case.safety_factor_required == 1.67
    with pytest.raises(ValueError):
        replace(case, condition="unknown")


@pytest.mark.parametrize("diameter", [140, 180])
def test_polyester_submerged_mass(diameter):
    # MoorPy default mass and fibre density in moorpy_coefficients.json.
    dry = 679 * (diameter / 1000)**2
    rope = models.get_material(f"polyester_{diameter}")
    assert rope.weight_water == pytest.approx(dry * (1 - 1025 / 1380))


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0, -1])
def test_weakest_segment(bad):
    chain = models.get_material("chain_r3_84")
    with pytest.raises(ValueError, match="mbl"):
        models.MooringLine("A", [chain, replace(chain, mbl=bad)], None, (0, 0, 0)).min_mbl


def test_vessel_flag():
    with pytest.raises(ValueError, match="bulk_or_tanker"):
        head_stern_breast_lines(5000, bulk_or_tanker="false")
    assert head_stern_breast_lines(5000, bulk_or_tanker=False) == pytest.approx(10.15)


@pytest.mark.parametrize("old", [True, False])
def test_consequence_class(old):
    kwargs = dict(limit_state="ULS", consequence_class=np.bool_(True))
    with pytest.raises(ValueError, match="consequence"):
        if old:
            screening.dnv_e301_2010_strength(mean_tension_kn=200, dynamic_tension_kn=100,
                                            characteristic_capacity_kn=400, analysis="dynamic", **kwargs)
        else:
            screening.dnv_e301_strength(pretension_kn=200, environmental_tension_kn=100,
                                        capacity_kn=400, **kwargs)


TUBE = spud.RoundTube(0.5, 0.05)
RESPONSE = spud.spud_response(TUBE, 10, youngs_modulus=spud.Sourced(2e8, "steel"),
                              clearance=spud.Sourced(0.05, "guide"))


def length(draft, mudline):
    return spud.free_length_m(guide_height_above_keel_m=4., draft_m=draft, water_level_m=np.uint16(0),
                              mudline_m=mudline, fixity_depth=spud.Sourced(3, "assumption"))


def test_free_length():
    assert length(np.uint16(2), -8.) == 13


@pytest.mark.parametrize("draft,mudline", [(-2, -8.), (2, -1.)])
def test_impossible_draft(draft, mudline):
    with pytest.raises(ValueError, match="draft"):
        length(draft, mudline)


def test_minimum_signed_load():
    load = np.int8(-128)
    assert RESPONSE.moment_knm(load) == 1280
    assert RESPONSE.stress_kpa(load) == pytest.approx(1280 / 0.007245298)
    assert RESPONSE.deflection_m(load) == pytest.approx(-0.05 - 128 / 1086.795)


def test_clearance_flag():
    with pytest.raises((TypeError, ValueError)):
        spud.Sourced(np.bool_(True), "guide")


@pytest.mark.parametrize("method,value", [("load_kn", False), ("stress_kpa", True),
                                          ("deflection_m", np.inf), ("load_kn", math.nan)])
def test_invalid_response_input(method, value):
    with pytest.raises((TypeError, ValueError)):
        getattr(RESPONSE, method)(value)


@pytest.mark.parametrize("args", [(10, 0, 0.05), (0, 1000, 0), (10, 1000, -1)])
def test_invalid_direct_response(args):
    with pytest.raises(ValueError):
        spud.SpudResponse(*args, TUBE)
