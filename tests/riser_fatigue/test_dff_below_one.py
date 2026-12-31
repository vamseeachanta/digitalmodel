"""A design fatigue factor below 1 is refused (#7867, finding F1).

DNV-OS-F201 gives DFF 3, 6 and 10 by safety class (held in
``riser_database.getters.RISER_DFF_BY_SAFETY_CLASS``); DFF = 1 is the
unfactored Miner limit. A DFF below 1 sets the allowable damage above 1, so a
design-life damage past the Miner limit (here 6.430) would read PASS.
"""
from dataclasses import replace
from fractions import Fraction
import math

import numpy as np
import pytest

from digitalmodel.riser_fatigue import (
    RiserSection,
    TouchdownFatigueInput,
    assess_touchdown_fatigue,
)
from digitalmodel.riser_fatigue.workflow import _evaluate_segment, resolve_dff


def _input(dff):
    # F1 seawater_cp, 80 MPa, 1e5 cycles a year: D = 0.257199 a year, 6.430 in 25 years.
    return TouchdownFatigueInput(
        scf_basis="Synthetic hot-spot stress includes concentration",
        sn_basis="Synthetic F1 detail with specified protection",
        histogram_basis={"period_years": 1.0, "evidence": "Synthetic annual cycle counts"},
        section=RiserSection(outer_diameter_mm=323.9, wall_thickness_mm=25.0),
        stress_ranges_mpa=[80.0], cycles=[1.0e5], sn_class="F1",
        environment="seawater_cp", scf=1.0, design_life_years=25.0,
        dff=dff, histogram_period_years=1.0,
    )


def test_dff_below_one_is_refused():
    with pytest.raises(ValueError, match="dff must be at least 1"):
        assess_touchdown_fatigue(_input(0.1))


def test_dff_of_one_is_the_unfactored_check():
    result = assess_touchdown_fatigue(_input(1.0))
    assert result.design_life_damage == pytest.approx(6.4299851458865, rel=1e-9)
    assert result.pass_fail == "FAIL"


@pytest.mark.parametrize("dff", [math.nextafter(1, 0), Fraction(10**20 - 1, 10**20),
                                 "0.99999999999999999999", "1", True, None, math.nan])
def test_dff_is_numeric_and_checked_before_rounding(dff):
    with pytest.raises(ValueError, match="dff"):
        assess_touchdown_fatigue(_input(dff))
    with pytest.raises(ValueError, match="dff"):
        resolve_dff({"dff": dff})


def test_wave_exclusion_cannot_bypass_dff_limit():
    # Same 100,000 annual cycles at 80 MPa as the touchdown example above.
    segment = {
        "wave_exclusion": {"reason": "VIV only", "evidence": "Synthetic case"},
        "viv_cases": [{"stress_range_MPa": 80, "frequency_hz": 1,
                       "exposure_hours_per_year": 1e5 / 3600}],
    }
    _, result = _evaluate_segment(segment, 25, 1, "F1", "seawater_cp")
    assert result["total_damage"] == pytest.approx(25 * 1e5 * 80**3 / 10**11.299)
    assert not result["passes_dff"]
    with pytest.raises(ValueError, match="dff"):
        _evaluate_segment(segment, 25, 0.1, "F1", "seawater_cp")


@pytest.mark.parametrize("scf", [0.5, math.nextafter(1, 0)])
def test_concentration_cannot_reduce_stress_or_bypass_unity_evidence(scf):
    with pytest.raises(ValueError, match="scf"):
        assess_touchdown_fatigue(replace(_input(1), scf=scf, scf_basis=None))


@pytest.mark.parametrize("changes", [
    {"section": None}, {"section": RiserSection(323.9, "25")},
    {"histogram_period_years": "1"}, {"scf": "1"}, {"design_life_years": "25"},
    {"cycles": ["100"]}, {"stress_ranges_mpa": ["80"]},
    {"stress_ranges_mpa": [np.timedelta64(1, "s")]},
])
def test_invalid_typed_inputs_raise_value_error(changes):
    with pytest.raises(ValueError):
        assess_touchdown_fatigue(replace(_input(1), **changes))


def test_missing_assessment_input_is_named():
    with pytest.raises(ValueError, match="inp"):
        assess_touchdown_fatigue(None)


def test_resolver_requires_settings_mapping():
    with pytest.raises(ValueError, match="settings"):
        resolve_dff(None)


def test_exact_knee_and_usage_limit():
    # F1 CP knee at 1e6 cycles. 4,000 cycles/year × 25 years × DFF 10.
    inp = replace(_input(10), stress_ranges_mpa=[10 ** ((11.299 - 6) / 3)], cycles=[4000])
    result = assess_touchdown_fatigue(inp)
    assert result.bins[0].allowable_cycles == pytest.approx(1e6)
    assert result.usage_factor == pytest.approx(1)
    assert result.pass_fail == "PASS"
    assert assess_touchdown_fatigue(replace(inp, cycles=[4001])).pass_fail == "FAIL"
