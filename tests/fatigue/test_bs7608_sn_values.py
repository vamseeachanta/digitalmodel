"""BS 7608 in-air design intercepts and slopes (stress range in MPa)."""

import math

import numpy as np
import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve
from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve


@pytest.mark.parametrize("selector", ["catalog", "api", "signal"])
def test_class_c_missing_range_preserved(selector):
    record = get_library_curve("BS7608:C:air")
    ranges = [40.0, np.nan, 0.0]
    if selector == "catalog":
        result = record.cycles(ranges)
    elif selector == "api":
        result = calculate_endurance(get_curve(record.curve_id), ranges)
    else:
        result = SNCurve("bilinear", curve_id=record.curve_id).get_allowable_cycles(ranges)
    np.testing.assert_allclose(result, [159169047.232, np.nan, np.inf], rtol=1e-10)


@pytest.mark.parametrize("selector", ["catalog", "api", "signal", "inverse"])
def test_class_c_calculation_requires_basis(monkeypatch, tmp_path, selector):
    from digitalmodel.citations.schema import CitationResolutionError
    from digitalmodel.fatigue import sn_library

    record = get_library_curve("BS7608:C:air")
    curve = SNCurve("bilinear", curve_id=record.curve_id)
    api_curve = get_curve(record.curve_id)
    monkeypatch.setattr(sn_library, "BS7608_BASIS_ROOT", tmp_path)
    with pytest.raises(CitationResolutionError, match="page_missing"):
        if selector == "api":
            calculate_endurance(api_curve, 40.0)
        elif selector == "signal":
            curve.get_allowable_cycles(40.0)
        elif selector == "inverse":
            curve.get_stress_range(5e7)
        else:
            record.cycles(40.0)


def test_class_c_signal_isolated_from_catalog_edits(monkeypatch):
    record = get_library_curve("BS7608:C:air")
    curve = SNCurve("bilinear", curve_id=record.curve_id)
    monkeypatch.setattr(record, "log_a1", record.log_a1 - 1)
    life = curve.get_allowable_cycles(120.0)
    assert life == pytest.approx(2233909.82821, rel=1e-10)
    assert curve.get_stress_range(life) == pytest.approx(120.0)


def test_named_signal_class_c_rejects_conflicting_standard_parameters():
    with pytest.raises(ValueError, match="Conflicting.*BS7608:C:air"):
        SNCurve("standard", standard="BS", **{"class": "C", "m": 3.0})


# BS 7608:2014+A1:2015, clause 16.2, Table 18: mean minus two SD.
# Public comparison: Im and Choung (2021), section 4.3, Eq. (9), Table 9:
# https://doi.org/10.26748/KSOE.2021.001
# https://www.joet.org/upload/pdf/JOET-35_2_book.pdf#page=73
# Class C is independently confirmed as m=3.5, log_a1=13.626 in Table 2:
# https://doi.org/10.3390/wind4030013 (2024; BS edition in reference 11).
@pytest.mark.parametrize(
    "curve_class,m,design_log_a1",
    [
        ("B", 4.0, 15.0055),
        ("C", 3.5, 13.6262),
        ("D", 3.0, 12.1818),
        ("E", 3.0, 12.0153),
        ("F", 3.0, 11.8005),
        ("F2", 3.0, 11.6344),
        ("G", 3.0, 11.3940),
        ("G2", 3.0, 11.2014),
        ("W1", 3.0, 10.9699),
        ("S1", 5.0, 16.3010),
    ],
)
def test_bs7608_in_air_design_parameters(curve_class, m, design_log_a1):
    curve = get_library_curve(f"BS7608:{curve_class}:air")
    assert curve.m1 == m
    # Preserve existing coarse precision (B differs by 0.0055); reject means.
    assert curve.log_a1 == pytest.approx(design_log_a1, rel=0, abs=0.006)


# Preserve the existing B through G2 library curves.
@pytest.mark.parametrize("curve_class", ["B", "C", "D", "E", "F", "F2", "G", "G2"])
def test_bs7608_catalogue_branch_continuity(curve_class):
    # Continuity of the stored records is not a design-basis assertion.
    curve = get_library_curve(f"BS7608:{curve_class}:air")
    n_knee = curve.n_transition
    knee_from_first = (curve.log_a1 - math.log10(n_knee)) / curve.m1
    knee_from_second = (curve.log_a2 - math.log10(n_knee)) / curve.m2
    assert knee_from_second == pytest.approx(knee_from_first, rel=0, abs=0.005)
    if curve_class != "C":
        # Classes other than C keep the 1e7-cycle knee and m2 = 5 (main).
        assert curve.n_transition == 1e7
        assert curve.m2 == 5.0


def test_class_c_variable_amplitude_knee_in_both_library_apis():
    record = get_library_curve("BS7608:C:air")
    # BS 7608:2014+A1:2015, clause 16.4, Class C in air only.
    assert record.n_transition == 5e7
    assert record.m2 == record.m1 + 2
    assert record.endurance_limit == 78.20
    assert record.switch_stress == pytest.approx(49.3735420411, rel=1e-10)
    stresses = [40.0, 60.0]
    lives = pytest.approx([159169047.232, 25273804.6094], rel=1e-10)
    assert record.cycles(stresses) == lives
    assert calculate_endurance(get_curve(record.curve_id), stresses) == lives


@pytest.mark.parametrize(
    "curve_class,n_knee,m2,log_a2,knee_mpa,limit_mpa",
    [
        ("W1", 5e7, 5, 13.15052, 12.31147, 21.05),
        ("S1", 1e8, 7, 19.6214, 45.72987, 45.73),
    ],
)
def test_bs7608_air_transition(curve_class, n_knee, m2, log_a2, knee_mpa, limit_mpa):
    curve = get_library_curve(f"BS7608:{curve_class}:air")
    assert curve.n_transition == n_knee
    assert curve.m2 == m2
    assert curve.log_a2 == pytest.approx(log_a2, abs=0.00005, rel=0)
    assert curve.switch_stress == pytest.approx(knee_mpa, abs=0.00001)
    assert curve.endurance_limit == limit_mpa
    assert curve.cycles(curve.switch_stress) == pytest.approx(n_knee)


@pytest.mark.parametrize(
    "curve_class,stress_mpa,expected_cycles",
    [
        ("W1", 15, 27_645_613),
        ("W1", 10, 141_422_984),
        ("S1", 50, 63_995_580),
        ("S1", 40, 255_258_411),
    ],
)
def test_bs7608_air_life(curve_class, stress_mpa, expected_cycles):
    curve_id = f"BS7608:{curve_class}:air"
    expected = pytest.approx(expected_cycles, rel=1e-6)
    assert get_library_curve(curve_id).cycles(stress_mpa) == expected
    assert calculate_endurance(get_curve(curve_id), stress_mpa) == expected


@pytest.mark.parametrize(
    "curve_class,log_a1,cycles_at_50_mpa",
    [
        ("W1", 10.4928, 248_823),  # Im and Choung (2021), Table 11
        ("S1", 11.88, 6_068_621),  # Pre-PR behavior; Table 11 excludes shear.
    ],
)
def test_bs7608_free_corrosion(curve_class, log_a1, cycles_at_50_mpa):
    curve = get_library_curve(f"BS7608:{curve_class}:free_corrosion")
    assert curve.m1 == 3
    assert curve.log_a1 == pytest.approx(log_a1)
    assert curve.m2 is None and curve.log_a2 is None
    assert curve.cycles(50) == pytest.approx(cycles_at_50_mpa, abs=1, rel=0)
