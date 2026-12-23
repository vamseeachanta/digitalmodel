# ABOUTME: check_collapse with internal pressure (issue #6015): API TR 5C3 2015
# ABOUTME: Addendum (Sa + Pi in Ypa) by default, Bulletin 5C3 1994 Formula 9 opt-in.
"""Collapse design factor with a non-zero internal pressure.

Published basis (values only): Wu and Liu, AADE-19-NTCE-041 (2019).
Example 1: 7 in 29 lb/ft L80, Po = 10020 psi, Pi = 3000 psi, no axial load.
Formula 9 (Bulletin 5C3, 1994): SFc = 7020 / [10020 - (1 - 2 x 0.408/7) x 3000]
= 0.953. The 2015 Addendum keeps Po - Pi as the load and evaluates the rating
at Ypa with (Sa + Pi)/Yp = 3000/80000: rating 6935.5 -> 6940 psi, DF 0.9886.
Example 3: 13-3/8 in 54.5 lb/ft J55 cementing, Po - Pi = 975 psi, SFc = 1.16.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.well.tubulars.casing import casing as build_casing
from digitalmodel.well.tubulars.casing_design import (
    PressureProfile,
    check_collapse,
    fluid_column_profile,
)

TD = 10_000.0


@pytest.fixture
def l80_7_29():
    return build_casing("L80", od_in=7.0, weight_ppf=29.0)


def _ex1_profiles():
    external = PressureProfile((0.0, TD), (0.0, 10_020.0))
    internal = PressureProfile((0.0, TD), (0.0, 3_000.0))
    return external, internal


def test_default_2015_addendum_derates_rating_for_internal_pressure(l80_7_29):
    external, internal = _ex1_profiles()
    res = check_collapse(l80_7_29, external, TD, internal=internal)
    assert res.max_load == pytest.approx(7_020.0)
    assert res.rating == pytest.approx(6_940.0)
    assert res.min_design_factor == pytest.approx(6_940.0 / 7_020.0, rel=1e-9)
    assert res.min_design_factor < 1.0
    assert res.governing_depth_ft == pytest.approx(TD)


def test_bulletin_1994_formula9_matches_aade_example1(l80_7_29):
    external, internal = _ex1_profiles()
    res = check_collapse(l80_7_29, external, TD, internal=internal,
                         edition="bulletin_1994")
    pe = 10_020.0 - (1.0 - 2.0 * 0.408 / 7.0) * 3_000.0
    assert res.max_load == pytest.approx(pe)
    assert res.rating == pytest.approx(7_030.0)
    # Published 0.953 uses the table rating 7020 psi; module rounds to 7030.
    assert res.min_design_factor == pytest.approx(0.953, abs=0.002)


def test_cementing_aade_example3_unchanged():
    j55 = build_casing("J55", od_in=13.375, weight_ppf=54.5)
    td = 2_500.0
    res = check_collapse(j55, fluid_column_profile(16.0, td), td,
                         internal=fluid_column_profile(8.5, td))
    assert res.max_load == pytest.approx(975.0)
    assert res.min_design_factor == pytest.approx(1.16, abs=0.005)


def test_full_evacuation_unchanged_by_edition(l80_7_29):
    external = fluid_column_profile(10.0, TD)
    a = check_collapse(l80_7_29, external, TD)
    b = check_collapse(l80_7_29, external, TD, edition="bulletin_1994")
    assert a.rating == b.rating == 7_030.0
    assert a.min_design_factor == pytest.approx(b.min_design_factor)
    assert a.max_load == pytest.approx(5_200.0)


def test_internal_pressure_with_tension_adds_both(l80_7_29):
    from digitalmodel.well.tubulars.casing_design import (
        api_round_pressure_psi, collapse_pressure_under_tension)
    external, internal = _ex1_profiles()
    both = check_collapse(l80_7_29, external, TD, internal=internal,
                          weight_ppf=29.0)
    pi_only = check_collapse(l80_7_29, external, TD, internal=internal)
    assert both.min_design_factor <= pi_only.min_design_factor
    z = both.governing_depth_ft
    sa = 29.0 * (TD - z) / l80_7_29.metal_area_in2
    expected = api_round_pressure_psi(collapse_pressure_under_tension(
        7.0, l80_7_29.wt_in, 80_000.0, sa + float(internal.at(z)))[0])
    assert both.rating == pytest.approx(expected)


def test_numpy_int_td_and_int_pressures(l80_7_29):
    external = PressureProfile((np.int32(0), np.int32(10_000)),
                               (np.int32(0), np.int32(10_020)))
    internal = PressureProfile((np.int32(0), np.int32(10_000)),
                               (np.int32(0), np.int32(3_000)))
    res = check_collapse(l80_7_29, external, np.int32(10_000),
                         internal=internal)
    assert res.min_design_factor == pytest.approx(6_940.0 / 7_020.0)


def test_nan_internal_pressure_rejected(l80_7_29):
    external, _ = _ex1_profiles()
    internal = PressureProfile((0.0, TD), (0.0, math.nan))
    with pytest.raises(ValueError):
        check_collapse(l80_7_29, external, TD, internal=internal)


def test_unknown_edition_rejected(l80_7_29):
    external, internal = _ex1_profiles()
    with pytest.raises(ValueError, match="edition"):
        check_collapse(l80_7_29, external, TD, internal=internal,
                       edition="2008")
