# ABOUTME: check_collapse with internal pressure (issue #6015): API TR 5C3 2015
# ABOUTME: Addendum (Sa + Pi in Ypa) by default, Bulletin 5C3 1994 Formula 9 opt-in.
"""Collapse design factor with a non-zero internal pressure.

Published values (Wu and Liu, AADE-19-NTCE-041, 2019), kept apart from the
module's own results:

* Example 1: 7 in 29 lb/ft L80, Po = 10020 psi, Pi = 3000 psi,
  Sa = -3000 psi (pp. 2-3). Bulletin 5C3 (1994) Formula 9 with the table
  rating 7020 psi: SFc = 7020 / [10020 - (1 - 2 x 0.408/7) x 3000] = 0.953.
* Example 2 applies the 2015 method to the same case: Sa + Pi = -3000 + 3000
  = 0, so Ypa = Yp = 80000 psi and SFc = 7020 / (10020 - 3000) = 1.00.
* Example 3: 13-3/8 in 54.5 lb/ft J55 cementing (p. 5). 1.15 is the
  required minimum SFc, not a result. Po - Pi = 0.052 x 2500 x (16 - 8.5)
  = 975 psi; Sa + Pi = -9935 + 1105 = -8830 psi keeps the table rating
  1130 psi, so SFc = 1130/975 = 1.158974 -> 1.16, above 1.15.

Module results for modified cases (not published): ``check_collapse`` has no
axial-stress input beyond string weight, so with no weight Sa = 0.
* Example 1 with Sa = 0: (Sa + Pi)/Yp = 3000/80000, Ypa = 78457.80 psi,
  plastic rating 6935.54 psi (unrounded), DF = 6935.54/7020 = 0.98797.
* Example 3 with Sa = 0: Sa + Pi = +1105 psi, transition rating 1128.78 psi,
  DF = 1128.78/975 = 1.157723 -> 1.16, the same 2-decimal value as the
  paper's 1130/975 = 1.158974, and above the 1.15 minimum.

A rating that varies with depth is kept at full precision (PR #6075 review):
rounding it to 10 psi made the verdict depend on the depth grid.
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
    assert res.rating == pytest.approx(6_935.541594, rel=1e-9)
    assert res.min_design_factor == pytest.approx(0.987968888, rel=1e-8)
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
    # Module result for Sa + Pi = +1105 psi. The paper (Sa + Pi = -8830 psi)
    # gets 1130/975 = 1.158974; its 1.15 is the required minimum.
    assert res.rating == pytest.approx(1_128.780014, rel=1e-8)
    assert res.min_design_factor == pytest.approx(1.157723091, rel=1e-8)
    assert round(res.min_design_factor, 2) == round(1_130.0 / 975.0, 2) == 1.16
    assert res.passes is (res.min_design_factor >= 1.15)


def test_full_evacuation_unchanged_by_edition(l80_7_29):
    external = fluid_column_profile(10.0, TD)
    a = check_collapse(l80_7_29, external, TD)
    b = check_collapse(l80_7_29, external, TD, edition="bulletin_1994")
    assert a.rating == b.rating == 7_030.0
    assert a.min_design_factor == pytest.approx(b.min_design_factor)
    assert a.max_load == pytest.approx(5_200.0)


def test_internal_pressure_with_tension_adds_both(l80_7_29):
    """Peak net load at 5000 ft, where both Sa and Pi derate the rating.

    Area = pi x 0.408 x (7 - 0.408) = 8.449427 in2; Sa = 29 x 5000 / area
    = 17160.93 psi; Pi = 1500 psi. Hand plastic ratings (DEA-130 A, B, C at
    Ypa): Sa + Pi = 18660.93 -> Ypa 69020.20, rating 6356.84 psi; Pi alone
    -> Ypa 79239.45, rating 6981.34 psi. Net load 7000 - 1500 = 5500 psi.
    """
    external = PressureProfile((0.0, 5_000.0, TD), (0.0, 7_000.0, 3_000.0))
    internal = PressureProfile((0.0, TD), (0.0, 3_000.0))
    both = check_collapse(l80_7_29, external, TD, internal=internal,
                          weight_ppf=29.0)
    pi_only = check_collapse(l80_7_29, external, TD, internal=internal)
    assert both.governing_depth_ft == pi_only.governing_depth_ft == 5_000.0
    assert both.rating == pytest.approx(6_356.841342, rel=1e-9)
    assert pi_only.rating == pytest.approx(6_981.342654, rel=1e-9)
    assert both.min_design_factor == pytest.approx(6_356.841342 / 5_500.0, rel=1e-9)
    assert pi_only.min_design_factor == pytest.approx(6_981.342654 / 5_500.0, rel=1e-9)


@pytest.mark.parametrize("internal", [
    PressureProfile((0.0, TD), (0.0, 4_000.0)),
    PressureProfile((0.0, 60.0, TD), (0.0, 24.0, 4_000.0)),
], ids=["two-anchor", "redundant-60ft-anchor"])
def test_redundant_anchor_does_not_change_verdict(l80_7_29, internal):
    """Review repro 1: Po - Pi = 6388 - 0.08z; minimum DF at the surface.

    Unrounded rating at Pi = 0 is 7025.59786 psi; 7025.59786/6388 = 1.099812
    < 1.10, so both profiles fail. The 10 psi rounded rating passed the
    two-anchor profile (7020/6380 = 1.100313 at 100 ft).
    """
    external = PressureProfile((0.0, TD), (6_388.0, 9_588.0))
    res = check_collapse(l80_7_29, external, TD, internal=internal)
    assert res.governing_depth_ft == 0.0
    assert res.min_design_factor == pytest.approx(1.099811813, rel=1e-8)
    assert res.max_load == pytest.approx(6_388.0)
    assert not res.passes


@pytest.mark.parametrize("internal", [
    PressureProfile((0.0, TD), (0.0, 3_000.0)),
    PressureProfile((0.0, 60.0, TD), (0.0, 18.0, 3_000.0)),
], ids=["two-anchor", "redundant-60ft-anchor"])
def test_zero_surface_profile_fails_just_under_limit(l80_7_29, internal):
    """Review repro 2: bottom Po 9308 psi; 6935.54159/6308 = 1.099483 fails
    (the rounded 6940/6308 = 1.100190 passed)."""
    external = PressureProfile((0.0, TD), (0.0, 9_308.0))
    res = check_collapse(l80_7_29, external, TD, internal=internal)
    assert res.governing_depth_ft == TD
    assert res.min_design_factor == pytest.approx(1.099483449, rel=1e-8)
    assert not res.passes


def test_max_load_is_string_maximum_not_load_at_governing_depth(l80_7_29):
    """Net load 6000 psi at the surface, 5900 psi at TD; Pi 0 -> 6000 psi.

    Surface: 7025.59786/6000 = 1.170933. TD: Ypa at 6000/80000 is 76831.07,
    rating 6839.18696; 6839.18696/5900 = 1.159184 governs. max_load stays
    6000 psi; the governing load is 5900 psi.
    """
    external = PressureProfile((0.0, TD), (6_000.0, 11_900.0))
    internal = PressureProfile((0.0, TD), (0.0, 6_000.0))
    res = check_collapse(l80_7_29, external, TD, internal=internal)
    assert res.governing_depth_ft == TD
    assert res.min_design_factor == pytest.approx(1.159184230, rel=1e-8)
    assert res.max_load == pytest.approx(6_000.0)
    assert res.governing_load == pytest.approx(5_900.0)
    assert res.as_dict()["governing_load"] == pytest.approx(5_900.0)


def test_published_example2_rating_at_zero_effective_axial_stress():
    """AADE Example 2 uses Sa + Pi = -3000 + 3000 = 0, so the rating is the
    uniaxial one: 7025.59786 psi unrounded, 7020 psi in the paper's table.
    Published SFc = 7020/(10020 - 3000) = 1.00; module rating gives 1.0008."""
    from digitalmodel.well.tubulars.casing_design import (
        collapse_pressure_under_tension)
    rating, regime = collapse_pressure_under_tension(7.0, 0.408, 80_000.0,
                                                     -3_000.0 + 3_000.0)
    assert regime == "plastic"
    assert rating == pytest.approx(7_025.597860, rel=1e-9)
    assert 7_020.0 / (10_020.0 - 3_000.0) == pytest.approx(1.00)
    assert rating / 7_020.0 == pytest.approx(1.00, abs=0.001)


def test_numpy_int_td_and_int_pressures(l80_7_29):
    external = PressureProfile((np.int32(0), np.int32(10_000)),
                               (np.int32(0), np.int32(10_020)))
    internal = PressureProfile((np.int32(0), np.int32(10_000)),
                               (np.int32(0), np.int32(3_000)))
    res = check_collapse(l80_7_29, external, np.int32(10_000),
                         internal=internal)
    assert res.min_design_factor == pytest.approx(0.987968888, rel=1e-8)


def test_nan_external_pressure_rejected(l80_7_29):
    _, internal = _ex1_profiles()
    external = PressureProfile((0.0, TD), (math.nan, 10_020.0))
    with pytest.raises(ValueError):
        check_collapse(l80_7_29, external, TD, internal=internal)


def test_pressure_step_at_duplicate_depth_is_refused():
    # PR #6075: interpolation lost the 9,350 psi peak and reported a pass.
    with pytest.raises(ValueError, match="depths_ft"):
        PressureProfile((0.0, 5_000.0, 5_000.0, TD),
                        (3_000.0, 9_350.0, 3_000.0, 3_000.0))


@pytest.mark.parametrize("depth", [math.nan, math.inf])
def test_nonfinite_anchor_depth_is_refused(depth):
    with pytest.raises(ValueError, match="depths_ft"):
        PressureProfile((0.0, depth), (3_000.0, 9_350.0))


def test_pressure_step_with_distinct_depths_retains_peak(l80_7_29):
    external = PressureProfile((0.0, 5_000.0, 5_000.00001, TD),
                               (3_000.0, 9_350.0, 3_000.0, 3_000.0))
    internal = PressureProfile((0.0, TD), (3_000.0, 3_000.0))
    result = check_collapse(l80_7_29, external, TD, internal=internal)
    assert result.governing_depth_ft == 5_000.0
    assert result.max_load == result.governing_load == 6_350.0
    # Same hand rating as Example 1 with Sa = 0, now at 9,350 - 3,000 psi.
    assert result.min_design_factor == pytest.approx(6_935.541594 / 6_350)
    assert result.required_design_factor == 1.10
    assert not result.passes


@pytest.mark.parametrize("weight, error", [
    (-29.0, ValueError), (math.nan, ValueError), (math.inf, ValueError), (True, TypeError),
])
def test_invalid_weight_rejected(l80_7_29, weight, error):
    external = PressureProfile((0.0, TD), (9_350.0, 3_000.0))
    internal = PressureProfile((0.0, TD), (3_000.0, 3_000.0))
    with pytest.raises(error, match="weight_ppf"):
        check_collapse(l80_7_29, external, TD, internal=internal, weight_ppf=weight)


@pytest.mark.parametrize("weight, expected_df", [(None, 1.092211), (29.0, 0.846028)])
def test_surface_load_fails_with_or_without_hanging_weight(l80_7_29, weight, expected_df):
    """PR #6075 review case, 6,350 psi net at surface and no buoyancy."""
    external = PressureProfile((0.0, TD), (9_350.0, 3_000.0))
    internal = PressureProfile((0.0, TD), (3_000.0, 3_000.0))
    result = check_collapse(l80_7_29, external, TD, internal=internal, weight_ppf=weight)
    assert result.governing_depth_ft == 0.0
    assert result.min_design_factor == pytest.approx(expected_df, abs=5e-7)
    assert not result.passes


def test_buoyancy_derates_surface_load_at_10_ppg(l80_7_29):
    # PR #6075 review. Sa = 29 x 10,000 x (1 - 10/65.4) / 8.449427 psi.
    external = PressureProfile((0.0, TD), (9_350.0, 3_000.0))
    internal = PressureProfile((0.0, TD), (3_000.0, 3_000.0))
    result = check_collapse(l80_7_29, external, TD, internal=internal,
                            weight_ppf=29.0, mud_ppg_for_buoyancy=10.0)
    assert result.governing_depth_ft == 0.0
    assert result.governing_load == 6_350.0
    assert result.min_design_factor == pytest.approx(0.8958, abs=5e-5)
    assert not result.passes


@pytest.mark.parametrize("mud", [65.4, 70.0])
@pytest.mark.parametrize("weight", [29.0, None])
def test_collapse_rejects_buoyancy_mud_at_or_above_steel_density(l80_7_29, mud, weight):
    # At 70 ppg the negative factor previously raised DF to 1.1037 with weight.
    external = PressureProfile((0.0, TD), (9_350.0, 3_000.0))
    internal = PressureProfile((0.0, TD), (3_000.0, 3_000.0))
    with pytest.raises(ValueError, match="mud_ppg"):
        check_collapse(l80_7_29, external, TD, internal=internal,
                       weight_ppf=weight, mud_ppg_for_buoyancy=mud)


@pytest.mark.parametrize("td, error", [
    (0.0, ValueError), (-1.0, ValueError), (True, TypeError), (False, TypeError),
    (math.nan, ValueError), (math.inf, ValueError),
])
def test_invalid_td_rejected_with_explicit_profiles(l80_7_29, td, error):
    external, internal = _ex1_profiles()
    with pytest.raises(error, match="td_ft"):
        check_collapse(l80_7_29, external, td, internal=internal)


def test_collapse_pressure_refuses_zero_yield():
    from digitalmodel.well.tubulars.casing import collapse_pressure
    with pytest.raises(ValueError, match="min_yield_psi"):
        collapse_pressure(7.0, 0.408, 0)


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


@pytest.mark.parametrize("depths", [(0.0, 14_000.0), (0.0, 35.0, 14_000.0)],
                         ids=["two-anchor", "redundant-35ft-anchor"])
def test_low_ypa_refused_with_or_without_redundant_anchor(depths):
    """Review round 3, point 1: 7 in 29 lb/ft J55, Po 3580, Pi 2800 psi,
    net 780 psi everywhere, weight 29 lb/ft to 14000 ft.

    Area = pi x 0.408 x (7 - 0.408) = 8.449427 in2. At the surface
    Sa + Pi = 29 x 14000/8.449427 + 2800 = 50850.60 psi and Ypa = 7524.094
    psi, below the 17302.214 psi where the regime limits are ordered. Main
    (Sa alone, Pi not in Ypa) passes both at the surface: Ypa = 11937.946
    psi, rating 1310 psi, DF 1310/780 = 1.679487. Round 2 of this PR added
    Pi at full precision and split the verdict by anchor (1.114728 pass at
    70 ft, 1.086897 fail at 35 ft); round 3 gave yield collapse (1.058939),
    which round 4 found unjustified. Both profiles now raise.
    """
    pipe = build_casing("J55", od_in=7.0, weight_ppf=29.0)
    po = PressureProfile((0.0, 14_000.0), (3_580.0, 3_580.0))
    pi = PressureProfile(depths, (2_800.0,) * len(depths))
    with pytest.raises(ValueError, match="regime limits"):
        check_collapse(pipe, po, 14_000.0, internal=pi, weight_ppf=29.0)


@pytest.mark.parametrize("pi", [0.0, 50_850.0])
def test_high_internal_pressure_cannot_pass_above_elastic_collapse(pi):
    """Review round 4, point 1: 28 in x 0.4 in J55, D/t 70, Po - Pi = 160 psi.

    Pi = 0: elastic 46950000/(70 x 69^2) = 140.876767 psi, rounded 140 psi;
    140/160 = 0.875 fails. Pi = 50850 psi: Ypa = sqrt(55000^2 - 0.75 x
    50850^2) - 50850/2 = 7525.085 psi. Round 3 forced yield collapse,
    2 x 7525.085 x 69/70^2 = 211.931 psi, DF 1.324569, a pass above the
    elastic limit (DF 0.880480). The check now raises instead.
    """
    pipe = build_casing("J55", od_in=28.0, wt_in=0.4)
    inside = PressureProfile((0.0, TD), (pi, pi))
    outside = PressureProfile((0.0, TD), (pi + 160.0, pi + 160.0))
    if pi == 0.0:
        res = check_collapse(pipe, outside, TD, internal=inside)
        assert res.rating == 140.0
        assert res.min_design_factor == pytest.approx(0.875)
        assert not res.passes
    else:
        with pytest.raises(ValueError, match="regime limits"):
            check_collapse(pipe, outside, TD, internal=inside)


def test_weight_alone_reaching_low_ypa_is_refused():
    """Review round 4, point 2: 7 in 29 lb/ft J55, Po 780 psi, Pi 0, weight
    to 14800 ft. Surface Sa = 29 x 14800/8.449427 = 50796.347 psi, Ypa =
    7613.921 psi. Main gave 880/780 = 1.128205 (pass at 74 ft); round 3 gave
    835.833245/780 = 1.071581 (fail at 0 ft). Ypa reaches 17302.214 psi at
    Sa = 44268.408 psi, a hanging length of 12898.02 ft, so a 12000 ft
    string keeps ordered limits and is still evaluated.
    """
    pipe = build_casing("J55", od_in=7.0, weight_ppf=29.0)
    with pytest.raises(ValueError, match="regime limits"):
        check_collapse(pipe, PressureProfile((0.0, 14_800.0), (780.0, 780.0)),
                       14_800.0, weight_ppf=29.0)
    ok = check_collapse(pipe, PressureProfile((0.0, 12_000.0), (780.0, 780.0)),
                        12_000.0, weight_ppf=29.0)
    assert ok.governing_depth_ft == 0.0
    assert ok.rating == pytest.approx(2_335.285114, rel=1e-8)
    assert ok.passes


@pytest.mark.parametrize("yp", [7_524.094, 7_651.0, 10_000.0, 15_000.0,
                                17_302.0])
@pytest.mark.parametrize("dt", [10.0, 17.156863, 30.0, 70.0])
def test_collapse_pressure_refuses_overlapping_regimes_at_every_dt(yp, dt):
    """Below 17302.214 psi the regime limits have no root or are out of
    order; no regime is chosen at any D/t, including the yield regime."""
    from digitalmodel.well.tubulars.casing import collapse_pressure
    with pytest.raises(ValueError, match="regime limits"):
        collapse_pressure(7.0, 7.0 / dt, yp)


def test_collapse_pressure_just_above_threshold_and_unusual_yields():
    from digitalmodel.well.tubulars.casing import collapse_pressure
    assert collapse_pressure(7.0, 0.408, 17_303.0)[1] == "yield"
    assert collapse_pressure(7.0, 0.408, np.int32(80_000)) == pytest.approx(
        (7_025.597860, "plastic"))
    with pytest.raises(ValueError):
        collapse_pressure(7.0, 0.408, math.nan)


@pytest.mark.parametrize("yp", [40_000.0, 55_000.0, 80_000.0, 110_000.0,
                                125_000.0, 150_000.0])
@pytest.mark.parametrize("dt", [10.0, 17.156863, 25.0, 35.0, 50.0])
def test_real_grades_unchanged_by_regime_guard(yp, dt):
    from digitalmodel.well.tubulars.casing import collapse_pressure
    p, _ = collapse_pressure(7.0, 7.0 / dt, yp)
    assert math.isfinite(p) and p > 0.0


@pytest.mark.parametrize("depths", [(0.0, TD), (0.0, 7_370.0, TD)],
                         ids=["two-anchor", "redundant-7370ft-anchor"])
def test_minimum_found_at_plastic_transition_crossing(depths):
    """Review round 5, point 1: 7 in 20 lb/ft J55, constant Pi 1000 psi,
    weight 20 lb/ft to 10000 ft, Po kinked at 7000 and 7500 ft.

    D/t = 7/0.272 = 25.735294; area = pi x 0.272 x 6.728 = 5.749165 in2.
    Sa + Pi = 20 (10000 - z)/5.749165 + 1000 puts the plastic/transition
    limit at D/t at z = 7369.369 ft (Ypa 49217.166 psi), where the two
    formulas meet at 2138.331813 psi. Load there 1943.974754 psi, so the
    minimum DF is 1.099979 and the string fails 1.10. Round 4 found 7350 ft,
    1.100090, pass with two anchors and 7370 ft, 1.099982, fail with three.
    """
    pipe = build_casing("J55", od_in=7.0, weight_ppf=20.0)
    po = PressureProfile((0.0, 7_000.0, 7_500.0, TD),
                         (1_000.0, 2_929.2, 2_949.2, 2_949.2))
    pi = PressureProfile(depths, (1_000.0,) * len(depths))
    r = check_collapse(pipe, po, TD, internal=pi, weight_ppf=20.0)
    assert r.governing_depth_ft == pytest.approx(7_369.369, abs=1e-3)
    assert r.rating == pytest.approx(2_138.331813, rel=1e-9)
    assert r.governing_load == pytest.approx(1_943.974754, rel=1e-9)
    assert r.min_design_factor == pytest.approx(1.099979, abs=1e-6)
    assert not r.passes


@pytest.mark.parametrize("edition", ["tr5c3_2015", "bulletin_1994"])
@pytest.mark.parametrize("grade,od,ppf,po_top,pi_top", [
    ("J55", 7.0, 20.0, 1_000.0, 1_000.0),
    ("J55", 7.0, 29.0, 2_000.0, 500.0),
    ("L80", 7.0, 29.0, 3_000.0, 1_500.0),
])
def test_minimum_matches_dense_search(edition, grade, od, ppf, po_top,
                                      pi_top):
    """The grid plus regime crossings matches a 4001-point dense search."""
    from digitalmodel.well.tubulars.casing_design import (
        collapse_pressure_under_tension)
    pipe = build_casing(grade, od_in=od, weight_ppf=ppf)
    po = PressureProfile((0.0, 6_000.0, TD), (po_top, 3_200.0, 5_400.0))
    pi = PressureProfile((0.0, TD), (pi_top, pi_top))
    r = check_collapse(pipe, po, TD, internal=pi, weight_ppf=ppf,
                       edition=edition)
    z = np.linspace(0.0, TD, 4001)
    pa = 1.0 if edition == "tr5c3_2015" else 0.0
    dt = pipe.od_in / pipe.wt_in
    net = po.at(z) - (pi.at(z) if pa else (1.0 - 2.0 / dt) * pi.at(z))
    sa = ppf * (TD - z) / pipe.metal_area_in2
    rating = np.array([collapse_pressure_under_tension(
        pipe.od_in, pipe.wt_in, pipe.grade.min_yield_psi,
        float(s + pa * p))[0] for s, p in zip(sa, pi.at(z))])
    loaded = net > 0.0
    dense = float(np.min(rating[loaded] / net[loaded]))
    assert r.min_design_factor <= dense * (1.0 + 1e-12)


def test_integer_yield_reaches_constants_as_python_float(monkeypatch):
    """Review round 5, point 2: with NumPy 1.x on Windows the default int is
    int32, so np.int32(80000) ** 2 wraps to 2105032704 and ** 3 to
    1243611136, giving 6699.766887 psi instead of 7025.597860 psi. On Linux
    the power promotes to int64, so the value test alone cannot see it;
    check that the constants receive a Python float."""
    import importlib
    casing_mod = importlib.import_module("digitalmodel.well.tubulars.casing")
    seen = []
    real = casing_mod._collapse_constants

    def spy(yp):
        seen.append(type(yp))
        return real(yp)

    monkeypatch.setattr(casing_mod, "_collapse_constants", spy)
    for y in (np.int32(80_000), np.int64(80_000), 80_000, np.float32(80_000)):
        p, regime = casing_mod.collapse_pressure(7.0, 0.408, y)
        assert (p, regime) == pytest.approx((7_025.597860, "plastic"))
    assert seen == [float] * 4
