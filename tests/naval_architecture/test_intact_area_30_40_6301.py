"""check_intact_stability applies every IS Code Part A 2.2 criterion (#6301).

Values only, from IMO MSC.267(85), 2008 IS Code, Part A 2.2.1 to 2.2.4:
area to 30 deg 0.055 m-rad; area to 40 deg (or the flooding angle if less)
0.090 m-rad; area 30-40 deg (or 30 deg to the flooding angle) 0.030 m-rad;
GZ 0.20 m at a heel of 30 deg or more; maximum GZ at 25 deg or more;
initial GM 0.15 m. 46 CFR 170.173(b)(6) gives 5.6 ft-deg (0.0300 m-rad)
for the 30-40 deg area.

Every area below is worked by hand with trapezoids in m-deg, then divided
by 180/pi to give m-rad.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture import floating_platform_stability as fps

DEG_PER_RAD = 180.0 / math.pi
CALM = fps.WindHeelResult(0.0, 0.0, 0.0, True)

# Issue #6301 curve (deg, m).
ISSUE_CURVE = [(0, 0), (10, 0.15), (20, 0.30), (25, 0.36), (30, 0.30), (35, 0.05), (40, 0.0)]
# Area 0-30 deg: 10*0.15/2 + 10*(0.15+0.30)/2 + 5*(0.30+0.36)/2 + 5*(0.36+0.30)/2
AREA_0_30_M_DEG = 0.75 + 2.25 + 1.65 + 1.65  # 6.3
# Area 30-40 deg: 5*(0.30+0.05)/2 + 5*(0.05+0.0)/2
AREA_30_40_M_DEG = 0.875 + 0.125  # 1.0

# Same up to 30 deg, but GZ holds up beyond it.
GOOD_CURVE = ISSUE_CURVE[:5] + [(35, 0.25), (40, 0.20)]
# Area 30-40 deg: 5*(0.30+0.25)/2 + 5*(0.25+0.20)/2
GOOD_30_40_M_DEG = 1.375 + 1.125  # 2.5


@pytest.mark.parametrize("platform", ["barge", "fpso"])
def test_issue_case_fails_only_the_30_40_area(platform):
    wind = fps.compute_wind_heel(0.504, 100, 5, 1000, 1.0)
    r = fps.check_intact_stability(platform, 0.8, ISSUE_CURVE, wind)

    assert r.area_0_to_30 == pytest.approx(AREA_0_30_M_DEG / DEG_PER_RAD)  # 0.10996
    assert r.area_0_to_40 == pytest.approx(
        (AREA_0_30_M_DEG + AREA_30_40_M_DEG) / DEG_PER_RAD
    )  # 0.12741
    assert r.area_30_to_40 == pytest.approx(AREA_30_40_M_DEG / DEG_PER_RAD)  # 0.01745
    # Every other criterion is met.
    assert r.area_0_to_30 >= 0.055 and r.area_0_to_40 >= 0.090
    assert r.gz_at_30deg == pytest.approx(0.30) and r.gz_at_or_beyond_30_m >= 0.20
    assert r.heel_at_max_gz == 25.0 and r.max_gz_m == pytest.approx(0.36)
    assert r.gm_m >= 0.15 and r.wind_criterion_ok
    # ...and only the 30-40 deg area, 0.01745 < 0.030 m-rad, fails.
    assert r.area_30_to_40 < 0.030
    assert r.intact is False


@pytest.mark.parametrize("platform", ["barge", "fpso"])
def test_same_curve_with_30_40_area_restored_passes(platform):
    r = fps.check_intact_stability(platform, 0.8, GOOD_CURVE, CALM)
    assert r.area_30_to_40 == pytest.approx(GOOD_30_40_M_DEG / DEG_PER_RAD)  # 0.04363
    assert r.area_0_to_40 == pytest.approx(8.8 / DEG_PER_RAD)
    assert r.intact is True


def test_criteria_rows_carry_the_is_code_30_40_limit():
    for pt in (fps.PlatformType.FPSO, fps.PlatformType.BARGE):
        assert fps.STABILITY_CRITERIA[pt].min_area_30_to_40 == 0.03
        assert fps.STABILITY_CRITERIA[pt].gz_at_or_beyond_30 is True
    # Uncited rows (#6239) set no 30-40 deg limit and keep GZ at 30 deg.
    for pt in (fps.PlatformType.SEMISUB, fps.PlatformType.SPAR, fps.PlatformType.TLP):
        assert fps.STABILITY_CRITERIA[pt].min_area_30_to_40 is None
        assert fps.STABILITY_CRITERIA[pt].gz_at_or_beyond_30 is False


def _barge_with_gz40(gz40):
    return fps.check_intact_stability("barge", 0.8, ISSUE_CURVE[:5] + [(40, gz40)], CALM)


def test_30_40_area_at_the_limit_passes_and_just_below_fails():
    # One straight segment 30-40 deg: area = 10*(0.30+gz40)/2 m-deg = 0.030 m-rad.
    gz40 = 2 * 0.030 * DEG_PER_RAD / 10 - 0.30  # 0.043775 m
    at_limit = _barge_with_gz40(gz40)
    assert at_limit.area_30_to_40 == pytest.approx(0.030)
    assert at_limit.intact is True
    assert _barge_with_gz40(gz40 - 1e-4).intact is False


def test_flooding_angle_below_40_ends_both_areas():
    no_flooding = fps.check_intact_stability("barge", 0.8, GOOD_CURVE, CALM)
    assert no_flooding.area_limit_deg == 40.0 and no_flooding.intact is True

    # Flooding at 35 deg: area 30-35 = 5*(0.30+0.25)/2 = 1.375 m-deg = 0.02400 m-rad.
    r = fps.check_intact_stability("barge", 0.8, GOOD_CURVE, CALM, flooding_angle_deg=35)
    assert r.area_limit_deg == 35.0 and r.flooding_angle_deg == 35.0
    assert r.area_30_to_40 == pytest.approx(1.375 / DEG_PER_RAD)
    assert r.area_0_to_40 == pytest.approx((6.3 + 1.375) / DEG_PER_RAD)  # 0.13395, meets 0.090
    assert r.intact is False


def test_flooding_angle_between_samples_is_interpolated():
    # GZ(37) = 0.25 - 0.05*2/5 = 0.23 m; area 35-37 = 2*(0.25+0.23)/2 = 0.48 m-deg.
    r = fps.check_intact_stability("barge", 0.8, GOOD_CURVE, CALM, flooding_angle_deg=37.0)
    assert r.area_30_to_40 == pytest.approx((1.375 + 0.48) / DEG_PER_RAD)  # 0.03238
    assert r.intact is True


def test_flooding_angle_at_or_above_40_changes_nothing():
    base = fps.check_intact_stability("barge", 0.8, ISSUE_CURVE, CALM)
    for angle in (40.0, 55.0):
        r = fps.check_intact_stability("barge", 0.8, ISSUE_CURVE, CALM, flooding_angle_deg=angle)
        assert r.area_30_to_40 == pytest.approx(base.area_30_to_40)
        assert r.area_0_to_40 == pytest.approx(base.area_0_to_40)
        assert r.intact is base.intact is False


def test_curve_beyond_flooding_is_not_counted():
    # Largest GZ at 45 deg; flooding at 35 deg leaves the maximum at 25 deg.
    curve = GOOD_CURVE + [(45, 0.50), (60, 0.0)]
    assert fps.check_intact_stability("barge", 0.8, curve, CALM).heel_at_max_gz == 45
    r = fps.check_intact_stability("barge", 0.8, curve, CALM, flooding_angle_deg=35)
    assert r.heel_at_max_gz == 25 and r.max_gz_m == pytest.approx(0.36)


def test_flooding_below_30_fails():
    r = fps.check_intact_stability("barge", 0.8, GOOD_CURVE, CALM, flooding_angle_deg=20)
    assert r.area_30_to_40 == 0.0 and r.gz_at_30deg is None
    assert r.intact is False


def test_gz_of_0p20_at_a_heel_beyond_30_meets_2_2_2():
    # GZ(30) = 0.18 m, but 0.24 m at 35 deg.
    curve = [(0, 0), (10, 0.12), (20, 0.16), (30, 0.18), (35, 0.24), (40, 0.22), (50, 0.0)]
    r = fps.check_intact_stability("barge", 0.8, curve, CALM)
    assert r.area_0_to_30 == pytest.approx((0.6 + 1.4 + 1.7) / DEG_PER_RAD)  # 0.06458
    assert r.area_30_to_40 == pytest.approx((1.05 + 1.15) / DEG_PER_RAD)  # 0.03840
    assert r.gz_at_30deg == pytest.approx(0.18)
    assert (r.gz_at_or_beyond_30_m, r.heel_at_gz_beyond_30_deg) == (pytest.approx(0.24), 35.0)
    assert r.intact is True
    # Flooding at 30 deg leaves only GZ(30) = 0.18 m, and no 30-40 area.
    assert fps.check_intact_stability(
        "barge", 0.8, curve, CALM, flooding_angle_deg=30
    ).intact is False


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(gm_m=float("nan")),
        dict(gz_curve=ISSUE_CURVE[:3] + [(25, float("nan"))] + ISSUE_CURVE[4:]),
        dict(gz_curve=[(float("nan"), 0.0)] + ISSUE_CURVE[1:]),
        dict(flooding_angle_deg=float("nan")),
        dict(flooding_angle_deg=float("inf")),
        dict(flooding_angle_deg=0.0),
        dict(flooding_angle_deg=-5.0),
    ],
)
def test_nonfinite_or_invalid_inputs_raise(kwargs):
    args = dict(platform_type="barge", gm_m=0.8, gz_curve=ISSUE_CURVE, wind_result=CALM)
    args.update(kwargs)
    with pytest.raises(ValueError, match="finite"):
        fps.check_intact_stability(**args)


@pytest.mark.parametrize(
    "curve",
    [
        list(reversed(ISSUE_CURVE)),
        [ISSUE_CURVE[0], ISSUE_CURVE[2], ISSUE_CURVE[1]] + ISSUE_CURVE[3:],
        ISSUE_CURVE[:4] + [(25, 0.36)] + ISSUE_CURVE[4:],
    ],
)
def test_unsorted_or_repeated_angles_raise(curve):
    with pytest.raises(ValueError, match="strictly increasing"):
        fps.check_intact_stability("barge", 0.8, curve, CALM)


def test_numpy_inputs_give_the_same_plain_python_result():
    expected = fps.check_intact_stability("barge", 0.8, GOOD_CURVE, CALM, flooding_angle_deg=37.0)
    arr = np.array(GOOD_CURVE, dtype=np.float64)
    wind = fps.WindHeelResult(np.float64(0.0), np.float32(0.0), np.int64(0), np.bool_(True))
    for curve in (arr, [(np.int64(h), np.float32(g)) for h, g in GOOD_CURVE]):
        r = fps.check_intact_stability(
            np.str_("BARGE"), np.float64(0.8), curve, wind, flooding_angle_deg=np.float32(37.0)
        )
        assert r.intact is True and type(r.intact) is bool
        assert r.area_30_to_40 == pytest.approx(expected.area_30_to_40, rel=1e-6)
        for value in (r.area_30_to_40, r.area_0_to_40, r.max_gz_m, r.gm_m, r.area_limit_deg):
            assert type(value) is float


def test_platform_type_enum_is_accepted():
    r = fps.check_intact_stability(fps.PlatformType.BARGE, 0.8, ISSUE_CURVE, CALM)
    assert r.intact is False


def test_uncited_rows_unchanged_by_the_30_40_area():
    # The semisubmersible row sets no 30-40 deg limit; the issue curve's
    # 0.01745 m-rad does not fail it there. GZ at 30 = 0.30 m meets 0.15 m.
    r = fps.check_intact_stability("semisubmersible", 1.0, ISSUE_CURVE, CALM)
    assert r.area_30_to_40 == pytest.approx(AREA_30_40_M_DEG / DEG_PER_RAD)
    assert r.intact is True
