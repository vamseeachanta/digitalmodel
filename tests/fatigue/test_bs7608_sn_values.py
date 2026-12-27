"""BS 7608 in-air design intercepts and slopes (stress range in MPa)."""

import math

import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve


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
    # BS 7608:2014 clause 16.4: slope m + 2 below Nov = 5e7 for B to W1 (#5230).
    assert curve.n_transition == 5e7
    assert curve.m2 == curve.m1 + 2


# Switch at 5e7 cycles, MPa. Round the calculated value directly.
# Class E with the Table 9 intercept gives 27.4648, not the old 27.5641.
@pytest.mark.parametrize(
    "curve_class,sov_rounded,sov_calc,m2,log_a2",
    [
        ("B", 67, 66.8740, 6.0, 18.65051),
        ("D", 31, 31.1657, 5.0, 15.16735),
        ("E", 27, 27.4648, 5.0, 14.89285),
        ("F", 23, 23.2814, 5.0, 14.53402),
        ("G", 17, 16.9959, 5.0, 13.85069),
        ("W1", 12, 12.3115, 5.0, 13.15052),
    ],
)
def test_bs7608_slope_change_at_5e7(
    curve_class, sov_rounded, sov_calc, m2, log_a2
):
    """Sov = (10**log_a1 / 5e7)**(1/m1); e.g. D: (10**12.18 / 5e7)**(1/3)
    = 30271.2**(1/3) = 31.166 MPa, Table 18 gives 31 (#5230)."""
    curve = get_library_curve(f"BS7608:{curve_class}:air")
    assert curve.switch_stress == pytest.approx(sov_calc, abs=1e-4)
    assert round(curve.switch_stress) == sov_rounded
    assert curve.m2 == m2
    assert curve.log_a2 == pytest.approx(log_a2, abs=1e-5)
    assert curve.cycles(curve.switch_stress) == pytest.approx(5e7)


@pytest.mark.parametrize(
    "curve_class,stress_mpa,expected_cycles,before_5230",
    [
        # D at 50 MPa, between Sov (31.17) and Soc (53.29): first segment,
        # N = 10**12.18 / 50**3 = 1.513561e12 / 1.25e5 = 1.210849e7.
        # Before #5230: 10**15.63 / 50**5 = 1.365054e7 (1.13 times).
        ("D", 50.0, 12_108_490, 13_650_545),
        # D at 20 MPa, below Sov: N = 5e7 * (31.1657 / 20)**5 = 4.594131e8.
        # Before #5230: 10**15.63 / 20**5 = 1.333061e9 (2.90 times).
        ("D", 20.0, 459_413_076, 1_333_060_996),
        # B at 40 MPa, below Sov: N = 5e7 * (66.8740 / 40)**6 = 1.091830e9.
        # Before #5230: 10**17.01 / 40**5 = 9.993096e8 (0.92 times).
        ("B", 40.0, 1_091_830_067, 999_309_563),
    ],
)
def test_bs7608_variable_amplitude_life_hand_calculation(
    curve_class, stress_mpa, expected_cycles, before_5230
):
    curve_id = f"BS7608:{curve_class}:air"
    expected = pytest.approx(expected_cycles, rel=1e-6)
    assert get_library_curve(curve_id).cycles(stress_mpa) == expected
    assert calculate_endurance(get_curve(curve_id), stress_mpa) == expected
    assert get_library_curve(curve_id).cycles(stress_mpa) != pytest.approx(
        before_5230, rel=1e-3)


def test_bs7608_class_b_free_corrosion_is_downgraded_to_class_c():
    """BS 7608:2014 16.3.4 / Table 20: plain-steel class B is downgraded to
    class C, then life / 3: log a = 13.6262 - log10(3) = 13.14908, m = 3.5.
    At 100 MPa: N = 10**13.149079 / 100**3.5 = 1.409544e13 / 1e7 = 1.409544e6;
    Table 20 gives C2 = 1.41e13. Before #5230: 10**(15 - log10 3) / 100**4
    = 3.3333e6 (2.36 times)."""
    curve = get_library_curve("BS7608:B:free_corrosion")
    assert curve.m1 == 3.5
    assert curve.log_a1 == pytest.approx(13.14908, abs=1e-5)
    assert curve.cycles(100.0) == pytest.approx(1_409_544, rel=1e-6)
    assert curve.cycles(100.0) == pytest.approx(1.41e13 / 100.0**3.5, rel=0.005)


def test_class_c_variable_amplitude_knee_in_both_library_apis():
    record = get_library_curve("BS7608:C:air")
    # BS 7608:2014+A1:2015, clause 16.4, variable-amplitude loading, Class C in air only.
    assert record.n_transition == 5e7
    assert record.m2 == 5.5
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
        # S1 free corrosion refuses to run (#4265): test_sn_constants_4265.py.
    ],
)
def test_bs7608_free_corrosion(curve_class, log_a1, cycles_at_50_mpa):
    curve = get_library_curve(f"BS7608:{curve_class}:free_corrosion")
    assert curve.m1 == 3
    assert curve.log_a1 == pytest.approx(log_a1)
    assert curve.m2 is None and curve.log_a2 is None
    assert curve.cycles(50) == pytest.approx(cycles_at_50_mpa, abs=1, rel=0)
