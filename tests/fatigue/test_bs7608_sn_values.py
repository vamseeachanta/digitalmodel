"""BS 7608 in-air design intercepts and slopes (stress range in MPa)."""

import pytest

from digitalmodel.fatigue.sn_library import get_library_curve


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
        pytest.param("W1", 3.0, 10.9699, marks=pytest.mark.xfail(strict=True, reason="library W1 log a1 11.08 differs from the design value; issue #4250")),
        pytest.param("S1", 5.0, 16.3010, marks=pytest.mark.xfail(strict=True, reason="library S1 carries class D values; issue #4250")),
    ],
)
def test_bs7608_in_air_design_parameters(curve_class, m, design_log_a1):
    curve = get_library_curve(f"BS7608:{curve_class}:air")
    assert curve.m1 == m
    # Preserve existing coarse precision (B differs by 0.0055); reject means.
    assert curve.log_a1 == pytest.approx(design_log_a1, rel=0, abs=0.006)


# Second branch (m2 = 5) must meet the first branch at N = 1e7 cycles.
# Im and Choung (2021), Table 11, gives class C log a2 = 16.4654.
@pytest.mark.parametrize("curve_class", ["B", "C", "D", "E", "F", "F2", "G", "G2"])
def test_bs7608_branches_meet_at_1e7_cycles(curve_class):
    curve = get_library_curve(f"BS7608:{curve_class}:air")
    knee_from_first = (curve.log_a1 - 7.0) / curve.m1
    knee_from_second = (curve.log_a2 - 7.0) / curve.m2
    assert knee_from_second == pytest.approx(knee_from_first, rel=0, abs=0.005)
