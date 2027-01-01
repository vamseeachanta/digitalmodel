"""#9689 (F36): MSF uses the Youd et al. (2001) Eq. 24 constant 10**2.24.

Caltrans Geotechnical Manual, Liquefaction Evaluation (January 2020)
prints MSF 1.19 at Mw 7.0 in Appendix A, Step 10 (p. 14). Appendix B,
Step 7 (p. 19) gives 0.97 at Mw 7.6 and attributes the formula to
Youd et al. (2001), Eq. 24.

By hand: 10**2.24 = 173.780083; 7**2.56 = 145.697 -> MSF(7.0) = 1.192749;
7.5**2.56 = 173.843 -> MSF(7.5) = 0.999639;
7.6**2.56 = 179.839 -> MSF(7.6) = 0.966312. The module used 174 (1.194258, 1.000904, 0.967534).
"""

import datetime
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.geotechnical.liquefaction import (
    assess_liquefaction,
    magnitude_scaling_factor,
)


@pytest.mark.parametrize("mw, msf, printed", [
    (7.0, 1.192749, 1.19), (7.5, 0.999639, None), (7.6, 0.966312, 0.97)])
def test_msf_hand_values(mw, msf, printed):
    assert magnitude_scaling_factor(mw) == pytest.approx(msf, abs=5e-7)
    assert magnitude_scaling_factor(mw) == pytest.approx(10**2.24 / mw**2.56, rel=1e-12)
    if printed is not None:  # Caltrans rounds both worked examples to two decimals.
        assert round(magnitude_scaling_factor(mw), 2) == printed


def test_msf_numpy_and_exact_types_agree():
    expected = 10**2.24 / 7.0**2.56
    for value in (7, np.int32(7), np.int64(7), np.float32(7.0), np.array(7.0),
                  Decimal("7"), Fraction(7, 1), Decimal("7.0")):
        assert magnitude_scaling_factor(value) == pytest.approx(expected, rel=1e-12)
    # Built the way a caller builds it: 15 steps of 0.5 is exactly 7.5.
    assert magnitude_scaling_factor(sum([0.5] * 15)) == pytest.approx(
        10**2.24 / 7.5**2.56, rel=1e-12)


@pytest.mark.parametrize("mw", [1e-200, 1e200, 5e-324, 1.7976931348623157e308, 10**400])
def test_msf_out_of_float_range_is_value_error(mw):
    with pytest.raises(ValueError, match="magnitude"):
        magnitude_scaling_factor(mw)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), float("nan"), float("inf"), None, "7.0", 7 + 0j,
    np.timedelta64(1, "ns"), datetime.timedelta(seconds=7),
    datetime.datetime(2026, 1, 1), np.ma.masked, 0.0, -7.0,
])
def test_msf_refuses_non_magnitudes(bad):
    with pytest.raises(ValueError):
        magnitude_scaling_factor(bad)


def test_assess_uses_youd_constant():
    layer = {"depth_m": 6.0, "sigma_v_kpa": 110.0, "sigma_v_eff_kpa": 70.0, "N1_60cs": 15.0}
    result = assess_liquefaction(0.25, 7.0, [layer])
    assert result.msf == pytest.approx(1.192749, abs=5e-7)
    # FS 0.784571809 with 174; times 10**2.24 / 174 -> 0.783580.
    assert result.governing_factor_of_safety == pytest.approx(0.783580, abs=5e-7)
    with pytest.raises(ValueError, match="magnitude"):
        assess_liquefaction(0.25, 1e200, [layer])
    with pytest.raises(ValueError, match="magnitude"):
        assess_liquefaction(0.25, np.timedelta64(7, "ns"), [layer])
