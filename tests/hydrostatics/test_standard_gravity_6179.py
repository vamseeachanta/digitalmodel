"""Default gravity in fluid_column is exact standard gravity (#6179).

Oracle: standard acceleration of gravity g_n = 9.80665 m/s^2, exact
(CODATA 2022; NIST SP 811 Appendix B.8). A second, independent oracle
needs no gravity value: at g_n, 1 lb/US gal over 1 ft gives exactly
12/231 psi, because the US gallon is 231 in^3 and the foot is 12 in.
That holds only when the column gravity matches the g_n inside psi.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrostatics import fluid_column as fc

G_N = 9.80665  # CODATA 2022 / NIST SP 811 B.8, exact


def test_constant_is_exact_standard_gravity():
    assert fc.G_STANDARD == G_N


def test_default_gravity_is_standard_gravity():
    assert fc.hydrostatic_pressure(1000.0, 10.0) == pytest.approx(
        1000.0 * G_N * 10.0, rel=1e-15
    )
    assert fc.seabed_pressure(1000.0, 10.0, surface_pressure=5.0) == pytest.approx(
        5.0 + 1000.0 * G_N * 10.0, rel=1e-15
    )


def test_one_ppg_one_ft_is_12_over_231_psi():
    rise_pa = fc.hydrostatic_pressure(fc.ppg_to_kg_m3(1.0), fc.ft_to_m(1.0))
    assert fc.pa_to_psi(rise_pa) == pytest.approx(12.0 / 231.0, rel=1e-8)


def test_numpy_int32_inputs():
    got = fc.hydrostatic_pressure(np.int32(1000), np.array([0, 10], dtype=np.int32))
    np.testing.assert_allclose(got, [0.0, 1000.0 * G_N * 10.0], rtol=1e-15)


@pytest.mark.parametrize("bad", [math.nan, -1.0])
def test_nan_or_negative_height_rejected(bad):
    with pytest.raises(ValueError):
        fc.hydrostatic_pressure(1000.0, bad)


def test_explicit_gravity_still_overrides_default():
    assert fc.hydrostatic_pressure(1000.0, 75.0, gravity=10.0) == 750000.0
