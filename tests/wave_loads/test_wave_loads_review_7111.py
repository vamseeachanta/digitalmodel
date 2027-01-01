"""Code-review fixes in wave_loads found by the module report (#7111).

F1: ``keulegan_carpenter`` returned NaN or infinity for a non-finite input and
read a bool as 0 or 1; KC = u_m T / D needs finite real numbers (the
package's own rule for bools, #6378).
F2: ``dnv_wake_amplification`` and ``dnv_coefficients`` took a negative or NaN
caller ``psi_high_kc`` (DNV-RP-C205 Sec. 6.7.2, KC >= 12) and gave a negative
drag coefficient: psi -2 gave Cd -1.3. ``reference_bases`` already refuses
such a value.
"""

import math

import pytest

from digitalmodel.wave_loads import (
    dnv_cm,
    dnv_coefficients,
    dnv_wake_amplification,
    keulegan_carpenter,
)


def test_keulegan_carpenter_value():
    # KC = u_m T / D = 2.5 x 12 / 1.5 = 20.
    assert keulegan_carpenter(2.5, 12.0, 1.5) == pytest.approx(20.0, rel=1e-15)


@pytest.mark.parametrize(
    "args",
    [(math.nan, 10.0, 1.0), (math.inf, 10.0, 1.0), (1.0, 10.0, math.nan),
     (1.0, math.inf, 1.0), (True, 10.0, 1.0), (1.0, 10.0, True), ("1", 10.0, 1.0)],
)
def test_keulegan_carpenter_refuses_non_finite_bool_and_text(args):
    with pytest.raises(ValueError):
        keulegan_carpenter(*args)


@pytest.mark.parametrize("psi", [-2.0, 0.0, math.nan, math.inf, math.nextafter(2.0, math.inf)])
def test_wake_amplification_refuses_bad_high_kc_psi(psi):
    with pytest.raises(ValueError, match="psi_high_kc"):
        dnv_wake_amplification(15.0, 0.65, psi)
    with pytest.raises(ValueError, match="psi_high_kc"):
        dnv_coefficients(15.0, 0.0, psi)


def test_wake_amplification_keeps_a_valid_high_kc_psi():
    # Smooth: C_DS 0.65, Cd = C_DS psi = 0.65 x 1.1; Cm = max(2 - 0.044 x 12, 1.6) = 1.6.
    c = dnv_coefficients(15.0, 0.0, 1.1)
    assert c.cd == pytest.approx(0.715, rel=1e-12)
    assert c.cm == pytest.approx(1.6, rel=1e-12)


@pytest.mark.parametrize("kc", [True, False])
def test_kc_bool_refused_by_dnv_rules(kc):
    with pytest.raises(ValueError):
        dnv_cm(kc, 0.65)
    with pytest.raises(ValueError):
        dnv_wake_amplification(kc, 0.65)
