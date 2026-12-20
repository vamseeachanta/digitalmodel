"""FPSO workflow wave spectrum: zero-crossing period on the Tp-based grid (#2613).

Reference: the JONSWAP shape of DNV-RP-C205 (2010) section 3.5.5,

    S(w) ~ w**-5 * exp(-1.25 * (w / wp)**-4) * gamma**exp(-0.5 * ((w - wp) / (sigma * wp))**2),
    sigma = 0.07 for w <= wp, 0.09 for w > wp,

integrated over 0 < w < inf with scipy.integrate.quad, independently of the code
under test. Tz = 2*pi*sqrt(m0/m2); the normalising constant cancels in the ratio.
At Tp 6 s and gamma 3.3 this gives Tz 4.6644 s; the DNV-RP-C205 section 3.5.5
fit Tz/Tp = 0.6673 + 0.05037*gamma - 0.006230*gamma**2 + 0.0003341*gamma**3
gives 4.6662 s. The former fixed grid (0.1 to 2.0 rad/s, 100 points) truncates
the m2 tail and gives 5.27 s (+13.0 %); the default grid gives 4.6752 s (+0.23 %).
"""

import math

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)


def _jonswap_tz(tp: float, gamma: float) -> float:
    wp = 2.0 * math.pi / tp

    def shape(w):
        sigma = 0.07 if w <= wp else 0.09
        peak = math.exp(-0.5 * ((w - wp) / (sigma * wp)) ** 2)
        return w**-5 * math.exp(-1.25 * (w / wp) ** -4) * gamma**peak

    def moment(n):
        lower = quad(lambda w: w**n * shape(w), 1e-3 * wp, wp, limit=200)[0]
        upper = quad(lambda w: w**n * shape(w), wp, np.inf, limit=200)[0]
        return lower + upper

    return 2.0 * math.pi * math.sqrt(moment(0) / moment(2))


@pytest.mark.parametrize("tp", [6.0, 10.0])
def test_fpso_spectrum_tz_matches_untruncated_jonswap(tp):
    spectrum = FPSOMooringFullWorkflow()._wave_spectrum(
        {"Hs": 4.0, "Tp": tp, "gamma": 3.3}
    )
    reference = _jonswap_tz(tp, 3.3)
    # The default grid documents at most 0.28 % Tz error (wave_spectra.py).
    assert spectrum["Tz"] == pytest.approx(reference, rel=5e-3)
    assert spectrum["Hs_check"] == pytest.approx(4.0, rel=1e-9)


def test_reference_tz_value_at_tp_6():
    gamma = 3.3
    fit = 0.6673 + 0.05037 * gamma - 0.006230 * gamma**2 + 0.0003341 * gamma**3
    assert _jonswap_tz(6.0, gamma) == pytest.approx(4.6644, abs=1e-3)
    assert _jonswap_tz(6.0, gamma) == pytest.approx(6.0 * fit, rel=1e-3)
