"""Issue #6299: eaton_pore_pressure refuses NaN, infinite or zero inputs.

A NumPy integer input must still give the Python-number answer.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.well.drilling.pore_pressure import eaton_pore_pressure

NAN, INF = math.nan, math.inf


# --- eaton_pore_pressure ---------------------------------------------------

_EATON = dict(overburden_emw_ppg=18.0, normal_pressure_emw_ppg=8.6)


def test_eaton_refuses_nan_observed():
    with pytest.raises(ValueError, match="observed"):
        eaton_pore_pressure(observed=NAN, normal=2.0, **_EATON)


def test_eaton_refuses_nan_normal():
    with pytest.raises(ValueError, match="normal"):
        eaton_pore_pressure(observed=1.0, normal=NAN, **_EATON)


def test_eaton_refuses_nan_exponent():
    with pytest.raises(ValueError, match="exponent"):
        eaton_pore_pressure(observed=1.0, normal=2.0, exponent=NAN, **_EATON)


def test_eaton_numpy_integers_match_hand_value():
    # 18 - (18 - 8.6) * (1/2)**1.2
    expected = 18.0 - 9.4 * 0.5 ** 1.2
    got = eaton_pore_pressure(
        overburden_emw_ppg=np.int64(18), normal_pressure_emw_ppg=8.6,
        observed=np.int32(1), normal=np.int64(2),
    )
    assert got == pytest.approx(expected, rel=1e-12)
