"""SNCurve Basquin uses the alternating stress, half the range (#6143).

Basquin (1910): S_a = sigma_f' * (2N)^b, with S_a the stress amplitude
(MIT 2.002, Lecture 21, Spring 2004, p. 31, Eqs. 15a–15b).
For a stress range S, S_a = S / 2, so N = 0.5 * (S / (2 sigma_f))^(1/b),
and the inverse range is S = 2 * sigma_f * (2N)^b.

Hand values for sigma_f = 1000 MPa, b = -0.1:
range 500 MPa -> S_a = 250, 2N = 0.25^-10 = 1,048,576, N = 524,288.
N = 524,288 -> S_a = 1000 * 1,048,576^-0.1 = 250, range 500 MPa.
"""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
    FatigueDamageCalculator,
)

PARAMS = {"sigma_f": 1000.0, "b": -0.1}


def _curve():
    return SNCurve(curve_type="basquin", **PARAMS)


def test_allowable_cycles_at_500_mpa_range():
    assert _curve().get_allowable_cycles(500.0) == pytest.approx(
        524288.0, rel=1e-12, abs=0
    )


def test_inverse_returns_the_range_not_the_amplitude():
    assert _curve().get_stress_range(524288.0) == pytest.approx(
        500.0, rel=1e-12, abs=0
    )


def test_range_of_twice_sigma_f_is_half_a_cycle():
    # S_a = sigma_f gives 2N = 1, the Basquin intercept at one reversal.
    assert _curve().get_allowable_cycles(2000.0) == pytest.approx(
        0.5, rel=1e-12, abs=0
    )


def test_round_trip_over_a_cycle_grid():
    n = np.array([1e3, 1e5, 1e7])
    s = _curve().get_stress_range(n)
    np.testing.assert_allclose(_curve().get_allowable_cycles(s), n, rtol=1e-12)


def test_agrees_with_damage_calculator_basquin_branch():
    # FatigueDamageCalculator was corrected the same way in #6072 (PR #6142).
    calc = FatigueDamageCalculator()
    curve = {"type": "basquin", **PARAMS}
    for s in (150.0, 500.0, 900.0):
        assert _curve().get_allowable_cycles(s) == pytest.approx(
            calc._calculate_allowable_cycles(s, curve), rel=1e-12, abs=0
        )


def test_amplitude_reference_identifies_reversal_equations():
    assert "MIT 2.002, Lecture 21" in SNCurve._basquin.__doc__
    assert "15a" in SNCurve._basquin.__doc__ and "15b" in SNCurve._basquin.__doc__


def test_changelog_qualifies_agreement_at_one_reversal():
    damage = FatigueDamageCalculator()
    assert _curve().get_allowable_cycles(2000) == 0.5
    assert damage._calculate_allowable_cycles(2000, {"type": "basquin", **PARAMS}) == 1
    root = Path(__file__).resolve().parents[3]
    fragment = root / "changelog.d/6143-sncurve-basquin-range.md"
    history = fragment if fragment.exists() else root / "CHANGELOG.md"
    assert "one-cycle minimum" in history.read_text(encoding="utf-8")
