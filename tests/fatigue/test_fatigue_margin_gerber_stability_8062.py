"""The Gerber factor stays accurate for a nearly fully reversed load (#8062).

``-1 + sqrt(1 + r*r)`` cancels for a small mean stress: at amplitude 70 MPa and mean
1e-6 MPa, r*r is about 7.6e-17, so ``1 + r*r`` rounds to 1.0 and the factor came out
0.0 against the correct 3.0. The rationalised root ``r*r / (1 + sqrt(1 + r*r))`` is the
same expression without the cancellation, so the factor approaches the zero-mean value
``Se / Sa`` continuously. Comparator: the Gerber criterion itself,
``n Sa / Se + (n Sm / Sut)^2 = 1``, substituted back.
"""

from __future__ import annotations

import pytest

from digitalmodel.fatigue.fatigue_margin import fatigue_margin_screen

CASE = dict(
    stress_amplitude_mpa=70.0,
    ultimate_strength_mpa=690.0,
    endurance_limit_mpa=210.0,
    yield_strength_mpa=580.0,
)
ZERO_MEAN = 210.0 / 70.0  # Se / Sa


@pytest.mark.parametrize("mean", [1e-6, 1e-5, 1e-4, 1e-3, 0.01, 0.1])
def test_a_small_mean_stress_keeps_the_gerber_factor_near_the_zero_mean_value(mean):
    r = fatigue_margin_screen(**CASE, mean_stress_mpa=mean)
    gerber = r["factor_of_safety"]["gerber"]
    assert gerber == pytest.approx(ZERO_MEAN, rel=1e-6)


@pytest.mark.parametrize("mean", [1e-6, 1e-4, 0.01, 1.0, 60.0, 300.0])
def test_the_gerber_factor_satisfies_its_own_criterion(mean):
    r = fatigue_margin_screen(**CASE, mean_stress_mpa=mean)
    n = r["factor_of_safety"]["gerber"]
    sa = r["notch"]["stress_amplitude_mpa"] if "notch" in r else 70.0
    assert n * sa / 210.0 + (n * mean / 690.0) ** 2 == pytest.approx(1.0, rel=1e-9)


@pytest.mark.parametrize("mean", [1e-6, 1e-4, 0.01, 1.0, 60.0, 300.0])
def test_gerber_is_never_below_goodman(mean):
    # The Gerber parabola lies outside the Goodman line for every positive mean stress,
    # so its factor of safety can never be the smaller of the two.
    fos = fatigue_margin_screen(**CASE, mean_stress_mpa=mean)["factor_of_safety"]
    assert fos["gerber"] >= fos["goodman"] - 1e-12


def test_the_governing_criterion_is_not_a_collapsed_gerber_factor():
    r = fatigue_margin_screen(**CASE, mean_stress_mpa=1e-6)
    assert r["factor_of_safety"]["gerber"] > 0.0
    # Before the fix, Gerber was reported as governing with a factor of safety of 0.0
    # while the margin of safety read healthy.
    assert r["governing_criterion"] != "gerber" or r["governing_factor_of_safety"] > 1.0


def test_the_zero_mean_case_is_unchanged():
    fos = fatigue_margin_screen(**CASE, mean_stress_mpa=0.0)["factor_of_safety"]
    assert fos["gerber"] == pytest.approx(ZERO_MEAN, rel=0, abs=0)
    assert fos["goodman"] == pytest.approx(ZERO_MEAN, rel=0, abs=0)


def test_an_ordinary_mean_stress_is_unchanged():
    # The rationalised root is algebraically identical, so the published-case value holds.
    fos = fatigue_margin_screen(**CASE, mean_stress_mpa=60.0)["factor_of_safety"]
    assert fos["gerber"] == pytest.approx(2.819650, abs=5e-7)
    assert fos["goodman"] == pytest.approx(2.379310, abs=5e-7)
