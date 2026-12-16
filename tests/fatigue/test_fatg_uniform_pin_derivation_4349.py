"""Independent derivation of the FATG occurrence-fraction damage pins (#4349).

The two literal damages in test_fatg_occurrence_fractions_4349.py are imported
from that module, so a change to either literal fails here. The reference below
uses only the synthetic RAO deck and explicit arithmetic; it calls no
production calculation helper or constant from digitalmodel.fatigue.fatg.
Unlike the method named in the occurrence file's comment, which takes the response
stresses from test_fatg.GOLDEN_SIGMAS, this derivation integrates the RAO itself;
its stresses are checked against GOLDEN_SIGMAS below.
"""

import math

import pytest

from tests.fatigue.test_fatg import GOLDEN_SIGMAS, SCATTER
from tests.fatigue.test_fatg_occurrence_fractions_4349 import (
    FIRST_TWO_STATES,
    OMEGA,
    ONE_STATE_FULL_YEAR,
    RAO,
)


def reference_stress_range(hs, tz):
    """Significant stress range Hs sqrt(2 integral) on the synthetic RAO grid."""
    ordinates = [r * r * 1400 * math.exp(-700 / (tz**4 * w**4)) / (tz**4 * w**5)
                 for w, r in zip(OMEGA, RAO)]
    integral = math.fsum((b - a) * (x + y) / 2 for a, b, x, y in
                         zip(OMEGA, OMEGA[1:], ordinates, ordinates[1:]))
    return hs * math.sqrt(2 * integral)


def reference_uniform_damage(states):
    """Uniform-mode annual damage for curve F and general member factors 1.

    The synthetic RAO grid is integrated by the trapezoidal rule against the
    Tz-form Bretschneider ordinate 1400 exp(-700 / (Tz**4 w**4)) / (Tz**4 w**5),
    scaled by RAO**2. The significant range is Hs sqrt(2 integral). Uniform
    mode assigns 31536000 f / (3 Tz) cycles to each of three blocks and three
    headings. The S-N intercept is 10**18.2845 with slope 3; block factors are
    1.271, 0.59 and 0.28; heading factors are 1, cos(pi/4) and cos(7 pi/16).
    """
    damage = 0.0
    for hs, tz, fraction in states:
        stress_range = reference_stress_range(hs, tz)
        damage += math.fsum(
            (31536000 * fraction / (3 * tz))
            * (stress_range * block * heading)**3 / 10**18.2845
            for block in (1.271, 0.59, 0.28)
            for heading in (1, math.cos(math.pi / 4), math.cos(7 * math.pi / 16)))
    return damage


@pytest.mark.parametrize("states, pin", [
    ([(3.0, 5.0, 1.0)], ONE_STATE_FULL_YEAR),
    ([(3.0, 5.0, 0.55), (8.0, 7.0, 0.35)], FIRST_TWO_STATES),
], ids=["one-state-full-year", "first-two-states"])
def test_literal_damage_pin_matches_independent_derivation(states, pin):
    # The reference agrees to under 1e-15; rel 1e-14 keeps a tenfold margin.
    assert reference_uniform_damage(states) == pytest.approx(pin, rel=1e-14, abs=0.0)


@pytest.mark.parametrize("state, sigma", list(zip(SCATTER, GOLDEN_SIGMAS)),
                         ids=["hs3-tz5", "hs8-tz7", "hs15-tz9.5"])
def test_reference_stress_range_matches_golden_sigmas(state, sigma):
    # Includes the third state, 21588.825957978726, which no damage pin uses.
    hs, tz = state[:2]
    assert reference_stress_range(hs, tz) == pytest.approx(sigma, rel=1e-14, abs=0.0)
