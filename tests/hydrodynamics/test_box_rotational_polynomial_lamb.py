"""P_up against Lamb (1932) for a prolate spheroid (#7737).

Lamb, Hydrodynamics, 6th ed. (Cambridge, 1932), Art. 115, Eq. (8) and the
table below it, p. 155: k' is the rotational inertia coefficient of a prolate
spheroid (b = c, a > b) rotating about an equatorial diameter, as a ratio to
the moment of inertia of the displaced fluid. The table row a/b = 1.50 was read
from the page image (the scan's text layer gives 1-60).
"""
from __future__ import annotations

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.box_hydro_coefficients import (
    LAMB_1932_PROLATE_K_ROT,
    lamb_prolate_rotational_k,
    rotational_polynomial_upper,
)

PRINTED = {
    1.0: 0.0, 1.50: 0.094, 2.00: 0.240, 2.51: 0.367, 2.99: 0.465, 3.99: 0.608,
    4.99: 0.701, 6.01: 0.764, 6.97: 0.805, 8.01: 0.840, 9.02: 0.865, 9.97: 0.883,
}


def test_table_is_the_printed_table():
    assert dict(LAMB_1932_PROLATE_K_ROT["rows"]) == PRINTED
    assert "p. 155" in LAMB_1932_PROLATE_K_ROT["locator"]
    assert "Art. 115" in LAMB_1932_PROLATE_K_ROT["locator"]


@pytest.mark.parametrize("aspect, printed", sorted(PRINTED.items()))
def test_equation_8_reproduces_the_printed_table(aspect, printed):
    # Lamb prints three decimals; his own evaluation differs from Eq. (8) by
    # up to 0.0019 (a/b = 4.99), so the tolerance is 0.002 absolute.
    assert lamb_prolate_rotational_k(aspect) == pytest.approx(printed, abs=0.002)


def test_equation_8_limits():
    assert lamb_prolate_rotational_k(1.0) == 0.0
    assert lamb_prolate_rotational_k(1e6) == pytest.approx(1.0, abs=1e-4)
    # e rounds to 1.0 beyond a/b ~ 1e8; the result must still tend to 1.
    for slender in (1e9, 1e150, 1e300):
        assert lamb_prolate_rotational_k(slender) == pytest.approx(1.0, abs=1e-9)
    with pytest.raises(ValueError, match="aspect_ratio"):
        lamb_prolate_rotational_k(0.9)


def test_p_up_follows_lamb_k_prime_in_b_over_a():
    """P_up(r), r = b/a < 1, tracks Lamb's k' within 0.0085 at every table row."""
    worst = max(abs(rotational_polynomial_upper(1.0 / a) - k) for a, k in PRINTED.items())
    assert worst < 0.0085
    assert worst > 0.008  # a/b = 3.99: P_up 0.6163 against 0.608
    exact = [abs(rotational_polynomial_upper(r / 100) - lamb_prolate_rotational_k(100 / r))
             for r in range(10, 100)]
    # Against Eq. (8) itself, r = 0.10 to 0.99 in steps of 0.01: worst 0.0095.
    assert max(exact) < 0.0096
