"""Box rotation fits against Lamb (1932) and an oblate continuation (#7737).

Lamb, Hydrodynamics, 6th ed. (Cambridge, 1932), Art. 115, Eq. (8) and the
table below it, p. 155: k' is the rotational inertia coefficient of a prolate
spheroid (b = c, a > b) rotating about an equatorial diameter, as a ratio to
the moment of inertia of the displaced fluid. The table row a/b = 1.50 was read
from the page image (the scan's text layer gives 1-60).
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.box_hydro_coefficients import (
    LAMB_1932_PROLATE_K_ROT,
    box_added_mass,
    box_hydro_coefficients,
    lamb_oblate_rotational_k,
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


def test_box_rotation_axis_differs_from_lamb_equatorial_axis():
    # Synthetic box in m. About x, a' = 2 and b' = sqrt(pi * 1 / pi) = 1.
    # Lamb (1932), Art. 115, p. 155 gives 0.240 about y or z for a/b = 2.
    # About x the spheroid's velocity (0, -z, y) has zero normal component
    # everywhere, hence zero potential-flow added inertia.
    result = box_hydro_coefficients(
        weight_air_te=2, weight_water_te=1, length_m=4, width_m=math.pi,
        height_m=1, perforation_pct=0, xg_m=0, yg_m=0, zg_m=0,
    )
    coefficient = result["added_mass"]["CArot"]["x"]
    assert coefficient == pytest.approx(0.238228125, abs=1e-12)
    assert coefficient == pytest.approx(0.240, abs=0.002)
    assert any("assumed" in note and "equatorial" in note for note in result["assumptions"])


def _box_z(r):
    # Synthetic square plan in m, b' = 1 m, a' = 1/r m. Isolate inertia
    # from the separate T1 drag limit for tall boxes.
    return box_added_mass(
        weight_air_te=2, weight_water_te=1, length_m=math.sqrt(math.pi),
        width_m=math.sqrt(math.pi), height_m=2 / r, perforation_pct=0,
    )["CArot"]["z"]


def test_oblate_upper_branch():
    # b/a = 5/4. t = 9/25, acos(4/5) = 0.643501109, alpha0 = 0.788880676.
    # alpha0 - beta0 = 0.183321013 in the continuation of Art. 115 (8).
    assert lamb_oblate_rotational_k(1.25) == pytest.approx(0.034545628, abs=1e-9)
    assert _box_z(1.25) == pytest.approx(0.034460596, abs=1e-9)
    gaps = [abs(_box_z(i / 100) - lamb_oblate_rotational_k(i / 100))
            for i in range(100, 160)]
    assert max(gaps) == pytest.approx(0.026546998, abs=1e-9)
    assert gaps.index(max(gaps)) == 59


def test_oblate_lower_branch_includes_switch_and_scale():
    # At r = 2, acos(1/2) = pi/3. delta = 3 - 4*pi/(3*sqrt(3))
    # after substituting t = 3/4. P_lo(1/2) = 0.098678125, scale = 16/5.
    delta = 3 - 4 * math.pi / (3 * math.sqrt(3))
    expected = 9 * delta / (5 * (6 - 5 * delta))
    assert lamb_oblate_rotational_k(2) == pytest.approx(expected, abs=1e-14)
    assert _box_z(2) == pytest.approx(0.31577, abs=1e-12)
    assert _box_z(1.6) == pytest.approx(0.145402112, abs=1e-9)
    assert lamb_oblate_rotational_k(1.6) == pytest.approx(0.155901514, abs=1e-9)


def test_oblate_lower_polynomial_without_geometric_scale():
    # Compare on the polynomial's own argument s = a'/b'. The workbook
    # multiplies P_lo by 2 / (s (1 + s^2)) to obtain CArot.
    gaps = {}
    for i in range(1, 626):
        s = i / 1000
        gap = _box_z(1 / s) - lamb_oblate_rotational_k(1 / s)
        gaps[s] = abs(gap) * s * (1 + s**2) / 2
    assert max(gaps, key=gaps.get) == 0.452
    assert max(gaps.values()) == pytest.approx(0.007403255, abs=1e-9)


def test_oblate_thin_disk_limit():
    # Compare slopes. The absolute coefficient difference grows with r.
    assert _box_z(1000) / 1000 == pytest.approx(0.418968723, abs=1e-9)
    for r in (1e12, 1e150, 1e300):
        assert lamb_oblate_rotational_k(r) / r == pytest.approx(4 / (3 * math.pi), rel=1e-11)


@pytest.mark.parametrize("reference", [lamb_prolate_rotational_k, lamb_oblate_rotational_k])
def test_nearly_spherical_limit(reference):
    assert reference(1) == 0
    for ratio in (math.nextafter(1.0, 2.0), 1.00000001):
        # Eq. (8) with (beta0 - alpha0) ~ 2 e^2 / 5 gives k' ~ e^4 / 6.
        assert reference(ratio) == pytest.approx(2 * (ratio - 1)**2 / 3, rel=1e-7, abs=0)


@pytest.mark.parametrize("reference", [lamb_prolate_rotational_k, lamb_oblate_rotational_k,
                                       rotational_polynomial_upper])
@pytest.mark.parametrize("bad", [None, True, "1.2", math.nan, math.inf, -math.inf, 0, -1])
def test_rotation_refuses_invalid_scalars(reference, bad):
    with pytest.raises((TypeError, ValueError)):
        reference(bad)


def test_rotation_refuses_ratios_outside_domain():
    with pytest.raises(ValueError, match="aspect_ratio"):
        lamb_oblate_rotational_k(math.nextafter(1.0, 0.0))
    with pytest.raises(ValueError, match="r"):
        rotational_polynomial_upper(2)
