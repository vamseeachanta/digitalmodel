"""Hand solutions for straight SCLs, independent of the FE solver."""

from math import log, sqrt

import numpy as np
import pytest

from digitalmodel.solvers.calculix.stress_linearization import (
    elastic_checks,
    equivalent,
    linearize,
)


def test_pure_membrane():
    # A 6 mm strip carrying 480 N/mm in tension has 80 MPa everywhere.
    s = np.array([[80, 0, 0, 0, 0, 0]] * 3)
    line = linearize([0, 2, 6], s)
    np.testing.assert_allclose(line.membrane, s[0])
    np.testing.assert_allclose(line.bending, 0, atol=1e-12)
    np.testing.assert_allclose(line.membrane_bending, s)
    np.testing.assert_allclose(line.peak, 0, atol=1e-12)
    assert equivalent(line.membrane) == pytest.approx((80, 80))


def test_pure_bending():
    # M=360 N mm/mm, t=6 mm -> 6M/t^2=60 MPa. Mean of |stress|
    # would be 30 MPa, so this also detects averaging the invariant.
    s = np.zeros((3, 6))
    s[:, 1] = [-60, -40, 60]
    line = linearize([2, 3, 8], s)
    np.testing.assert_allclose(line.membrane, 0, atol=1e-12)
    np.testing.assert_allclose(line.bending, s, atol=1e-12)
    np.testing.assert_allclose(line.peak, 0, atol=1e-12)
    for invariant in equivalent(line.membrane_bending):
        np.testing.assert_allclose(invariant, [60, 40, 60])


def test_thick_closed_cylinder():
    # a=2, b=4, p=3 -> A=1, B=16 in A +/- B/r^2.
    # Mean B/r^2 = B/(ab) = 2. Its first moment about r=3 is
    # B*(log(b/a)+3*(1/b-1/a)). Multiply by 6/t^2 at the outer fibre.
    r = np.linspace(2, 4, 4097)
    s = np.zeros((len(r), 6))
    s[:, 0], s[:, 1], s[:, 2] = 1, 1 + 16 / r**2, 1 - 16 / r**2
    line = linearize(r, s)
    outer = 24 * (log(2) - 0.75)
    np.testing.assert_allclose(line.membrane, [1, 3, -1, 0, 0, 0], atol=1e-7)
    np.testing.assert_allclose(line.bending[-1], [0, outer, -outer, 0, 0, 0], atol=1e-7)
    assert line.peak[0, 1] == pytest.approx(5 - (3 - outer), abs=2e-7)
    assert equivalent(line.membrane) == pytest.approx((sqrt(12), 4))


def test_shear_peak_and_hydrostatic_invariance():
    # A triangular shear pulse from 0 to 12 to 0 has mean 6, zero moment.
    # Peak shear has principal deviations +6, 0, -6 at the centre.
    s = np.array([[25, 25, 25, 0, y, 0] for y in [0, 12, 0]])
    line = linearize([0, 1, 2], s)
    np.testing.assert_allclose(line.peak[:, 4], [-6, 6, -6])
    assert equivalent(line.peak[1]) == pytest.approx((6 * sqrt(3), 12))
    assert equivalent(line.membrane) == pytest.approx((6 * sqrt(3), 12))


def test_checks_use_signed_face_sums_and_supplied_limits():
    def strip(inner, outer):
        return linearize([0, 1], [[x, 0, 0, 0, 0, 0] for x in (inner, outer)])

    # Local primary 120 +/- 40. Opposing thermal bending of 60 reverses
    # the governing face. Zero-to-hot range is max(140,100), not 160+60.
    checks = elastic_checks(
        strip(100, 100), strip(80, 160), strip(60, -60), allowable=100, s_ps=130
    )
    for name, value, limit, passes in [
        ("Pm", 100, 100, True),
        ("PL", 120, 150, True),
        ("PL+Pb", 160, 150, False),
        ("PL+Pb+Q", 140, 130, False),
    ]:
        assert checks[name] == {"stress": value, "limit": limit, "passes": passes}


@pytest.mark.parametrize("x", [[0], [0, 0], [0, -1], [0, np.nan]])
def test_invalid_line(x):
    with pytest.raises(ValueError):
        linearize(x, np.zeros((len(x), 6)))


def test_missing_component_or_nonfinite_sample():
    for stress in (np.zeros((2, 5)), np.full((2, 6), np.inf)):
        with pytest.raises(ValueError):
            linearize([0, 1], stress)
