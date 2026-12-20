"""Strip-theory forward-speed terms against hand values (#5333).

Uniform box: sectional coefficients constant from x_a = -40 m to x_f = 60 m
(L = 100 m, x forward from the reference point), so the strip integrals are
closed form:

    int dx = 100 m,  int x dx = (60^2 - 40^2)/2 = 1000 m^2,
    int x^2 dx = (60^3 + 40^3)/3 = 280000/3 m^3.

Sectional values at the encounter frequency w = 0.8 rad/s:
a33 = 2000 kg/m, b33 = 800 kg/(m s), a22 = 1500 kg/m, b22 = 600 kg/(m s),
a24 = a42 = -300 kg, b24 = b42 = -100 kg/s.  U = 5 m/s, so
U/w^2 = 7.8125 m s and U^2/w^2 = 39.0625 m^2.

Zero speed (strip integrals; A_35 = -int x a33 dx, A_26 = +int x a22 dx):
A33 = 2.0e5 kg, B33 = 8.0e4 kg/s, A35(0) = A53(0) = -2.0e6 kg m,
B35(0) = B53(0) = -8.0e5 kg m/s, A55(0) = 1.8666...e8 kg m^2,
B55(0) = 7.4666...e7 kg m^2/s; A22 = 1.5e5, B22 = 6.0e4, A26(0) = 1.5e6,
B26(0) = 6.0e5, A66(0) = 1.4e8, B66(0) = 5.6e7; A24 = -3.0e4 kg m,
B24 = -1.0e4 kg m/s, A46(0) = -3.0e5 kg m^2, B46(0) = -1.0e5 kg m^2/s.

Hand values at U = 5 m/s (each line: zero-speed value, speed term, result):
A35 = -2.0e6 - 7.8125*8.0e4 = -2.625e6      A53 = -2.0e6 + 6.25e5 = -1.375e6
B35 = -8.0e5 + 5*2.0e5 = 2.0e5              B53 = -8.0e5 - 1.0e6 = -1.8e6
A55 = 1.866667e8 + 39.0625*2.0e5 = 1.9447917e8
B55 = 7.466667e7 + 39.0625*8.0e4 = 7.779167e7
A26 = 1.5e6 + 7.8125*6.0e4 = 1.96875e6      A62 = 1.5e6 - 4.6875e5 = 1.03125e6
B26 = 6.0e5 - 5*1.5e5 = -1.5e5              B62 = 6.0e5 + 7.5e5 = 1.35e6
A66 = 1.4e8 + 39.0625*1.5e5 = 1.45859375e8  B66 = 5.6e7 + 39.0625*6.0e4 = 5.834375e7
A46 = -3.0e5 + 7.8125*(-1.0e4) = -3.78125e5 A64 = -3.0e5 + 7.8125e4 = -2.21875e5
B46 = -1.0e5 - 5*(-3.0e4) = 5.0e4           B64 = -1.0e5 + 5*(-3.0e4) = -2.5e5
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis import forward_speed
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    strip_theory_speed_correction,
)

W = 0.8   # encounter frequency [rad/s]
U = 5.0   # forward speed [m/s]
I0, I1, I2 = 100.0, 1000.0, 280000.0 / 3.0  # int x^n dx over the box


def _box_zero_speed():
    """Zero-speed 6x6 matrices of the box from the strip integrals."""
    a33, b33, a22, b22, a24, b24 = 2000.0, 800.0, 1500.0, 600.0, -300.0, -100.0
    A = np.zeros((1, 6, 6))
    B = np.zeros((1, 6, 6))
    for M, s33, s22, s24 in ((A, a33, a22, a24), (B, b33, b22, b24)):
        M[0, 0, 0] = 1.0e4  # surge: no strip-theory speed term
        M[0, 2, 2] = s33 * I0
        M[0, 2, 4] = M[0, 4, 2] = -s33 * I1
        M[0, 4, 4] = s33 * I2
        M[0, 1, 1] = s22 * I0
        M[0, 1, 5] = M[0, 5, 1] = s22 * I1
        M[0, 5, 5] = s22 * I2
        M[0, 1, 3] = M[0, 3, 1] = s24 * I0
        M[0, 3, 5] = M[0, 5, 3] = s24 * I1
        M[0, 3, 3] = 5.0e5
    return A, B


HAND_A = {
    (2, 4): -2.625e6, (4, 2): -1.375e6, (4, 4): 1.9447916666666666e8,
    (1, 5): 1.96875e6, (5, 1): 1.03125e6, (5, 5): 1.45859375e8,
    (3, 5): -3.78125e5, (5, 3): -2.21875e5,
}
HAND_B = {
    (2, 4): 2.0e5, (4, 2): -1.8e6, (4, 4): 7.779166666666667e7,
    (1, 5): -1.5e5, (5, 1): 1.35e6, (5, 5): 5.834375e7,
    (3, 5): 5.0e4, (5, 3): -2.5e5,
}


def test_box_hand_values():
    """Fails on the code before #5333, which gave A_35 = -3.25e6 kg m."""
    A0, B0 = _box_zero_speed()
    A, B = strip_theory_speed_correction(A0, B0, [W], U, 100.0)
    for (j, k), value in HAND_A.items():
        assert A[0, j, k] == pytest.approx(value, rel=1e-12), (j, k)
    for (j, k), value in HAND_B.items():
        assert B[0, j, k] == pytest.approx(value, rel=1e-12), (j, k)
    changed = set(HAND_A)
    for j in range(6):
        for k in range(6):
            if (j, k) not in changed:
                assert A[0, j, k] == A0[0, j, k], (j, k)
                assert B[0, j, k] == B0[0, j, k], (j, k)


@pytest.mark.parametrize("speed", [2.0, 5.0, -3.0])
def test_timman_newman_symmetry(speed):
    """A_jk(U) = A_kj(-U) and B_jk(U) = B_kj(-U) for symmetric A(0), B(0)."""
    A0, B0 = _box_zero_speed()
    Ap, Bp = strip_theory_speed_correction(A0, B0, [W], speed, 100.0)
    Am, Bm = strip_theory_speed_correction(A0, B0, [W], -speed, 100.0)
    np.testing.assert_allclose(Ap[0], Am[0].T, rtol=1e-14, atol=0.0)
    np.testing.assert_allclose(Bp[0], Bm[0].T, rtol=1e-14, atol=0.0)


def test_symmetry_random_symmetric_matrices():
    rng = np.random.default_rng(5333)
    A0 = rng.uniform(-1e5, 1e5, (3, 6, 6))
    B0 = rng.uniform(-1e4, 1e4, (3, 6, 6))
    A0 = A0 + A0.transpose(0, 2, 1)
    B0 = B0 + B0.transpose(0, 2, 1)
    w = np.array([0.4, 0.9, 1.6])
    Ap, Bp = strip_theory_speed_correction(A0, B0, w, 4.0, 120.0)
    Am, Bm = strip_theory_speed_correction(A0, B0, w, -4.0, 120.0)
    np.testing.assert_allclose(Ap, Am.transpose(0, 2, 1), rtol=1e-13)
    np.testing.assert_allclose(Bp, Bm.transpose(0, 2, 1), rtol=1e-13)


def test_zero_speed_unchanged_box():
    A0, B0 = _box_zero_speed()
    A, B = strip_theory_speed_correction(A0, B0, [W], 0.0, 100.0)
    np.testing.assert_array_equal(A, A0)
    np.testing.assert_array_equal(B, B0)


def test_surge_row_and_column_unchanged():
    A0 = np.full((1, 6, 6), 7.0)
    B0 = np.full((1, 6, 6), 3.0)
    A, B = strip_theory_speed_correction(A0, B0, [W], U, 100.0)
    for M, M0 in ((A, A0), (B, B0)):
        np.testing.assert_array_equal(M[0, 0, :], M0[0, 0, :])
        np.testing.assert_array_equal(M[0, :, 0], M0[0, :, 0])


def test_omitted_terms_are_named():
    text = " ".join(forward_speed.STRIP_THEORY_OMITTED_TERMS)
    assert "transom" in text and "B_44" in text and "surge" in text
