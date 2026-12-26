"""PyNite 3.3.0 int32 overflow arithmetic for the matched-case cantilever.

Needs NumPy only, so it runs where PyNite is absent. The PyNite-paired
module ``test_pynite_matched_cases.py`` imports the constants, the re-derived
arithmetic and the checker from here.

Which result PyNite gives for int32 E and Iz depends on one promotion:
``2 * np.int32(E)``. It is 64-bit under NumPy 1.x where the C ``long`` is
64-bit (Linux, macOS), and 32-bit under NumPy 2 (NEP 50) and under NumPy 1.x
on Windows, where ``long`` is 4 bytes. The expected row is chosen by that
promotion, never by the NumPy version.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

# One cantilever for both codes: L = 8000 mm, tip load 16000 N down,
# E = 200000 MPa, Iz = 2e9 mm^4, so EI = 4e14 N mm^2, above 2**31 - 1.
# PyNite also carries a 1e6 N mm tip torque, G = 77000 MPa, J = 1e6 mm^4.
INT_L, INT_X, INT_P, INT_T = 8000, 4000, 16000, 1_000_000
INT_E, INT_IZ, INT_G, INT_J = 200000, 2_000_000_000, 77000, 10**6
INT_EI = float(INT_E) * INT_IZ  # 4e14
INT_CLOSED_FORM = {
    # P x^2 (3L - x) / (6 EI) = 16000*4000^2*20000 / 2.4e15 = 2.1333 mm, down
    "v mid": INT_P * INT_X**2 * (3 * INT_L - INT_X) / (6 * INT_EI),
    # P L^3 / (3 EI) = 16000*8000^3 / 1.2e15 = 6.8267 mm, down
    "v tip": INT_P * INT_L**3 / (3 * INT_EI),
    # T L / (G J) = 8e9 / 7.7e10 = 0.10390 rad
    "twist": INT_T * INT_L / (INT_G * INT_J),
}

# PyNite 3.3.0 int32 results (down positive), keyed by the width of
# ``2 * np.int32(E)``. 64: j*E*Iz widened, only E*Iz and G*J wrap
# (NumPy 1.x on Linux and macOS). 32: every product wraps (NumPy 2 on all
# platforms, NumPy 1.x on Windows).
INT32_PYNITE = {
    64: {"v mid": -463014.425818, "v tip": 6.8266667, "twist": -25.855550},
    32: {"v mid": -2156711.853587, "v tip": -278286.880261, "twist": -25.855550},
}


def int_promotion_bits(dtype=None) -> int:
    """Width in bits of ``2 * np.int32(E)`` here, or of the given dtype."""
    if dtype is None:
        dtype = (2 * np.int32(INT_E)).dtype
    dtype = np.dtype(dtype)
    if dtype.kind != "i":
        raise ValueError("expected signed integer promotion")
    bits = dtype.itemsize * 8
    if bits not in INT32_PYNITE:
        raise ValueError(f"unexpected promotion width {bits}")
    return bits


def int32_overflow_repro(bits: int | None = None) -> dict[str, float]:
    """PyNite 3.3.0's int32 arithmetic for this cantilever, re-derived.

    Member3D forms the stiffness terms as ``j*E*Iz`` (j = 2, 4, 6, 12) and
    the torsion term as ``G*J``; BeamSegZ uses ``B = E*Iz``, ``6*B`` and
    ``2*B``. The leading Python integer takes the width ``bits`` (default:
    the promotion in this interpreter); E*Iz and G*J are int32 products and
    always wrap. Free-end equations (local y up):
    [[K12/L^3, -K6/L^2], [-K6/L^2, K4/L]] [y, r] = [-P, 0]. Root values
    V1 = -K12 y/L^3 + K6 r/L^2, M1 = -K6 y/L^2 + K2 r/L; start slope
    (M1 L/B + 3 y/L)/3; deflection theta1 x + V1 x^3/(6B) - M1 x^2/(2B).
    """
    if bits is None:
        bits = int_promotion_bits()
    if not isinstance(bits, (int, np.integer)) or bits not in INT32_PYNITE:
        raise ValueError("expected 32 or 64 bits")
    lead = {64: np.int64, 32: np.int32}[bits]
    i32 = np.int32
    e, iz, g, j = i32(INT_E), i32(INT_IZ), i32(INT_G), i32(INT_J)
    length, x = float(INT_L), float(INT_X)
    with np.errstate(over="ignore"):
        k = {n: lead(n) * e * iz for n in (2, 4, 6, 12)}
        b = e * iz
        gj = g * j
        stiffness = np.array(
            [
                [k[12] / length**3, -k[6] / length**2],
                [-k[6] / length**2, k[4] / length],
            ],
            dtype=float,
        )
        y, r = np.linalg.solve(stiffness, [-float(INT_P), 0.0])
        v1 = -k[12] * y / length**3 + k[6] * r / length**2
        m1 = -k[6] * y / length**2 + k[2] * r / length
        theta1 = (m1 * length / b + 3 * y / length) / 3
        dy = theta1 * x + v1 * x**3 / (lead(6) * b) - m1 * x**2 / (lead(2) * b)
        twist = INT_T / (gj / length)
    return {"v mid": float(-dy), "v tip": float(-y), "twist": float(twist)}


def assert_int32_overflow_signature(
    out: dict, warned: list[str], bits: int | None = None
) -> None:
    """PyNite's int32 result is the overflow result, not just any wrong value.

    Every quantity must be present and finite and equal both the re-derived
    arithmetic and the tabulated row for the promotion width ``bits``
    (default: this interpreter's); the twist and midspan deflection must be
    far from theory; a RuntimeWarning about overflow must have been raised.
    ``warned`` holds ``"<category>: <message>"`` strings.
    """
    bits = int_promotion_bits() if bits is None else bits
    expected = int32_overflow_repro(bits)
    table = INT32_PYNITE[bits]
    for key in ("v mid", "v tip", "twist"):
        assert key in out, f"missing {key}"
        value = out[key]
        assert isinstance(value, (int, float, np.integer, np.floating)), key
        assert math.isfinite(value), f"{key} not finite: {value}"
        assert value == pytest.approx(expected[key], rel=1e-9), key
        assert value == pytest.approx(table[key], rel=1e-6), key
    for key in ("v mid", "twist"):
        assert abs(out[key] - INT_CLOSED_FORM[key]) > 10 * abs(INT_CLOSED_FORM[key])
    assert isinstance(warned, list) and WARNED[0] in warned, warned


WARNED = ["RuntimeWarning: overflow encountered in scalar multiply"]


@pytest.mark.parametrize("bits", [64, 32])
def test_each_arithmetic_reproduces_its_row(bits):
    out = int32_overflow_repro(bits)
    for key, value in INT32_PYNITE[bits].items():
        assert out[key] == pytest.approx(value, rel=1e-6), key
    assert_int32_overflow_signature(out, WARNED, bits)


def test_rows_differ_so_a_wrong_selection_fails():
    # Windows, NumPy 1.26: 32-bit promotion. Its result fails the 64-bit row
    # and the 64-bit result fails the 32-bit row.
    with pytest.raises(AssertionError):
        assert_int32_overflow_signature(int32_overflow_repro(32), WARNED, 64)
    with pytest.raises(AssertionError):
        assert_int32_overflow_signature(int32_overflow_repro(64), WARNED, 32)


def test_stiffness_terms_wrap_only_in_32_bit_arithmetic():
    # 2, 4, 6, 12 x 4e14 mod 2**32, signed: -2083389440, 128188416,
    # -1955201024, 384565248. E*Iz wraps to 4e14 - 93132 * 2**32.
    i32 = np.int32
    with np.errstate(over="ignore"):
        wrapped = [int(i32(n) * i32(INT_E) * i32(INT_IZ)) for n in (2, 4, 6, 12)]
        wide = [int(np.int64(n) * i32(INT_E) * i32(INT_IZ)) for n in (2, 4, 6, 12)]
        b = int(i32(INT_E) * i32(INT_IZ))
    assert wrapped == [-2083389440, 128188416, -1955201024, 384565248]
    assert wide == [n * 4 * 10**14 for n in (2, 4, 6, 12)]
    assert b == 4 * 10**14 - 93132 * 2**32 == 1_105_788_928


@pytest.mark.parametrize(
    "dtype, bits", [(np.int32, 32), (np.int64, 64), (np.dtype("int32"), 32)]
)
def test_promotion_width_selects_the_row(dtype, bits):
    assert int_promotion_bits(dtype) == bits


def test_promotion_width_is_measured_not_guessed():
    assert int_promotion_bits() == (2 * np.int32(INT_E)).dtype.itemsize * 8
    with pytest.raises(ValueError):
        int_promotion_bits(np.int16)


@pytest.mark.parametrize(
    "mutant",
    [
        {"v mid": 2.1333333333, "twist": 1.0},  # right bending, wrong twist
        {k: float("nan") for k in ("v mid", "v tip", "twist")},
        {"v tip": 6.8266667, "twist": -25.855550},  # missing midspan value
        {k: np.array([v]) for k, v in int32_overflow_repro().items()},
        "reversed",  # every quantity with the opposite sign
    ],
)
@pytest.mark.parametrize("bits", [64, 32])
def test_int32_overflow_check_rejects_unrelated_failures(mutant, bits):
    if mutant == "reversed":
        mutant = {k: -v for k, v in int32_overflow_repro(bits).items()}
    with pytest.raises(AssertionError):
        assert_int32_overflow_signature(mutant, WARNED, bits)


@pytest.mark.parametrize(
    "warned",
    [
        [],
        ["UserWarning: overflow encountered"],
        ["RuntimeWarning: divide by zero"],
        "No " + WARNED[0],
        {WARNED[0]: False},
    ],
)
def test_int32_overflow_check_needs_a_runtime_overflow_warning(warned):
    with pytest.raises(AssertionError):
        assert_int32_overflow_signature(int32_overflow_repro(), warned)


@pytest.mark.parametrize("dtype", [float, object, np.float32, np.uint32, "U1"])
def test_promotion_rejects_non_signed_integer_dtypes(dtype):
    with pytest.raises(ValueError):
        int_promotion_bits(dtype)


@pytest.mark.parametrize("bits", [True, 32.0, -1, 0, 16, 128, "32", float("nan")])
def test_overflow_rejects_invalid_width(bits):
    with pytest.raises(ValueError):
        int32_overflow_repro(bits)


@pytest.mark.parametrize("message", ["no overflow", "overflow encountered in exp"])
def test_unrelated_runtime_warning_is_not_multiplication_overflow(message):
    with pytest.raises(AssertionError):
        assert_int32_overflow_signature(
            int32_overflow_repro(), [f"RuntimeWarning: {message}"]
        )
