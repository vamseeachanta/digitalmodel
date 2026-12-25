"""#6236: a NumPy scalar (int32, int64, 0-d array) stiffness or mass is a scalar."""
import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis import tensioned_beam_modes as TB

L, T, EI, M = 100.0, 1.0e6, 1.0e7, 200.0
# pinned uniform member: k = pi / L exactly, omega = k sqrt(k^2 EI / m + T / m)
K = math.pi / L
OMEGA = K * math.sqrt(K * K * EI / M + T / M)

SCALARS = [np.int64, np.int32, np.float32, np.asarray, float, int]


@pytest.mark.parametrize("cast", SCALARS, ids=lambda c: c.__name__)
def test_natural_frequency_numpy_scalar_stiffness(cast):
    w = TB.wkb_natural_circular_frequency(1, [L], [T], cast(EI), M)
    assert w == pytest.approx(OMEGA, rel=1e-12)


@pytest.mark.parametrize("cast", SCALARS, ids=lambda c: c.__name__)
def test_natural_frequency_numpy_scalar_mass(cast):
    w = TB.wkb_natural_circular_frequency(1, [L], [T], EI, cast(M))
    assert w == pytest.approx(OMEGA, rel=1e-12)


@pytest.mark.parametrize("cast", SCALARS, ids=lambda c: c.__name__)
def test_phase_integral_numpy_scalar_properties(cast):
    # two equal segments: the phase condition k L = pi holds at OMEGA
    phase = TB.wkb_phase_integral(OMEGA, [L / 2, L / 2], [T, T], cast(EI), cast(M))
    assert phase == pytest.approx(math.pi, rel=1e-12)


def test_matches_closed_form():
    f = TB.tensioned_beam_natural_frequency(1, L, EI, T, M)
    assert OMEGA == pytest.approx(2 * math.pi * f, rel=1e-12)


def test_numpy_array_of_properties():
    w = TB.wkb_natural_circular_frequency(
        1, [L / 2, L / 2], [T, T], np.array([EI, EI], dtype=np.int64), np.array([M, M], dtype=np.int32)
    )
    assert w == pytest.approx(OMEGA, rel=1e-12)


def test_nan_scalar_stiffness_rejected():
    with pytest.raises(ValueError, match="finite"):
        TB.wkb_phase_integral(OMEGA, [L], [T], np.float64("nan"), M)


def test_clamped_rejects_numpy_zero_stiffness():
    with pytest.raises(ValueError, match="pinned ends"):
        TB.wkb_natural_circular_frequency(1, [L], [T], np.int64(0), M, ends="clamped")


def test_wrong_length_sequence_still_rejected():
    with pytest.raises(ValueError, match="must match"):
        TB.wkb_phase_integral(OMEGA, [L, L], [T, T], np.array([EI]), M)
