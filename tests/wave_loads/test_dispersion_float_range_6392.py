"""#6392: dispersion solvers refuse omega whose omega^2 terms leave float range.

``long_wave_limits.wavenumber`` (#6627) and
``capytaine.screening.finite_depth_wave_number`` already refuse these inputs
and are tested there. Before this change the four solvers below returned NaN,
inf or a floor value without an error, from the overflow of omega^2 (inf - inf
in the Newton step) or its underflow to 0 (0 / 0).

The comparator for the accepted cases is the dispersion relation itself
(class ``conservation``): ``|omega^2 - g k tanh(k h)| <= 1e-9 omega^2``, the
tolerance of the wave-number lookup table that found the defect.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    wave_number as fs_wave_number,
)
from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion
from digitalmodel.wave_loads.theory import wave_number as wl_wave_number
from digitalmodel.wind_energy.waves import wave_number as wind_wave_number

G_STD = 9.80665


def _omega(period):
    return 2.0 * math.pi / period


PERIOD_CALLS = {
    "wave_loads.theory.wave_number": lambda t: wl_wave_number(t, 10.0),
    "wind_energy.waves.wave_number": lambda t: wind_wave_number(t, 10.0),
    "solve_dispersion": lambda t: solve_dispersion(np.array([_omega(t)]), 10.0)[0],
    "forward_speed.wave_number": lambda t: fs_wave_number(np.array([_omega(t)]), 10.0)[0],
    "forward_speed.wave_number deep": lambda t: fs_wave_number(np.array([_omega(t)]))[0],
}


@pytest.mark.parametrize("name", sorted(PERIOD_CALLS))
@pytest.mark.parametrize("period", [1e-160, 1e200])
def test_out_of_range_period_is_refused(name, period):
    # 1e-160 s: omega^2 overflows; 1e200 s: omega^2 underflows to 0.
    with pytest.raises(ValueError, match=r"omega\^2.*floating-point range"):
        PERIOD_CALLS[name](period)


@pytest.mark.parametrize(
    "omega, depth, term",
    [
        (1e160, 10.0, r"omega\^2 is"),  # omega^2 overflows
        (100.0, 1e306, r"omega\^2 h / g is"),  # omega^2 h / g overflows
        (1e-200, 10.0, r"omega\^2 is"),  # omega^2 underflows to 0
        (1e-150, 1e-10, r"omega\^2 h / g is"),  # omega^2 h / g subnormal
    ],
)
def test_solve_dispersion_names_the_term(omega, depth, term):
    with pytest.raises(ValueError, match=term):
        solve_dispersion(np.array([1.0, omega]), depth)


def test_forward_speed_names_the_depth_term():
    with pytest.raises(ValueError, match=r"omega\^2 h / g is"):
        fs_wave_number(np.array([100.0]), 1e306)


def test_forward_speed_keeps_omega_zero_floor():
    # omega = 0 is accepted and held at the floor 1e-12 (documented); the new
    # check applies to positive omega only.
    k = fs_wave_number(np.array([0.0, _omega(10.0)]), 10.0)
    assert k[0] == 1e-12
    assert k[1] > 0.0


@pytest.mark.parametrize("period", [0.1, 10.0, 90_000.0])
@pytest.mark.parametrize("depth", [0.01, 50.0, 12_000.0])
def test_lookup_range_still_satisfies_dispersion(period, depth):
    # Corners of the Deckhand wave_number tool range (0.1 to 90,000 s,
    # 0.01 to 12,000 m) stay inside float range and keep the residual.
    omega = _omega(period)
    for k in (
        wl_wave_number(period, depth),
        wind_wave_number(period, depth),
        float(solve_dispersion(np.array([omega]), depth, tol=1e-13, max_iter=100)[0]),
    ):
        assert abs(omega**2 - G_STD * k * math.tanh(k * depth)) <= 1e-9 * omega**2
    k_fs = float(fs_wave_number(np.array([omega]), depth, g=G_STD, max_iter=200, tol=1e-13)[0])
    assert abs(omega**2 - G_STD * k_fs * math.tanh(k_fs * depth)) <= 1e-9 * omega**2
