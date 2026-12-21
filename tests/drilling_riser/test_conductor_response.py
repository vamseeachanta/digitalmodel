"""#1345 (C2): conductor wellhead-moment model (Hetényi beam-on-elastic-foundation).

The riser lower-flex-joint reaction H acts a stand-off ``h_stack`` above the
mudline. Below the mudline that is an end force H plus an end moment
``M0 = H * h_stack`` in the same sense, so the moment keeps rising at the rate H
as it enters the soil:

    M(x) = M0 e^{-bx}(cos bx + sin bx) + (H/b) e^{-bx} sin bx,   b = (k/4EI)^{1/4}
    dM/dx = 0  at  tan bx = 1/(1 + 2 b h_stack)

The finite-difference test solves the beam without this closed form.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.conductor_response import (
    ConductorResponse,
    solve_conductor_moment,
)

# 30" conductor in firm soil (SI, synthetic screening values).
_OD, _WT, _E = 0.762, 0.0254, 2.07e11
_I = math.pi / 64.0 * (_OD**4 - (_OD - 2 * _WT) ** 4)
_EI = _E * _I
_BASE = dict(soil_modulus_n_per_m2=5.0e6, ei_nm2=_EI)


def test_zero_shear_zero_moment():
    r = solve_conductor_moment(shear_n=0.0, stand_off_m=18.0, **_BASE)
    assert isinstance(r, ConductorResponse)
    assert r.max_moment_nm == pytest.approx(0.0, abs=1e-6)


def test_peak_lies_below_the_mudline_and_exceeds_the_standoff_moment():
    H, h = 5.0e5, 18.0
    r = solve_conductor_moment(shear_n=H, stand_off_m=h, n_nodes=20001, **_BASE)
    b = r.beta_per_m
    assert b == pytest.approx((5.0e6 / (4.0 * _EI)) ** 0.25)
    assert r.stand_off_moment_nm == pytest.approx(H * h)
    assert r.moment_nm[0] == pytest.approx(H * h, rel=1e-12)
    phase = math.atan(1.0 / (1.0 + 2.0 * b * h))
    peak = math.exp(-phase) * (
        H * h * (math.cos(phase) + math.sin(phase)) + H / b * math.sin(phase))
    assert r.max_moment_nm == pytest.approx(peak, rel=1e-6)
    assert r.max_moment_nm > r.stand_off_moment_nm
    assert b * r.x_m[int(np.argmax(r.moment_nm))] == pytest.approx(phase, abs=1e-3)


def test_zero_standoff_gives_the_tabulated_end_force_peak():
    """Hetényi end-force case: peak (H/b) e^{-pi/4} sin(pi/4) = 0.3224 H/b."""
    r = solve_conductor_moment(shear_n=1.0e5, stand_off_m=0.0, n_nodes=20001, **_BASE)
    assert r.max_moment_nm == pytest.approx(0.32240 * 1.0e5 / r.beta_per_m, rel=1e-4)


@pytest.mark.parametrize("beta_h", [0.3, 1.0, 3.0])
def test_moment_matches_a_finite_difference_beam(beta_h):
    """Central differences on EI y'''' + k y = 0 with only the physical end conditions.

    Top: EI y'' = H h (moment of the force acting above the mudline) and
    EI y''' = H (shear is continuous through the mudline). Free at depth 12/b.
    """
    H, b = 1.0e5, 0.1
    ei = 1.0e10
    k = 4.0 * ei * b**4
    h = beta_h / b
    n = 1201
    dx = 12.0 / b / (n - 1)
    size = n + 4  # two ghost nodes beyond each end
    a = np.zeros((size, size))
    rhs = np.zeros(size)
    for i in range(2, n + 2):
        a[i, i - 2:i + 3] = ei / dx**4 * np.array([1.0, -4.0, 6.0, -4.0, 1.0])
        a[i, i] += k

    def second(j):
        row = np.zeros(size)
        row[j - 1:j + 2] = np.array([1.0, -2.0, 1.0]) / dx**2
        return row

    def third(j):
        row = np.zeros(size)
        row[j - 2:j + 3] = np.array([-0.5, 1.0, 0.0, -1.0, 0.5]) / dx**3
        return row

    a[0], rhs[0] = ei * second(2), H * h
    a[1], rhs[1] = ei * third(2), H
    a[-2], a[-1] = second(n + 1), third(n + 1)
    scale = np.abs(a).max(axis=1)
    y = np.linalg.solve(a / scale[:, None], rhs / scale)
    moment = ei * (y[1:-3] - 2.0 * y[2:-2] + y[3:-1]) / dx**2
    r = solve_conductor_moment(shear_n=H, stand_off_m=h, soil_modulus_n_per_m2=k, ei_nm2=ei,
                               n_char_lengths=12.0, n_nodes=n)
    assert np.abs(r.moment_nm - moment).max() < 2e-4 * r.max_moment_nm


@pytest.mark.parametrize("change", [
    {"soil_modulus_n_per_m2": 0.0}, {"ei_nm2": -1.0}, {"shear_n": -1.0}, {"stand_off_m": -1.0}])
def test_invalid_inputs_are_rejected(change):
    with pytest.raises(ValueError):
        solve_conductor_moment(**{"shear_n": 1.0e5, "stand_off_m": 18.0, **_BASE, **change})


def test_standoff_moment_dominates_soil_reaction_term():
    H, h = 5.0e5, 18.0
    r = solve_conductor_moment(shear_n=H, stand_off_m=h, **_BASE)
    soil_reaction_peak = 0.3224 * H / r.beta_per_m  # pure end-force Hetényi peak
    # the stand-off moment is ~an order of magnitude larger (non-conservative to omit)
    assert r.max_moment_nm > 5.0 * soil_reaction_peak


def test_monotone_in_shear_and_standoff():
    a = solve_conductor_moment(shear_n=2.0e5, stand_off_m=18.0, **_BASE)
    b = solve_conductor_moment(shear_n=6.0e5, stand_off_m=18.0, **_BASE)
    c = solve_conductor_moment(shear_n=2.0e5, stand_off_m=25.0, **_BASE)
    assert b.max_moment_nm > a.max_moment_nm > 0.0     # more shear -> more moment
    assert c.max_moment_nm > a.max_moment_nm            # more stand-off -> more moment


def test_moment_decays_with_depth():
    r = solve_conductor_moment(shear_n=5.0e5, stand_off_m=18.0, **_BASE)
    # decayed to a small fraction of the mudline peak by the far end of the grid
    assert abs(r.moment_nm[-1]) < 0.05 * r.max_moment_nm
    assert r.beta_per_m > 0.0
