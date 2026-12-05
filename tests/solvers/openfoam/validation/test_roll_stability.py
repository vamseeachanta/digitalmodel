# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Cycle-by-cycle stability qualification of the normalized roll reduction (#1577).

Hand basis as in test_normalized_roll_reduction.py: theta = theta0 sin(omega t)
with theta0 = 10 degrees and omega = 2 rad/s (T = pi s, not exactly
representable). M = a cos(omega t) + b sin(omega t), a = -1 N.m gives
B = 9/pi N.m.s/rad and b = -2 N.m gives K = 36/pi N.m/rad. The fundamental
phase is atan2(a, b). The grid has four cycles and 80 intervals per cycle.
All signals and policy values are synthetic software checks, not engineering
acceptance limits.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation.roll_stability import (
    StabilityPolicy,
    qualify_roll_reduction,
)

PERIOD = math.pi
END = 4.0 * math.pi


def _grid(cycles=4, per_cycle=80):
    return np.linspace(0.0, cycles * PERIOD, cycles * per_cycle + 1)


def _policy(**overrides):
    values = dict(sampling_rel_tol=1e-6, amplitude_rel_tol=0.01, phase_tol_rad=0.01,
                  min_fundamental_amplitude=1e-3)
    values.update(overrides)
    return StabilityPolicy(**values)


def _qualify(t, m, window=(0.0, END), policy=None, **overrides):
    options = dict(roll_amplitude_deg=10.0, settled_window=window,
                   max_condition_number=10.0,
                   policy=policy if policy is not None else _policy())
    options.update(overrides)
    return qualify_roll_reduction(t, m, PERIOD, **options)


def _reject(match, t, m, **kwargs):
    with pytest.raises(ValueError, match=match):
        _qualify(t, m, **kwargs)


# --- stable signals ---------------------------------------------------------------

def test_pure_damping_recovers_the_reducer_coefficients():
    t = _grid()
    result = _qualify(t, -np.cos(2.0 * t))
    assert result.reduction.damping == pytest.approx(9.0 / math.pi)
    assert result.reduction.stiffness == pytest.approx(0.0, abs=1e-12)
    assert len(result.cycles) == 4


def test_pure_stiffness_recovers_the_reducer_coefficients():
    t = _grid()
    result = _qualify(t, -2.0 * np.sin(2.0 * t))
    assert result.reduction.stiffness == pytest.approx(36.0 / math.pi)
    assert result.reduction.damping == pytest.approx(0.0, abs=1e-12)


def test_mixed_signal_with_harmonic_passes_and_retains_diagnostics():
    t = _grid()
    m = -np.cos(2.0 * t) - 2.0 * np.sin(2.0 * t) + 0.3 * np.sin(4.0 * t)
    result = _qualify(t, m)
    assert result.reduction.damping == pytest.approx(9.0 / math.pi)
    assert result.reduction.stiffness == pytest.approx(36.0 / math.pi)
    assert result.policy == _policy()
    assert result.window == (0.0, pytest.approx(END))
    phase = math.atan2(-1.0, -2.0)
    for k, cycle in enumerate(result.cycles):
        assert cycle.index == k
        assert cycle.amplitude == pytest.approx(math.sqrt(5.0))
        assert cycle.phase_rad == pytest.approx(phase)
        assert cycle.window[0] == pytest.approx(k * PERIOD)
        assert cycle.window[1] == pytest.approx((k + 1) * PERIOD)
    # adjacent diagnostics share exactly one boundary sample
    for left, right in zip(result.cycles, result.cycles[1:]):
        assert left.window[1] == right.window[0]
    # the whole-window fit uses each original sample once
    assert result.reduction.sample_count == t.size


def test_cycle_boundaries_follow_the_reducer_cycle_count():
    # T = pi is not representable; each cycle still spans >= one period as the
    # reducer computes it, so per-cycle fits with min_cycles=1 succeed.
    t = _grid()
    result = _qualify(t, -np.cos(2.0 * t))
    for cycle in result.cycles:
        assert (cycle.window[1] - cycle.window[0]) / PERIOD >= 1.0


def test_phase_wrapping_across_plus_minus_pi_is_not_drift():
    # M = -2 sin(omega t + phi(t)) has fundamental phase phi - pi; a small phi ramp
    # through zero moves the phase across the +/-pi cut.
    t = _grid()
    phi = -0.002 + 0.004 * t / END
    result = _qualify(t, -2.0 * np.sin(2.0 * t + phi))
    signs = {math.copysign(1.0, c.phase_rad) for c in result.cycles}
    assert signs == {1.0, -1.0}  # the cut is crossed
    assert all(abs(c.phase_change_rad) < 0.01 for c in result.cycles)


# --- drift -------------------------------------------------------------------------

def test_amplitude_drift_fails_naming_the_cycle_and_criterion():
    t = _grid()
    m = (1.0 + 0.04 * t / PERIOD) * (-np.cos(2.0 * t) - 2.0 * np.sin(2.0 * t))
    _reject(r"cycle [1-3]: fundamental amplitude", t, m)
    _qualify(t, m, policy=_policy(amplitude_rel_tol=0.2))  # wider policy passes


def test_accumulated_drift_is_caught_against_the_first_cycle():
    # 0.6 % per cycle passes an adjacent comparison at 1 % but reaches 1.8 % by cycle 3.
    t = _grid()
    m = (1.0 + 0.006 * t / PERIOD) * (-np.cos(2.0 * t) - 2.0 * np.sin(2.0 * t))
    _reject(r"cycle [23]: fundamental amplitude", t, m)


def test_phase_drift_fails_naming_the_cycle_and_criterion():
    t = _grid()
    _reject(r"cycle [1-3]: fundamental phase", t, -2.0 * np.sin(2.0 * t + 0.05 * t / PERIOD))


# --- refusals ----------------------------------------------------------------------

def test_one_cycle_is_insufficient():
    t = _grid()
    _reject("two complete cycles", t, -np.cos(2.0 * t), window=(0.0, PERIOD))


def test_irregular_spacing_is_refused():
    t = _grid()
    jittered = t.copy()
    jittered[1:-1] += 1e-3 * np.sin(7.0 * np.arange(1, t.size - 1))
    _reject("uniform", jittered, -np.cos(2.0 * jittered))


def test_truncated_end_cycle_is_refused():
    t = _grid()
    _reject("partial", t, -np.cos(2.0 * t), window=(0.0, 3.5 * PERIOD))


def test_boundary_between_samples_is_refused():
    # 80.5 intervals per period: the cycle-1 boundary falls between two samples.
    t = np.linspace(0.0, END, 4 * 80 + 3)
    _reject("aligned", t, -np.cos(2.0 * t))


def test_near_zero_fundamental_has_no_identifiable_phase():
    t = _grid()
    _reject("identification floor", t, 1e-6 * (-np.cos(2.0 * t)))
    _reject("identification floor", t, 0.5 * np.sin(4.0 * t))  # second harmonic only


@pytest.mark.parametrize("field,value", [
    ("sampling_rel_tol", math.nan), ("sampling_rel_tol", -1e-6), ("sampling_rel_tol", 1.0),
    ("amplitude_rel_tol", math.inf), ("amplitude_rel_tol", 0.0),
    ("phase_tol_rad", math.nan), ("phase_tol_rad", 0.0), ("phase_tol_rad", 4.0),
    ("min_fundamental_amplitude", math.nan), ("min_fundamental_amplitude", 0.0),
    ("min_fundamental_amplitude", True),
])
def test_invalid_policy_values_are_refused(field, value):
    with pytest.raises(ValueError, match=field):
        _policy(**{field: value})


def test_policy_must_be_a_stability_policy():
    t = _grid()
    with pytest.raises(TypeError, match="StabilityPolicy"):
        _qualify(t, -np.cos(2.0 * t), policy={"sampling_rel_tol": 1e-6})


def test_reducer_refusals_still_apply_per_cycle():
    # Five intervals per cycle leave six samples, too few for the seven-parameter
    # fit; the reducer's refusal is re-raised with the cycle index.
    t = _grid(per_cycle=5)
    _reject("cycle 0: .*more than seven samples", t, -np.cos(2.0 * t))
