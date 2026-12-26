"""Duplicate engines (#5433 D7): Findley critical plane.

The two members run on the same 50 cases: 10 plane stress states times
5 Findley constants. Each state is fully reversed (R = -1) and proportional;
``CriticalPlaneAnalysis`` gets it as a time history whose components peak at
+range/2 and -range/2. Both members must agree to 1e-9 relative (plus the
0.0005 MPa rounding of ``findley_critical_plane``). The audit note is
docs/audits/duplicate-engines-2026-12-20.md, section "Critical plane (D7)".
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.fatigue.multiaxial_fatigue import StressState, findley_critical_plane
from digitalmodel.structural.fatigue.damage_accumulation import CriticalPlaneAnalysis

# (sigma_x, sigma_y, tau_xy) stress ranges in MPa; a sign sets the phase.
STATES = [
    (100.0, 0.0, 0.0), (-100.0, 0.0, 0.0), (0.0, 0.0, 80.0), (100.0, 50.0, 30.0),
    (-120.0, -40.0, 25.0), (60.0, -60.0, 0.0), (0.0, -90.0, 45.0),
    (200.0, 200.0, 0.0), (-75.0, 20.0, -60.0), (15.0 * 0.4, 0.1 * 3, 0.0),
]
K_VALUES = [0.0, 0.2, 0.3, 0.5, 1.0]
CASES = [(s, k) for s in STATES for k in K_VALUES]


def _history(sx, sy, txy, n_steps=401):
    """Fully reversed history; steps 100 and 300 sit on the +1 and -1 peaks."""
    wave = np.sin(np.linspace(0.0, 2.0 * np.pi, n_steps))
    history = np.zeros((n_steps, 6))
    history[:, 0], history[:, 1], history[:, 3] = sx / 2 * wave, sy / 2 * wave, txy / 2 * wave
    return history


@pytest.mark.parametrize("state,k", CASES)
def test_critical_plane_members_agree(state, k):
    reference = findley_critical_plane(StressState(sigma_x=state[0], sigma_y=state[1],
                                                   tau_xy=state[2]), k_findley=k)
    member = CriticalPlaneAnalysis("findley").calculate_equivalent_stress(
        _history(*state), {"k": k})
    assert math.isclose(member, reference.equivalent_stress_range,
                        rel_tol=1e-9, abs_tol=5e-4)


@pytest.mark.parametrize("state,k", CASES)
def test_reversing_every_component_changes_nothing(state, k):
    """At R = -1 the states s and -s are the same load half a cycle apart."""
    def eq(sign):
        return findley_critical_plane(StressState(
            sigma_x=sign * state[0], sigma_y=sign * state[1], tau_xy=sign * state[2]),
            k_findley=k).equivalent_stress_range
    assert eq(1.0) == eq(-1.0)


@pytest.mark.parametrize("k", K_VALUES)
def test_uniaxial_closed_form(k):
    """Uniaxial range 100 MPa: 2 max(a/2 |sin 2t| + k a cos^2 t) = 50 (k + sqrt(1 + k^2))."""
    member = CriticalPlaneAnalysis("findley").calculate_equivalent_stress(
        _history(100.0, 0.0, 0.0), {"k": k})
    assert member == pytest.approx(50.0 * (k + math.sqrt(1.0 + k * k)), rel=3e-4)


def test_static_stress_has_no_shear_amplitude():
    """Constant sigma_x 50 and tau_xy 20: tau_a = 0, so 2 k max sigma_n = 2 k (25 + sqrt(25^2 + 20^2))."""
    history = np.zeros((10, 6))
    history[:, 0], history[:, 3] = 50.0, 20.0
    member = CriticalPlaneAnalysis("findley").calculate_equivalent_stress(history, {"k": 0.5})
    assert member == pytest.approx(25.0 + math.sqrt(25.0**2 + 20.0**2), rel=1e-4)


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), float("inf"), None,
                                 "5", 1 + 0j, np.timedelta64(1, "s")])
def test_bad_scalars_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        findley_critical_plane(StressState(sigma_x=bad))
    with pytest.raises((TypeError, ValueError)):
        findley_critical_plane(StressState(sigma_x=100.0), k_findley=bad)
    with pytest.raises((TypeError, ValueError)):
        CriticalPlaneAnalysis("findley").calculate_equivalent_stress(_history(1, 0, 0), {"k": bad})
    history = _history(1, 0, 0).astype(object)
    history[5, 0] = bad
    with pytest.raises((TypeError, ValueError)):
        CriticalPlaneAnalysis("findley").calculate_equivalent_stress(history, {"k": 0.5})


@pytest.mark.parametrize("kwargs", [{"k_findley": -0.1}, {"n_angles": 0}, {"n_angles": 90.0},
                                    {"n_angles": True}, {"normalise_uniaxial": 1}])
def test_bad_options_refused(kwargs):
    with pytest.raises((TypeError, ValueError)):
        findley_critical_plane(StressState(sigma_x=100.0), **kwargs)


def test_numpy_integer_inputs_accepted():
    a = findley_critical_plane(StressState(sigma_x=np.int32(100)), n_angles=np.int32(180))
    assert a.equivalent_stress_range == findley_critical_plane(
        StressState(sigma_x=100.0)).equivalent_stress_range


@pytest.mark.parametrize("history", [np.zeros((0, 6)), np.zeros((5, 5)), np.zeros(6),
                                     np.ma.masked_array(np.zeros((3, 6)), mask=[[1] + [0] * 5] * 3),
                                     np.zeros((3, 6), dtype=bool)])
def test_bad_histories_refused(history):
    with pytest.raises((TypeError, ValueError)):
        CriticalPlaneAnalysis("findley").calculate_equivalent_stress(history, {"k": 0.5})


@pytest.mark.parametrize("column", [2, 4, 5])
def test_findley_history_refuses_out_of_plane_component(column):
    history = _history(100.0, 0.0, 0.0)
    history[:, column] = 10.0
    with pytest.raises(ValueError, match="in-plane"):
        CriticalPlaneAnalysis("findley").calculate_equivalent_stress(history, {"k": 0.5})
