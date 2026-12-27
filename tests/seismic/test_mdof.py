# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Analytic checks of the base-driven linear MDOF integrator (#1187).

All values are synthetic SI choices. The step-load history is the closed-form
modal solution, not another time integrator.
"""

import warnings

import numpy as np
import pytest

from digitalmodel.seismic.mdof import integrate_mdof
from digitalmodel.seismic.sdof import integrate_sdof

M = np.diag([2.0, 1.0])
K = np.array([[300.0, -100.0], [-100.0, 100.0]])


def test_undamped_step_matches_modal_closed_form():
    # Each mode j: q'' + w_j² q = -G_j A, from rest, so
    # q = -G_j A (1 - cos w_j t) / w_j², with G_j = phi_jᵀ M r for M-normal phi_j.
    accel = 0.5
    time = np.linspace(0.0, 3.0, 30001)
    result = integrate_mdof(time, np.full_like(time, accel), mass_kg=M, stiffness_n_m=K)
    m_half_inv = np.diag(1.0 / np.sqrt(np.diag(M)))
    w2, vecs = np.linalg.eigh(m_half_inv @ K @ m_half_inv)
    phi = m_half_inv @ vecs  # M-normalised mode shapes
    expected = np.zeros((time.size, 2))
    for j in range(2):
        gamma = phi[:, j] @ M @ np.ones(2)
        q = -gamma * accel * (1.0 - np.cos(np.sqrt(w2[j]) * time)) / w2[j]
        expected += np.outer(q, phi[:, j])
    np.testing.assert_allclose(result.relative_displacement_m, expected, atol=2e-7)
    np.testing.assert_allclose(
        result.absolute_acceleration_m_s2,
        result.relative_acceleration_m_s2 + accel,
    )


def test_damped_step_settles_to_static_offset():
    # Static equilibrium K u = -M r A gives u = [-0.015, -0.025] m for A = 1.
    damping = 0.4 * K + 2.0 * M
    time = np.linspace(0.0, 20.0, 4001)
    result = integrate_mdof(
        time, np.ones_like(time), mass_kg=M, stiffness_n_m=K, damping_n_s_m=damping
    )
    np.testing.assert_allclose(result.relative_displacement_m[-1], [-0.015, -0.025], atol=1e-9)


def test_uncoupled_dofs_match_sdof_and_accept_int32():
    time = np.arange(0, 201, dtype=np.int32) * 0.01
    ground = np.sin(7.0 * time)
    mass = np.diag(np.array([4, 1], dtype=np.int32))
    stiffness = np.diag(np.array([400, 900], dtype=np.int32))
    result = integrate_mdof(time, ground, mass_kg=mass, stiffness_n_m=stiffness,
                            influence=np.array([1, 2], dtype=np.int32))
    for j, (period, r) in enumerate([(2 * np.pi / 10.0, 1.0), (2 * np.pi / 30.0, 2.0)]):
        single = integrate_sdof(time, r * ground, natural_period_s=period)
        np.testing.assert_allclose(
            result.relative_displacement_m[:, j], single.relative_displacement_m, atol=1e-12
        )


T = np.linspace(0.0, 1.0, 11)
G = np.zeros(11)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"time_s": np.r_[T[:-1], np.nan]},
        {"ground_acceleration_m_s2": np.r_[G[:-1], np.nan]},
        {"ground_acceleration_m_s2": None},
        {"ground_acceleration_m_s2": G[:5]},
        {"ground_acceleration_m_s2": G.astype(complex)},
        {"ground_acceleration_m_s2": np.ma.masked_array(G, mask=[True] + [False] * 10)},
        {"ground_acceleration_m_s2": [True] * 11},
        {"time_s": np.r_[0.0, 0.1, 0.3, T[3:]]},
        {"time_s": T.astype("timedelta64[s]")},
        {"mass_kg": np.diag([1.0, -1.0])},
        {"mass_kg": np.array([[1.0, 0.5], [0.0, 1.0]])},
        {"mass_kg": "1"},
        {"stiffness_n_m": np.array([[np.nan, 0.0], [0.0, 1.0]])},
        {"stiffness_n_m": np.eye(3)},
        {"stiffness_n_m": np.diag([1.0, -1.0])},
        {"damping_n_s_m": np.eye(2, dtype=bool)},
        {"influence": [1.0, 1.0, 1.0]},
        {"influence": [1.0, np.inf]},
        {"method": "central_difference"},
    ],
)
def test_refuses_out_of_domain_inputs(kwargs):
    args = {"time_s": T, "ground_acceleration_m_s2": G, "mass_kg": M, "stiffness_n_m": K}
    args.update(kwargs)
    with pytest.raises(ValueError):
        integrate_mdof(args.pop("time_s"), args.pop("ground_acceleration_m_s2"), **args)


# After-merge read of #7028: arithmetic that overflows float64 must give the
# promised ValueError, also when warnings are errors (as in the pytest config).
@pytest.mark.parametrize(
    ("kwargs", "message"),
    [
        # M r = [2.5e308, 2.5e308] overflows float64 (max about 1.798e308).
        ({"mass_kg": [[1.5e308, 1e308], [1e308, 1.5e308]],
          "ground_acceleration_m_s2": np.sin(3.0 * T)}, "floating-point range"),
        # 1e308 - (-1e308) = 2e308 overflows in the time step.
        ({"time_s": [-1e308, 1e308], "ground_acceleration_m_s2": [0.0, 0.0]},
         "time_s must be strictly increasing with finite steps"),
        # |1.7e308 - (-1.7e308)| = 3.4e308 overflows in the symmetry test.
        ({"mass_kg": [[1e308, 1.7e308], [-1.7e308, 1e308]]}, "mass_kg must be symmetric"),
    ],
)
@pytest.mark.parametrize("warning_mode", ["error", "ignore"])
def test_float_overflow_is_value_error(kwargs, message, warning_mode):
    args = {"time_s": T, "ground_acceleration_m_s2": G, "mass_kg": M, "stiffness_n_m": K}
    args.update(kwargs)
    with warnings.catch_warnings():
        warnings.simplefilter(warning_mode)
        with pytest.raises(ValueError, match=message):
            integrate_mdof(args.pop("time_s"), args.pop("ground_acceleration_m_s2"), **args)


def test_result_time_is_not_the_callers_array():
    time = np.linspace(0.0, 1.0, 11)
    result = integrate_mdof(time, G, mass_kg=M, stiffness_n_m=K)
    assert not np.shares_memory(result.time_s, time)
    np.testing.assert_array_equal(result.time_s, time)


@pytest.mark.parametrize("mass, stiffness", [
    (np.full((2, 2), 2.), 1e5 * np.eye(2)), (np.eye(2), np.diag([1e12, -1])),
])
def test_invalid_mode(mass, stiffness):
    with pytest.raises(ValueError):
        integrate_mdof([0, .01, .02], [0, 1, 0], mass_kg=mass, stiffness_n_m=stiffness)
