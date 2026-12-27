"""Coupled-DOF Cummins equation tests (digitalmodel #1358).

Analytic body: damping matrix ``B(w) = S * exp(-(w/wc)^2)`` with ``S``
symmetric and positive definite. Each entry follows the one-DOF analytic
body of ``test_cummins.py``: ``K(t) = S * wc / sqrt(pi) * exp(-(wc t)^2 / 4)``
and ``A(w) = A_inf - 2 * S * D(w/wc) / (sqrt(pi) * w)``.
"""

import math

import numpy as np
import pytest
from scipy.special import dawsn

from digitalmodel.motion_forecast.cummins import (
    retardation_kernel,
    retardation_kernel_matrix,
    simulate_cummins,
    simulate_cummins_coupled,
)

WC = 1.5
S = np.array([[0.3, 0.1], [0.1, 0.2]])
M = np.diag([1.0, 2.0])
A_INF = np.array([[0.5, 0.1], [0.1, 0.4]])
C = np.array([[1.0, -0.2], [-0.2, 1.5]])
W = np.linspace(0.0, 15.0, 3001)


def _beta(w):
    return np.exp(-((w / WC) ** 2))


def _a(w):
    return A_INF - 2.0 * S * dawsn(w / WC) / (math.sqrt(math.pi) * w)


def _kernel(dt):
    return retardation_kernel_matrix(W, _beta(W)[:, None, None] * S, np.arange(0.0, 15.0, dt))


def test_kernel_matrix_matches_analytic_and_allows_negative_off_diagonal():
    t = np.arange(0.0, 15.0, 0.05)
    sneg = np.array([[0.3, -0.1], [-0.1, 0.2]])
    k = retardation_kernel_matrix(W, _beta(W)[:, None, None] * sneg, t)
    exact = sneg[None] * (WC / math.sqrt(math.pi) * np.exp(-((WC * t) ** 2) / 4.0))[:, None, None]
    assert k.shape == (t.size, 2, 2)
    assert np.max(np.abs(k - exact)) < 1e-6
    # Hand check: K12(0) = -0.1 * 1.5 / 1.77245 = -0.084628
    assert k[0, 0, 1] == pytest.approx(-0.084628, abs=1e-5)


def test_coupled_steady_state_matches_frequency_domain():
    # Hand check at w = 0.8: D(0.53333) = 0.44282, so A(w) = A_inf - 0.62476 S.
    w, dt = 0.8, 0.05
    t = np.arange(0.0, 300.0, dt)
    force = np.column_stack([np.cos(w * t), np.zeros(t.size)])
    x = simulate_cummins_coupled(M, A_INF, C, _kernel(dt), dt, force)
    z = C - w**2 * (M + _a(w)) + 1j * w * S * _beta(w)
    g = np.linalg.solve(z, [1.0, 0.0])
    assert dawsn(0.8 / WC) == pytest.approx(0.44282, abs=1e-5)
    assert np.abs(g) == pytest.approx([1.5671, 2.8365], abs=1e-4)
    tail = t > 200.0
    for i in range(2):
        expected = abs(g[i]) * np.cos(w * t + np.angle(g[i]))
        assert np.max(np.abs(x[tail, i] - expected[tail])) < 0.005 * abs(g[i])
    # The second DOF moves only through coupling, and visibly so.
    assert abs(g[1]) > 0.1 * abs(g[0])


@pytest.mark.parametrize("nk", [1, 50, 101, 400])  # shorter, one less, equal, longer
def test_diagonal_system_equals_two_one_dof_runs(nk):
    dt, n = 0.1, 101
    t = dt * np.arange(n)
    b = 0.3 * _beta(W)
    k1 = retardation_kernel(W, b, dt * np.arange(nk))
    k2 = retardation_kernel(W, 2.0 * b, dt * np.arange(nk))
    kern = np.zeros((nk, 2, 2))
    kern[:, 0, 0], kern[:, 1, 1] = k1, k2
    force = np.column_stack([np.cos(0.8 * t), np.sin(0.5 * t)])
    x = simulate_cummins_coupled(np.diag([1.0, 2.0]), np.diag([0.5, 0.4]),
                                 np.diag([1.0, 1.5]), kern, dt, force)
    assert np.allclose(x[:, 0], simulate_cummins(1.0, 0.5, 1.0, k1, dt, force[:, 0]),
                       rtol=1e-12, atol=1e-12)
    assert np.allclose(x[:, 1], simulate_cummins(2.0, 0.4, 1.5, k2, dt, force[:, 1]),
                       rtol=1e-12, atol=1e-12)
    # First and last samples: at rest at t = 0, finite at the end.
    assert np.all(x[0] == 0.0) and np.all(np.isfinite(x[-1]))


def test_free_mass_is_exact_and_numpy_integers_accepted():
    # Free unit masses, no memory, unit force: x = t^2 / 2 exactly under Newmark.
    eye = np.eye(2, dtype=np.int32)
    x = simulate_cummins_coupled(eye, np.zeros((2, 2), dtype=np.int64), np.zeros((2, 2)),
                                 np.zeros((1, 2, 2)), np.float32(0.5), np.ones((11, 2)))
    assert x[-1] == pytest.approx([12.5, 12.5], rel=1e-9)


def test_two_sample_force_is_one_newmark_step():
    # Unit masses and stiffness, unit force, dt = 0.1: acc1 = 0.9975 / 1.0025,
    # x1 = 0.0025 * (1 + acc1) = 0.005 / 1.0025 = 0.00498753.
    x = simulate_cummins_coupled(np.eye(2), np.zeros((2, 2)), np.eye(2),
                                 np.zeros((1, 2, 2)), 0.1, np.ones((2, 2)))
    assert x.shape == (2, 2) and np.all(x[0] == 0.0)
    assert x[1] == pytest.approx([0.00498753, 0.00498753], rel=1e-6)


ARR_BAD = [np.nan, np.inf, True, 1j, None, "1"]


@pytest.mark.parametrize("bad", ARR_BAD, ids=repr)
@pytest.mark.parametrize("name", ["mass", "a_inf", "stiffness", "kernel", "force"])
def test_bad_entries_refused(name, bad):
    kw = {"mass": np.eye(2), "a_inf": np.zeros((2, 2)), "stiffness": np.eye(2),
          "kernel": np.zeros((1, 2, 2)), "force": np.zeros((3, 2))}
    arr = kw[name].astype(object)
    arr.flat[-1] = bad
    kw[name] = arr.tolist()
    with pytest.raises((TypeError, ValueError)):
        simulate_cummins_coupled(kw["mass"], kw["a_inf"], kw["stiffness"], kw["kernel"],
                                 0.1, kw["force"])


def test_masked_time_and_bad_dt_refused():
    masked = np.ma.masked_array(np.zeros((3, 2)), mask=[[0, 0], [0, 0], [0, 1]])
    timed = np.zeros((3, 2), dtype="timedelta64[s]")
    for f in (masked, timed):
        with pytest.raises((TypeError, ValueError)):
            simulate_cummins_coupled(np.eye(2), np.zeros((2, 2)), np.eye(2),
                                     np.zeros((1, 2, 2)), 0.1, f)
    for dt in (0.0, -0.1, np.nan, True, None, np.timedelta64(1, "s"), 1j):
        with pytest.raises((TypeError, ValueError)):
            simulate_cummins_coupled(np.eye(2), np.zeros((2, 2)), np.eye(2),
                                     np.zeros((1, 2, 2)), dt, np.zeros((3, 2)))


def test_bad_shapes_and_mass_refused():
    ok = dict(a_inf=np.zeros((2, 2)), stiffness=np.eye(2), kernel=np.zeros((1, 2, 2)),
              dt=0.1, force=np.zeros((3, 2)))
    cases = [
        ({"mass": np.eye(3)}, "square"),
        ({"mass": np.ones(2)}, "square"),
        ({"a_inf": np.zeros((2, 3))}, "square"),
        ({"stiffness": np.eye(3)}, "square"),
        ({"kernel": np.zeros((2, 2))}, "kernel"),
        ({"kernel": np.zeros((0, 2, 2))}, "kernel"),
        ({"force": np.zeros((1, 2))}, "force"),
        ({"force": np.zeros((3, 3))}, "force"),
        ({"force": np.zeros(3)}, "force"),
        ({"mass": np.array([[1.0, 0.5], [0.0, 1.0]])}, "symmetric"),
        ({"mass": np.diag([1.0, 0.0])}, "positive definite"),
        ({"mass": np.diag([1.0, -1.0])}, "positive definite"),
    ]
    for change, match in cases:
        kw = {"mass": np.eye(2), **ok, **change}
        with pytest.raises(ValueError, match=match):
            simulate_cummins_coupled(**kw)
    # M + A_inf singular: no acceleration can be solved for.
    with pytest.raises(ValueError, match="singular"):
        simulate_cummins_coupled(np.eye(2), -np.eye(2), np.zeros((2, 2)),
                                 np.zeros((1, 2, 2)), 0.1, np.ones((3, 2)))


def test_kernel_matrix_bad_inputs_refused():
    with pytest.raises(ValueError, match="shape"):
        retardation_kernel_matrix([0.0, 1.0], np.zeros((3, 2, 2)), [0.0])
    with pytest.raises(ValueError, match="shape"):
        retardation_kernel_matrix([0.0, 1.0], np.zeros((2, 2, 3)), [0.0])
    with pytest.raises(ValueError, match="strictly increasing"):
        retardation_kernel_matrix([1.0, 0.5], np.zeros((2, 1, 1)), [0.0])
    with pytest.raises(ValueError):
        retardation_kernel_matrix([0.0, 1.0], np.zeros((2, 1, 1)), [-1.0])
    for bad in (np.nan, True, 1j, None):
        b = np.zeros((2, 1, 1)).astype(object)
        b[1, 0, 0] = bad
        with pytest.raises((TypeError, ValueError)):
            retardation_kernel_matrix([0.0, 1.0], b.tolist(), [0.0])


def test_rank_one_rigid_mass_is_not_positive_definite():
    # [1, 3] outer product: determinant 9 - 9 = 0 even if eigvalsh rounds up.
    with pytest.raises(ValueError, match="positive definite"):
        simulate_cummins_coupled([[1, 3], [3, 9]], np.eye(2), np.eye(2),
                                 np.zeros((1, 2, 2)), 0.1, np.ones((3, 2)))


@pytest.mark.parametrize("newmark", [False, True])
def test_rank_one_system_is_singular_despite_roundoff(newmark):
    # Both systems reduce to B with determinant 25 * 225 - 75**2 = 0.
    eye, zero = np.eye(2), np.zeros((2, 2))
    delta = np.array([[25., 75.], [75., 225.]]) - eye
    added, stiffness, dt = (zero, 4 * delta, 1.0) if newmark else (delta, zero, 0.1)
    with pytest.raises(ValueError, match="singular"):
        simulate_cummins_coupled(eye, added, stiffness, zero[None], dt, np.ones((2, 2)))
