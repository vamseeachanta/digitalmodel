"""Coupled-DOF Cummins forecast tests (digitalmodel #1358).

Analytic body as in ``test_cummins_coupled.py``: ``B(w) = S * exp(-(w/wc)^2)``,
``A(w) = A_inf - 2 * S * D(w/wc) / (sqrt(pi) * w)`` with ``D`` the Dawson
integral. The comparator is the frequency-domain steady state
``X = Z^-1 F`` with ``Z = C - w^2 (M + A(w)) + i w B(w)`` and
``F_j = a H_j exp(i (phi - k d))``.
"""

import math

import numpy as np
import pytest
from scipy.special import dawsn

from digitalmodel.motion_forecast.cummins import (
    cummins_forecast,
    cummins_forecast_coupled,
    retardation_kernel,
    retardation_kernel_matrix,
)
from digitalmodel.motion_forecast.models import WaveComponent, WaveForecast
from digitalmodel.motion_forecast.reconstruct import wavenumber

WC = 1.5
S = np.array([[0.3, 0.1], [0.1, 0.2]])
M = np.diag([1.0, 2.0])
A_INF = np.array([[0.5, 0.1], [0.1, 0.4]])
C = np.array([[1.0, -0.2], [-0.2, 1.5]])
W = np.linspace(0.0, 15.0, 3001)
HF = {"heave": 3.0 * np.exp(0.4j), "pitch": 1.5 * np.exp(-0.7j)}


class _ForceRAO:
    def H(self, dof, omega, heading):
        return HF.get(dof, 0.0)


def _beta(w):
    return np.exp(-((w / WC) ** 2))


def _kernel(dt):
    return retardation_kernel_matrix(W, _beta(W)[:, None, None] * S, np.arange(0.0, 15.0, dt))


def _forecast(horizon=300.0, amp=2.0, omega=0.8, phase=0.3, t0=0.0):
    return WaveForecast([WaveComponent(omega, amp, phase, 0.0)], horizon=horizon,
                        origin_time=t0, phase_reference_location=(0.0, 0.0))


def _kw(dt=0.1):
    return dict(mass=M, a_inf=A_INF, stiffness=C, kernel=_kernel(dt), dt=dt)


def test_coupled_forecast_matches_frequency_domain_amplitude_and_phase():
    # Hand check at w = 0.8, a = 2 m, d = 50 m: k = 0.065262, so
    # F = (6 at -2.56309 rad, 3 at 2.62009 rad);
    # Z11 = 0.15992 + 0.18058i, Z12 = -0.22403 + 0.06019i,
    # Z22 = 0.04395 + 0.12039i; X = (5.0098 at 1.40370, 25.8676 at 1.04274).
    # dt = 0.025 s: heave here is a small sum of near-cancelling coupled
    # terms, so the Newmark error shows more in it than in pitch. At
    # dt = 0.05 s the heave error is 0.66 %, above the 0.5 % band; it falls
    # by about dt^2 (see test_coupled_forecast_converges_with_dt).
    w, dt, dx = 0.8, 0.025, 50.0
    res = cummins_forecast_coupled(_forecast(), _ForceRAO(), ("heave", "pitch"),
                                   asset_location=(dx, 0.0), **_kw(dt))
    k = wavenumber(w)
    a = A_INF - 2.0 * S * dawsn(w / WC) / (math.sqrt(math.pi) * w)
    z = C - w**2 * (M + a) + 1j * w * S * _beta(w)
    f = 2.0 * np.array([HF["heave"], HF["pitch"]]) * np.exp(1j * (0.3 - k * dx))
    x = np.linalg.solve(z, f)
    assert k == pytest.approx(0.065262, abs=1e-6)
    assert z[0, 1] == pytest.approx(-0.22403 + 0.06019j, abs=1e-5)
    assert z[1, 1] == pytest.approx(0.04395 + 0.12039j, abs=1e-5)
    assert np.abs(x) == pytest.approx([5.0098, 25.8676], abs=1e-3)
    assert np.angle(x) == pytest.approx([1.40370, 1.04274], abs=1e-4)
    tail = res.t > 200.0
    for j, name in enumerate(("heave", "pitch")):
        expected = abs(x[j]) * np.cos(w * res.t + np.angle(x[j]))
        if name == "pitch":
            expected = np.rad2deg(expected)
        assert np.max(np.abs(res.dof[name][tail] - expected[tail])) < 0.005 * np.max(np.abs(expected))
    assert res.metadata["method"] == "cummins_coupled" and res.metadata["starts_at_rest"]
    assert res.metadata["dofs"] == ("heave", "pitch")
    # Excitation force recorded per DOF: heave amplitude a |H| = 6 N.
    assert np.max(np.abs(res.metadata["force"]["heave"])) == pytest.approx(6.0, rel=1e-3)


def _steady_error(dt, dx=50.0, w=0.8):
    res = cummins_forecast_coupled(_forecast(), _ForceRAO(), ("heave", "pitch"),
                                   asset_location=(dx, 0.0), **_kw(dt))
    a = A_INF - 2.0 * S * dawsn(w / WC) / (math.sqrt(math.pi) * w)
    z = C - w**2 * (M + a) + 1j * w * S * _beta(w)
    f = 2.0 * np.array([HF["heave"], HF["pitch"]]) * np.exp(1j * (0.3 - wavenumber(w) * dx))
    x = np.linalg.solve(z, f)
    tail = res.t > 200.0
    unit = {"heave": 1.0, "pitch": 180.0 / np.pi}
    return [np.max(np.abs(res.dof[n][tail] / unit[n]
                          - abs(x[j]) * np.cos(w * res.t[tail] + np.angle(x[j]))))
            / abs(x[j]) for j, n in enumerate(("heave", "pitch"))]


def test_coupled_forecast_converges_with_dt():
    # Newmark average acceleration is second order: halving dt cuts the
    # steady-state error by well over half in both DOFs.
    coarse, fine = _steady_error(0.05), _steady_error(0.025)
    for c, f in zip(coarse, fine):
        assert f < 0.5 * c


def test_coupling_changes_the_answer():
    # With the off-diagonal terms removed the pitch amplitude differs by more
    # than 10 %: the coupling is load-bearing, not decoration.
    dt = 0.05
    res = cummins_forecast_coupled(_forecast(), _ForceRAO(), ["heave", "pitch"], **_kw(dt))
    diag = lambda m: np.diag(np.diag(m))  # noqa: E731
    kern = _kernel(dt)
    kd = np.zeros_like(kern)
    kd[:, 0, 0], kd[:, 1, 1] = kern[:, 0, 0], kern[:, 1, 1]
    unc = cummins_forecast_coupled(_forecast(), _ForceRAO(), ["heave", "pitch"],
                                   mass=M, a_inf=diag(A_INF), stiffness=diag(C),
                                   kernel=kd, dt=dt)
    tail = res.t > 200.0
    p_c = np.max(np.abs(res.dof["pitch"][tail]))
    p_u = np.max(np.abs(unc.dof["pitch"][tail]))
    assert abs(p_c - p_u) > 0.1 * p_u


def test_one_dof_coupled_equals_one_dof_forecast():
    dt = 0.1
    k1 = retardation_kernel(W, 0.3 * _beta(W), np.arange(0.0, 15.0, dt))
    fc = _forecast(horizon=60.0)
    one = cummins_forecast(fc, _ForceRAO(), "heave", mass=1.0, a_inf=0.5,
                           stiffness=1.0, kernel=k1, dt=dt, asset_location=(20.0, 5.0))
    cpl = cummins_forecast_coupled(fc, _ForceRAO(), ["heave"], mass=[[1.0]],
                                   a_inf=[[0.5]], stiffness=[[1.0]], kernel=k1[:, None, None],
                                   dt=dt, asset_location=(20.0, 5.0))
    assert np.max(np.abs(one.dof["heave"] - cpl.dof["heave"])) < 1e-12
    assert np.array_equal(one.t, cpl.t)
    assert cpl.origin_time == one.origin_time and cpl.horizon == one.horizon


def test_dof_order_follows_the_matrices():
    # Swapping the DOF order together with the matrix rows and columns gives
    # the same motions.
    dt = 0.1
    p = np.array([[0, 1], [1, 0]])
    fc = _forecast(horizon=30.0)
    ab = cummins_forecast_coupled(fc, _ForceRAO(), ("heave", "pitch"), **_kw(dt))
    kern = _kernel(dt)
    ba = cummins_forecast_coupled(fc, _ForceRAO(), ("pitch", "heave"), mass=p @ M @ p,
                                  a_inf=p @ A_INF @ p, stiffness=p @ C @ p,
                                  kernel=p[None] @ kern @ p[None], dt=dt)
    for name in ("heave", "pitch"):  # pitch in degrees: tolerance scales with it
        assert np.max(np.abs(ab.dof[name] - ba.dof[name])) < 1e-12 * max(
            1.0, np.max(np.abs(ab.dof[name])))


@pytest.mark.parametrize("dofs, err", [
    ({"heave", "pitch"}, TypeError),
    ("heave", TypeError), (b"heave", TypeError), ((), ValueError),
    (("heave", "bogus"), ValueError), (("heave", "heave"), ValueError),
    (("heave", 1), ValueError), (("heave", None), ValueError),
])
def test_bad_dofs_refused(dofs, err):
    with pytest.raises(err):
        cummins_forecast_coupled(_forecast(horizon=1.0), _ForceRAO(), dofs, **_kw())


def test_matrix_size_must_match_dofs():
    with pytest.raises(ValueError):
        cummins_forecast_coupled(_forecast(horizon=1.0), _ForceRAO(),
                                 ("heave", "pitch", "roll"), **_kw())


def test_other_bad_inputs_refused():
    kw = _kw()
    with pytest.raises(ValueError, match="no wave components"):
        cummins_forecast_coupled(WaveForecast([], horizon=1.0), _ForceRAO(),
                                 ("heave", "pitch"), **kw)
    with pytest.raises(ValueError, match="shorter than one"):
        cummins_forecast_coupled(_forecast(horizon=0.05), _ForceRAO(),
                                 ("heave", "pitch"), **kw)
    for loc in [(np.nan, 0.0), (0.0,), (True, 0.0)]:
        with pytest.raises((TypeError, ValueError)):
            cummins_forecast_coupled(_forecast(horizon=1.0), _ForceRAO(),
                                     ("heave", "pitch"), asset_location=loc, **kw)

    class _NanPitch:
        def H(self, dof, omega, heading):
            return complex("nan") if dof == "pitch" else 1.0

    with pytest.raises(ValueError, match="force RAO for pitch"):
        cummins_forecast_coupled(_forecast(horizon=1.0), _NanPitch(),
                                 ("heave", "pitch"), **kw)


def test_rotations_returned_in_degrees():
    # MotionForecast holds rotations in degrees; the solver works in radians.
    # A free unit inertia under a unit moment gives 0.5 t^2 rad, so
    # 0.5 rad = 28.6479 deg at t = 1 s. Heave keeps metres.
    class _Unit:
        def H(self, dof, omega, heading):
            return 1.0

    fc = WaveForecast([WaveComponent(0.0, 1.0, 0.0, 0.0)], horizon=1.0)
    res = cummins_forecast_coupled(fc, _Unit(), ("heave", "pitch"), mass=np.eye(2),
                                   a_inf=np.zeros((2, 2)), stiffness=np.zeros((2, 2)),
                                   kernel=np.zeros((1, 2, 2)), dt=0.1)
    assert res.dof["heave"][-1] == pytest.approx(0.5, rel=1e-9)
    assert res.dof["pitch"][-1] == pytest.approx(28.6479, abs=1e-4)
    one = cummins_forecast(fc, _Unit(), "roll", mass=1.0, a_inf=0.0, stiffness=0.0,
                           kernel=[0.0], dt=0.1)
    assert one.dof["roll"][-1] == pytest.approx(28.6479, abs=1e-4)


def test_masked_pitch_moment_is_missing():
    class Force:
        def H(self, dof, omega, heading):
            transfers = np.ma.array([1.0, 0.1], mask=[False, True])
            return transfers[1 if dof == "pitch" else 0]

    fc = _forecast(horizon=1.0, amp=1.0, phase=0.0)
    with pytest.raises(ValueError, match="force RAO for pitch"):
        cummins_forecast_coupled(fc, Force(), ("heave", "pitch"), **_kw())
