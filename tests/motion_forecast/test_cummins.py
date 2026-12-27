"""Cummins radiation-memory equation tests (digitalmodel #1358).

Analytic body: radiation damping ``B(w) = b0 * exp(-(w/wc)^2)``. Its
retardation kernel ``K(t) = (2/pi) int_0^inf B cos(w t) dw`` is
``b0 * wc / sqrt(pi) * exp(-(wc t)^2 / 4)``, and Ogilvie's relation then
gives ``A(w) = A_inf - 2 * b0 * D(w/wc) / (sqrt(pi) * w)`` with ``D`` the
Dawson integral (``int_0^inf exp(-a t^2) sin(w t) dt = D(w/(2 sqrt a))/sqrt a``).
"""

import math

import numpy as np
import pytest
from scipy.special import dawsn

from digitalmodel.motion_forecast.cummins import (
    added_mass_infinite,
    retardation_kernel,
    simulate_cummins,
)

B0, WC, A_INF, M, C = 0.3, 1.5, 0.5, 1.0, 1.0


def _b(w):
    return B0 * np.exp(-((w / WC) ** 2))


def _a(w):
    return A_INF - 2.0 * B0 * dawsn(w / WC) / (math.sqrt(math.pi) * w)


def _k(t):
    return B0 * WC / math.sqrt(math.pi) * np.exp(-((WC * t) ** 2) / 4.0)


W = np.linspace(0.0, 15.0, 3001)
T = np.arange(0.0, 15.0 + 1e-9, 0.05)


def test_kernel_matches_analytic():
    k = retardation_kernel(W, _b(W), T)
    assert np.max(np.abs(k - _k(T))) < 1e-6
    # Hand check: K(0) = 0.3 * 1.5 / 1.77245 = 0.25389
    assert k[0] == pytest.approx(0.25389, abs=1e-5)


def test_added_mass_infinite_recovered():
    w = np.linspace(0.2, 3.0, 15)
    assert added_mass_infinite(w, _a(w), T, _k(T)) == pytest.approx(A_INF, abs=1e-4)


def test_regular_force_matches_frequency_domain_steady_state():
    # Hand check at w = 0.8: D(0.53333) = 0.44282, A = 0.31262, B = 0.22573,
    # |C - w^2 (M + A) + i w B| = |0.15992 + 0.18059i| = 0.24122, X = 4.1456.
    w, dt = 0.8, 0.05
    t = np.arange(0.0, 300.0, dt)
    k = retardation_kernel(W, _b(W), np.arange(0.0, 15.0, dt))
    x = simulate_cummins(M, A_INF, C, k, dt, np.cos(w * t))
    exact = 1.0 / abs(C - w**2 * (M + _a(w)) + 1j * w * _b(w))
    assert exact == pytest.approx(4.1456, abs=1e-3)
    tail = x[t > 200.0]
    assert np.max(np.abs(tail)) == pytest.approx(exact, rel=0.003)
    # Without memory (A_inf only, no damping) the response is far from it.
    assert abs(1.0 / abs(C - w**2 * (M + A_INF)) - exact) > 1.0


def test_numpy_integer_inputs_and_zero_stiffness_accepted():
    k = retardation_kernel(np.arange(0, 16, dtype=np.int32), _b(np.arange(16.0)),
                           np.arange(3, dtype=np.int64))
    assert k.shape == (3,) and np.all(np.isfinite(k))
    x = simulate_cummins(np.int32(1), np.int64(0), 0, k, np.float32(0.1), np.ones(5))
    assert x[0] == 0.0 and x[-1] > 0.0


def test_first_step_is_on_newmark():
    # Free mass, no memory, unit force: x = t^2 / 2 exactly under Newmark.
    x = simulate_cummins(1.0, 0.0, 0.0, [0.0], 0.1, np.ones(11))
    assert x[-1] == pytest.approx(0.5, rel=1e-9)


def test_one_sample_kernel_is_a_linear_damper():
    # Kernel [20] at dt = 0.1 is a damper 0.5 * dt * 20 = 1 N s/m. Unit mass,
    # unit force from rest: x = t - (1 - exp(-t)), 4.00674 at t = 5 s.
    t = np.arange(0.0, 5.0 + 1e-9, 0.1)
    x = simulate_cummins(1.0, 0.0, 0.0, [20.0], 0.1, np.ones(t.size))
    assert np.max(np.abs(x - (t - (1.0 - np.exp(-t))))) < 1e-3
    assert x[-1] == pytest.approx(4.00674, abs=1e-3)


BAD = [float("nan"), float("inf"), True, np.bool_(True), None, "1.0", 1 + 0j,
       np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("bad", BAD + [0.0, -1.0], ids=repr)
@pytest.mark.parametrize("name", ["mass", "dt"])
def test_bad_positive_scalars_refused(name, bad):
    kw = {"mass": 1.0, "a_inf": 0.5, "stiffness": 1.0, "dt": 0.1, name: bad}
    with pytest.raises((TypeError, ValueError)):
        simulate_cummins(kw["mass"], kw["a_inf"], kw["stiffness"], [0.1], kw["dt"], [0.0, 1.0])


@pytest.mark.parametrize("bad", BAD + [-1.0], ids=repr)
@pytest.mark.parametrize("name", ["a_inf", "stiffness"])
def test_bad_non_negative_scalars_refused(name, bad):
    kw = {"a_inf": 0.5, "stiffness": 1.0, name: bad}
    with pytest.raises((TypeError, ValueError)):
        simulate_cummins(1.0, kw["a_inf"], kw["stiffness"], [0.1], 0.1, [0.0, 1.0])


ARR_BAD = [[0.0, np.nan], [np.nan, 0.0], [0.0, True], [0.0, 1j], [0.0, None],
           ["0", "1"], np.ma.masked_array([0.0, 1.0], mask=[False, True]),
           np.array([1, 2], dtype="timedelta64[s]"), [0.0], [[0.0, 1.0]]]


@pytest.mark.parametrize("bad", ARR_BAD, ids=repr)
def test_bad_kernel_and_force_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        simulate_cummins(1.0, 0.0, 1.0, [0.1, 0.0], 0.1, bad)
    if np.size(bad) != 1:  # a one-sample kernel is valid
        with pytest.raises((TypeError, ValueError)):
            simulate_cummins(1.0, 0.0, 1.0, bad, 0.1, [0.0, 1.0])


@pytest.mark.parametrize("bad", ARR_BAD + [[1.0, 0.5], [-1.0, 0.0]], ids=repr)
def test_bad_frequency_grid_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        retardation_kernel(bad, [0.1, 0.1], [0.0])
    with pytest.raises((TypeError, ValueError)):
        added_mass_infinite(bad, [0.1, 0.1], [0.0, 1.0], [0.1, 0.0])


def test_negative_damping_time_and_shape_mismatch_refused():
    with pytest.raises(ValueError):
        retardation_kernel([0.0, 1.0], [0.1, -0.1], [0.0])
    with pytest.raises(ValueError):
        retardation_kernel([0.0, 1.0], [0.1, 0.1], [-1.0])
    with pytest.raises(ValueError, match="same length"):
        retardation_kernel([0.0, 1.0, 2.0], [0.1, 0.1], [0.0])
    with pytest.raises(ValueError, match="one-dimensional"):
        simulate_cummins(1.0, 0.0, 1.0, [[0.1, 0.0]], 0.1, [0.0, 1.0])
    with pytest.raises(ValueError, match="one-dimensional"):
        simulate_cummins(1.0, 0.0, 1.0, [0.1], 0.1, [[0.0, 1.0]])
    with pytest.raises(ValueError, match="omega > 0"):
        added_mass_infinite([0.0, 1.0], [0.1, 0.1], [0.0, 1.0], [0.1, 0.0])
    with pytest.raises(ValueError, match="must match"):
        added_mass_infinite([1.0, 2.0], [0.1, 0.1], [0.0, 1.0], [0.1, 0.0, 0.0])
    with pytest.raises(ValueError, match="must match"):
        added_mass_infinite([1.0, 2.0], [0.1, 0.1, 0.1], [0.0, 1.0], [0.1, 0.0])


# --- Wave excitation force from a phased forecast into the Cummins equation ---

from digitalmodel.motion_forecast.cummins import cummins_forecast  # noqa: E402
from digitalmodel.motion_forecast.models import WaveComponent, WaveForecast  # noqa: E402
from digitalmodel.motion_forecast.reconstruct import wavenumber  # noqa: E402

HF = 3.0 * np.exp(0.4j)  # excitation force per metre of wave amplitude


class _ForceRAO:
    def H(self, dof, omega, heading):
        return HF if dof == "heave" else 0.0


def _forecast(horizon=300.0, amp=2.0, omega=0.8, phase=0.3, t0=0.0):
    return WaveForecast([WaveComponent(omega, amp, phase, 0.0)], horizon=horizon,
                        origin_time=t0, phase_reference_location=(0.0, 0.0))


def _kernel(dt):
    return retardation_kernel(W, _b(W), np.arange(0.0, 15.0, dt))


def test_forecast_force_gives_frequency_domain_amplitude_and_phase():
    # Hand check at w = 0.8, a = 2 m, |HF| = 3: amplitude 2 * 3 * 4.1456 =
    # 24.874; phase 0.3 - k*50 + 0.4 + arg G with k = 0.64/9.80665 = 0.065262,
    # arg G = -atan2(0.18059, 0.15992) = -0.84593.
    w, dt, dx = 0.8, 0.05, 50.0
    res = cummins_forecast(_forecast(), _ForceRAO(), "heave", mass=M, a_inf=A_INF,
                           stiffness=C, kernel=_kernel(dt), dt=dt,
                           asset_location=(dx, 0.0))
    g = 1.0 / (C - w**2 * (M + _a(w)) + 1j * w * _b(w))
    amp = 2.0 * abs(HF) * abs(g)
    assert amp == pytest.approx(24.874, abs=2e-3)
    assert wavenumber(w) == pytest.approx(0.065262, abs=1e-6)
    assert np.angle(g) == pytest.approx(-0.84593, abs=1e-4)
    expected = amp * np.cos(w * res.t + 0.3 - wavenumber(w) * dx + 0.4 + np.angle(g))
    tail = res.t > 200.0
    assert np.max(np.abs(res.dof["heave"][tail] - expected[tail])) < 0.005 * amp
    assert res.t[0] == 0.0 and res.t[-1] == pytest.approx(300.0, rel=1e-9)
    assert res.metadata["method"] == "cummins" and res.metadata["starts_at_rest"]


def test_forecast_grid_on_horizon_edge_and_origin_offset():
    # Horizon 0.3 s at dt 0.1 (built from decimals): 4 samples, last on the edge.
    res = cummins_forecast(_forecast(horizon=0.1 + 0.1 + 0.1, t0=np.int32(5)),
                           _ForceRAO(), "heave", mass=np.int32(1), a_inf=0.0,
                           stiffness=0, kernel=[0.0], dt=0.1)
    assert res.t.size == 4 and res.t[0] == 5.0
    assert math.isclose(res.t[-1], 5.3, rel_tol=1e-9)
    assert res.dof["heave"][0] == 0.0


@pytest.mark.parametrize("field", ["omega", "amplitude", "phase", "heading"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, None, "1", 1j], ids=repr)
def test_forecast_bad_component_refused(field, bad):
    vals = {"omega": 0.8, "amplitude": 1.0, "phase": 0.0, "heading": 0.0, field: bad}
    fc = WaveForecast([WaveComponent(**vals)], horizon=1.0)
    with pytest.raises((TypeError, ValueError)):
        cummins_forecast(fc, _ForceRAO(), "heave", mass=1.0, a_inf=0.0,
                         stiffness=1.0, kernel=[0.0], dt=0.1)


@pytest.mark.parametrize("bad", BAD + [0.0, -1.0], ids=repr)
def test_forecast_bad_horizon_and_dt_refused(bad):
    for fc, dt in ((_forecast(horizon=bad), 0.1), (_forecast(horizon=1.0), bad)):
        with pytest.raises((TypeError, ValueError)):
            cummins_forecast(fc, _ForceRAO(), "heave", mass=1.0, a_inf=0.0,
                             stiffness=1.0, kernel=[0.0], dt=dt)


def test_forecast_other_bad_inputs_refused():
    kw = dict(mass=1.0, a_inf=0.0, stiffness=1.0, kernel=[0.0], dt=0.1)
    with pytest.raises(ValueError, match="unknown dof"):
        cummins_forecast(_forecast(horizon=1.0), _ForceRAO(), "bogus", **kw)
    with pytest.raises(ValueError, match="no wave components"):
        cummins_forecast(WaveForecast([], horizon=1.0), _ForceRAO(), "heave", **kw)
    with pytest.raises(ValueError, match="shorter than one"):
        cummins_forecast(_forecast(horizon=0.05), _ForceRAO(), "heave", **kw)
    for loc in [(np.nan, 0.0), (0.0,), (True, 0.0), ("0", "0")]:
        with pytest.raises((TypeError, ValueError)):
            cummins_forecast(_forecast(horizon=1.0), _ForceRAO(), "heave",
                             asset_location=loc, **kw)

    class _NanRAO:
        def H(self, dof, omega, heading):
            return complex("nan")

    with pytest.raises(ValueError, match="force RAO"):
        cummins_forecast(_forecast(horizon=1.0), _NanRAO(), "heave", **kw)
