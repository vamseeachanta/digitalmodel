"""Error vs lead against a HOS reference of an irregular sea (#1357).

The reference is a higher-order spectral (HOS) run, the method HOS-Ocean uses:
deep water, long-crested, periodic domain, order M = 3, in the form of
Dommermuth & Yue (1987, J. Fluid Mech. 184) with the nonlinear terms ramped in
by ``1 - exp(-(t/Ta)^4)`` (Dommermuth 2000, Wave Motion 32). The solver lives
here, in the test, as a reference only. Checks before the result is used:

* regular wave, ka = 0.1: the HOS frequency rises by (ka)^2 / 2, the
  third-order Stokes value, within 2 %;
* Hs = 0.01 m: HOS equals the linear forecast (nrmse < 1e-3);
* the table in ``motion_forecast/docs/reference-compare.md`` comes from
  ``test_hos_irregular_error_table``.
"""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import GRAVITY, WaveComponent, WaveForecast
from digitalmodel.motion_forecast.reference_compare import error_vs_lead
from digitalmodel.motion_forecast.wave_source import bin_spectrum

G = GRAVITY
TP = 10.0
LAM_P = G * TP**2 / (2.0 * np.pi)            # 156.13 m deep-water peak wavelength
DT = 0.1
EDGES = np.arange(0.0, 301.0, 30.0)


def _hos(eta, psi, length, n_steps, *, order=3, t_relax=0.0, probes=(0,)):
    """March (eta, psi_surface) with RK4; return eta at ``probes`` each step."""
    n = eta.size
    k = 2.0 * np.pi * np.fft.fftfreq(n, length / n)
    ak = np.abs(k)
    keep = ak <= ak.max() * 2.0 / (order + 1)      # de-aliasing
    fft = np.fft.fft

    def ifft(f):
        return np.real(np.fft.ifft(f))

    def rhs(eta, psi, ramp):
        phi = [psi]                                 # phi^(m) on z = 0
        for m in range(2, order + 1):
            phi.append(-sum(eta**j / math.factorial(j) * ifft(ak**j * fft(phi[m - 1 - j]))
                            for j in range(1, m)))
        w = sum(eta**j / math.factorial(j) * ifft(ak ** (j + 1) * fft(phi[m - 1]))
                for m in range(1, order + 1) for j in range(order - m + 1))
        w1 = ifft(ak * fft(psi))
        ex, px = ifft(1j * k * fft(eta)), ifft(1j * k * fft(psi))
        d_eta = -ex * px + (1.0 + ex**2) * w
        d_psi = -0.5 * px**2 + 0.5 * (1.0 + ex**2) * w**2
        d_eta = w1 + ramp * (d_eta - w1)
        d_psi = -G * eta + ramp * d_psi
        return (ifft(np.where(keep, fft(d_eta), 0.0)), ifft(np.where(keep, fft(d_psi), 0.0)))

    def ramp(t):
        return 1.0 if t_relax <= 0 else 1.0 - math.exp(-((t / t_relax) ** 4))

    out = np.empty((n_steps, len(probes)))
    for s in range(n_steps):
        out[s] = eta[list(probes)]
        t = s * DT
        k1 = rhs(eta, psi, ramp(t))
        k2 = rhs(eta + DT / 2 * k1[0], psi + DT / 2 * k1[1], ramp(t + DT / 2))
        k3 = rhs(eta + DT / 2 * k2[0], psi + DT / 2 * k2[1], ramp(t + DT / 2))
        k4 = rhs(eta + DT * k3[0], psi + DT * k3[1], ramp(t + DT))
        eta = eta + DT / 6 * (k1[0] + 2 * k2[0] + 2 * k3[0] + k4[0])
        psi = psi + DT / 6 * (k1[1] + 2 * k2[1] + 2 * k3[1] + k4[1])
    return out


def _irregular(hs, duration=300.0, n=512):
    """JONSWAP (gamma 3.3, Tp 10 s) on 16 peak wavelengths; nrmse at 16 probes."""
    length = 16 * LAM_P
    x = np.arange(n) * length / n
    dk = 2.0 * np.pi / length
    kn = dk * np.arange(1, n // 2)
    wn = np.sqrt(G * kn)
    wp = 2.0 * np.pi / TP
    sel = (wn >= 0.6 * wp) & (wn <= 2.5 * wp)
    kn, wn = kn[sel], wn[sel]
    dw = 0.5 * np.sqrt(G / kn) * dk                # d_omega = (d omega / dk) dk
    ph = np.random.default_rng(1357).uniform(0.0, 2.0 * np.pi, kn.size)
    a = np.sqrt(2.0 * bin_spectrum(wn, dw, hs, TP) * dw)
    arg = kn[:, None] * x + ph[:, None]
    eta = (a[:, None] * np.cos(arg)).sum(0)
    psi = ((G * a / wn)[:, None] * np.sin(arg)).sum(0)   # linear deep-water potential
    probes = tuple(range(0, n, n // 16))
    t = np.arange(0.0, duration, DT)
    ref = _hos(eta, psi, length, t.size, t_relax=2 * TP, probes=probes)
    # surface_elevation uses cos(w t + phase - k x): phase = -ph matches eta.
    fc = WaveForecast(components=[WaveComponent(w, ai, -p) for w, ai, p in zip(wn, a, ph)],
                      horizon=60.0)
    edges = EDGES[EDGES <= duration]
    e2 = [error_vs_lead(fc, ref[:, j], x[i], 0.0, t, lead_edges=edges)["nrmse"] ** 2
          for j, i in enumerate(probes)]
    return np.sqrt(np.mean(e2, axis=0))


def test_hos_regular_wave_gives_stokes_frequency():
    ka, n = 0.1, 64
    k0 = 2.0 * np.pi / LAM_P
    a, w0 = ka / k0, np.sqrt(G * k0)
    th = k0 * np.arange(n) * LAM_P / n
    eta = a * (np.cos(th) + ka / 2 * np.cos(2 * th) + 3 / 8 * ka**2 * np.cos(3 * th))
    psi = G * a / w0 * (1 - ka**2 / 8) * np.exp(k0 * eta) * np.sin(th)
    e = _hos(eta, psi, LAM_P, 2001)[:, 0]
    up = np.where((e[:-1] < 0) & (e[1:] >= 0))[0]
    tz = DT * (up - e[up] / (e[up + 1] - e[up]))     # upward zero crossings
    w = 2.0 * np.pi * (up.size - 1) / (tz[-1] - tz[0])
    assert (w / w0 - 1.0) == pytest.approx(ka**2 / 2, rel=0.02)


def test_hos_small_sea_equals_linear_forecast():
    assert np.all(_irregular(0.01, duration=120.0) < 1e-3)


def test_hos_irregular_error_table():
    table = {
        2.0: [0.049, 0.071, 0.117, 0.147, 0.188, 0.218, 0.252, 0.294, 0.326, 0.359],
        4.0: [0.120, 0.226, 0.398, 0.524, 0.636, 0.735, 0.842, 0.921, 0.996, 1.095],
        6.0: [0.184, 0.410, 0.719, 0.946, 1.072, 1.261, 1.355, 1.406, 1.466, 1.485],
    }
    got = {hs: _irregular(hs) for hs in table}
    for hs, want in table.items():
        np.testing.assert_allclose(got[hs], want, atol=0.005)
    assert np.all(got[2.0] < got[4.0]) and np.all(got[4.0] < got[6.0])
