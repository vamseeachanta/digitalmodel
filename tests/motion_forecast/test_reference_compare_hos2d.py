"""Error vs lead against a HOS reference of a short-crested sea (#1357).

The reference is the order-3 HOS solver of ``test_reference_compare_hos.py``
(Dommermuth & Yue 1987, deep water, periodic domain, nonlinear terms ramped in
by ``1 - exp(-(t/Ta)^4)``, Dommermuth 2000), written here with two horizontal
dimensions. It is a reference only. Checks before the result is used:

* regular wave, ka = 0.1, heading 63.4 deg to the grid: the HOS frequency
  rises by (ka)^2 / 2, the third-order Stokes value, within 2 %;
* a long-crested sea on the 2-D grid gives the 1-D table of
  ``test_reference_compare_hos.py``;
* Hs = 0.01 m: HOS equals the linear forecast (nrmse < 1e-3);
* the table in ``motion_forecast/docs/reference-compare.md`` comes from
  ``test_hos2d_short_crested_error_table``.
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
EDGES = np.arange(0.0, 121.0, 30.0)


def _hos2(eta, psi, lx, ly, n_steps, *, order=3, t_relax=0.0, probes=((0, 0),)):
    """March (eta, psi_surface) on a (ny, nx) grid with RK4; eta at ``probes`` (iy, ix)."""
    ny, nx = eta.shape
    kx = 2.0 * np.pi * np.fft.rfftfreq(nx, lx / nx)[None, :]
    ky = 2.0 * np.pi * np.fft.fftfreq(ny, ly / ny)[:, None]
    ak = np.hypot(kx, ky)
    keep = ((np.abs(kx) <= np.abs(kx).max() * 2.0 / (order + 1))
            & (np.abs(ky) <= np.abs(ky).max() * 2.0 / (order + 1)))   # de-aliasing
    fft = np.fft.rfft2

    def ifft(f):
        return np.fft.irfft2(f, s=(ny, nx))

    def rhs(eta, psi, ramp):
        phi = [psi]                                 # phi^(m) on z = 0
        for m in range(2, order + 1):
            phi.append(-sum(eta**j / math.factorial(j) * ifft(ak**j * fft(phi[m - 1 - j]))
                            for j in range(1, m)))
        w = sum(eta**j / math.factorial(j) * ifft(ak ** (j + 1) * fft(phi[m - 1]))
                for m in range(1, order + 1) for j in range(order - m + 1))
        fe, fp = fft(eta), fft(psi)
        w1 = ifft(ak * fp)
        ex, ey = ifft(1j * kx * fe), ifft(1j * ky * fe)
        px, py = ifft(1j * kx * fp), ifft(1j * ky * fp)
        slope2 = 1.0 + ex**2 + ey**2
        d_eta = -(ex * px + ey * py) + slope2 * w
        d_psi = -0.5 * (px**2 + py**2) + 0.5 * slope2 * w**2
        d_eta = w1 + ramp * (d_eta - w1)
        d_psi = -G * eta + ramp * d_psi
        return (ifft(np.where(keep, fft(d_eta), 0.0)), ifft(np.where(keep, fft(d_psi), 0.0)))

    def ramp(t):
        return 1.0 if t_relax <= 0 else 1.0 - math.exp(-((t / t_relax) ** 4))

    iy, ix = np.array(probes).T
    out = np.empty((n_steps, len(probes)))
    for s in range(n_steps):
        out[s] = eta[iy, ix]
        t = s * DT
        k1 = rhs(eta, psi, ramp(t))
        k2 = rhs(eta + DT / 2 * k1[0], psi + DT / 2 * k1[1], ramp(t + DT / 2))
        k3 = rhs(eta + DT / 2 * k2[0], psi + DT / 2 * k2[1], ramp(t + DT / 2))
        k4 = rhs(eta + DT * k3[0], psi + DT * k3[1], ramp(t + DT))
        eta = eta + DT / 6 * (k1[0] + 2 * k2[0] + 2 * k3[0] + k4[0])
        psi = psi + DT / 6 * (k1[1] + 2 * k2[1] + 2 * k3[1] + k4[1])
    return out


def _sea(hs, *, duration=120.0, nx=128, ny=128, mx=4, my=4, short_crested=True):
    """JONSWAP (gamma 3.3, Tp 10 s) on mx x my peak wavelengths; nrmse over 16 probes.

    Short-crested: every grid wavenumber heading within 90 deg of +x, weighted
    by D = (2/pi) cos^2(theta). ``a^2/2 = S(w) D (c_g / k) dkx dky``, scaled by
    ``bin_spectrum`` so the variance is hs^2/16. Long-crested: ky = 0 only,
    ``a^2/2 = S(w) c_g dkx``, as in the 1-D test.
    """
    lx, ly = mx * LAM_P, my * LAM_P
    dkx, dky = 2.0 * np.pi / lx, 2.0 * np.pi / ly
    i, j = np.meshgrid(np.arange(1, nx // 2), np.arange(1 - ny // 2, ny // 2))
    kx, ky = (i * dkx).ravel(), (j * dky).ravel()
    k = np.hypot(kx, ky)
    th = np.arctan2(ky, kx)
    w = np.sqrt(G * k)
    wp = 2.0 * np.pi / TP
    sel = (w >= 0.6 * wp) & (w <= 2.5 * wp) & (short_crested | (ky == 0))
    kx, ky, k, th, w = kx[sel], ky[sel], k[sel], th[sel], w[sel]
    cg = 0.5 * np.sqrt(G / k)
    dw = (2.0 / np.pi) * np.cos(th) ** 2 * cg / k * dkx * dky if short_crested else cg * dkx
    ph = np.random.default_rng(1357).uniform(0.0, 2.0 * np.pi, k.size)
    a = np.sqrt(2.0 * bin_spectrum(w, dw, hs, TP) * dw)
    xx, yy = np.meshgrid(np.arange(nx) * lx / nx, np.arange(ny) * ly / ny)
    arg = kx[:, None, None] * xx + ky[:, None, None] * yy + ph[:, None, None]
    eta = (a[:, None, None] * np.cos(arg)).sum(0)
    psi = ((G * a / w)[:, None, None] * np.sin(arg)).sum(0)   # linear deep-water potential
    probes = [((p % 4) * ny // 4, p * nx // 16) for p in range(16)]
    t = np.arange(0.0, duration, DT)
    ref = _hos2(eta, psi, lx, ly, t.size, t_relax=2 * TP, probes=probes)
    # surface_elevation uses cos(w t + phase - k.x): phase = -ph matches eta.
    fc = WaveForecast(components=[WaveComponent(wi, ai, -p, math.degrees(h))
                                  for wi, ai, p, h in zip(w, a, ph, th)], horizon=60.0)
    edges = EDGES[EDGES <= duration]
    e2 = [error_vs_lead(fc, ref[:, n], xx[iy, ix], yy[iy, ix], t, lead_edges=edges)["nrmse"] ** 2
          for n, (iy, ix) in enumerate(probes)]
    return np.sqrt(np.mean(e2, axis=0))


def test_hos2d_oblique_regular_wave_gives_stokes_frequency():
    ka, n = 0.1, 32
    length = LAM_P * math.sqrt(5.0)                # lattice wavenumber (1, 2) has |k| = 2 pi / LAM_P
    k0 = 2.0 * np.pi / LAM_P
    a, w0 = ka / k0, np.sqrt(G * k0)
    xx, yy = np.meshgrid(np.arange(n) * length / n, np.arange(n) * length / n)
    th = 2.0 * np.pi / length * (xx + 2.0 * yy)
    eta = a * (np.cos(th) + ka / 2 * np.cos(2 * th) + 3 / 8 * ka**2 * np.cos(3 * th))
    psi = G * a / w0 * (1 - ka**2 / 8) * np.exp(k0 * eta) * np.sin(th)
    e = _hos2(eta, psi, length, length, 2001)[:, 0]
    up = np.where((e[:-1] < 0) & (e[1:] >= 0))[0]
    tz = DT * (up - e[up] / (e[up + 1] - e[up]))     # upward zero crossings
    w = 2.0 * np.pi * (up.size - 1) / (tz[-1] - tz[0])
    assert (w / w0 - 1.0) == pytest.approx(ka**2 / 2, rel=0.02)


def test_hos2d_long_crested_limit_gives_1d_table():
    # First four bins of the Hs = 4 m row of test_hos_irregular_error_table.
    got = _sea(4.0, nx=512, ny=4, mx=16, my=1, short_crested=False)
    np.testing.assert_allclose(got, [0.120, 0.226, 0.398, 0.524], atol=0.005)


def test_hos2d_small_sea_equals_linear_forecast():
    assert np.all(_sea(0.01, duration=60.0) < 1e-3)


@pytest.mark.parametrize("hs, want", [
    (2.0, [0.017, 0.038, 0.067, 0.092]),
    (4.0, [0.039, 0.119, 0.247, 0.338]),
    (6.0, [0.069, 0.242, 0.506, 0.647]),
])
def test_hos2d_short_crested_error_table(hs, want):
    np.testing.assert_allclose(_sea(hs), want, atol=0.005)
