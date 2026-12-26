"""Worked examples for the hydrodynamics and wave mechanics study (WRK-5067).

Each test pins a number quoted in
docs/domains/hydrodynamics/hydrodynamics-method-selection.md, or checks a
closed-form relation the method depends on.
"""
import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.seakeeping import (
    compute_response_spectrum,
    motion_exceedance,
    significant_amplitude,
    spectral_moments,
)
from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.naval_architecture.holtrop_mennen import (
    effective_power,
    total_resistance,
)
from digitalmodel.wind_energy.waves import (
    design_wave,
    kinematics,
    morison_pile_load,
    wave_number,
)

G = 9.80665
HS, TP = 4.0, 10.0


@pytest.fixture(scope="module")
def spectra():
    ws = WaveSpectra()
    return ws, ws.jonswap(HS, TP), ws.pierson_moskowitz(HS, TP)


def test_jonswap_m0_gives_hs(spectra):
    ws, (w, s), _ = spectra
    m0 = ws.spectral_moment(w, s, 0)
    assert 4 * math.sqrt(m0) == pytest.approx(HS, rel=1e-9)


def test_pm_m0_gives_hs(spectra):
    ws, _, (w, s) = spectra
    assert 4 * math.sqrt(ws.spectral_moment(w, s, 0)) == pytest.approx(HS, rel=1e-9)


def test_pm_peak_at_peak_frequency(spectra):
    _, _, (w, s) = spectra
    assert w[np.argmax(s)] == pytest.approx(2 * math.pi / TP, abs=0.01)


def test_jonswap_peakier_than_pm(spectra):
    _, (_, sj), (_, sp) = spectra
    assert sj.max() > sp.max()


def test_jonswap_m2_pinned(spectra):
    ws, (w, s), _ = spectra
    assert ws.spectral_moment(w, s, 2) == pytest.approx(0.65071, rel=1e-4)


def test_deep_water_dispersion():
    k = wave_number(10.0, 1000.0)
    assert k == pytest.approx((2 * math.pi / 10.0) ** 2 / G, rel=1e-6)


def test_finite_depth_dispersion_residual():
    k, h, t = wave_number(10.0, 20.0), 20.0, 10.0
    omega = 2 * math.pi / t
    assert omega**2 == pytest.approx(G * k * math.tanh(k * h), rel=1e-4)


def test_kinematics_crest_velocity_deep_water():
    # deep water, z = 0: u = omega * H / 2 at the crest
    u, _ = kinematics(6.0, 10.0, 1000.0, 0.0, 0.0)
    assert float(u) == pytest.approx(2 * math.pi / 10.0 * 3.0, rel=1e-4)


def test_design_wave_depth_cap():
    assert design_wave(4.0, 100.0) == (pytest.approx(7.44), False)
    h, capped = design_wave(8.0, 10.0)
    assert capped and h == pytest.approx(7.8)


def test_morison_pile_pinned_case():
    r = morison_pile_load(6.0, 10.0, 50.0, 2.0)
    # Airy drag and inertia depth integrals with Wheeler stretching (Table 4).
    assert r["base_shear_kn"] == pytest.approx(184.3, abs=0.05)
    assert r["shear_phase_deg"] == pytest.approx(277.5)
    assert r["phase_deg"] == pytest.approx(287.5)
    assert r["mudline_moment_knm"] == pytest.approx(5854.9, abs=0.05)
    # inertia-dominated regime: peak shear near the inertia amplitude
    assert r["base_shear_kn"] == pytest.approx(r["inertia_amplitude_kn"], rel=0.02)


def test_morison_load_grows_with_height():
    lo = morison_pile_load(3.0, 10.0, 50.0, 2.0)["base_shear_kn"]
    hi = morison_pile_load(6.0, 10.0, 50.0, 2.0)["base_shear_kn"]
    assert hi > 1.9 * lo


def test_rao_response_pinned(spectra):
    _, (w, s), _ = spectra
    wn, zeta = 0.6, 0.1
    rao = 1 / np.sqrt((1 - (w / wn) ** 2) ** 2 + (2 * zeta * w / wn) ** 2)
    m = spectral_moments(w, compute_response_spectrum(rao, s), [0, 2])
    assert m[0] == pytest.approx(10.2906, rel=1e-4)
    assert significant_amplitude(m[0]) == pytest.approx(6.4158, rel=1e-4)
    assert motion_exceedance(m[0], 2.0) == pytest.approx(0.82337, rel=1e-4)


def test_holtrop_series60_pinned():
    kw = dict(lwl=121.92, beam=16.26, draft=6.50, cb=0.60, cm=0.977, cwp=0.70,
              cp=0.614, lcb_pct=-2.02, cstern=0, abt=0.0, tf=6.50, hb=0.0, at=0.0)
    rt = total_resistance(speed_ms=7.72, **kw)
    assert rt == pytest.approx(195697.8, rel=1e-4)
    assert effective_power(rt, 7.72) == pytest.approx(rt * 7.72)
    r_lo = total_resistance(speed_ms=6.17, **kw)
    r_hi = total_resistance(speed_ms=9.26, **kw)
    assert r_lo == pytest.approx(114102.6, rel=1e-4) and r_hi == pytest.approx(353793.7, rel=1e-4)
    assert r_lo < rt < r_hi
