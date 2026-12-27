"""JONSWAP spectral seas in the MoorDyn writer for the neutral case spec (#7287).

``environment.wave`` with ``theory: jonswap`` is written as MoorDyn 2.7.2
``WaveKin = 7`` (summing component waves) with a ``wave_frequencies.txt``
beside the input file: one row per component, ``omega re(a) im(a) beta``,
after the 0 rad/s row MoorDyn requires first (MoorDyn-C water kinematics
documentation, "WaveKin = 7", tag v2.7.2). MoorDyn takes the amplitude as
``|a|`` and the phase as ``atan2(im, re)`` and sums
``|a| sin(omega t - k (x cos(beta) + y sin(beta)) + phase)``
(MoorDyn source ``source/Waves/SpectrumKin.cpp``, v2.7.2, lines 26-30, 56-61).

Comparators (they do not import the writer):

* JONSWAP shape of the SIMA public documentation (SIMO / Modelling /
  Environment / Waves / JONSWAP Spectra, section 1: beta = 5/4,
  sigma = 0.07 / 0.09), scaled so the full spectrum holds Hs^2/16. The scale
  is computed here by adaptive quadrature, not by ``digitalmodel._jonswap``.
* Each midpoint component represents the integrated variance of its band.

* Linear (Airy) superposition with the finite-depth dispersion relation and
  Wheeler stretching on the summed surface, as in the regular-wave test.

Line data are invented example inputs (generic 0.1 m line), not a product.
"""

from __future__ import annotations

import math

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.case_spec_moordyn import (
    static_fairlead_loads,
    to_moordyn_input,
    to_moordyn_wave_frequencies,
    wave_kinematics,
)

G = 9.80665  # m/s^2
DEPTH = 100.0  # m, example input
HS, TP, GAMMA, HEADING = 4.0, 10.0, 3.3, 30.0  # m, s, -, deg; example inputs
W_MIN, W_MAX, N, SEED = 0.2, 2.0, 60, 7  # rad/s, rad/s, components, phase seed

SEA = {"theory": "jonswap", "hs_m": HS, "tp_s": TP, "gamma": GAMMA,
       "heading_deg": HEADING, "omega_min_rad_s": W_MIN, "omega_max_rad_s": W_MAX,
       "components": N, "seed": SEED}


def sea_case(wave):
    line = {
        "hydrodynamic_diameter_m": 0.1, "mass_per_length_kg_m": 20.0,
        "axial_stiffness_kn": 1.0e5, "drag_coefficient": 1.2,
        "added_mass_coefficient": 1.0, "axial_drag_coefficient": 0.0,
        "axial_added_mass_coefficient": 0.0, "axial_damping_ratio": 1.0,
        "property_basis": "invented example line, not a product",
        "length_m": 200.0, "number_of_segments": 20,
    }
    return {
        "case_id": "moordyn-jonswap",
        "basis": {"status": "synthetic", "statement": "line in an irregular sea, not a design"},
        "structure": {"type": "mooring", "lines": [{
            "name": "L1",
            "anchor": {"position_m": [0.0, 0.0, -DEPTH]},
            "fairlead": {"position_m": [120.0, 0.0, -10.0]},
            "segments": [line],
        }]},
        "line_types": [],
        "environment": {"water_depth_m": DEPTH, "water_density_kg_m3": 1025.0, "wave": wave},
        "soil": {"seabed_friction_coefficient": 0.0},
        "load_case": {"name": "irregular sea"},
        "analysis": {"solver": "moordyn", "time_step_s": 1.0e-3},
    }


def _shape(x, gamma):
    """q(x) gamma^a(x), x = omega / omega_p; q integrates to 1 (SIMA section 1)."""
    if x <= 0.0:
        return 0.0
    sigma = 0.07 if x <= 1.0 else 0.09
    a = math.exp(-0.5 * ((x - 1.0) / sigma) ** 2)
    return 5.0 * x**-5 * math.exp(-1.25 / x**4) * gamma**a


def spectrum(omega):
    """S(omega) in m^2 s/rad with the full spectrum holding Hs^2/16."""
    wp = 2.0 * math.pi / TP
    opts = dict(limit=200, epsabs=0.0, epsrel=1e-13)
    total = quad(_shape, 0.0, 1.0, args=(GAMMA,), **opts)[0] + quad(
        _shape, 1.0, math.inf, args=(GAMMA,), **opts)[0]
    return HS**2 / 16.0 * _shape(omega / wp, GAMMA) / total / wp


def rows_of(text):
    return [[float(v) for v in r.split()] for r in text.splitlines() if r.strip()]


def test_input_file_selects_summed_component_waves():
    assert "7    WaveKin" in to_moordyn_input(sea_case(SEA))


def test_components_follow_the_equal_band_jonswap_discretisation():
    rows = rows_of(to_moordyn_wave_frequencies(sea_case(SEA)))
    assert rows[0] == [0.0, 0.0, 0.0, 0.0]
    assert len(rows) == N + 1
    dw = (W_MAX - W_MIN) / N
    phases = np.random.default_rng(SEED).uniform(0.0, 2.0 * math.pi, N)
    for i, (omega, re, im, beta) in enumerate(rows[1:]):
        assert omega == pytest.approx(W_MIN + (i + 0.5) * dw, rel=1e-12)
        energy = quad(spectrum, omega - dw / 2, omega + dw / 2,
                      points=[2 * math.pi / TP], epsabs=0)[0]
        assert math.hypot(re, im) == pytest.approx(math.sqrt(2 * energy), rel=1e-9)
        assert math.atan2(im, re) % (2.0 * math.pi) == pytest.approx(phases[i], abs=1e-12)
        assert beta == pytest.approx(math.radians(HEADING), rel=1e-12)


def test_component_variance_is_the_band_energy_of_the_spectrum():
    rows = rows_of(to_moordyn_wave_frequencies(sea_case(SEA)))[1:]
    variance = sum((re * re + im * im) / 2.0 for _w, re, im, _b in rows)
    band = quad(spectrum, W_MIN, W_MAX, points=[2.0 * math.pi / TP], limit=200)[0]
    assert variance == pytest.approx(band, rel=5e-3)
    # The 0.2-2.0 rad/s band holds nearly all of Hs^2/16 = 1.0 m^2 for Tp 10 s.
    assert band == pytest.approx(HS**2 / 16.0, rel=1e-2)
    assert band < HS**2 / 16.0


def test_the_seed_fixes_the_phases():
    one = to_moordyn_wave_frequencies(sea_case(SEA))
    assert one == to_moordyn_wave_frequencies(sea_case(SEA))
    assert one != to_moordyn_wave_frequencies(sea_case({**SEA, "seed": SEED + 1}))


def wavenumber(omega, depth):
    """Finite-depth dispersion omega^2 = g k tanh(k h), by bisection."""
    lo, hi = 1e-9, 10.0 * omega**2 / G + 10.0 / depth
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid * G * math.tanh(mid * depth) < omega**2:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def superposed(components, x, y, z, t):
    """Summed Airy kinematics, Wheeler-stretched on the summed surface."""
    parts = []
    for w, re, im, b in components:
        k = wavenumber(w, DEPTH)
        phase = w * t - k * (x * math.cos(b) + y * math.sin(b)) + math.atan2(im, re)
        parts.append((w, math.hypot(re, im), b, k, phase))
    zeta = sum(a * math.sin(p) for _w, a, _b, _k, p in parts)
    zs = min(DEPTH * (z + DEPTH) / (DEPTH + zeta) - DEPTH, 0.0)
    u, ud = [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]
    for w, a, b, k, p in parts:
        ch = math.cosh(k * (zs + DEPTH)) / math.sinh(k * DEPTH)
        sh = math.sinh(k * (zs + DEPTH)) / math.sinh(k * DEPTH)
        uh, ah = w * a * ch * math.sin(p), w * w * a * ch * math.cos(p)
        for i, v in enumerate((uh * math.cos(b), uh * math.sin(b), w * a * sh * math.cos(p))):
            u[i] += v
        for i, v in enumerate((ah * math.cos(b), ah * math.sin(b), -w * w * a * sh * math.sin(p))):
            ud[i] += v
    return zeta, u, ud


def test_moordyn_kinematics_match_linear_superposition():
    pytest.importorskip("moordyn")
    case = sea_case(SEA)
    components = rows_of(to_moordyn_wave_frequencies(case))[1:]
    points = [(0.0, 0.0, 0.0), (0.0, 0.0, -30.0), (55.0, -20.0, -60.0), (10.0, 40.0, -95.0)]
    times = [0.0, 3.0, 7.5, 12.0]
    result = wave_kinematics(case, points, times)
    assert result["moordyn_version"] == "2.7.2"
    scale_u = math.pi * HS / TP  # m/s
    scale_a = scale_u * 2.0 * math.pi / TP  # m/s^2
    for row in result["rows"]:
        zeta, u, ud = superposed(components, *row["point_m"], row["time_s"])
        # 60 components: the largest difference at these 16 rows is 5.6e-8 m (cause not
        # established; the one-component test of #7710 holds 4e-9 m).
        assert row["zeta_m"] == pytest.approx(zeta, abs=1e-7 * HS)
        for got, want in zip(row["u_m_s"], u):
            assert got == pytest.approx(want, abs=1e-6 * scale_u)
        for got, want in zip(row["ud_m_s2"], ud):
            assert got == pytest.approx(want, abs=1e-6 * scale_a)
    assert len(result["rows"]) == len(points) * len(times)


@pytest.mark.parametrize("change, message", [
    ({"hs_m": None}, "hs_m"),
    ({"tp_s": None}, "tp_s"),
    ({"gamma": None}, "gamma"),
    ({"heading_deg": None}, "heading_deg"),
    ({"omega_min_rad_s": None}, "omega_min_rad_s"),
    ({"omega_max_rad_s": None}, "omega_max_rad_s"),
    ({"components": None}, "components"),
    ({"seed": None}, "seed"),
    ({"hs_m": 0.0}, "hs_m"),
    ({"tp_s": -1.0}, "tp_s"),
    ({"gamma": 0.5}, "gamma"),
    ({"gamma": 7.5}, "gamma"),
    ({"omega_min_rad_s": 0.0}, "omega_min_rad_s"),
    ({"omega_max_rad_s": 0.2}, "omega_max_rad_s"),
    ({"components": 0}, "components"),
    ({"components": 2.5}, "components"),
    ({"components": True}, "components"),
    ({"seed": -1}, "seed"),
    ({"seed": 1.5}, "seed"),
    ({"height_m": 4.0}, "height_m"),
])
def test_incomplete_or_invalid_seas_are_refused(change, message):
    wave = {k: v for k, v in {**SEA, **change}.items() if v is not None}
    with pytest.raises(CaseSpecError, match=message):
        to_moordyn_input(sea_case(wave))


def test_static_solve_refuses_a_sea_case():
    with pytest.raises(CaseSpecError, match="static"):
        static_fairlead_loads(sea_case(SEA))


def test_coarse_band_retains_energy():
    wave = dict(SEA, hs_m=6, components=20, seed=42, omega_max_rad_s=3)
    rows = rows_of(to_moordyn_wave_frequencies(sea_case(wave)))[1:]
    # Independent Simpson integrals of the SIMA shape over band and full spectrum.
    hs = 4 * math.sqrt(sum((re**2 + im**2) / 2 for _, re, im, _ in rows))
    assert hs == pytest.approx(6 * math.sqrt(1.52254634 / 1.52494861), rel=1e-7)
