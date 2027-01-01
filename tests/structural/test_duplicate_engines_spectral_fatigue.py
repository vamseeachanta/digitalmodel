"""Duplicate engines (#5433 D5): spectral fatigue damage from a stress PSD.

The audit covers 10 stress PSDs times 5 single S-N slopes. An extra bimodal
case checks a reversal of the Dirlik and narrow-band damage ordering.
Members that claim the same method must agree to 1e-9 relative.
The audit note is docs/audits/duplicate-engines-2026-12-20.md,
section "Spectral fatigue (D5)".
"""

from __future__ import annotations

import math

import numpy as np
import pytest

RTOL = 1e-9
LOG_A = 12.164  # DNV-RP-C203 (October 2011) Table 2-1, curve D in air, N <= 1e7
SLOPES = (3.0, 3.5, 4.0, 4.38, 5.0)
FREQ = np.linspace(0.01, 2.0, 400)  # Hz


def _gauss(centre, width, height):
    return height * np.exp(-0.5 * ((FREQ - centre) / width) ** 2)


# Ten one-sided stress PSDs (MPa**2/Hz): single peaks, two peaks and flat bands,
# from narrow to wide band.
PSDS = {
    "peak 0.3 Hz": _gauss(0.3, 0.05, 10.0),
    "peak 0.8 Hz": _gauss(0.8, 0.05, 10.0),
    "peak 1.4 Hz": _gauss(1.4, 0.05, 10.0),
    "narrow 0.5 Hz": _gauss(0.5, 0.02, 40.0),
    "two 0.2+0.6 Hz": _gauss(0.2, 0.03, 20.0) + _gauss(0.6, 0.05, 5.0),
    "two 0.2+1.0 Hz": _gauss(0.2, 0.03, 20.0) + _gauss(1.0, 0.05, 5.0),
    "two 0.2+1.6 Hz": _gauss(0.2, 0.03, 20.0) + _gauss(1.6, 0.05, 5.0),
    "flat 0.1-0.5 Hz": np.where((FREQ > 0.1) & (FREQ < 0.5), 4.0, 0.0),
    "flat 0.1-1.5 Hz": np.where((FREQ > 0.1) & (FREQ < 1.5), 4.0, 0.0),
    "flat 0.1-2.0 Hz": np.where(FREQ > 0.1, 4.0, 0.0),
}
CASES = [(name, m) for name in PSDS for m in SLOPES]
WEAK_SECOND_PEAK = "weak second peak"
PSDS[WEAK_SECOND_PEAK] = _gauss(0.2, 0.02, 10.0) + _gauss(1.6, 0.02, 0.005)


def _rel(a: float, b: float) -> float:
    return abs(a - b) / abs(b)


def test_fifty_cases():
    assert len(CASES) == 50


@pytest.mark.parametrize("name,m", CASES + [(WEAK_SECOND_PEAK, 3.0)])
def test_spectral_fatigue_members_agree(name, m):
    from digitalmodel.fatigue import spectral_fatigue as sf
    from digitalmodel.structural import spectral_fatigue as ssf
    from digitalmodel.structural.fatigue import frequency_domain as fd
    from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve

    psd = PSDS[name]
    moments = sf.compute_spectral_moments(FREQ, psd)
    curve = PowerLawSNCurve(name="one slope", A=10.0 ** LOG_A, m=m,
                            cutoff_cycles=np.inf)

    # Narrow band (Rayleigh ranges at the zero up-crossing rate), per second.
    reference = sf.narrow_band_damage(moments, m, LOG_A).damage_rate
    m0_hz = ssf.spectral_moment(list(FREQ), list(psd), 0)
    m2_hz = ssf.spectral_moment(list(FREQ), list(psd), 2)
    tz = ssf.zero_crossing_period(m0_hz, m2_hz)
    narrow = {
        "structural.fatigue NarrowBandMethod":
            fd.NarrowBandMethod().calculate_damage_rate(FREQ, psd, curve).damage_rate,
        "structural.fatigue SingleMomentMethod":
            fd.SingleMomentMethod().calculate_damage_rate(FREQ, psd, curve).damage_rate,
        "structural.spectral_fatigue narrow_band_damage, 3600 s / 3600":
            ssf.narrow_band_damage(m0_hz, tz, 3600.0, LOG_A, m).damage / 3600.0,
    }
    for member, value in narrow.items():
        assert _rel(value, reference) < RTOL, (member, value, reference)

    # Dirlik (1985) and Benasciutti-Tovo BT2, per second.
    pairs = {
        "Dirlik": (sf.dirlik_damage(moments, m, LOG_A).damage_rate,
                   fd.DirlikMethod().calculate_damage_rate(FREQ, psd, curve).damage_rate),
        "BT2": (sf.benasciutti_tovo_damage(moments, m, LOG_A).damage_rate,
                fd.TovoBenasciuttiMethod().calculate_damage_rate(FREQ, psd, curve).damage_rate),
    }
    for method, (value, other) in pairs.items():
        assert _rel(other, value) < RTOL, (method, value, other)
        # Only the original 50 cases establish this ordering for both methods.
        if (name, m) in CASES:
            assert value <= reference * (1 + RTOL), (method, value, reference)
        elif name == WEAK_SECOND_PEAK and method == "Dirlik":
            assert value / reference == pytest.approx(1.0291566300, rel=RTOL)


@pytest.mark.parametrize("sigma", [0.5, 5.0, 20.0, 60.0, 200.0])
def test_two_slope_narrow_band_members_agree(sigma):
    """DNV-D two-slope curve: the closed form with incomplete gamma functions
    in subsea.viv_analysis.measured_damage against the integrated narrow band
    of structural.fatigue, on the same curve parameters."""
    from digitalmodel.structural.fatigue import frequency_domain as fd
    from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve
    from digitalmodel.subsea.viv_analysis.measured_damage import (
        VIVFatigueCalculator,
        narrow_band_damage_rate,
    )

    p = VIVFatigueCalculator().SN_CURVES["DNV-D"]
    curve = PowerLawSNCurve(name="DNV-D", A=10.0 ** p.log_a1, m=p.m1,
                            cutoff_cycles=np.inf, A2=10.0 ** p.log_a2,
                            m2=p.m2, knee_cycles=p.knee)
    shape = _gauss(0.5, 0.02, 1.0)
    psd = shape / float(np.sum(np.diff(FREQ) * (shape[1:] + shape[:-1]) / 2)) * sigma ** 2
    result = fd.NarrowBandMethod().calculate_damage_rate(FREQ, psd, curve)
    closed = narrow_band_damage_rate(math.sqrt(result.spectral_moments.m0),
                                     result.expected_cycles_per_second, "DNV-D")
    assert _rel(closed / 3600.0, result.damage_rate) < RTOL
