"""RAO spectral-fatigue Dirlik damage against a time-domain rainflow baseline (#4094).

The independent baseline does not import the code under test. It builds the
JONSWAP spectrum from DNV-RP-C205 (2010) Sec. 3.5.5 (A_gamma = 1 - 0.287 ln
gamma), multiplies it by the squared stress RAO, synthesises Gaussian stress
histories by random-phase superposition, counts them by three-point rainflow
(ASTM E1049-85, Sec. 5.4.4; the counter is checked on that standard's worked
sequence) and sums Miner damage with the same one-slope S-N curve.

Comparison criterion (assumed): the Dirlik annual damage lies within 5 % of
the time-domain mean. Dirlik's range PDF was fitted to simulated rainflow
ranges, and the 24 h of simulated record gives a standard error of about
0.3 % here, so 5 % separates an estimator or grid defect from sampling noise.
"""

import numpy as np
import pytest

from digitalmodel.rao_spectral_fatigue.workflow import router

RAO_F = [0.02, 0.1, 0.15, 0.2, 0.3, 0.5]  # Hz, rolls off to zero
RAO_S = [10.0, 15.0, 20.0, 12.0, 4.0, 0.0]  # MPa/m
HS, TP, GAMMA = 4.0, 10.0, 3.3
SLOPE, LOG_A = 3.0, 12.0
YEAR = 365.25 * 86400.0


def _jonswap(omega):
    wp = 2 * np.pi / TP
    sigma = np.where(omega <= wp, 0.07, 0.09)
    pm = 5 / 16 * HS**2 * wp**4 * omega**-5 * np.exp(-1.25 * (omega / wp) ** -4)
    peak = GAMMA ** np.exp(-0.5 * ((omega - wp) / (sigma * wp)) ** 2)
    return (1 - 0.287 * np.log(GAMMA)) * pm * peak


def _turning_points(x):
    d = np.diff(x)
    keep = np.r_[True, d[1:] * d[:-1] < 0, True]
    return x[keep]


def _rainflow(x):
    """Return (full-cycle ranges, half-cycle ranges)."""
    stack, full, half = [], [], []
    for point in _turning_points(np.asarray(x, dtype=float)):
        stack.append(point)
        while len(stack) >= 3:
            x_range = abs(stack[-1] - stack[-2])
            y_range = abs(stack[-2] - stack[-3])
            if x_range < y_range:
                break
            if len(stack) == 3:
                half.append(y_range)
                stack.pop(0)
            else:
                full.append(y_range)
                last = stack.pop()
                del stack[-2:]
                stack.append(last)
    half += [abs(b - a) for a, b in zip(stack, stack[1:])]
    return np.array(full), np.array(half)


def test_rainflow_counter_reproduces_astm_e1049_example():
    # ASTM E1049-85 rainflow example: ranges 3 (0.5), 4 (1.5), 6 (0.5),
    # 8 (1.0) and 9 (0.5) cycles.
    full, half = _rainflow([-2, 1, -3, 5, -1, 3, -4, 4, -2])
    counts = {}
    for r, n in [(r, 1.0) for r in full] + [(r, 0.5) for r in half]:
        counts[r] = counts.get(r, 0.0) + n
    assert counts == {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}


def _time_domain_annual_damage(seeds=8, duration=10800.0, dt=0.25):
    n = int(duration / dt)
    f = np.fft.rfftfreq(n, dt)
    df = f[1]
    psd = np.zeros_like(f)
    psd[1:] = np.interp(f[1:], RAO_F, RAO_S) ** 2 * _jonswap(2 * np.pi * f[1:]) * 2 * np.pi
    damages = []
    for seed in range(seeds):
        phase = np.random.default_rng(seed).uniform(0, 2 * np.pi, f.size)
        spectrum = np.sqrt(2 * psd * df) * np.exp(1j * phase) * n / 2
        spectrum[0] = 0
        stress = np.fft.irfft(spectrum, n=n)
        full, half = _rainflow(stress)
        damage = (np.sum(full**SLOPE) + 0.5 * np.sum(half**SLOPE)) / 10**LOG_A
        damages.append(damage * YEAR / duration)
    return float(np.mean(damages)), float(np.std(damages) / np.sqrt(seeds))


def test_dirlik_matches_time_domain_rainflow(tmp_path):
    cfg = {
        "basename": "rao_spectral_fatigue",
        "rao_spectral_fatigue": {
            "design_life_years": 25,
            "dff": 1.0,
            "method": "dirlik",
            "sn_curve": {"slope": SLOPE, "log_intercept": LOG_A},
            "output_dir": str(tmp_path),
            "locations": [{
                "id": "example",
                "rao_frequency_Hz": RAO_F,
                "rao_stress_MPa_per_m": RAO_S,
                "sea_states": [{
                    "wave_spectrum": {"type": "jonswap", "Hs": HS, "Tp": TP, "gamma": GAMMA},
                    "occurrence_fraction": 1.0,
                }],
            }],
        },
    }
    (location,) = router(cfg)["rao_spectral_fatigue"]["locations"]
    assert location["grid_qualified"]
    dirlik = location["annual_damage"]
    baseline, standard_error = _time_domain_annual_damage()
    assert standard_error / baseline < 0.01  # sampling noise well inside the criterion
    assert dirlik == pytest.approx(baseline, rel=0.05)
    # Recorded with the RAO knots on the response grid, S_wave evaluated there
    # and the RAO intervals subdivided until resolved (PR 8919): Dirlik
    # 0.420740 /yr (0.420731 with 16 fixed subdivisions, 0.42061 without the
    # knots, 0.42076 with S_wave interpolated); time domain 0.42372 /yr.
    # Gauss-Legendre quadrature of the continuous JONSWAP gives 0.42053 /yr.
    assert dirlik == pytest.approx(0.420740, rel=1e-5)
