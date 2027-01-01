"""API and NPD gust spectra, side by side, on one generic storm.

Generic case: a 25 m/s one-hour mean at 10 m. For each spectrum, separately:
the spectrum, one-hour records from the same five seeds, the largest 3 s, 30 s,
1 min and 10 min means and the gust factors they give, beside each code's own
gust-factor formula.

Sources (API RP 2SK, 2005, Appendix B):

- NPD spectrum: B.2.2, Eq. B.5 and B.6, p59 (register ``spectrum.npd.constants``);
  NPD gust formula B.2.1, Eq. B.1 to B.4, p59 (``froya.dnv.coefficients``).
- API spectrum: B.3.2, Eq. B.14 to B.16, p60-61 (``spectrum.api.constants``);
  API gust formula B.3.1, Eq. B.11 to B.13, p60 (``gust.api2sk.older_api``).

Records are built as in :func:`digitalmodel.wind.mooring.spectrum_series`:
random phases, fixed amplitudes sqrt(2 S df), zero DC and Nyquist, no variance
renormalisation. Speeds are at 10 m; no response of a structure is computed.
"""
from __future__ import annotations

import functools
import math

import numpy as np

from digitalmodel.wind.mooring import _froya, npd_spectrum, older_api_gust
from digitalmodel.wind.sources import load_register, positive_number

U0 = 25.0
SEEDS = tuple(range(5))
DT = 0.5
DURATION = 3600.0
#: Averaging periods of the study, label to seconds.
PERIODS = {"3 s": 3.0, "30 s": 30.0, "1 min": 60.0, "10 min": 600.0}
#: Surge natural periods used to read the spectra (s): generic, describing no ship.
SURGE_PERIODS = (60.0, 120.0, 300.0, 600.0, 1000.0)


@functools.lru_cache(maxsize=1)
def _api():
    return dict(load_register()["spectrum.api.constants"].require())


@functools.lru_cache(maxsize=1)
def _api_gust():
    return dict(load_register()["gust.api2sk.older_api"].require())


def api_turbulence(z: float = 10.0) -> float:
    """Turbulence intensity I(z) of the API wind, B.13 p60, surface layer only (z up to zs)."""
    c = _api_gust()
    if not math.isfinite(z) or not 0 < z <= c["zs"]:
        raise ValueError("only the surface-layer branch (0 < z <= zs) is registered")
    return c["i0"]*(z/c["zs"])**c["exponent"]


def api_spectrum(frequency, u0: float, z: float = 10.0, alpha: float | None = None):
    """One-sided API PSD, (m/s)^2/Hz: S = sigma^2/fp / (1 + 1.5 f/fp)^(5/3), API RP 2SK B.3.2.

    sigma = I(z) U(z) (B.15), fp = alpha U(z)/z (B.16), U(z) = U0 (z/10)^0.125 (B.10).
    ``alpha`` defaults to 0.025, the average of measured spectra; B.16 bounds it to 0.01 to 0.1.
    """
    c = _api()
    alpha = c["alpha_mean"] if alpha is None else alpha
    if not math.isfinite(u0) or u0 <= 0:
        raise ValueError("u0 must be positive and finite")
    if not c["alpha_min"] <= alpha <= c["alpha_max"]:
        raise ValueError("alpha must lie in the range of B.16, 0.01 to 0.1")
    f = np.asarray(frequency, dtype=float)
    if np.any(~np.isfinite(f)) or np.any(f < 0):
        raise ValueError("frequency must be finite and non-negative")
    uz = u0*(z/c["z_ref"])**c["profile_exponent"]
    sigma = api_turbulence(z)*uz
    fp = alpha*uz/z
    return sigma**2/fp/(1 + c["peak_factor"]*f/fp)**(c["exponent_num"]/c["exponent_den"])


def spectra(alpha: float | None = None) -> dict:
    """The two spectra of the study, name to S(f) at 10 m for any hourly mean."""
    return {"API": lambda f, u0: api_spectrum(f, u0, alpha=alpha), "NPD": npd_spectrum}


def record(spectrum, u0: float, seed: int, dt: float = DT, duration: float = DURATION):
    """Random-phase record about the mean u0 from the one-sided PSD ``spectrum(f, u0)``.

    Same construction and random stream as :func:`digitalmodel.wind.mooring.spectrum_series`,
    so the two spectra share their phases seed by seed.
    """
    n = int(round(duration/dt))
    if n <= 0 or n % 2 or not math.isclose(n*dt, duration):
        raise ValueError("duration must contain a positive even number of samples")
    freq = np.fft.rfftfreq(n, dt)
    coefficients = np.zeros(len(freq), dtype=complex)
    phase = np.random.default_rng(seed).uniform(0, 2*np.pi, len(freq) - 2)
    coefficients[1:-1] = n/2*np.sqrt(2*spectrum(freq[1:-1], u0)/duration)*np.exp(1j*phase)
    return u0 + np.fft.irfft(coefficients, n=n)


def largest_mean(speed, seconds: float, dt: float = DT) -> float:
    """Largest complete running mean over ``seconds``; windows do not wrap."""
    seconds = positive_number(seconds, "seconds")
    dt = positive_number(dt, "dt")
    count = round(seconds/dt)
    if not 1 <= count <= len(speed) or not math.isclose(count * dt, seconds):
        raise ValueError("window must contain a whole number of samples within the record")
    return float(np.convolve(speed, np.ones(count)/count, mode="valid").max())


def formula_gust(name: str, seconds: float, u0: float = U0):
    """Gust factor of the code's own formula at 10 m, or None where the formula gives none.

    NPD: B.2.1 Eq. B.1 to B.4 (Froya), any t below one hour. API: B.3.1 Eq. B.11 to B.13,
    t up to 60 s only, independent of the speed.
    """
    if name == "NPD":
        return _froya().speed(u0, seconds, 10)/u0
    if name != "API":
        raise ValueError("spectrum must be API or NPD")
    if seconds > _api_gust()["t_max"]:
        return None
    return older_api_gust(seconds)


def band_variance(spectrum, u0: float, low_s: float, high_s: float, dt: float = DT, duration: float = DURATION):
    """Variance of the record lines with periods from low_s to high_s, (m/s)^2."""
    n = round(duration/dt)
    bins = np.arange(1, n // 2)
    freq = bins / duration
    first = math.ceil(math.nextafter(duration / high_s, -math.inf))
    last = math.floor(math.nextafter(duration / low_s, math.inf))
    keep = (bins >= first) & (bins <= last)
    return float(spectrum(freq[keep], u0).sum()/duration)


def analysis(name: str, u0: float = U0, seeds=SEEDS, dt: float = DT, alpha: float | None = None) -> dict:
    """One spectrum's complete analysis: records, maxima, gust factors and spectral summary."""
    spectrum = spectra(alpha)[name]
    records = {seed: record(spectrum, u0, seed, dt) for seed in seeds}
    rows = []
    for label, seconds in PERIODS.items():
        maxima = [largest_mean(records[s], seconds, dt) for s in seeds]
        average = sum(maxima)/len(maxima)
        rows.append(dict(period=label, seconds=seconds, maxima=maxima, average_m_s=average,
                         largest_m_s=max(maxima), gust_average=average/u0, gust_largest=max(maxima)/u0,
                         gust_formula=formula_gust(name, seconds, u0)))
    instant = [float(r.max()) for r in records.values()]
    total = band_variance(spectrum, u0, 2*dt, DURATION, dt)
    return dict(name=name, u0=u0, seeds=tuple(seeds), dt=dt, records=records, rows=rows,
                instant_average_m_s=sum(instant)/len(instant), instant_largest_m_s=max(instant),
                std_m_s=math.sqrt(total), intensity=math.sqrt(total)/u0,
                slow_share=band_variance(spectrum, u0, 500, DURATION, dt)/total,
                surge=[(t, float(spectrum(1/t, u0))) for t in SURGE_PERIODS])


@functools.lru_cache(maxsize=4)
def side_by_side(u0: float = U0, seeds=SEEDS, dt: float = DT) -> dict:
    """API (alpha = 0.025) and NPD analyses, each complete on its own. Cached; treat as read-only."""
    return {name: analysis(name, u0, seeds, dt) for name in ("API", "NPD")}


def bounds(u0: float = U0) -> dict:
    """API spectrum at the bounds of B.16 (alpha 0.01 upper bound, 0.1 lower bound), at the surge periods."""
    c = _api()
    return {alpha: [(t, float(api_spectrum(1/t, u0, alpha=alpha))) for t in SURGE_PERIODS]
            for alpha in (c["alpha_min"], c["alpha_mean"], c["alpha_max"])}
