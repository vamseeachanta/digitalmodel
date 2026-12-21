"""Mooring wind basis study using the existing averaging and force engine.

All speeds are at 10 m. No capacity or structural response is evaluated.
"""
from __future__ import annotations

import math

from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.loads import wind_force
from digitalmodel.wind.sources import load_register

KNOT = 0.514444


def comparison(speed_m_s=60 * KNOT, period_s=30.0, rho=1.225, area_m2=1.0, cf=1.0):
    """Return force steps with common density, area and coefficient at 10 m.

    Each code starts from the same Froya-derived one-hour mean. UFC's
    alternative conversion therefore need not recover the supplied 30 s wind.
    """
    for name, value in locals().copy().items():
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be positive and finite")
    reg = load_register()
    model = FroyaTypeModel.from_mapping("Froya DNV", reg["froya.dnv.coefficients"])
    u0 = model.convert(speed_m_s, period_s, 3600, 10)
    base = wind_force(rho, u0, cf, area_m2).force
    rows = []

    def add(label, period, key, factor=1.0, speed=None, group="mooring"):
        u = model.speed(u0, period, 10) if speed is None else speed
        avg = wind_force(rho, u, cf, area_m2).force
        force = wind_force(rho, u, cf, area_m2, {"code speed factor squared": factor**2}).force
        rows.append(dict(code=label, group=group, period_s=period, U_m_s=u*factor,
                         F0_N=base, averaging_N=avg-base, code_factor_N=force-avg,
                         averaging_factor=avg/base, code_factor=factor**2, F_N=force,
                         source=reg[key].source.cite()))

    add("One-hour mean", 3600, "froya.dnv.coefficients", group="reference")
    add("BS 6349-1 (2000)", 3, "mooring.bs.factor", reg["mooring.bs.factor"].require())
    add("API RP 2SK (2005) Method 1", reg["mooring.api2sk.period"].require()["steady"], "mooring.api2sk.period")
    for period in sorted(reg["mooring.pianc.period"].require(), reverse=True):
        add(f"PIANC WG 153B (2022), {period:g} s", period, "mooring.pianc.period")
    add("OCIMF MEG4 (2018)", reg["mooring.meg4.period"].require(), "mooring.meg4.period")
    for climate in ("non_hurricane", "hurricane"):
        ratio = reg["mooring.ufc.ratios"].require()[f"hour_over_30_{climate}"]
        add(f"UFC (2016), {climate.replace('_', ' ')}", 30, "mooring.ufc.ratios", speed=u0/ratio)
    add("DNV-RP-C205 (2010), global", reg["mooring.dnv.period"].require(), "mooring.dnv.period", group="global")
    iso = FroyaTypeModel.from_mapping("ISO at 10 m", reg["froya.iso.coefficients"])
    for name, period in reg["mooring.iso.period"].require().items():
        add(f"ISO 19901-1 (2005), {name.replace('_', ' ')}", period, "mooring.iso.period", speed=iso.speed(u0, period, 10), group="component" if name == "local" else "global")
    add("API RP 2A-WSD, component", reg["loads.api.gust_period"].require()["member"], "loads.api.gust_period", group="component")
    ratios = reg["mooring.ufc.ratios"].require()
    three_s = ratios["three_over_30_non_hurricane"] / ratios["hour_over_30_non_hurricane"]
    add("UFC (2016) Figure 3-5, 3 s speed step", 3, "mooring.ufc.ratios", speed=u0*three_s, group="onshore")
    return rows


def npd_spectrum(frequency, u0):
    """One-sided NPD PSD at 10 m, (m/s)^2/Hz; see registered equations."""
    import numpy as np

    if not math.isfinite(u0) or u0 <= 0:
        raise ValueError("u0 must be positive and finite")
    f = np.asarray(frequency)
    if np.any(~np.isfinite(f)) or np.any(f < 0):
        raise ValueError("frequency must be finite and non-negative")
    c = load_register()["spectrum.npd.constants"].require()
    reduced = c["frequency"] * f * (u0/c["speed_scale"])**c["speed_exponent"]
    return c["amplitude"]*(u0/c["speed_scale"])**2/(1+reduced**c["n"])**(5/(3*c["n"]))


def spectrum_series(u0, seed, dt=0.5, duration=3600):
    """Random-phase NPD record (default 3600 s), zero DC and Nyquist.

    Frequency range is 1/duration to just below 1/(2 dt) Hz. No variance
    renormalisation or clipping. The record is periodic; windows do not wrap.
    """
    import numpy as np

    if dt <= 0 or not math.isfinite(dt) or 3600/dt != int(3600/dt) or 3/dt != int(3/dt):
        raise ValueError("dt must divide both 3600 s and 3 s exactly")
    if not math.isfinite(duration) or duration <= 0 or duration/dt != int(duration/dt) or int(duration/dt) % 2:
        raise ValueError("duration must contain a positive even number of samples")
    n = int(duration/dt)
    freq = np.fft.rfftfreq(n, dt)
    coefficients = np.zeros(len(freq), dtype=complex)
    phase = np.random.default_rng(seed).uniform(0, 2*np.pi, len(freq)-2)
    coefficients[1:-1] = n/2*np.sqrt(2*npd_spectrum(freq[1:-1], u0)/duration)*np.exp(1j*phase)
    return u0 + np.fft.irfft(coefficients, n=n)


def spectrum_study(seeds=range(10), dt=0.5):
    """Reference case statistics; peak force is sampled quasi-static force."""
    import numpy as np

    reference = comparison()
    u0 = reference[0]["U_m_s"]
    steady = next(r["F_N"] for r in reference if r["code"] == "OCIMF MEG4 (2018)")
    rows = []
    for seed in seeds:
        speed = spectrum_series(u0, seed, dt)
        def maximum(period):
            count = int(period/dt)
            return float(np.convolve(speed, np.ones(count)/count, mode="valid").max())
        peak = wind_force(1.225, float(np.abs(speed).max()), 1, 1).force
        rows.append(dict(seed=seed, mean_m_s=float(speed.mean()), max_30s_m_s=maximum(30),
                         max_3s_m_s=maximum(3), peak_N=peak, peak_over_steady=peak/steady))
    return rows
