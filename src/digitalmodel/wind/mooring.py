"""Mooring wind basis study using the existing averaging and force engine.

All speeds are at 10 m. No capacity or structural response is evaluated.
"""
from __future__ import annotations

import math

from digitalmodel.common import validate
from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.loads import wind_force
from digitalmodel.wind.sources import load_register

KNOT = 0.514444
PERIODS = {"3 s": 3.0, "30 s": 30.0, "1 min": 60.0, "10 min": 600.0, "1 h": 3600.0}


def comparison(speed_m_s=60 * KNOT, period_s=30.0, rho=1.225, area_m2=1.0, cf=1.0):
    """Return force steps with common density, area and coefficient at 10 m.

    Each code starts from the same Froya-derived one-hour mean. UFC's
    alternative conversion therefore need not recover the supplied 30 s wind.
    """
    try:
        speed_m_s = validate.positive("speed_m_s", speed_m_s)
        period_s = validate.positive("period_s", period_s)
        rho = validate.positive("rho", rho)
        area_m2 = validate.positive("area_m2", area_m2)
        cf = validate.positive("cf", cf)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    reg = load_register()
    model = FroyaTypeModel.from_mapping("Froya DNV", reg["froya.dnv.coefficients"])
    u0 = model.convert(speed_m_s, period_s, 3600, 10)
    # At extreme scales the bounded inversion can stop before resolving the input.
    if not math.isclose(model.speed(u0, period_s, 10), speed_m_s, rel_tol=1e-9):
        raise ValueError("speed_m_s cannot be recovered at the supplied period_s")
    base = wind_force(rho, u0, cf, area_m2).force
    if not math.isfinite(base) or base <= 0:
        raise ValueError("speed_m_s, period_s, rho, area_m2 and cf must give a finite positive reference force")
    rows = []

    def add(label, period, key, factor=1.0, speed=None, group="mooring"):
        u = model.speed(u0, period, 10) if speed is None else speed
        avg = wind_force(rho, u, cf, area_m2).force
        force = wind_force(rho, u, cf, area_m2, {"code speed factor squared": factor**2}).force
        if not (0 < avg < math.inf and 0 < force < math.inf):
            raise ValueError(f"{label} wind force must be finite and positive")
        rows.append(dict(code=label, group=group, rho=rho, area_m2=area_m2, cf=cf, period_s=period, U_m_s=u*factor,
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


def _froya():
    return FroyaTypeModel.from_mapping("Froya DNV", load_register()["froya.dnv.coefficients"])


def period_mixup(speed_m_s=60 * KNOT):
    """Force ratio when one number is quoted on one averaging period and needed on another.

    ``ratio[needed]`` is the force on the needed basis divided by the force from
    using the quoted number unchanged. Same density, area and coefficient, 10 m.
    """
    model = _froya()
    rows = []
    for given, seconds in PERIODS.items():
        u0 = model.convert(speed_m_s, seconds, 3600, 10)
        rows.append(dict(given=given, U0_m_s=u0,
                         ratio={need: (model.speed(u0, t, 10)/speed_m_s)**2 for need, t in PERIODS.items()}))
    return rows


def older_api_gust(period_s, z=10.0):
    """Gust speed over hourly mean of the older API spectrum (API RP 2SK B.3.1)."""
    c = load_register()["gust.api2sk.older_api"].require()
    if not 0 < period_s <= c["t_max"]:
        raise ValueError("the older API gust factor is given for periods up to 60 s")
    if not 0 < z <= c["zs"]:
        raise ValueError("only the surface-layer branch is registered")
    return 1 + (c["g3"] + c["n"]*math.log(3/period_s))*c["i0"]*(z/c["zs"])**c["exponent"]


def gust_ratios(speeds_kn=(20, 40, 60, 80, 100)):
    """Short-mean speed over hourly mean by hourly speed; constant for tabulated curves."""
    model, reg = _froya(), load_register()
    rows = []
    for knots in speeds_kn:
        u0 = knots*KNOT
        rows.append(dict(basis=f"Froya / ISO / NPD, hourly mean {knots:g} kn", speed_kn=knots,
                         **{f"r{t}": model.speed(u0, t, 10)/u0 for t in (60, 30, 3)}))
    r = reg["mooring.ufc.ratios"].require()
    for climate in ("non_hurricane", "hurricane"):
        hour = r[f"hour_over_30_{climate}"]
        rows.append(dict(basis=f"UFC (2016), {climate.replace('_', ' ')}, any speed", speed_kn=None,
                         r60=r[f"sixty_over_30_{climate}"]/hour, r30=1/hour, r3=r[f"three_over_30_{climate}"]/hour))
    asce = dict(reg["durst.asce7.curve"].require())
    rows.append(dict(basis="ASCE 7-02 curve, any speed", speed_kn=None, r60=asce[60.0], r30=asce[30.0], r3=asce[3.0]))
    rows.append(dict(basis="Older API gust factor, any speed", speed_kn=None,
                     **{f"r{t}": older_api_gust(t) for t in (60, 30, 3)}))
    return rows


def mean_to_peak(study=None):
    """Hourly mean to instantaneous peak: conversion formula against the simulated records.

    Force uses the largest running-mean speed. The hourly row uses the mean of
    the sampled force, which exceeds the force of the mean speed by the
    turbulence. The formula gives no instantaneous value.
    """
    study = spectrum_study() if study is None else study
    model = _froya()
    u0 = comparison()[0]["U_m_s"]
    force = lambda u: wind_force(1.225, u, 1, 1).force
    rows = []
    for label, seconds, values in (
        ("One-hour mean", 3600, [r["mean_force_N"] for r in study]),
        ("Largest 60 s mean", 60, [force(r["max_60s_m_s"]) for r in study]),
        ("Largest 30 s mean", 30, [force(r["max_30s_m_s"]) for r in study]),
        ("Largest 3 s mean", 3, [force(r["max_3s_m_s"]) for r in study]),
        ("Largest instant, 0.5 s sample", None, [r["peak_N"] for r in study]),
    ):
        formula = None if seconds is None else force(model.speed(u0, seconds, 10))
        rows.append(dict(basis=label, formula_N=formula, record_mean_N=sum(values)/len(values),
                         record_min_N=min(values), record_max_N=max(values)))
    return rows


def turbulence():
    """Turbulence intensity at 10 m: gust formula, NPD spectrum from 2 s to 600 s, simulated record."""
    import numpy as np

    c = load_register()["froya.dnv.coefficients"].require()
    u0 = comparison()[0]["U_m_s"]
    band = np.arange(6, 1801)/3600  # 1/600 to 0.5 Hz, the range stated by ISO 19901-1 A.7.4
    return dict(formula=c["i0"]*(1+c["i1"]*u0),
                stated_range=math.sqrt(float(npd_spectrum(band, u0).sum())/3600)/u0,
                record=float(spectrum_series(u0, 0).std()/u0))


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


_STUDY: dict = {}


def spectrum_study(seeds=range(10), dt=0.5):
    """Reference case statistics; peak force is sampled quasi-static force.

    The rows depend only on the register, the seeds and dt, so they are computed
    once per process and each call returns fresh copies.
    """
    key = (tuple(seeds), dt)
    if key not in _STUDY:
        _STUDY[key] = _spectrum_study(key[0], dt)
    return [dict(r) for r in _STUDY[key]]


def _spectrum_study(seeds, dt):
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
        rows.append(dict(seed=seed, mean_m_s=float(speed.mean()), max_60s_m_s=maximum(60),
                         max_30s_m_s=maximum(30), max_3s_m_s=maximum(3),
                         mean_force_N=float(wind_force(1.225, 1.0, 1, 1).force*(speed**2).mean()), peak_N=peak, peak_over_steady=peak/steady))
    return rows


def _largest_mean(speed, seconds, dt):
    """Largest complete running mean and its window, in seconds from the record start."""
    import numpy as np

    count = int(round(seconds/dt))
    means = np.convolve(speed, np.ones(count)/count, mode="valid")
    i = int(means.argmax())
    return float(means[i]), i*dt, (i+count)*dt


def averaging_trace(seed=0, dt=0.5):
    """One simulated hour of the reference storm and the largest mean on each period.

    The record is seed ``seed`` of :func:`spectrum_study`. Rows run from one hour
    down to 3 s and give the conversion formula beside the record's own value.
    """
    model = _froya()
    u0 = comparison()[0]["U_m_s"]
    speed = spectrum_series(u0, seed, dt)
    rows = []
    for label, seconds in reversed(PERIODS.items()):
        value, start, end = _largest_mean(speed, seconds, dt)
        formula = model.speed(u0, seconds, 10)
        rows.append(dict(period=label, seconds=seconds, formula_m_s=formula,
                         formula_N=wind_force(1.225, formula, 1, 1).force,
                         record_m_s=value, start_s=start, end_s=end))
    return speed, rows


def mixup_trace(speed_m_s=60 * KNOT, seed=0, dt=0.5):
    """The same number read as a 30 s mean and as a one-hour mean: two storms.

    Each case keeps the record of seed ``seed`` for its own hourly mean, so the
    two records have the same phases. Force uses the conversion formula.
    """
    model = _froya()
    cases = []
    for label, seconds in (("30 s", 30.0), ("1 h", 3600.0)):
        u0 = model.convert(speed_m_s, seconds, 3600, 10)
        speed = spectrum_series(u0, seed, dt)
        value, start, end = _largest_mean(speed, 30, dt)
        u30 = model.speed(u0, 30, 10)
        cases.append(dict(quoted_as=label, U0_m_s=u0, U30_m_s=u30, F30_N=wind_force(1.225, u30, 1, 1).force,
                          record_30s_m_s=value, start_s=start, end_s=end, series=speed))
    for case in cases:
        case["ratio"] = case["F30_N"]/cases[0]["F30_N"]
    return cases
