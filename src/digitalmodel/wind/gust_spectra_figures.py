"""SVG figures for the API and NPD gust spectra, side by side.

Same drawing rules as :mod:`digitalmodel.wind.pressure_figures`: Okabe-Ito hues,
direct labels and a <title> on each mark. Left panel API, right panel NPD, on
the same axes so the two can be read across.
"""
from __future__ import annotations

import math

import numpy as np

from digitalmodel.wind.mooring_figures import INK, PERIOD_COLOURS, _hline, _open, _scale, _text, _vline
from digitalmodel.wind.pressure_figures import _close, _dot, _polyline

SPECTRUM_COLOURS = {"API": "#0072B2", "NPD": "#D55E00"}
PANELS = ((70, 560), (650, 1140))
TITLES = {"API": "API (API RP 2SK B.3.2), alpha = 0.025", "NPD": "NPD (API RP 2SK B.2.2)"}


def _log_scale(d0, d1, r0, r1):
    a, b = math.log10(d0), math.log10(d1)
    return lambda v: r0 + (math.log10(v) - a)*(r1 - r0)/(b - a)


def spectrum_chart(api_curves, npd_curve, surge_periods, u0):
    """S(f) against frequency on a log axis: API left with its alpha bounds, NPD right."""
    out = _open("gust-spectra", 1160, 490, f"Gust spectra at 10 m for a {u0:g} m/s one-hour mean: API left, NPD right")
    top, bottom = 100, 390
    freq = np.logspace(-4, 0, 121)
    values = {key: np.asarray(curve(freq), dtype=float) for key, curve in api_curves.items()}
    values["NPD"] = np.asarray(npd_curve(freq), dtype=float)
    maximum = max(v.max() for v in values.values())
    tick = max(400, 100 * math.ceil(maximum / 600))
    smax = 6 * tick
    y = _scale(0, smax, bottom, top)
    for (x0, x1), name in zip(PANELS, ("API", "NPD")):
        x = _log_scale(1e-4, 1, x0, x1)
        for s in range(0, smax + 1, tick):
            out.append(_hline(x0, x1, y(s)))
            out.append(_text(x0 - 6, y(s) + 4, f"{s}", "s", "end"))
        for k in range(-4, 1):
            out.append(_vline(x(10.0**k), top, bottom))
            out.append(_text(x(10.0**k), bottom + 16, f"1e{k}", "s", "middle"))
            out.append(_text(x(10.0**k), top - 8, f"{10.0**-k:g} s", "s", "middle"))
        for t in surge_periods:
            out.append(_vline(x(1/t), top, bottom, INK, 0.8, "2 4"))
        out.append(_text(x0, top - 30, TITLES[name], "b"))
        other = values["NPD"] if name == "API" else values[0.025]
        out.append(_polyline([(x(f), y(v)) for f, v in zip(freq, other)], "#9a9a9a", 1.5,
                             tip=("NPD" if name == "API" else "API, alpha 0.025") + " shown for reference"))
        if name == "API":
            for alpha, dash in ((0.01, "7 4"), (0.1, "2 3")):
                pts = [(x(f), y(v)) for f, v in zip(freq, values[alpha])]
                out.append(_polyline(pts, SPECTRUM_COLOURS["API"], 1.8, dash,
                                     f"API, alpha = {alpha:g} ({'upper' if alpha == 0.01 else 'lower'} bound of B.16)"))
                f_label = 2e-4
                out.append(_text(x(f_label) + 4, y(float(api_curves[alpha](f_label))) - 6,
                                 f"alpha {alpha:g}", "s h"))
            curve = api_curves[0.025]
        else:
            curve = npd_curve
        curve_values = values[0.025] if name == "API" else values["NPD"]
        out.append(_polyline([(x(f), y(v)) for f, v in zip(freq, curve_values)], SPECTRUM_COLOURS[name], 3,
                             tip=f"{name} spectrum"))
        for t in surge_periods:
            s = float(curve(1/t))
            out.append(_dot(x(1/t), y(s), SPECTRUM_COLOURS[name], f"{name}: S = {s:.0f} (m/s)^2/Hz at T = {t:g} s", 4))
        out.append(_text((x0 + x1)/2, bottom + 36, "Frequency (Hz); period above the plot", "b", "middle"))
    out.append(_text(15, 455, "S(f) in (m/s)^2/Hz, same vertical axis in both panels. Dotted verticals: surge periods "
                     "60, 120, 300, 600 and 1000 s, with a dot where each spectrum crosses them.", "s"))
    out.append(_text(15, 475, "Grey: the other spectrum, for reading across. API dashed: alpha 0.01 (upper bound) and "
                     "0.1 (lower bound) of Eq. B.16.", "s"))
    return _close(out)


def record_chart(records, u0, dt, seed=0):
    """One hour of seed ``seed`` for each spectrum, with its 1 min and 10 min running means."""
    out = _open("gust-records", 1160, 440, f"One hour of wind at 10 m, seed {seed}, the same phases: API left, NPD right")
    top, bottom, vmin, vmax = 70, 350, 10, 45
    y = _scale(vmin, vmax, bottom, top)
    for (x0, x1), name in zip(PANELS, ("API", "NPD")):
        speed = records[name][seed]
        x = _scale(0, 3600, x0, x1)
        for v in range(vmin, vmax + 1, 5):
            out.append(_hline(x0, x1, y(v)))
            out.append(_text(x0 - 6, y(v) + 4, f"{v}", "s", "end"))
        for t in range(0, 3601, 600):
            out.append(_vline(x(t), top, bottom))
            out.append(_text(x(t), bottom + 16, f"{t // 60}", "s", "middle"))
        step = max(1, round(1/dt))
        out.append(_polyline([(x(i*dt), y(v)) for i, v in enumerate(speed) if i % step == 0], "#b9b9b9", 0.7,
                             tip=f"{name} record, plotted every {step*dt:g} s"))
        for label, seconds in (("1 min", 60), ("10 min", 600)):
            n = int(round(seconds/dt))
            mean = np.convolve(speed, np.ones(n)/n, mode="valid")
            pts = [(x((i + n/2)*dt), y(v)) for i, v in enumerate(mean) if i % 20 == 0]
            out.append(_polyline(pts, PERIOD_COLOURS[label], 2.2, tip=f"{name}: running {label} mean"))
        out.append(_hline(x0, x1, y(u0), PERIOD_COLOURS["1 h"], 2, "6 4"))
        n3 = int(round(3/dt))
        mean3 = np.convolve(speed, np.ones(n3)/n3, mode="valid")
        i = int(mean3.argmax())
        out.append(_dot(x((i + n3/2)*dt), y(mean3[i]), PERIOD_COLOURS["3 s"],
                        f"{name}: largest 3 s mean {mean3[i]:.2f} m/s at {(i*dt):.0f} s"))
        out.append(_text(x((i + n3/2)*dt) + 8, y(mean3[i]) + 4, f"3 s: {mean3[i]:.1f}", "s h"))
        out.append(_text(x0, top - 14, TITLES[name], "b"))
        out.append(_text((x0 + x1)/2, bottom + 36, "Time (min)", "b", "middle"))
    out.append(_text(15, 405, "Speed in m/s. Grey: the record. Purple: running 1 min mean. Green: running 10 min mean. "
                     f"Blue dashed: the 1 h mean, {u0:g} m/s. Orange dot: the largest 3 s mean.", "s"))
    out.append(_text(15, 425, "The NPD record wanders more slowly and further from the mean; the API record carries more "
                     "short, sharp gusts.", "s"))
    return _close(out)


def gust_chart(study):
    """Gust factor by averaging period: five seeds, their average and the code's own formula."""
    out = _open("gust-factors", 1160, 420, "Gust factor, largest t-second mean over the 1 h mean: API left, NPD right")
    top, bottom, gmin, gmax = 70, 330, 1.0, 1.6
    y = _scale(gmin, gmax, bottom, top)
    for (x0, x1), name in zip(PANELS, ("API", "NPD")):
        rows = study[name]["rows"]
        slot = (x1 - x0)/len(rows)
        for g in np.arange(gmin, gmax + 1e-9, 0.1):
            out.append(_hline(x0, x1, y(g)))
            out.append(_text(x0 - 6, y(g) + 4, f"{g:.1f}", "s", "end"))
        for k, row in enumerate(rows):
            cx = x0 + slot*(k + 0.5)
            colour = PERIOD_COLOURS[row["period"]]
            for j, m in enumerate(row["maxima"]):
                out.append(_dot(cx - 22 + 6*j, y(m/study[name]["u0"]), colour,
                                f"{name}, {row['period']}, seed {study[name]['seeds'][j]}: {m/study[name]['u0']:.3f}", 3.5))
            out.append(_hline(cx - 30, cx + 6, y(row["gust_average"]), INK, 2.5))
            out.append(_text(cx - 34, y(row["gust_average"]) + 4, f"{row['gust_average']:.3f}", "s h", "end"))
            if row["gust_formula"] is None:
                out.append(_text(cx, y(row["gust_average"]) - 24, "no formula above 60 s", "s", "middle"))
            else:
                g = row["gust_formula"]
                out.append(f'<path d="M{cx+18:.1f} {y(g)-6:.1f} l6 6 l-6 6 l-6 -6 z" fill="#fbfcfd" stroke="{INK}" '
                           f'stroke-width="1.5"><title>{name}, {row["period"]}: formula {g:.3f}</title></path>')
                out.append(_text(cx + 28, y(g) + 4, f"{g:.3f}", "s h"))
            out.append(_text(cx, bottom + 16, row["period"], "b", "middle"))
        out.append(_text(x0, top - 14, TITLES[name], "b"))
    out.append(_text(15, 385, "Dots: the five seeds. Black bar and number at left: average of the seed maxima. Diamond "
                     "and number at right: the code's gust formula (API B.11 to B.13, t up to 60 s; NPD B.1 to B.4).", "s"))
    out.append(_text(15, 405, "Records are 3600 s at 0.5 s; periods below 1 s are absent, so a record 3 s gust is a "
                     "sampled value, not a continuous-time extreme.", "s"))
    return _close(out)
