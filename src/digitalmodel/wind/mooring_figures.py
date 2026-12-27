"""Dependency-free SVG figures for the mooring wind basis page.

Colours are a fixed Okabe-Ito subset, checked for colour-vision deficiency.
Each averaging period keeps one hue in every figure. No white fills: every
mark is a colour, with a thin outline, and is named on the figure. Every mark
carries a <title>, so a browser shows its value on hover. The page links each
figure to the table that holds its numbers.
"""
from __future__ import annotations

import math
from html import escape

from digitalmodel.common import validate
from digitalmodel.wind.mooring import KNOT
from digitalmodel.wind.sources import positive_number

#: Both knot definitions of the package: exact (benchmarks.KNOT) and rounded (mooring.KNOT).
KNOTS = (1852.0 / 3600.0, KNOT)

INK, MUTED, GRID = "#1b1b1b", "#5a5a5a", "#d9dee5"
PERIOD_COLOURS = {"1 h": "#0072B2", "10 min": "#009E73", "1 min": "#CC79A7", "30 s": "#D55E00", "3 s": "#E69F00"}
RECORD = "#56B4E9"
GROUP_COLOURS = {"reference": "#0072B2", "mooring": "#009E73", "global": "#CC79A7",
                 "component": "#E69F00", "onshore": "#D55E00"}
GROUP_NAMES = {"reference": "Reference: hourly mean", "mooring": "Mooring codes", "global": "Global action",
               "component": "Component action", "onshore": "Onshore speed step"}
STEP_COLOURS = {"base": "#0072B2", "averaging": "#56B4E9", "factor": "#D55E00"}
LOWER, HIGHER = "#0072B2", "#D55E00"


def force_basis(row):
    return f"density {row['rho']:g} kg/m3, A = {row['area_m2']:g} m2, Cf = {row['cf']:g}"


def spread_cause(row, governing):
    if row["code"] == governing:
        return "governing"
    if row["code"].startswith("UFC"):
        return "hurricane gust ratio" if row["code"].endswith(", hurricane") else "UFC gust ratio"
    if row["code_factor"] != 1:
        return f"{math.sqrt(row['code_factor']):g} factor on the {row['period_s']:g} s gust"
    return f"{row['period_s']:g} s mean"


_STYLE = ("<style>text{font:13px sans-serif;fill:#1b1b1b}.t{font-size:15px;font-weight:600}"
          ".s{font-size:11.5px;fill:#5a5a5a}.b{font-weight:600}"
          ".h{paint-order:stroke;stroke:#fff;stroke-width:3px;stroke-linejoin:round}</style>")


def _open(name: str, width: int, height: int, title: str) -> list[str]:
    return [f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" role="img">',
            f"<title>{escape(title)}</title>", '<rect width="100%" height="100%" fill="#fbfcfd"/>', _STYLE,
            f'<text class="t" x="15" y="26">{escape(title)}</text>']


def _tint(colour: str, share: float) -> str:
    """Mix a colour with the page surface; share is the colour's part."""
    rgb = [int(colour[i:i+2], 16) for i in (1, 3, 5)]
    return "#" + "".join(f"{round(c*share + 251*(1-share)):02x}" for c in rgb)


def _rect(x, y, w, h, colour, tip, outline=None):
    return (f'<rect x="{x:.1f}" y="{y:.1f}" width="{max(w, 0):.1f}" height="{h:.1f}" fill="{colour}" '
            f'stroke="{outline or INK}" stroke-width="0.6"><title>{escape(tip)}</title></rect>')


def _text(x, y, text, cls="", anchor="start"):
    c = f' class="{cls}"' if cls else ""
    a = f' text-anchor="{anchor}"' if anchor != "start" else ""
    return f'<text x="{x:.1f}" y="{y:.1f}"{c}{a}>{escape(text)}</text>'


def _hline(x1, x2, y, colour=GRID, width=1.0, dash=""):
    d = f' stroke-dasharray="{dash}"' if dash else ""
    return f'<line x1="{x1:.1f}" x2="{x2:.1f}" y1="{y:.1f}" y2="{y:.1f}" stroke="{colour}" stroke-width="{width}"{d}/>'


def _vline(x, y1, y2, colour=GRID, width=1.0, dash=""):
    d = f' stroke-dasharray="{dash}"' if dash else ""
    return f'<line x1="{x:.1f}" x2="{x:.1f}" y1="{y1:.1f}" y2="{y2:.1f}" stroke="{colour}" stroke-width="{width}"{d}/>'


def _scale(d0: float, d1: float, r0: float, r1: float):
    """Linear map from data [d0, d1] to drawing [r0, r1]."""
    def at(v: float) -> float:
        return r0 + (v-d0)*(r1-r0)/(d1-d0)
    return at


def _spread(ys: list[float], gap: float, low: float, high: float) -> list[float]:
    """Move label positions apart by at least gap, keeping their order, inside [low, high]."""
    order = sorted(range(len(ys)), key=lambda i: ys[i])
    out = list(ys)
    for k in range(1, len(order)):
        a, b = order[k-1], order[k]
        out[b] = max(out[b], out[a] + gap)
    over = out[order[-1]] - high
    if over > 0:
        for i in order:
            out[i] -= over
    for k in range(1, len(order)):
        a, b = order[k-1], order[k]
        out[b] = max(out[b], out[a] + gap, low)
    return out


# ------------------------------------------------------------- force bars

def chart(rows, waterfall=False):
    """Force by code at common density, area and Cf; the waterfall splits each bar into its steps."""
    title = ("Force steps from the one-hour mean (N)" if waterfall else "Design basis force by code (N)")
    top, row_h, scale, x0, gap = 74, 36, 560/max(r["F_N"] for r in rows), 330, 26
    starts = [i for i, r in enumerate(rows) if i == 0 or rows[i-1]["group"] != r["group"]]
    # A reduced row needs a line under its bar for the net force label.
    extra = 18 if waterfall else 0
    reduced = [waterfall and abs(r["code_factor_N"]) > 0.05 for r in rows]
    ys = [top + i*row_h + gap*sum(1 for k in starts if k <= i) + extra*sum(reduced[:i]) for i in range(len(rows))]
    bottom = ys[-1] + row_h + (extra if reduced[-1] else 0)
    height = bottom + 70
    out = _open("forces", 1160, height, title + "; " + force_basis(rows[0]))
    for tick in range(0, 1000, 100):
        x = x0 + tick*scale
        if tick*scale <= 600:
            out.append(_vline(x, top+gap-8, bottom))
            out.append(_text(x, bottom+16, f"{tick}", "s", "middle"))
    for i, r in enumerate(rows):
        y = ys[i]
        if i in starts:
            out.append(f'<rect x="12" y="{y-gap+6}" width="5" height="16" fill="{GROUP_COLOURS[r["group"]]}"/>')
            out.append(_text(24, y-gap+19, GROUP_NAMES[r["group"]], "b"))
            if i:
                out.append(_hline(12, 1140, y-gap+1, GRID, 1))
        out.append(_text(24, y+19, r["code"]))
        if waterfall:
            base, avg = r["F0_N"], r["F0_N"] + r["averaging_N"]
            pieces = [(0, base, STEP_COLOURS["base"], f"Hour base {base:.1f} N"),
                      (base, avg, STEP_COLOURS["averaging"], f"Averaging step {r['averaging_N']:+.1f} N")]
            if abs(r["code_factor_N"]) > 0.05:
                pieces.append((avg, r["F_N"], STEP_COLOURS["factor"], f"Code factor step {r['code_factor_N']:+.1f} N"))
        else:
            pieces = [(0, r["F_N"], GROUP_COLOURS[r["group"]], f"{r['code']}: {r['F_N']:.1f} N")]
        for a, b, colour, tip in pieces:
            out.append(_rect(x0 + min(a, b)*scale, y+5, abs(b-a)*scale, 20, colour, f"{r['code']}. {tip}"))
        if reduced[i]:
            # The reduction is drawn back over the averaging step; the line marks the net force, and the
            # net force is labelled at that line, below the bar, not at the end of the reduced step.
            a = x0 + r["F_N"]*scale
            out.append(f'<line x1="{a:.1f}" x2="{a:.1f}" y1="{y+1}" y2="{y+40}" stroke="{INK}" stroke-width="2"/>')
            out.append(_text(a + (r["F0_N"] + r["averaging_N"] - r["F_N"])*scale/2, y+19.5, f"{r['code_factor_N']:+.1f}", "b", "middle"))
            out.append(_text(a + 6, y+41, f"{r['F_N']:.1f} net force (black line)", "b"))
        else:
            end = max(max(a, b) for a, b, *_ in pieces)
            out.append(_text(x0 + end*scale + 8, y+20, f"{r['F_N']:.1f}", "b"))
    y = bottom + 44
    if waterfall:
        x = 15
        for key, label in (("base", "Hour base (one-hour mean force)"), ("averaging", "Averaging step to the code's period"),
                           ("factor", "Code factor step (BS 6349-1: a reduction; black line = net force)")):
            out.append(_rect(x, y-11, 14, 14, STEP_COLOURS[key], label))
            out.append(_text(x+20, y, label))
            x += 30 + 7.2*len(label)
    else:
        out.append(_text(15, y, "Bar colour gives the kind of action; rows are grouped and named at the left. "
                         "Value in N at each bar end."))
    out.append("</svg>")
    return "\n".join(out)


# ------------------------------------------------------------- time traces

def time_trace(speed, rows, dt=0.5, zoom=(900.0, 1400.0)):
    """One simulated hour: the record, and the largest mean on each averaging period."""
    dt = positive_number(dt, "dt")
    out = _open("trace", 1160, 760, "One hour of the same storm: what each averaging period means (m/s at 10 m)")
    out.append(_text(15, 46, f"Synthetic record from the NPD (Froya) spectrum about the hourly mean, {dt:g} s steps.", "s"))
    lo, hi = 10.0, 38.0
    by = {r["period"]: r for r in rows}

    def panel(t0, t1, top, bottom, left=70, right=960):
        sx, sy = _scale(t0, t1, left, right), _scale(lo, hi, bottom, top)
        parts = []
        for u in range(10, 40, 5):
            parts.append(_hline(left, right, sy(u)))
            parts.append(_text(left-8, sy(u)+4, f"{u}", "s", "end"))
        step = 600 if t1-t0 > 1000 else 50
        t = math.ceil(t0/step)*step
        while t <= t1:
            parts.append(_vline(sx(t), top, bottom))
            parts.append(_text(sx(t), bottom+16, f"{t:g} s", "s", "middle"))
            t += step
        return sx, sy, parts

    # Panel A: the whole hour as a min-max band.
    sx, sy, parts = panel(0, 3600, 70, 300)
    out += parts
    n = len(speed)
    per = 12
    tops, bots = [], []
    for k in range(0, n, per):
        chunk = speed[k:k+per]
        t = (k + per/2)*dt
        tops.append(f"{sx(t):.1f},{sy(float(chunk.max())):.1f}")
        bots.append(f"{sx(t):.1f},{sy(float(chunk.min())):.1f}")
    out.append(f'<polygon points="{" ".join(tops + bots[::-1])}" fill="{_tint(RECORD, 0.55)}" stroke="{RECORD}" '
               f'stroke-width="0.6"><title>Record, {dt:g} s samples: {float(speed.min()):.1f} to {float(speed.max()):.1f} m/s</title></polygon>')
    z0, z1 = zoom
    out.append(f'<rect x="{sx(z0):.1f}" y="70" width="{sx(z1)-sx(z0):.1f}" height="230" fill="none" stroke="{INK}" '
               f'stroke-width="1" stroke-dasharray="4 3"/>')
    out.append(_text(sx(z0)+4, 84, "zoomed below", "s"))
    for key in ("1 h", "10 min"):
        r = by[key]
        out.append(f'<line x1="{sx(r["start_s"]):.1f}" x2="{sx(r["end_s"]):.1f}" y1="{sy(r["record_m_s"]):.1f}" '
                   f'y2="{sy(r["record_m_s"]):.1f}" stroke="{PERIOD_COLOURS[key]}" stroke-width="4">'
                   f'<title>Largest {key} mean of this record: {r["record_m_s"]:.2f} m/s, {r["start_s"]:g} to {r["end_s"]:g} s</title></line>')
    ya, yb = _spread([sy(by["1 h"]["record_m_s"]), sy(by["10 min"]["record_m_s"])], 17, 160, 296)
    out.append(_text(970, ya+4, f"1 h mean {by['1 h']['record_m_s']:.1f}", "b"))
    out.append(_text(970, yb+4, f"largest 10 min {by['10 min']['record_m_s']:.1f}", "b"))
    out.append(_text(970, 120, "Record", "b"))
    out.append(_text(970, 136, "(band: min to max", "s"))
    out.append(_text(970, 150, f"in each {per*dt:g} s)", "s"))

    # Panel B: the zoom, every sample, the running 30 s mean and the largest means.
    sx, sy, parts = panel(z0, z1, 380, 680)
    out += parts
    i0, i1 = max(0, math.ceil(z0/dt)), min(n - 1, int(z1/dt))
    points = " ".join(f"{sx(k*dt):.1f},{sy(float(speed[k])):.1f}" for k in range(i0, i1+1))
    out.append(f'<polyline points="{points}" fill="none" stroke="{RECORD}" stroke-width="1.2"><title>Record, {dt:g} s samples</title></polyline>')
    count = round(30/dt)
    if count < 1 or not math.isclose(count * dt, 30):
        raise ValueError("dt must divide the 30 s window")
    cumulative = [0.0]
    for v in speed:
        cumulative.append(cumulative[-1] + float(v))
    running = []
    for k in range(i0, i1+1, 4):
        a, b = k - count//2, k + (count+1)//2
        if a >= 0 and b <= n:
            running.append(f"{sx(k*dt):.1f},{sy((cumulative[b]-cumulative[a])/count):.1f}")
    out.append(f'<polyline points="{" ".join(running)}" fill="none" stroke="{PERIOD_COLOURS["30 s"]}" stroke-width="1.4" '
               f'stroke-dasharray="5 3"><title>Running 30 s mean</title></polyline>')
    labels = []
    for key in ("1 h", "10 min", "1 min", "30 s", "3 s"):
        r = by[key]
        a, b = max(r["start_s"], z0), min(r["end_s"], z1)
        y = sy(r["record_m_s"])
        colour = PERIOD_COLOURS[key]
        if a < b:
            out.append(f'<line x1="{sx(a):.1f}" x2="{sx(b):.1f}" y1="{y:.1f}" y2="{y:.1f}" stroke="{colour}" stroke-width="5">'
                       f'<title>Largest {key} mean: {r["record_m_s"]:.2f} m/s over {r["start_s"]:g} to {r["end_s"]:g} s; '
                       f'formula {r["formula_m_s"]:.2f} m/s</title></line>')
            if r["end_s"] - r["start_s"] < 200:
                for t in (a, b):
                    out.append(_vline(sx(t), y-7, y+7, colour, 2))
                out.append(_text(sx(a), y-10, key, "b h"))
        labels.append((key, y))
        # Formula value on the right edge, in the same hue.
        fy = sy(r["formula_m_s"])
        out.append(f'<path d="M960 {fy:.1f} l9 -5 v10 z" fill="{colour}" stroke="{INK}" stroke-width="0.5">'
                   f'<title>Formula {key}: {r["formula_m_s"]:.2f} m/s</title></path>')
    ys = _spread([y for _, y in labels], 16, 390, 676)
    for (key, y), ly in zip(labels, ys):
        r = by[key]
        out.append(_text(976, ly+4, f"{key}: {r['record_m_s']:.1f}", "b"))
        out.append(_text(1062, ly+4, f"(formula {r['formula_m_s']:.1f})", "s"))
    out.append(_text(976, 370, "Largest mean in the hour", "s b"))
    out.append(_text(70, 724, "Thick bar: the window of the largest mean on that period, at its level. Dashed: running 30 s mean. "
                     "Triangle at the right edge: conversion formula.", "s"))
    out.append(_text(70, 742, "The shorter the period, the higher its largest value in the same hour: "
                     "3 s above 30 s above 1 min above 10 min above 1 h.", "s"))
    out.append('<text x="22" y="185" class="s" transform="rotate(-90 22 185)" text-anchor="middle">Wind speed (m/s)</text>')
    out.append('<text x="22" y="530" class="s" transform="rotate(-90 22 530)" text-anchor="middle">Wind speed at 10 m (m/s)</text>')
    out.append("</svg>")
    return "\n".join(out)


def mixup_figure(cases, speed_kn=None, dt=0.5, window=(900.0, 1500.0)):
    """The same number read on two periods, drawn as the two storms it implies.

    Accepted inputs (``digitalmodel.common.validate``): ``dt`` and, if given,
    ``speed_kn`` finite real scalars above zero; booleans, NaN, None, time
    values, complex numbers and text are refused. ``speed_kn`` must give the
    quoted speed of ``cases`` in either knot of the package, the exact
    1852/3600 m/s (``benchmarks.KNOT``) or the rounded 0.514444 m/s
    (``mooring.KNOT``), within a relative 1e-9. The two differ by 8.6e-7, so
    a single tolerance would have to admit a wrong speed of that size.
    """
    dt = validate.positive("dt", dt)
    quoted = validate.positive("quoted speed", cases[1]["U0_m_s"])
    if speed_kn is None:
        label = f"{quoted / KNOT:g}"
    else:
        speed_kn = validate.positive("speed_kn", speed_kn)
        if not any(math.isclose(speed_kn * knot, quoted, rel_tol=1e-9) for knot in KNOTS):
            raise ValueError("speed_kn disagrees with the quoted speed")
        label = f"{speed_kn:g}"
    speed_kn = label
    out = _open("mixup", 1160, 500, f"{speed_kn} kn read as a 30 s mean and as a one-hour mean: two different storms (m/s at 10 m)")
    out.append(_text(15, 46, "Synthetic records: NPD (Froya) spectrum, seed 0 for both, so the gusts line up. Simulated, not measured.", "s"))
    left, right, top, bottom, lo, hi = 70, 880, 70, 430, 10.0, 50.0
    t0, t1 = window
    sx, sy = _scale(t0, t1, left, right), _scale(lo, hi, bottom, top)
    for u in range(10, 51, 10):
        out.append(_hline(left, right, sy(u)))
        out.append(_text(left-8, sy(u)+4, f"{u}", "s", "end"))
    for t in range(int(t0), int(t1)+1, 100):
        out.append(_vline(sx(t), top, bottom))
        out.append(_text(sx(t), bottom+16, f"{t} s", "s", "middle"))
    colours = {"30 s": LOWER, "1 h": HIGHER}
    names = {"30 s": f"A: {speed_kn} kn is the 30 s mean", "1 h": f"B: {speed_kn} kn is the hourly mean"}
    for case in cases:
        c = colours[case["quoted_as"]]
        s = case["series"]
        pts = " ".join(f"{sx(k*dt):.1f},{sy(float(s[k])):.1f}" for k in range(max(0, math.ceil(t0/dt)), min(len(s), int(t1/dt)+1), 2))
        out.append(f'<polyline points="{pts}" fill="none" stroke="{c}" stroke-width="1.1" opacity="0.75">'
                   f'<title>{names[case["quoted_as"]]}: hourly mean {case["U0_m_s"]:.2f} m/s</title></polyline>')
        out.append(_hline(left, right, sy(case["U0_m_s"]), c, 2, "8 4"))
        a, b = max(case["start_s"], t0), min(case["end_s"], t1)
        if a < b:
            y = sy(case["record_30s_m_s"])
            out.append(f'<line x1="{sx(a):.1f}" x2="{sx(b):.1f}" y1="{y:.1f}" y2="{y:.1f}" stroke="{c}" stroke-width="5">'
                       f'<title>Largest 30 s mean of record {names[case["quoted_as"]][0]}: {case["record_30s_m_s"]:.2f} m/s</title></line>')
    out.append(_hline(left, right, sy(quoted), INK, 1.5, "2 3"))
    a, b = cases
    rows = [(sy(a["U0_m_s"]), LOWER, f"A hourly mean {a['U0_m_s']:.1f}"),
            (sy(quoted), INK, f"{speed_kn} kn = {quoted:.2f} m/s as quoted"),
            (sy(b["U30_m_s"]), HIGHER, f"B 30 s mean {b['U30_m_s']:.1f} (formula)")]
    ys = _spread([r[0] for r in rows], 18, top, bottom)
    for (y, c, label), ly in zip(rows, ys):
        out.append(f'<rect x="890" y="{ly-9:.1f}" width="10" height="10" fill="{c}"/>')
        out.append(_text(906, ly+1, label, "b"))
    out.append(_text(890, 350, "Force from a 30 s mean, 1 m2, Cf 1:", "s b"))
    out.append(_text(890, 368, f"A: {a['F30_N']:.1f} N", "b"))
    out.append(_text(890, 386, f"B: {b['F30_N']:.1f} N = {b['ratio']:.2f} x A", "b"))
    out.append(_text(890, 408, "Reading B's number as A's", "s"))
    out.append(_text(890, 422, f"understates the force by {b['ratio']:.2f}.", "s"))
    out.append(_text(70, 470, "Dashed lines show hourly means. Thick bars show the largest simulated 30 s means. "
                     "The quote is A's formula 30 s mean. Its instantaneous gusts can exceed it.", "s"))
    out.append('<text x="22" y="250" class="s" transform="rotate(-90 22 250)" text-anchor="middle">Wind speed at 10 m (m/s)</text>')
    out.append("</svg>")
    return "\n".join(out)


# ------------------------------------------------------------- gust ratios

def ratio_chart(rows):
    """Short-mean speed over hourly mean against hourly mean speed; hue gives the period."""
    out = _open("ratio-speed", 960, 470, "Short-mean speed over hourly mean, against hourly mean speed")
    x, y = _scale(20, 100, 80, 640), _scale(1.0, 1.7, 410, 74)
    for tick in (1.0, 1.1, 1.2, 1.3, 1.4, 1.5, 1.6):
        out.append(_hline(80, 640, y(tick)))
        out.append(_text(70, y(tick)+4, f"{tick:.1f}", "s", "end"))
    varying = [r for r in rows if r["speed_kn"]]
    ufc = next(r for r in rows if r["basis"].startswith("UFC (2016), non"))
    labels = []
    for key, label in (("r3", "3 s"), ("r30", "30 s"), ("r60", "1 min")):
        c = PERIOD_COLOURS[label]
        points = " ".join(f'{x(r["speed_kn"])},{y(r[key]):.1f}' for r in varying)
        out.append(f'<polyline points="{points}" fill="none" stroke="{c}" stroke-width="2.5"/>')
        for r in varying:
            out.append(f'<circle cx="{x(r["speed_kn"])}" cy="{y(r[key]):.1f}" r="4.5" fill="{c}" stroke="#fff" stroke-width="2">'
                       f'<title>{label}, offshore formula, {r["speed_kn"]:g} kn: {r[key]:.3f}</title></circle>')
        out.append(_hline(80, 640, y(ufc[key]), c, 2, "7 4"))
        labels.append((y(varying[-1][key]), f"{label}, offshore formula"))
        labels.append((y(ufc[key]), f"{label}, UFC (dashed)"))
    ys = _spread([v for v, _ in labels], 17, 60, 420)
    for (v, text), ly in zip(labels, ys):
        out.append(_text(652, ly+4, text, "b"))
    for r in varying:
        out.append(_text(x(r["speed_kn"]), 432, f"{r['speed_kn']:g}", "s", "middle"))
    out.append(_text(80, 456, "Hourly mean speed at 10 m (kn). Solid with dots: ISO, API, DNV formula. "
                     "Dashed: UFC (2016), non hurricane, one ratio at every speed.", "s"))
    out.append("</svg>")
    return "\n".join(out)


def period_chart(model, asce_curve, ufc, older_api, speeds_kn=(20, 60, 100), knot=0.514444):
    """Speed ratio against averaging period; every curve drawn to one hour meets 1 there.

    The older API gust factor is defined only up to 60 s and stops there.
    """
    out = _open("ratio-period", 1160, 520, "Gust factor: largest t-second mean over the hourly mean, against averaging period t")
    left, right, top, bottom = 300, 1000, 70, 440
    log = _scale(math.log10(3), math.log10(3600), left, right)

    def lx(t):
        return log(math.log10(t))
    y = _scale(1.0, 1.7, bottom, top)
    for tick in (1.0, 1.1, 1.2, 1.3, 1.4, 1.5, 1.6, 1.7):
        out.append(_hline(left, right, y(tick)))
        out.append(_text(right+8, y(tick)+4, f"{tick:.1f}", "s"))
    for t, name in ((3, "3 s"), (30, "30 s"), (60, "1 min"), (600, "10 min"), (3600, "1 h")):
        out.append(_vline(lx(t), top, bottom, PERIOD_COLOURS[name], 1.5, "3 3"))
        out.append(_text(lx(t), bottom+18, name, "b", "middle"))
    for t in (5, 10, 100, 300, 1000):
        out.append(_text(lx(t), bottom+18, f"{t} s", "s", "middle"))
    labels = []
    grid = [3*(1200**(k/60)) for k in range(61)]
    speeds_kn = [positive_number(kn, "speed_kn") for kn in speeds_kn]
    if not speeds_kn:
        raise ValueError("speeds_kn must include at least one speed")
    knot = positive_number(knot, "knot")
    for i, kn in enumerate(speeds_kn):
        colour = _tint("#0b4f8a", 0.4 + 0.6*i/max(1, len(speeds_kn)-1))
        u0 = kn*knot
        pts = " ".join(f"{lx(t):.1f},{y(model.speed(u0, t, 10)/u0):.1f}" for t in grid)
        out.append(f'<polyline points="{pts}" fill="none" stroke="{colour}" stroke-width="2.5">'
                   f'<title>Offshore formula at {kn:g} kn hourly mean: {model.speed(u0, 3, 10)/u0:.3f} at 3 s</title></polyline>')
        labels.append((y(model.speed(u0, 3, 10)/u0), f"Offshore formula, {kn:g} kn hourly: {model.speed(u0, 3, 10)/u0:.3f}", colour))
    series = [("UFC (2016), hurricane", ufc["hurricane"], "#CC79A7"),
              ("UFC (2016), non hurricane", ufc["non_hurricane"], "#D55E00"),
              ("ASCE 7-02 curve", asce_curve, "#009E73"),
              ("Older API gust factor (to 60 s)", older_api, "#E69F00")]
    for name, points, c in series:
        pts = " ".join(f"{lx(t):.1f},{y(r):.1f}" for t, r in points)
        # Sparse UFC readings do not establish values between ordinates.
        if not name.startswith("UFC"):
            out.append(f'<polyline points="{pts}" fill="none" stroke="{c}" stroke-width="2" stroke-dasharray="6 3"/>')
        for t, r in points:
            out.append(f'<circle cx="{lx(t):.1f}" cy="{y(r):.1f}" r="4.5" fill="{c}" stroke="#fff" stroke-width="2">'
                       f'<title>{name}, {t:g} s: {r:.3f}</title></circle>')
        labels.append((y(points[0][1]), f"{name}: {points[0][1]:.3f}", c))
    ys = _spread([v for v, *_ in labels], 17, top-6, bottom)
    for (v, text, c), ly in zip(labels, ys):
        out.append(f'<path d="M{left-6} {v:.1f} L{left-20} {ly:.1f} H{left-26}" fill="none" stroke="{c}" stroke-width="1.2"/>')
        out.append(_text(left-30, ly+4, text, "", "end"))
    speeds = ", ".join(f"{kn:g}" for kn in speeds_kn)
    out.append(_text(left, 490, f"Log time axis. ISO, API and DNV formula in blue, light to dark at {speeds} kn.", "s"))
    out.append(_text(left, 506, "UFC dots show individual readings without interpolation. Dashed curves show ASCE "
                     "and older API values. The labels give the 3 s ratios.", "s"))
    out.append("</svg>")
    return "\n".join(out)


def ratio_bars(rows):
    """Force over hourly force by basis, one panel per averaging period."""
    out = _open("ratio-bars", 1160, 440, "Force on a short mean over the force on the hourly mean, at 10 m")
    names = {r["basis"]: r["basis"].replace("Froya / ISO / NPD, hourly mean", "Offshore formula,").replace(", any speed", "")
             for r in rows}
    top, row_h, label_w = 92, 32, 260
    panels = (("r60", "1 min"), ("r30", "30 s"), ("r3", "3 s"))
    width, scale = 270, 270/3.0
    for p, (key, period) in enumerate(panels):
        x0 = label_w + p*(width+30)
        c = PERIOD_COLOURS[period]
        out.append(f'<rect x="{x0}" y="56" width="14" height="14" fill="{c}" stroke="{INK}" stroke-width="0.6"/>')
        out.append(_text(x0+20, 68, f"{period} mean", "b"))
        for tick in (0, 1, 2, 3):
            out.append(_vline(x0 + tick*scale, top-6, top + len(rows)*row_h - 6))
            out.append(_text(x0 + tick*scale, top + len(rows)*row_h + 10, f"{tick}", "s", "middle"))
        out.append(_vline(x0 + scale, top-6, top + len(rows)*row_h - 6, INK, 1.5, "6 4"))
        for i, r in enumerate(rows):
            y = top + i*row_h
            value = r[key]**2
            out.append(_rect(x0, y, value*scale, 18, c, f"{names[r['basis']]}, {period}: force ratio {value:.2f} (speed {r[key]:.3f})"))
            out.append(_text(x0 + value*scale + 6, y+14, f"{value:.2f}", "b"))
    for i, r in enumerate(rows):
        out.append(_text(label_w-12, top + i*row_h + 14, names[r["basis"]], "", "end"))
    out.append(_text(label_w, 414, "Dashed line at 1: the hourly force. Bar: force on the largest short mean in the hour, "
                     "divided by the hourly force (speed ratio squared).", "s"))
    out.append(_text(label_w, 430, "Offshore formula rows grow with the hourly mean; tabulated curves do not.", "s"))
    out.append("</svg>")
    return "\n".join(out)


def peak_chart(rows):
    """Formula value against the range of the simulated records; hue gives the period."""
    colours = [PERIOD_COLOURS["1 h"], PERIOD_COLOURS["1 min"], PERIOD_COLOURS["30 s"], PERIOD_COLOURS["3 s"], RECORD]
    out = _open("peaks", 960, 130+len(rows)*50, "From hourly mean to peak: force on 1 m2 (N)")
    x = _scale(0, 1000, 240, 840)
    for tick in range(300, 1000, 100):
        out.append(_vline(x(tick), 50, 55+len(rows)*50))
        out.append(_text(x(tick), 70+len(rows)*50, f"{tick}", "s", "middle"))
    for i, (r, c) in enumerate(zip(rows, colours)):
        y = 70+i*50
        out.append(_text(15, y+5, r["basis"]))
        a, b = x(r["record_min_N"]), x(r["record_max_N"])
        out.append(_rect(a-1, y-8, b-a+2, 16, _tint(c, 0.45), f"{r['basis']}: ten records {r['record_min_N']:.1f} to {r['record_max_N']:.1f} N", c))
        out.append(f'<circle cx="{x(r["record_mean_N"]):.1f}" cy="{y}" r="6" fill="{c}" stroke="#fff" stroke-width="2">'
                   f'<title>Mean of ten records: {r["record_mean_N"]:.1f} N</title></circle>')
        if r["formula_N"] is not None:
            out.append(f'<path d="M{x(r["formula_N"]):.1f} {y-14} v28" stroke="{INK}" stroke-width="3">'
                       f'<title>Conversion formula: {r["formula_N"]:.1f} N</title></path>')
        label = f'{r["record_mean_N"]:.0f}' + ("" if r["formula_N"] is None else f' (formula {r["formula_N"]:.0f})')
        out.append(_text(b+14, y+5, label, "b"))
    out.append(_text(15, 100+len(rows)*50, "Band: range of ten records, in the hue of the period. Dot: their mean. "
                     "Black upright line: conversion formula.", "s"))
    out.append("</svg>")
    return "\n".join(out)


# ------------------------------------------------------------- spread about the governing code

def spread_chart(rows, governing="OCIMF MEG4 (2018)"):
    """Each mooring code's steady force against the governing code, as a percentage."""
    base = next(r["F_N"] for r in rows if r["code"] == governing)
    rows = [r for r in rows if r["group"] == "mooring"]
    out = _open("spread", 1160, 140 + len(rows)*40, f"Steady force of each mooring code against {governing}, same storm")
    # Keep nondefault comparisons clear of the force and cause columns.
    span = max(abs(r["F_N"]/base - 1) * 100 for r in rows)
    mid, scale, top = 600, min(9.0, 270 / max(span, 1)), 80
    for pct in range(-15, 35, 5):
        out.append(_vline(mid + pct*scale, top-10, top + len(rows)*40 - 6, INK if pct == 0 else GRID, 1.5 if pct == 0 else 1))
        out.append(_text(mid + pct*scale, top + len(rows)*40 + 10, f"{pct:+d} %" if pct else "0", "s", "middle"))
    out.append(_text(mid - 8, top-16, "lower than the governing code", "s", "end"))
    out.append(_text(mid + 8, top-16, "higher", "s"))
    for i, r in enumerate(rows):
        y = top + i*40
        pct = (r["F_N"]/base - 1)*100
        out.append(_text(15, y+15, f"{r['code']}", "b" if r["code"] == governing else ""))
        out.append(_text(330, y+15, f"{r['F_N']:.1f} N", "s"))
        out.append(_text(930, y+15, spread_cause(r, governing), "s"))
        if abs(pct) < 0.05:
            out.append(f'<path d="M{mid} {y+1} l8 9 l-8 9 l-8 -9 z" fill="{INK}"><title>{r["code"]}: {r["F_N"]:.1f} N, 0 %</title></path>')
            out.append(_text(mid + 14, y+15, "0 %" + (" (governing)" if r["code"] == governing else " (same force)"), "b"))
            continue
        colour = LOWER if pct < 0 else HIGHER
        x = mid + min(pct, 0)*scale
        out.append(_rect(x, y+2, abs(pct)*scale, 18, colour, f"{r['code']}: {r['F_N']:.1f} N, {pct:+.1f} %"))
        tx = mid + pct*scale + (8 if pct > 0 else -8)
        out.append(_text(tx, y+16, f"{pct:+.1f} %", "b", "start" if pct > 0 else "end"))
    out.append(_text(930, top-16, "Cause", "s b"))
    out.append(_text(15, 124 + len(rows)*40, f"Common {force_basis(rows[0])}. Blue indicates a lower force than the governing code. "
                     "Vermillion indicates a higher force.", "s"))
    out.append("</svg>")
    return "\n".join(out)


# ------------------------------------------------------------- how to choose a code

# The first decision: the design intent, set by whoever owns the design basis (the client or the
# design authority) before any further analysis. (name, colour, short note, what it needs)
INTENTS = {
    "standard": ("Standard design", "#D55E00", "MEG4 and PIANC criteria",
                 "Inputs: the guidelines' standard environmental criteria (MEG4 3.2.2: 60 kn from any direction "
                 "as a 30 s mean at 10 m, with each of its standard current cases: 3 kn at 0 or 180 deg, 2 kn at "
                 "10 or 170 deg, 0.75 kn at the heading of greatest beam load). Method: quasi-static. Acceptance: "
                 "the ship's motions and its lines, winches, hooks, fittings (bitts) and fenders against the guideline "
                 "limits that apply. MEG4 (2018) is current and MEG5 is in preparation; this page does not hold a "
                 "complete set of those limits (assumed)."),
    "project": ("Project-specific design", "#0b4f8a", "site data, the code's method",
                "Inputs: the site's environment (wind with its directionality, gusts as a spectrum or time series, "
                "squalls, current, water levels) and foundation data for dolphins, piles and spuds representative "
                "of the design life (assumed). Method: the governing code's method for the case: a dynamic analysis "
                "where the code requires one (UFC service types III and IV, 3-2.6; a permanent offshore mooring), "
                "a quasi-static check where it allows one and the case suits it (UFC service types I and II within "
                "UFC Table 3-9 and with no condition of UFC Table 3-10). Bodies moored close together: UFC 3-2.6 asks "
                "that specialised tools be considered for multiple or nested ships, and no code read here makes "
                "proximity alone require a dynamic analysis; a coupled dynamic multi-body analysis is this study's "
                "choice, with wave interaction from a coupled diffraction analysis and each body's damping. "
                "Diffraction gives no sheltering. Wind sheltering is credited only from directional aerodynamic data "
                "for the configuration (wind tunnel or CFD). Current sheltering is credited only from direction- and "
                "configuration-specific current data or a validated hydrodynamic current model; wind data alone "
                "give no current reduction. Acceptance: the governing checks of that code and the project's criteria."),
}

CHOICE_GROUPS = {
    "standard": ("Ship at a standard berth", "#D55E00", "guideline criteria, held steady"),
    "berth": ("Ship at a berth", "#0072B2", "site data, method by code"),
    "offshore": ("Floating unit offshore", "#009E73", "station keeping"),
    "fixed": ("Fixed structure or building", "#E69F00", "wind only, no mooring method"),
    "squall": ("Squall or gust front", "#CC79A7", "any site"),
}
GROUP_INTENT = {"standard": "standard", "berth": "project", "offshore": "project", "fixed": "project",
                "squall": "project"}

# Leaf records: (id, group, case, code, wind, clause, watch for). Paraphrase with locators only.
CHOICES = [
    ("meg4", "standard", "Ship's lines and fittings (bitts)", "OCIMF MEG4",
     "60 kn from any direction, 30 s mean at 10 m, held steady; standard current cases",
     "3.2.2, p49-50; 9.3.4.1, p208",
     "Quasi-static check against the guideline limits, not the site's own environment. Convert a site speed "
     "to a 30 s mean first. MEG4 uses its own air density (1.28 kg/m3, Appendix A, p234). MEG4 (2018) is "
     "current and MEG5 is in preparation; this page does not hold a complete set of the limits (assumed)."),
    ("pianc-static", "standard", "Berth: fenders, bollards, dolphins", "PIANC WG 153B",
     "30 s to 60 s mean, held steady: the static check", "7.3, p7-152",
     "WG 153B covers oil, gas and petrochemical terminals. Rigid foundations and no interaction between "
     "bodies. No single fender limit for a moored ship is established here: PIANC WG 211 (2024) covers "
     "fender design and supersedes WG 33. The dynamic case belongs to a project-specific design."),
    ("pianc", "berth", "Berth: site wind, multi-body", "PIANC WG 153B; API RP 2SK Method 2",
     "Site wind from all directions as a time series or spectrum, dynamic", "7.3, p7-152; p7-163; 3.3, p15",
     "Bodies moored close together: a coupled dynamic multi-body analysis is this study's choice, not a code "
     "requirement (UFC 3-2.6: consider specialised tools for nested ships). Wave interaction from a coupled "
     "diffraction analysis, with the damping of each body. Diffraction gives no sheltering. Wind sheltering is "
     "credited only from directional aerodynamic data for the configuration (wind tunnel or CFD). Current "
     "sheltering is credited only from direction- and configuration-specific current data or a validated "
     "hydrodynamic current model; wind data alone give no current reduction. Foundation stiffness of dolphins, piles and "
     "spuds from site data. API RP 2SK is a stationkeeping code: its Method 2 at a berth is a modelling "
     "choice. The spectrum is not established in PIANC; take it from API RP 2SK or DNV."),
    ("ufc", "berth", "Naval facility, service types I and II", "UFC 4-159-03",
     "30 s mean at 10 m, held steady: quasi-static design where suitable",
     "3-2.6, p23; 3-3.1, p28; 3-8.1, p38; Tables 3-9 and 3-10, 2020 edition p27-28",
     "Quasi-static tools often suffice for types I and II. Use the steady check only where the case suits it: "
     "the notes of Table 3-9 hold (waves neglected; if waves matter, dynamic analyses are recommended) and no "
     "condition of Table 3-10 applies (for example wind above 65 kn for larger vessels, current above 3 kn, "
     "forcing within 80 to 120 % of a natural period). For passing ships and multiple or nested ships, "
     "specialised tools are to be considered. UFC ratios to 30 s differ for hurricane and other winds "
     "(Figure 3-5)."),
    ("ufc-dynamic", "berth", "Naval facility, service types III and IV", "UFC 4-159-03",
     "Site wind for the design storm, dynamic analysis, case by case", "3-2.6, p23",
     "Types III and IV are designed case by case with dynamic methods, whatever the ship size. The 30 s "
     "duration for ships of about 1000 t and above sets the gust of a quasi-static check, not the method. "
     "The dynamic results govern; a steady check is a comparison only."),
    ("bs", "berth", "Port to British practice", "BS 6349-1",
     "One-minute speed taken as 0.85 of the 3 s gust, steady", "34, p100",
     "The 0.85 factor is a convention; it gives the lowest force of the mooring codes at the same storm."),
    ("api2sk-perm", "offshore", "Permanent mooring", "API RP 2SK Method 2; DNV-OS-E301",
     "One-hour mean plus NPD gust spectrum, dynamic", "3.3, p15; Ch.2 Sec.1 B302 to B304, p24",
     "Low-frequency damping governs slow drift; use several seeds and report each maximum and their mean."),
    ("api2sk-mobile", "offshore", "Mobile mooring", "API RP 2SK Method 1 or 2",
     "One-minute mean held steady, or hourly mean plus spectrum", "3.3, p15",
     "Method 1 is not the default for final design of a permanent mooring."),
    ("member", "fixed", "One member or component", "API RP 2A-WSD; ISO 19901-1",
     "3 s gust, constant", "2.3.2.b.3, p19; A.7.2, p37", "A member gust is not the whole-ship force."),
    ("structure", "fixed", "Whole fixed structure", "API RP 2A-WSD; ISO 19901-1",
     "5 s below 50 m wide, 15 s above; one minute with extreme waves", "2.3.2.b.3, p19; A.7.2, p37",
     "One hour applies where the structure hardly responds to the wind."),
    ("building", "fixed", "Building or structure onshore", "ASCE 7; EN 1991-1-4",
     "3 s gust (ASCE); mean wind with peak factor 1 + 7 Iv (EN)", "Figure C6-2, p298; 4.5, p22-23",
     "Building codes give the wind, not a mooring method."),
    ("squall", "squall", "Squall or gust front, any site", "DNV-OS-E301; ISO 19901-1; API RP 2MET",
     "Time history; without one, constant one-minute speed", "B306 and B307, p24-25; 7.4, p19; 7.4, p22",
     "No period conversion and no stationary spectrum applies to a squall."),
]

NEXT_STEPS = ("3. Match the wind to the response: the code's period, gust treatment, coefficients and height rule.",
              "4. Run the other applicable codes on the same storm. A convention gap is stated; a physics gap is analysed.",
              "5. Apply the selected design's governing checks: steady where its code allows a quasi-static check and "
              "the case suits it, dynamic where the code requires it or the study chooses it.")

SCREENING_NOTE = ("A wind-only screen (steady MEG4 wind force against the force of gust records, rigid foundations, "
                  "no mooring response or multi-body interaction) is neither intent: state which simplifications "
                  "the design removes.")


def _wrap(text: str, width: int) -> list[str]:
    line, lines = "", []
    for w in text.split():
        if line and len(line) + len(w) + 1 > width:
            lines.append(line)
            line = ""
        line = (line + " " + w).strip()
    return lines + [line]


def choose_chart(highlight: str | None = None):
    """Decision tree: the design intent first, then what is moored, and where, to the code and its wind."""
    top, row_h = 92, 62
    height = top + len(CHOICES)*row_h + 150
    out = _open("choose", 1400, height, "How to choose a code: set the design intent first; then what is moored, "
                "and where, decides the code and its wind")
    out.append(_text(15, 46, "Click or hover a box in the HTML edition for the code's wind, clause and what to watch for.", "s"))
    for x, head in ((15, "1. Design intent (owner of the design basis)"), (415, "2. What is moored, and where?"),
                    (635, "Part or case"), (895, "Code, its wind and clause")):
        out.append(_text(x, 76, head, "s b"))
    rows = {c[0]: top + i*row_h for i, c in enumerate(CHOICES)}
    root_y = top + len(CHOICES)*row_h/2 - 40
    out.append(f'<g id="choose-intent" class="root" data-node="design-intent">')
    out.append(_rect(15, root_y, 150, 80, _tint("#0b4f8a", 0.18), "First decision: set the design intent, standard or "
                     "project-specific, before any further analysis", "#0b4f8a"))
    for k, line in enumerate(("Set the design", "intent: standard or", "project-specific?")):
        out.append(_text(90, root_y+24 + k*18, line, "b", "middle"))
    out.append("</g>")
    group_y = {}
    for key, (name, colour, note) in CHOICE_GROUPS.items():
        leaves = [c for c in CHOICES if c[1] == key]
        y0, y1 = rows[leaves[0][0]], rows[leaves[-1][0]] + row_h - 10
        group_y[key] = (y0 + y1)/2 - 24
    for intent, (name, colour, note, needs) in INTENTS.items():
        keys = [k for k in CHOICE_GROUPS if GROUP_INTENT[k] == intent]
        iy = (group_y[keys[0]] + group_y[keys[-1]])/2
        out.append(f'<path d="M165 {root_y+40:.1f} C185 {root_y+40:.1f} 180 {iy+24:.1f} 200 {iy+24:.1f}" fill="none" stroke="{colour}" stroke-width="2.5"/>')
        out.append(f'<g id="choose-{intent}" class="intent" data-intent="{intent}">')
        out.append(_rect(200, iy, 180, 48, _tint(colour, 0.35), f"{name}: {needs}", colour))
        out.append(_text(210, iy+20, name, "b"))
        out.append(_text(210, iy+37, note, "s"))
        out.append("</g>")
        for key in keys:
            gy, gcolour = group_y[key], CHOICE_GROUPS[key][1]
            out.append(f'<path d="M380 {iy+24:.1f} C400 {iy+24:.1f} 395 {gy+24:.1f} 415 {gy+24:.1f}" fill="none" stroke="{gcolour}" stroke-width="2"/>')
    for key, (name, colour, note) in CHOICE_GROUPS.items():
        gy = group_y[key]
        out.append(_rect(415, gy, 185, 48, _tint(colour, 0.35), f"{name}: {note}", colour))
        out.append(_text(425, gy+20, name, "b"))
        out.append(_text(425, gy+37, note, "s"))
        for leaf in (c for c in CHOICES if c[1] == key):
            ly = rows[leaf[0]]
            out.append(f'<path d="M600 {gy+24:.1f} C620 {gy+24:.1f} 615 {ly+27:.1f} 635 {ly+27:.1f}" fill="none" stroke="{colour}" stroke-width="1.5"/>')
    for leaf_id, group, case, code, wind, clause, watch in CHOICES:
        y = rows[leaf_id]
        colour = CHOICE_GROUPS[group][1]
        on = highlight == leaf_id
        cls = "leaf on" if on else ("leaf off" if highlight else "leaf")
        out.append(f'<g id="choose-{leaf_id}" class="{cls}" data-leaf="{leaf_id}" data-intent="{GROUP_INTENT[group]}" '
                   f'tabindex="0" role="button" aria-label="{escape(case)}: {escape(code)}">')
        out.append(f"<title>{escape(code)}: {escape(wind)} ({escape(clause)}). {escape(watch)}</title>")
        out.append(f'<rect x="635" y="{y:.1f}" width="230" height="54" fill="{_tint(colour, 0.2)}" stroke="{colour}" stroke-width="{2.5 if on else 1}"/>')
        out.append(_text(645, y+32, case))
        out.append(f'<path d="M865 {y+27:.1f} H895" stroke="{colour}" stroke-width="1.5"/>')
        out.append(f'<rect x="895" y="{y:.1f}" width="490" height="54" fill="{_tint(colour, 0.35 if on else 0.2)}" stroke="{colour}" stroke-width="{2.5 if on else 1}"/>')
        out.append(_text(905, y+17, code, "b"))
        out.append(_text(905, y+33, wind))
        out.append(_text(905, y+48, clause, "s"))
        out.append("</g>")
    y = top + len(CHOICES)*row_h + 12
    out.append(_text(15, y+8, "Then, whichever box applies:", "b"))
    for i, step in enumerate(NEXT_STEPS):
        out.append(_rect(15 + i*460, y+18, 450, 64, _tint("#0b4f8a", 0.1), step, "#0b4f8a"))
        for k, text in enumerate(_wrap(step, 62)[:3]):
            out.append(_text(25 + i*460, y+38 + k*16, text))
    out.append(_text(15, y+108, SCREENING_NOTE, "s"))
    out.append("</svg>")
    return "\n".join(out)


def choose_widget(figure_number: int) -> str:
    """Interactive picker for the decision tree; works with the inline figure's boxes."""
    intents = "".join(f'<button type="button" class="pick" data-intent="{k}" aria-pressed="false">'
                      f'<span class="sw" style="background:{c}"></span>{escape(n)}</button>'
                      for k, (n, c, _, _) in INTENTS.items())
    groups = "".join(f'<button type="button" class="pick" data-group="{k}" data-intent-of="{GROUP_INTENT[k]}" '
                     f'aria-pressed="false"><span class="sw" style="background:{c}"></span>{escape(n)}</button>'
                     for k, (n, c, _) in CHOICE_GROUPS.items())
    cases = "".join(f'<button type="button" class="pick" data-leaf="{c[0]}" data-in="{c[1]}" '
                    f'data-intent-of="{GROUP_INTENT[c[1]]}" aria-pressed="false" hidden>{escape(c[2])}</button>'
                    for c in CHOICES)
    needs = "".join(f'<div id="intent-{k}"><p class="code">{escape(n)}</p><p>{escape(d)}</p>'
                    f'<p>Set before any further analysis by whoever owns the design basis (the client or the '
                    f'design authority). {escape(SCREENING_NOTE)}</p></div>'
                    for k, (n, _, _, d) in INTENTS.items())
    # A case is committed only under an explicit intent; otherwise the picker says which intent it needs.
    holds = "".join(f'<div id="chooser-hold-{k}"><p class="code">{escape(n)} first</p><p>This case belongs to a '
                    f'{escape(n.lower())}. Set the design intent in step 1 to {escape(n)}, then pick the case.</p></div>'
                    for k, (n, _, _, _) in INTENTS.items())
    group_notes = "".join(f'<div id="chooser-group-{k}"><p class="code">{escape(n)}</p><p>{escape(note)}. '
                          f'Pick the part or case in step 3.</p></div>' for k, (n, _, note) in CHOICE_GROUPS.items())
    details = "".join(
        f'<div id="choice-{leaf_id}" data-group="{group}" data-intent="{GROUP_INTENT[group]}">'
        f'<p class="code">{escape(code)}</p><dl>'
        f"<dt>Design intent</dt><dd>{escape(INTENTS[GROUP_INTENT[group]][0])}</dd>"
        f"<dt>Case</dt><dd>{escape(CHOICE_GROUPS[group][0])}: {escape(case)}</dd>"
        f"<dt>Wind to use</dt><dd>{escape(wind)}</dd><dt>Clause and page</dt><dd>{escape(clause)}</dd>"
        f"<dt>Watch for</dt><dd>{escape(watch)}</dd></dl>"
        "<p>Then: " + " ".join(escape(s) for s in NEXT_STEPS) + "</p></div>"
        for leaf_id, group, case, code, wind, clause, watch in CHOICES)
    return (f'<div class="chooser" id="chooser"><p class="q"><strong>1. Set the design intent: standard or '
            f'project-specific?</strong></p><div class="opts">{intents}</div>'
            f'<p class="q"><strong>2. What is moored, and where?</strong></p><div class="opts">{groups}</div>'
            f'<p class="q"><strong>3. Which part or case?</strong></p>'
            f'<div class="opts" id="chooser-cases">{cases}</div>'
            f'<div class="answer" id="chooser-answer" aria-live="polite">Set the design intent first, then what is '
            f'moored, then the case. Once the intent is set, a box in Figure {figure_number} picks its case.</div>'
            f'<button type="button" class="reset" id="chooser-reset">Start again</button></div>'
            f'<div hidden>{needs}{holds}{group_notes}{details}</div>')


CHOOSER_CSS = """
.chooser{border:1px solid var(--line);background:#f6f9fc;padding:12px 16px;margin:1em 0;max-width:1120px}
.chooser .q{margin:.4em 0}.opts{display:flex;flex-wrap:wrap;gap:8px}
.pick,.reset{font:inherit;font-size:.92rem;border:1px solid #5a5a5a;background:#fff;border-radius:4px;padding:5px 10px;cursor:pointer}
.pick[aria-pressed="true"]{background:#dbe9f6;border-color:#0b4f8a;font-weight:600}
.pick:focus-visible,.reset:focus-visible,svg .leaf:focus-visible{outline:3px solid #0b4f8a;outline-offset:2px}
.sw{display:inline-block;width:12px;height:12px;margin-right:6px;vertical-align:-1px;border:1px solid #1b1b1b}
.answer{margin:.8em 0;padding:10px 12px;background:#fff;border-left:4px solid #0072B2;min-height:2.5em}
.answer .code{font-weight:700;font-size:1.05rem;margin:0}.answer dl{margin:.3em 0;display:grid;grid-template-columns:max-content 1fr;gap:2px 12px}
.answer dt{font-weight:600}.answer dd{margin:0}
svg .leaf{cursor:pointer}svg .leaf.off{opacity:.35}svg .leaf.on rect{stroke-width:3}
@media print{.chooser{display:none}}
"""

# State: the intent, then the group, then the case. A case (button or figure box) is committed only
# under an explicit intent that matches it; changing a parent clears the answer, selection and highlight.
CHOOSER_JS = """
(function(){var c=document.getElementById('chooser');if(!c)return;
var ans=document.getElementById('chooser-answer'),first=ans.innerHTML,st={i:null,g:null};
function each(s,f,r){Array.prototype.forEach.call((r||c).querySelectorAll(s),f);}
function press(s,a,v){each(s,function(b){b.setAttribute('aria-pressed',String(v!==null&&b.getAttribute(a)===v));});}
function show(id){var s=id?document.getElementById(id):null;ans.innerHTML=s?s.innerHTML:first;}
function light(id){each('svg .leaf',function(g){var on=g.getAttribute('data-leaf')===id;g.classList.toggle('on',!!id&&on);g.classList.toggle('off',!!id&&!on);},document);}
function clear(){press('.pick[data-leaf]','data-leaf',null);light(null);}
function intent(i){st.i=i;st.g=null;press('.pick[data-intent]','data-intent',i);press('.pick[data-group]','data-group',null);clear();
each('.pick[data-group]',function(b){b.hidden=!i||b.getAttribute('data-intent-of')!==i;});
each('.pick[data-leaf]',function(b){b.hidden=true;});show(i?'intent-'+i:null);}
function group(g){var b=c.querySelector('.pick[data-group="'+g+'"]');if(!b||!st.i||b.getAttribute('data-intent-of')!==st.i)return;
st.g=g;press('.pick[data-group]','data-group',g);clear();
each('.pick[data-leaf]',function(b){b.hidden=b.getAttribute('data-in')!==g;});show('chooser-group-'+g);}
function pick(id){var s=document.getElementById('choice-'+id);if(!s)return;var i=s.getAttribute('data-intent'),g=s.getAttribute('data-group');
if(st.i!==i){clear();show('chooser-hold-'+i);return;}
if(st.g!==g)group(g);
press('.pick[data-leaf]','data-leaf',id);light(id);show('choice-'+id);}
each('.pick[data-intent]',function(b){b.addEventListener('click',function(){intent(b.getAttribute('data-intent'));});});
each('.pick[data-group]',function(b){b.addEventListener('click',function(){group(b.getAttribute('data-group'));});});
each('.pick[data-leaf]',function(b){b.addEventListener('click',function(){pick(b.getAttribute('data-leaf'));});});
document.getElementById('chooser-reset').addEventListener('click',function(){intent(null);});
each('svg .leaf',function(g){var id=g.getAttribute('data-leaf');
g.addEventListener('click',function(){pick(id);});g.addEventListener('keydown',function(e){if(e.key==='Enter'||e.key===' '){e.preventDefault();pick(id);}});},document);
intent(null);})();
"""
