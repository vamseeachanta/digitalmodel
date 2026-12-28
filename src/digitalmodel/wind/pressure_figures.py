"""Dependency-free SVG figures for the "Environmental loads as pressure" page.

Same rules as :mod:`digitalmodel.wind.mooring_figures`: a fixed Okabe-Ito
subset, no white fills, thin outlines, direct labels and a <title> on every
mark. Each averaging period keeps its hue from the mooring wind basis page.
"""
from __future__ import annotations

import math
from html import escape

from digitalmodel.wind.mooring_figures import (
    GRID, INK, PERIOD_COLOURS, _hline, _open, _rect, _scale, _text, _tint, _vline,
)

#: One hue per kind of step, used in the chain infographic and the spread study.
STEP_KIND = {"speed": "#0072B2", "height": "#56B4E9", "density": "#009E73", "coefficient": "#E69F00",
             "area": "#CC79A7", "direction": "#5a5a5a", "force": "#D55E00"}
MODEL_COLOURS = {"UFC Eq. 4-2": "#0072B2", "API RP 2A overall": "#009E73", "DNV block (bound)": "#E69F00",
                 "API RP 2A cylinder": "#009E73", "DNV cylinder": "#E69F00"}
K_COLOURS = {2.0: "#0072B2", 3.0: "#E69F00", 5.0: "#CC79A7"}


def _close(out):
    out.append("</svg>")
    return "\n".join(out)


def _polyline(points, colour, width=2.5, dash="", tip=""):
    d = f' stroke-dasharray="{dash}"' if dash else ""
    pts = " ".join(f"{x:.1f},{y:.1f}" for x, y in points)
    t = f"<title>{escape(tip)}</title>" if tip else ""
    return f'<polyline points="{pts}" fill="none" stroke="{colour}" stroke-width="{width}"{d}>{t}</polyline>'


def _dot(x, y, colour, tip, r=5.5):
    return (f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{r}" fill="{colour}" stroke="{INK}" stroke-width="0.8">'
            f"<title>{escape(tip)}</title></circle>")


# ------------------------------------------------------------------ 1. the chain

CHAIN = (
    ("speed", "Speed", "averaging period", "1 h, 10 min, 1 min; 30 s, 3 s"),
    ("height", "Height", "profile to the area", "10 m flat, 1/7 power, Froya"),
    ("density", "Density", "rho of air or water", "air 1.22 to 1.28; water 999 to 1026"),
    ("speed", "Pressure", "q = 0.5 rho V^2", "Pa; follows the square of V"),
    ("coefficient", "Coefficient", "shape, drag, blockage", "C, Cyw, Cyc, Cd"),
    ("area", "Area", "projected, normal to flow", "laden or ballast; L x T"),
    ("direction", "Direction", "f(theta), shielding", "beam sector; frames, wharf"),
    ("force", "Force", "F = q C A f eta", "N, per load case"),
)


def chain_chart():
    """Infographic: the eight steps from a speed to a force, and what the codes choose at each."""
    out = _open("chain", 1160, 300, "From a speed to a force: the eight steps every code takes")
    w, gap, top = 128, 13, 70
    for i, (kind, name, what, choice) in enumerate(CHAIN):
        x = 15 + i*(w + gap)
        colour = STEP_KIND[kind]
        out.append(_rect(x, top, w, 92, _tint(colour, 0.22), f"Step {i+1}, {name}: {what}. Codes choose: {choice}", colour))
        out.append(f'<rect x="{x:.1f}" y="{top}" width="{w}" height="8" fill="{colour}"/>')
        out.append(_text(x + w/2, top + 32, f"{i+1}. {name}", "b", "middle"))
        out.append(_text(x + w/2, top + 54, what, "s", "middle"))
        if i < len(CHAIN) - 1:
            out.append(f'<path d="M{x+w+1:.1f} {top+42} l{gap-3} 5 l-{gap-3} 5 z" fill="{INK}"/>')
        out.append(_text(x + w/2, top + 118, choice.split("; ")[0], "s", "middle"))
        if "; " in choice:
            out.append(_text(x + w/2, top + 134, choice.split("; ")[1], "s", "middle"))
    y = 240
    out.append(_text(15, y, "Current here is a mean current: DNV-RP-C205 4.1.7.2 (p45) finds a 10 min or longer mean sufficient; "
                     "dynamic response needs shorter means. The current profile acts over the immersed depth.", "s"))
    out.append(_text(15, y + 20, "Colour gives the kind of step: blue speed and pressure, sky blue height, green density, "
                     "orange coefficient, purple area, grey direction, vermillion force.", "s"))
    return _close(out)


# ------------------------------------------------------------------ 2. pressure of air and water


def pressure_curves(rho_air, rho_water, wind_m_s, current_m_s, knot, equal_m_s=None):
    """q against speed for air (0 to 80 kn) and sea water (0 to 3 kn) on one pressure axis.

    The water panel marks the example current ``current_m_s`` and, if given, the speed ``equal_m_s``
    whose pressure equals the marked wind in air of ``rho_air``.
    """
    out = _open("pressure", 1160, 420, "Step 4: the same pressure from 60 kn of wind and about 2 kn of current")
    top, bottom = 70, 340
    qmax = 1200
    y = _scale(0, qmax, bottom, top)
    panels = ((60, 540, 80, rho_air, "Air, wind speed (kn)", wind_m_s, "#0072B2", "air"),
              (640, 1120, 3, rho_water, "Sea water, current speed (kn)", current_m_s, "#009E73", "sea water"))
    for x0, x1, vmax, rho, label, mark, colour, fluid in panels:
        x = _scale(0, vmax, x0, x1)
        for q in range(0, qmax + 1, 200):
            out.append(_hline(x0, x1, y(q)))
            out.append(_text(x0 - 6, y(q) + 4, f"{q}", "s", "end"))
        step = 10 if vmax > 10 else 0.5
        v = 0.0
        while v <= vmax + 1e-9:
            out.append(_vline(x(v), top, bottom))
            out.append(_text(x(v), bottom + 16, f"{v:g}", "s", "middle"))
            v += step
        pts = [(x(k*vmax/80), y(0.5*rho*(k*vmax/80*knot)**2)) for k in range(81) if 0.5*rho*(k*vmax/80*knot)**2 <= qmax]
        out.append(_polyline(pts, colour, 3, tip=f"q = 0.5 x {rho:g} x V^2"))
        q = 0.5*rho*mark**2
        out.append(_hline(x0, x(mark/knot), y(q), INK, 1, "4 3"))
        out.append(_vline(x(mark/knot), y(q), bottom, INK, 1, "4 3"))
        out.append(_dot(x(mark/knot), y(q), colour, f"{fluid}: {mark/knot:.2f} kn = {mark:.3f} m/s gives {q:.1f} Pa"))
        out.append(_text(x(mark/knot) - 8, y(q) - 12, f"{mark/knot:.2f} kn: {q:.0f} Pa", "b h", "end"))
        out.append(_text((x0 + x1)/2, bottom + 40, label, "b", "middle"))
        out.append(_text(x0 + 8, top + 16, f"rho = {rho:g} kg/m3", "b h"))
        if fluid == "sea water" and equal_m_s is not None:
            qe = 0.5*rho*equal_m_s**2
            out.append(_hline(x0, x(equal_m_s/knot), y(qe), colour, 1, "2 3"))
            out.append(_dot(x(equal_m_s/knot), y(qe), "#E69F00",
                            f"equal to the wind pressure in {rho_air:g} kg/m3 air: {equal_m_s:.3f} m/s gives {qe:.1f} Pa"))
            out.append(_text(x(equal_m_s/knot) + 8, y(qe) - 6, f"{equal_m_s/knot:.2f} kn = wind pressure", "s", "start"))
    out.append(_text(15, 405, "Pressure q in Pa on the vertical axis of both panels. Water is about 840 times denser than air, "
                     "so 1/29 of the speed gives the same pressure.", "s"))
    return _close(out)


# ------------------------------------------------------------------ 3. speed and pressure by code


#: Figure 3 label marker by density basis (pressure_chain.RHO_*): none where the code gives the density.
BAR_MARKS = {"code": "", "fallback": " *", "borrowed": " \u2020"}


def pressure_bars(rows):
    """Steps 1 to 4 for wind: speed at 10 m on each code's period, its density and q."""
    top, row_h = 78, 34
    out = _open("pressure-bars", 1160, top + row_h*len(rows) + 80, "Steps 1 to 4: wind pressure at 10 m by code, same storm")
    x0, scale = 470, 560/800
    for q in range(0, 801, 100):
        out.append(_vline(x0 + q*scale, top - 8, top + row_h*len(rows)))
        out.append(_text(x0 + q*scale, top + row_h*len(rows) + 16, f"{q}", "s", "middle"))
    out.append(_text(x0, top - 16, "q at 10 m (Pa)", "s b"))
    out.append(_text(290, top - 16, "speed, period, density", "s b"))
    for i, r in enumerate(rows):
        y = top + i*row_h
        colour = PERIOD_COLOURS[r["period"]]
        out.append(_text(15, y + 19, r["code"]))
        out.append(_text(290, y + 19, f'{r["U10_m_s"]:.2f} m/s, {r["period"]}, {r["rho"]:g}', "s"))
        out.append(_rect(x0, y + 5, r["q10_Pa"]*scale, 20, colour,
                         f'{r["code"]}: {r["U10_m_s"]:.3f} m/s on {r["period"]}, rho {r["rho"]:g}, q {r["q10_Pa"]:.1f} Pa'))
        star = BAR_MARKS[r["rho_basis"]]
        out.append(_text(x0 + r["q10_Pa"]*scale + 8, y + 20, f'{r["q10_Pa"]:.1f}{star}', "b"))
    y = top + row_h*len(rows) + 46
    x = 15
    for period in ("1 h", "1 min", "30 s"):
        out.append(_rect(x, y - 11, 14, 14, PERIOD_COLOURS[period], period))
        out.append(_text(x + 20, y, f"{period} mean"))
        x += 120
    if any(r["rho_basis"] == "fallback" for r in rows):
        out.append(_text(x + 10, y - 8, "* 1.225 kg/m3 assumed by this comparison", "s"))
    if any(r["rho_basis"] == "borrowed" for r in rows):
        out.append(_text(x + 10, y + 8, "\u2020 1.226 kg/m3 from DNV-RP-C205 5.2.1, taken for OS-E301; assumed for API RP 2SK M2 and ISO 19901-1", "s"))
    return _close(out)


# ------------------------------------------------------------------ 4. height


def height_chart(model, u10_30s, u10_hour, alpha_power, parts):
    """Step 2: pressure ratio (U(z)/U(10))^2 against height for the three height treatments."""
    out = _open("height", 1160, 470, "Step 2: how the pressure changes with height above the water")
    x0, x1, top, bottom = 90, 760, 70, 400
    x = _scale(0.5, 1.5, x0, x1)
    y = _scale(0, 40, bottom, top)
    for r in (0.5, 0.75, 1.0, 1.25, 1.5):
        out.append(_vline(x(r), top, bottom, INK if r == 1 else GRID, 1.2 if r == 1 else 1))
        out.append(_text(x(r), bottom + 16, f"{r:g}", "s", "middle"))
    for z in range(0, 41, 5):
        out.append(_hline(x0, x1, y(z)))
        out.append(_text(x0 - 8, y(z) + 4, f"{z}", "s", "end"))
    out.append(_text((x0 + x1)/2, bottom + 40, "q(z) / q(10 m)", "b", "middle"))
    out.append(_text(15, top - 12, "height above water (m)", "s b"))
    zs = [1 + k*0.5 for k in range(79)]
    curves = (("UFC Eq. 4-2: 1/7 power on speed", [(x((z/10)**(2*alpha_power)), y(z)) for z in zs], "#0072B2", ""),
              ("Froya, 30 s", [(x((model.speed(model.reference_speed(u10_30s, 30, 10), 30, z) /
                                   u10_30s)**2), y(z)) for z in zs], "#D55E00", ""),
              ("Froya, 1 h", [(x((model.speed(model.reference_speed(u10_hour, 3600, 10), 3600, z) /
                                  u10_hour)**2), y(z)) for z in zs], "#009E73", "6 4"))
    for k, (name, pts, colour, dash) in enumerate(curves):
        out.append(_polyline(pts, colour, 3, dash, name))
        ly = top + 14 + k*22
        out.append(_polyline([(800, ly - 4), (836, ly - 4)], colour, 3, dash, name))
        out.append(_text(844, ly, name, "b"))
    for (area, z), name in zip(parts, ("hull", "superstructure")):
        out.append(_hline(x0, x1, y(z), "#CC79A7", 1.5, "2 3"))
        out.append(_text(x0 + 6, y(z) - 5, f"{name} centroid, {z:.1f} m, {area:.0f} m2", "s h"))
    lx, top = 800, top + 66
    notes = ["UFC carries the height inside Cyw",
             "(Eq. 4-2, p55): speed at 10 m,",
             "then (h/10)^(2/7) on pressure.",
             "",
             "DNV, ISO and API take the speed at",
             "the height of each area (DNV-RP-C205",
             "5.2.1, p47) from the Froya profile",
             "(2.3.2.12, p16-17). The gustier the",
             "period, the flatter the profile.",
             "",
             "MEG4, PIANC and BS 6349-1 quote the",
             "speed at 10 m; their height rule is",
             "not established here."]
    for k, line in enumerate(notes):
        out.append(_text(lx, top + 14 + k*20, line, "s"))
    out.append(_text(15, 455, "Ratio 1 at 10 m. Below 10 m every treatment lowers the pressure, above 10 m it raises it.", "s"))
    return _close(out)


# ------------------------------------------------------------------ 5. coefficients


def coefficient_chart(models):
    """Step 5 for wind: coefficient times height factor, by system and model."""
    rows = [(system, name, c, h) for system, entries in models.items() for name, (c, h) in entries.items()]
    top, row_h = 70, 32
    height = top + row_h*len(rows) + 10*len(models) + 76
    out = _open("coefficients", 1160, height, "Step 5: wind coefficient models on the same system")
    x0, scale = 430, 450/1.4
    for v in (0, 0.2, 0.4, 0.6, 0.8, 1.0, 1.2, 1.4):
        out.append(_vline(x0 + v*scale, top - 6, top + row_h*len(rows) + 8 + 10*len(models)))
        out.append(_text(x0 + v*scale, top + row_h*len(rows) + 26 + 10*len(models), f"{v:g}", "s", "middle"))
    y = top
    last = None
    for system, name, c, h in rows:
        if system != last:
            if last is not None:
                y += 10
                out.append(_hline(12, 1140, y - 3))
            out.append(_text(15, y + 20, system, "b"))
            last = system
        colour = MODEL_COLOURS[name]
        out.append(_text(170, y + 20, name))
        out.append(_rect(x0, y + 6, c*h*scale, 18, colour, f"{system}, {name}: C {c:.3f} x height {h:.3f} = {c*h:.3f}"))
        out.append(_rect(x0 + c*h*scale, y + 6, max(c - c*h, 0)*scale, 18, _tint(colour, 0.3),
                         f"{system}, {name}: C alone {c:.3f}", colour) if c > c*h else "")
        out.append(_text(x0 + max(c, c*h)*scale + 8, y + 20, f"C {c:.3f}, x height {h:.3f} = {c*h:.3f}", "s"))
        y += row_h
    out.append(_text(15, height - 12, "Solid bar: coefficient times the height factor of 30 s wind, "
                     "which multiplies q at 10 m. Pale part: what the low height takes off the coefficient.", "s"))
    return _close(out)


def cyc_chart(curves, points):
    """Step 5 for current: UFC Cyc against T/d for K = 2, 3, 5, with the generic hulls marked."""
    out = _open("cyc", 1160, 440, "Step 5 for current: the coefficient grows as the keel nears the seabed (UFC Eq. 4-10)")
    x0, x1, top, bottom = 80, 760, 70, 370
    x = _scale(0, 1, x0, x1)
    y = _scale(0, 3.4, bottom, top)
    for v in range(0, 11):
        out.append(_vline(x(v/10), top, bottom))
        out.append(_text(x(v/10), bottom + 16, f"{v/10:g}", "s", "middle"))
    for c in (0, 0.5, 1, 1.5, 2, 2.5, 3):
        out.append(_hline(x0, x1, y(c)))
        out.append(_text(x0 - 8, y(c) + 4, f"{c:g}", "s", "end"))
    out.append(_text((x0 + x1)/2, bottom + 40, "draft over water depth, T/d", "b", "middle"))
    out.append(_text(15, top - 12, "Cyc", "s b"))
    for n, ((label, k), pts) in enumerate(curves.items()):
        out.append(_polyline([(x(t), y(c)) for t, c in pts], K_COLOURS[k], 3, "" if k == 2 else "6 4", label))
        out.append(_polyline([(800, top + 10 + n*22), (836, top + 10 + n*22)], K_COLOURS[k], 3, "" if k == 2 else "6 4", label))
        out.append(_text(844, top + 14 + n*22, f"{label}" + (": most ships and barges" if k == 2 else ": few tests"), "b"))
    for n, (name, td, c, colour) in enumerate(points):
        out.append(_dot(x(td), y(c), colour, f"{name}: T/d {td:.2f}, Cyc {c:.3f}", 7))
        below = n == len(points) - 1
        out.append(_text(x(td) + (10 if below else -10), y(c) + (22 if below else -10), f"{name}: {c:.2f}", "b h",
                         "start" if below else "end"))
    top = top + 70
    notes = ["Deep water (T/d near 0): C0 = 0.22 sqrt(chi)",
             "(Eq. 4-11, p71); chi from the hull form.",
             "",
             "Keel on the seabed (T/d = 1): C1 = 3.2,",
             "for currents up to 1.5 m/s in wide",
             "harbours (p71-72).",
             "",
             "K: exponent of Eq. 4-10 (p71).",
             "",
             "The generic ship's curve is drawn;",
             "the barge has its own chi."]
    for k, line in enumerate(notes):
        out.append(_text(800, top + 14 + k*20, line, "s"))
    out.append(_text(15, 425 - 0, "Curves: generic ship, chi from its hull form. Points: generic ship laden and in ballast, "
                     "and the deck barge.", "s"))
    return _close(out)


# ------------------------------------------------------------------ 6. force matrix


def matrix_chart(cells, models):
    """Steps 6 to 8: ship beam wind force, each pressure basis with each coefficient model."""
    bases = list(dict.fromkeys(c["basis"] for c in cells))
    top, row_h, bar = 80, 52, 13
    out = _open("matrix", 1160, top + row_h*len(bases) + 70,
                "Steps 6 to 8: beam wind force on the generic ship (kN), pressure basis by coefficient model")
    maximum = max(2600, max(c["F_kN"] for c in cells))
    x0, scale = 400, 640/maximum
    for f in range(0, int(maximum) + 1, 500):
        out.append(_vline(x0 + f*scale, top - 8, top + row_h*len(bases)))
        out.append(_text(x0 + f*scale, top + row_h*len(bases) + 16, f"{f}", "s", "middle"))
    for i, b in enumerate(bases):
        y = top + i*row_h
        out.append(_text(15, y + 26, b))
        for k, m in enumerate(models):
            c = next(c for c in cells if c["basis"] == b and c["model"] == m)
            out.append(_rect(x0, y + 4 + k*bar, c["F_kN"]*scale, bar - 1, MODEL_COLOURS[m],
                             f'{b}, {m}: q10 {c["q10_Pa"]:.1f} Pa x height {c["height"]:.3f} x C {c["C"]:.3f} x '
                             f'A {c["A_m2"]:.0f} m2 = {c["F_kN"]:.1f} kN'))
            out.append(_text(x0 + c["F_kN"]*scale + 6, y + 4 + k*bar + 10, f'{c["F_kN"]:.0f}', "s"))
        if i:
            out.append(_hline(12, 1140, y))
    y = top + row_h*len(bases) + 48
    x = 15
    for m in models:
        out.append(_rect(x, y - 11, 14, 14, MODEL_COLOURS[m], m))
        out.append(_text(x + 20, y, m))
        x += 50 + 7.5*len(m)
    condition = "Ballast" if cells[0]["ballast"] else "Laden"
    out.append(_text(x + 10, y, f"{condition} ship, {cells[0]['A_m2']:g} m2, beam wind.", "s"))
    return _close(out)


# ------------------------------------------------------------------ 7. what dominates


def spread_tornado(wind, current, kinds):
    """Each step's max/min force ratio, on a log scale, for wind and for current on the ship."""
    rows = [("Wind", r) for r in wind] + [("Current", r) for r in current]
    top, row_h = 84, 34
    out = _open("spread", 1160, top + row_h*len(rows) + 110, "What moves the force on the generic ship: max/min ratio of each step")
    x0, x1 = 470, 940
    x = _scale(0, math.log(4), x0, x1)
    for v in (1, 1.25, 1.5, 2, 3, 4):
        out.append(_vline(x(math.log(v)), top - 8, top + row_h*len(rows) + 30))
        out.append(_text(x(math.log(v)), top + row_h*len(rows) + 46, f"x{v:g}", "s", "middle"))
    last = None
    y = top
    for load, r in rows:
        if load != last:
            if last:
                y += 30
                out.append(_hline(12, 1140, y - 26))
            out.append(_text(15, y - 8, load, "b"))
            last = load
        colour = STEP_KIND[kinds[r["step"]]]
        out.append(_text(15, y + 18, r["step"]))
        out.append(_rect(x0, y + 5, x(math.log(r["ratio"])) - x0, 18, colour, f'{load}, {r["step"]}: x{r["ratio"]:.3f} ({r["between"]})'))
        out.append(_text(x(math.log(r["ratio"])) + 8, y + 19, f'x{r["ratio"]:.2f}', "b"))
        y += row_h
    out.append(_text(15, y + 50, "Log scale: equal lengths are equal factors. Colour gives the kind of step as in Figure 1. "
                     "Area is a project input (loading condition), not a code choice.", "s"))
    return _close(out)
