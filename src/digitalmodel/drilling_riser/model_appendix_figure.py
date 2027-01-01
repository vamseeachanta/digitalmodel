"""Figure C-1 renderer: step profiles against elevation as plain SVG (issue 2153).

Input is the ``figures["C-1"]`` dictionary returned by
``model_data_appendix.build_appendix``. The output is a self-contained SVG
string drawn from lines, rectangles and text only: no ``<pattern>``,
``clip-path``, ``<mask>``, ``<filter>`` or ``<foreignObject>``, so it renders
alike in browser and PDF engines (workspace-hub rule svg-pdf-portability).

Each panel shares the elevation axis (top of line at the top). A component
with a value is drawn as a vertical step at that value between its top and
bottom elevations; adjacent supplied steps are joined by a horizontal riser
at the shared elevation. A NOT_EVALUATED step is not drawn; the panel prints
"not evaluated" across its elevation band. Flagged interfaces from the C.2
screens are dashed lines across every panel, labelled with the flagged
metrics. Screening flags are not code criteria.

Axis scaling is linear from zero (every plotted quantity is non-negative in
``build_appendix``) to the rounded ceiling (1, 2, 2.5, 5 or 10 times a power of
ten) of 1.1 times the largest value. The mapping
from value to pixel is ``x0 + value / vmax * (x1 - x0)``; each panel records
``data-x0``, ``data-x1`` and ``data-vmax`` so the geometry can be checked.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from xml.sax.saxutils import escape, quoteattr

from digitalmodel.drilling_riser.model_data_appendix import PROFILE_FIELDS

PANEL_TITLES = {
    "hydrodynamic_diameter_m": "Hydrodynamic D",
    "ei_n_m2": "EI",
    "dry_mass_kg_m": "Mass/m (dry)",
    "added_mass_kg_m": "Added mass/m",
}
FONT = "Inter, Liberation Sans, Arial, sans-serif"
# Layout constants are drawing sizes in SVG user units, not engineering values.
PANEL_WIDTH, PANEL_GAP, LEFT, TOP, PLOT_HEIGHT = 170.0, 30.0, 70.0, 40.0, 420.0
RIGHT, CAPTION_SPACE = 200.0, 60.0
# Axis headroom: a step at the largest value stays clear of the panel frame.
HEADROOM = 1.1
TICKS = 4


def _finite(value, name):
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite number")
    if not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    return float(value)


def _nice_ceiling(value: float) -> float:
    """Smallest of 1, 2, 2.5, 5 or 10 times a power of ten that is >= value."""
    if value <= 0:
        return 1.0
    power = 10.0 ** math.floor(math.log10(value))
    for factor in (1.0, 2.0, 2.5, 5.0, 10.0):
        if factor * power >= value * (1 - 1e-12):
            return factor * power
    return 10.0 * power  # pragma: no cover - the loop always returns


def _fmt(value: float) -> str:
    return format(value, ".4g")


def _steps(figure: Mapping) -> dict:
    if not isinstance(figure, Mapping) or not isinstance(figure.get("series"), Mapping):
        raise ValueError("figure must be the Figure C-1 mapping from build_appendix")
    series = {}
    for name in PROFILE_FIELDS:
        entry = figure["series"].get(name)
        if not isinstance(entry, Mapping) or not entry.get("steps"):
            raise ValueError(f"series {name} is missing or empty")
        steps = []
        for step in entry["steps"]:
            top = _finite(step["top_elevation_m"], "top_elevation_m")
            bottom = _finite(step["bottom_elevation_m"], "bottom_elevation_m")
            if top <= bottom:
                raise ValueError("top elevation must exceed bottom elevation")
            value = step["value"]
            if value is not None:
                value = _finite(value, name)
                if value < 0:
                    raise ValueError(f"{name} must be non-negative to plot")
            steps.append((str(step["component_id"]), top, bottom, value))
        for upper, lower in zip(steps, steps[1:]):
            if upper[2] != lower[1]:
                raise ValueError("steps must be continuous, ordered top to bottom")
        series[name] = (str(entry.get("units", "")), steps)
    tops = {tuple(s[:3] for s in steps) for _, steps in series.values()}
    if len(tops) != 1:
        raise ValueError("all series must share the same component elevations")
    return series


def render_step_profile_svg(figure: Mapping) -> str:
    """Render Figure C-1 data to an SVG string; deterministic for equal input.

    Raises ValueError for a mapping that is not Figure C-1 data: a missing or
    empty series, a non-finite or negative value, non-continuous elevations,
    or series that disagree on component elevations.
    """
    series = _steps(figure)
    first = next(iter(series.values()))[1]
    e_top, e_bottom = first[0][1], first[-1][2]

    def y_of(elevation):
        return TOP + (e_top - elevation) / (e_top - e_bottom) * PLOT_HEIGHT

    x_end = LEFT + len(series) * PANEL_WIDTH + (len(series) - 1) * PANEL_GAP
    flags = []
    for item in figure.get("flagged_interfaces", []):
        metrics = ", ".join(PANEL_TITLES.get(m, m) for m in item["metrics"])
        flags.append((item["elevation_m"], f"screen flag: {metrics}"))
    # Allow six units per character for the 9-unit flag font and padding on both sides.
    longest = max((len(label) for _, label in flags), default=0)
    width = x_end + max(RIGHT, 12 + 6 * longest)
    height = TOP + PLOT_HEIGHT + CAPTION_SPACE + 30
    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width:g}" '
        f'height="{height:g}" viewBox="0 0 {width:g} {height:g}" '
        f'font-family="{FONT}" font-size="11">',
        f'<rect x="0" y="0" width="{width:g}" height="{height:g}" fill="#ffffff"/>',
    ]
    # Elevation axis (shared): labels at the component boundaries.
    boundaries = [first[0][1]] + [step[2] for step in first]
    for elevation in boundaries:
        y = y_of(elevation)
        out.append(f'<text x="{LEFT - 6:g}" y="{y + 4:.2f}" text-anchor="end" '
                   f'fill="#333333">{_fmt(elevation)}</text>')
    out.append(f'<text x="14" y="{TOP + PLOT_HEIGHT / 2:.2f}" text-anchor="middle" '
               f'transform="rotate(-90 14 {TOP + PLOT_HEIGHT / 2:.2f})" '
               f'fill="#333333">Elevation (m)</text>')
    for index, (name, (units, steps)) in enumerate(series.items()):
        x0 = LEFT + index * (PANEL_WIDTH + PANEL_GAP)
        x1 = x0 + PANEL_WIDTH
        values = [step[3] for step in steps if step[3] is not None]
        vmax = _nice_ceiling(HEADROOM * max(values) if values else 0.0)

        def x_of(value, x0=x0, vmax=vmax):
            return x0 + value / vmax * PANEL_WIDTH

        out.append(f'<g data-series="{name}" data-x0="{x0:g}" data-x1="{x1:g}" '
                   f'data-vmax="{vmax!r}">')
        out.append(f'<rect x="{x0:g}" y="{TOP:g}" width="{PANEL_WIDTH:g}" '
                   f'height="{PLOT_HEIGHT:g}" fill="none" stroke="#999999"/>')
        out.append(f'<text x="{(x0 + x1) / 2:g}" y="{TOP - 22:g}" text-anchor="middle" '
                   f'font-weight="bold">{escape(PANEL_TITLES[name])}</text>')
        out.append(f'<text x="{(x0 + x1) / 2:g}" y="{TOP - 8:g}" text-anchor="middle" '
                   f'fill="#333333">({escape(units)})</text>')
        for k in range(TICKS + 1):
            tick = vmax * k / TICKS
            x = x_of(tick)
            out.append(f'<line x1="{x:.2f}" y1="{TOP + PLOT_HEIGHT:g}" x2="{x:.2f}" '
                       f'y2="{TOP + PLOT_HEIGHT + 4:g}" stroke="#999999"/>')
            out.append(f'<text x="{x:.2f}" y="{TOP + PLOT_HEIGHT + 16:g}" '
                       f'text-anchor="middle" font-size="9" '
                       f'fill="#333333">{_fmt(tick)}</text>')
        previous = None
        for component_id, top, bottom, value in steps:
            if value is None:
                mid = (y_of(top) + y_of(bottom)) / 2
                out.append(f'<text class="not-evaluated" data-component='
                           f'{quoteattr(component_id)} x="{(x0 + x1) / 2:g}" '
                           f'y="{mid + 4:.2f}" text-anchor="middle" '
                           f'fill="#777777">not evaluated</text>')
                previous = None
                continue
            x = x_of(value)
            if previous is not None:
                out.append(f'<line class="riser" x1="{x_of(previous):.2f}" '
                           f'y1="{y_of(top):.2f}" x2="{x:.2f}" y2="{y_of(top):.2f}" '
                           f'stroke="#1f5f8b" stroke-width="2"/>')
            out.append(f'<line class="step" data-component={quoteattr(component_id)} '
                       f'data-value="{value!r}" x1="{x:.2f}" y1="{y_of(top):.2f}" '
                       f'x2="{x:.2f}" y2="{y_of(bottom):.2f}" stroke="#1f5f8b" '
                       f'stroke-width="2"/>')
            previous = value
        out.append("</g>")
    for elevation, label in flags:
        elevation = _finite(elevation, "flagged elevation_m")
        if not e_bottom < elevation < e_top:
            raise ValueError("flagged interface lies outside the line")
        y = y_of(elevation)
        out.append(f'<line class="flag" data-elevation="{elevation!r}" x1="{LEFT:g}" '
                   f'y1="{y:.2f}" x2="{x_end:g}" y2="{y:.2f}" stroke="#b03a2e" '
                   f'stroke-width="1.5" stroke-dasharray="6 4"/>')
        out.append(f'<text x="{x_end + 6:g}" y="{y + 4:.2f}" font-size="9" '
                   f'fill="#b03a2e">{escape(label)}</text>')
    caption = (f"Figure C-1. {figure.get('caption', '')}. Screening flags are "
               "not code criteria.")
    out.append(f'<text x="{LEFT:g}" y="{TOP + PLOT_HEIGHT + 44:g}" font-size="10" '
               f'fill="#333333">{escape(caption)}</text>')
    out.append("</svg>")
    return "\n".join(out) + "\n"
