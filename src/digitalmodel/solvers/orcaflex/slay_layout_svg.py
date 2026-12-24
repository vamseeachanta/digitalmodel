"""Licence-free SVG schematic of a declared S-lay layout (#2431).

``render_svg`` draws two panels from a ``SlayLayout`` (``slay_layout_reader``):
plan (x, y) and elevation (x, z), each at one scale for both axes, in metres.
It draws declared inputs only: the hull centre line (stern to bow, the vessel
origin at mid-length), support roller centres, End A, the anchored End B, the
sea surface and the seabed. The suspended pipe configuration is not computed;
the dashed chord from End A to End B is not a pipe path.

Accepted input: a ``SlayLayout`` whose numbers are finite real scalars
(``digitalmodel.common.validate.finite``; NumPy integers and floats included),
``vessel_length`` positive, the seabed below the sea surface, each point a
tuple of three numbers, ``supports`` a tuple of points and ``vessel_name`` a
non-empty printable string. Anything else raises ``TypeError`` or
``ValueError``. Output is UTF-8 text with LF line ends, coordinates to three
decimals and no timestamp, so the same layout always gives the same bytes.
"""

from __future__ import annotations

import math
from xml.sax.saxutils import escape

from digitalmodel.common.validate import finite, positive
from digitalmodel.solvers.orcaflex.pipeline_schematic import BC_COLORS, BoundaryConditionType
from digitalmodel.solvers.orcaflex.slay_layout_reader import Point, SlayLayout

_LEFT, _WIDTH, _PANEL, _TOP, _HEIGHT = 60.0, 900.0, 300.0, 40.0, 220.0
_SUPPORT = BC_COLORS[BoundaryConditionType.VERTICAL_RESTRAINT]
_END_A = BC_COLORS[BoundaryConditionType.FREE_6DOF]
_END_B = BC_COLORS[BoundaryConditionType.FIXED_SEABED]
_NOTE = "declared inputs only; suspended configuration not computed"


def _point(name: str, value: object) -> Point:
    if not isinstance(value, tuple) or len(value) != 3:
        raise ValueError(f"{name} must be a tuple of three coordinates, got {value!r}")
    x, y, z = (finite(f"{name}[{i}]", v) for i, v in enumerate(value))
    return (x, y, z)


def _num(value: float) -> str:
    return f"{round(value, 3) + 0.0:.3f}"  # + 0.0 turns -0.0 into 0.0


def _checked(layout: object) -> dict:
    if not isinstance(layout, SlayLayout):
        raise TypeError(f"layout must be a SlayLayout, got {type(layout).__name__}")
    name = layout.vessel_name
    if not isinstance(name, str) or not name or not name.isprintable():
        raise ValueError(f"vessel_name must be a non-empty printable string, got {name!r}")
    surface = finite("sea_surface_z", layout.sea_surface_z)
    seabed = finite("seabed_z", layout.seabed_z)
    if seabed >= surface:
        raise ValueError(f"seabed_z {seabed} must be below sea_surface_z {surface}")
    if not isinstance(layout.supports, tuple):
        raise ValueError("supports must be a tuple of points")
    heading = math.radians(finite("vessel_heading_deg", layout.vessel_heading_deg))
    half = positive("vessel_length", layout.vessel_length) / 2.0
    vx, vy, vz = _point("vessel_position", layout.vessel_position)
    dx, dy = half * math.cos(heading), half * math.sin(heading)
    return {
        "name": name, "surface": surface, "seabed": seabed,
        "hull": ((vx - dx, vy - dy, vz), (vx + dx, vy + dy, vz)),
        "supports": [_point(f"supports[{i}]", p) for i, p in enumerate(layout.supports)],
        "end_a": _point("end_a", layout.end_a), "end_b": _point("end_b", layout.end_b),
    }


def _panel(index: int, title: str, axis: str, geo: dict, xs: list, vs: list, v) -> list[str]:
    """One panel; ``v`` picks the vertical coordinate (y or z) of a point."""
    x0, x1, v0, v1 = min(xs), max(xs), min(vs), max(vs)
    scale = min(_WIDTH / max(x1 - x0, 1e-9), _HEIGHT / max(v1 - v0, 1e-9))
    top = index * _PANEL + _TOP + (_HEIGHT - (v1 - v0) * scale) / 2.0
    key = title.split()[0].lower()

    def px(p: Point) -> tuple[str, str]:
        return _num(_LEFT + (p[0] - x0) * scale), _num(top + (v1 - v(p)) * scale)

    def line(ident: str, a: Point, b: Point, style: str) -> str:
        (xa, ya), (xb, yb) = px(a), px(b)
        return f'<line id="{key}-{ident}" x1="{xa}" y1="{ya}" x2="{xb}" y2="{yb}" {style}/>'

    def dot(ident: str, p: Point, colour: str) -> str:
        cx, cy = px(p)
        return f'<circle {ident} cx="{cx}" cy="{cy}" r="3" fill="{colour}"/>'

    base = index * _PANEL
    out = [
        f'<text x="{_num(_LEFT)}" y="{_num(base + 20)}" font-weight="bold">{title}</text>',
        f'<text x="{_num(_LEFT + _WIDTH)}" y="{_num(base + _PANEL - 8)}" text-anchor="end">'
        f"x (m): {_num(x0)} to {_num(x1)}; {axis} (m): {_num(v0)} to {_num(v1)}</text>",
    ]
    if key == "elevation":
        for ident, z, colour in (("sea-surface", geo["surface"], _END_A),
                                 ("seabed", geo["seabed"], _END_B)):
            out.append(line(ident, (x0, 0.0, z), (x1, 0.0, z), f'stroke="{colour}"'))
    out.append(line("hull", *geo["hull"], 'stroke="#333333" stroke-width="3"'))
    out.append(line("chord", geo["end_a"], geo["end_b"],
                    'stroke="#777777" stroke-dasharray="6 4"'))
    out.extend(dot('class="support"', p, _SUPPORT) for p in geo["supports"])
    out.append(dot(f'id="{key}-end-a"', geo["end_a"], _END_A))
    out.append(dot(f'id="{key}-end-b"', geo["end_b"], _END_B))
    return out


def render_svg(layout: SlayLayout) -> str:
    """Return the plan and elevation SVG of ``layout`` (see the module docstring)."""
    geo = _checked(layout)
    points = [*geo["hull"], *geo["supports"], geo["end_a"], geo["end_b"]]
    xs = [p[0] for p in points]
    body = _panel(0, "Plan (x, y)", "y", geo, xs, [p[1] for p in points], lambda p: p[1])
    zs = [p[2] for p in points] + [geo["surface"], geo["seabed"]]
    body += _panel(1, "Elevation (x, z)", "z", geo, xs, zs, lambda p: p[2])
    width, height = _num(_LEFT + _WIDTH + 40.0), _num(2 * _PANEL + 30.0)
    head = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" font-family="sans-serif" font-size="12">',
        f"<title>S-lay declared layout: {escape(geo['name'])}</title>",
        f'<rect width="{width}" height="{height}" fill="#ffffff"/>',
    ]
    foot = [
        f'<text x="{_num(_LEFT)}" y="{_num(2 * _PANEL + 20.0)}">{_NOTE}; markers are support '
        "roller centres; the dashed chord is not a pipe path</text>",
        "</svg>",
    ]
    return "\n".join(head + body + foot) + "\n"
