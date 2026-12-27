"""Generic schematic of where a mooring line leaves a ship: closed chock or roller fairlead.

The drawing is not to scale. It shows the deck fittings a berth mooring line passes
(bitt on deck, closed chock in the bulwark or a roller fairlead at the deck edge), the
point where the line leaves the ship, and how its vertical angle is measured: from
that point, along the line, to the shore fitting (dolphin hook or barge bitt).

    angle = atan(drop / horizontal run)

drop is the height of the leaving point above the shore fitting; the horizontal run is
the plan length of the line from the leaving point to the shore fitting. Where a line
lies on the ship's side before it leaves, the run along the hull is added to the plan
length, because a line on a vertical side keeps one slope.

Typical heights are defaults only, and each one is a named input:
  * bulwark or rail, at least 1.0 m above the deck: International Convention on Load
    Lines 1966, Annex I, Regulation 25(2);
  * closed chock opening centre about 0.7 m above the deck and bitt post about 0.7 m
    high: typical values, not from a standard; take the ship's fittings drawing.

All lengths are in metres and angles in degrees.
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from html import escape

LOAD_LINE_MIN_BULWARK_M = 1.0  # ICLL 1966, Annex I, Reg. 25(2)


@dataclass(frozen=True)
class LeadGeometry:
    """Heights above the water and plan length for one line."""

    freeboard_m: float           # deck at the fitting, above the water
    lead_above_deck_m: float     # chock opening centre or roller top, above the deck
    shore_above_water_m: float   # shore fitting (hook or bitt) above the water
    horizontal_m: float          # plan length from leaving point to shore fitting
    hull_run_m: float = 0.0      # length lying on the ship's side before it leaves

    def __post_init__(self) -> None:
        if self.horizontal_m <= 0 or self.hull_run_m < 0:
            raise ValueError("horizontal_m must be positive and hull_run_m not negative")
        if self.freeboard_m <= 0 or self.lead_above_deck_m < 0:
            raise ValueError("freeboard_m must be positive and lead_above_deck_m not negative")

    @property
    def lead_above_water_m(self) -> float:
        return self.freeboard_m + self.lead_above_deck_m

    @property
    def drop_m(self) -> float:
        return self.lead_above_water_m - self.shore_above_water_m

    @property
    def vertical_angle_deg(self) -> float:
        """Angle below the horizontal, positive when the line runs down to the shore."""
        return math.degrees(math.atan2(self.drop_m, self.horizontal_m + self.hull_run_m))


def vertical_angle_deg(drop_m: float, horizontal_m: float, hull_run_m: float = 0.0) -> float:
    """Vertical line angle from the leaving point: atan(drop / (plan length + hull run))."""
    if horizontal_m + hull_run_m <= 0:
        raise ValueError("the plan length must be positive")
    return math.degrees(math.atan2(drop_m, horizontal_m + hull_run_m))


def _t(x: float, y: float, s: str, size: int = 13, anchor: str = "start", weight: int = 400,
       fill: str = "#222") -> str:
    return (f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" text-anchor="{anchor}" '
            f'font-weight="{weight}" fill="{fill}">{escape(s)}</text>')


def _panel(ox: float, kind: str, g: LeadGeometry, bulwark_m: float, bitt_m: float) -> str:
    """One elevation panel, 470 x 330 px, not to scale. kind: closed_chock or roller_fairlead."""
    ink, hull, line, shore = "#333", "#5b6770", "#1f6fb5", "#8a6d3b"
    wl_y, deck_y = 280.0, 140.0          # water line and deck in panel pixels
    side_x = ox + 150.0                  # ship's side (shell)
    h = []
    h.append(f'<rect x="{ox}" y="{wl_y:.0f}" width="470" height="40" fill="#e8f1fa"/>')
    h.append(f'<line x1="{ox}" y1="{wl_y}" x2="{ox + 470}" y2="{wl_y}" stroke="#7aa7d6" stroke-width="1.5"/>')
    h.append(_t(ox + 6, wl_y + 16, "water level", 12, fill="#3c6d9e"))
    # hull: deck and side
    h.append(f'<path d="M{ox + 10} {deck_y} H{side_x} V{wl_y + 40}" fill="none" stroke="{hull}" stroke-width="4"/>')
    h.append(_t(ox + 14, deck_y - 8, "deck", 12, fill=hull))
    # bitt (double bollard) inboard
    bx = ox + 60
    for dx in (0, 18):
        h.append(f'<rect x="{bx + dx}" y="{deck_y - 34}" width="12" height="34" rx="2" fill="#9aa5ad" stroke="{ink}"/>')
    h.append(_t(bx + 15, deck_y + 18, f"bitt, about {bitt_m:.1f} m high", 11, "middle"))
    if kind == "closed_chock":
        top = deck_y - 52
        h.append(f'<rect x="{side_x - 8}" y="{top}" width="8" height="{deck_y - top}" fill="#c7ced3" stroke="{ink}"/>')
        h.append(_t(side_x + 12, top + 2, f"bulwark {bulwark_m:g} m (ICLL Reg. 25 general minimum {LOAD_LINE_MIN_BULWARK_M:.1f} m)", 11))
        cy = deck_y - 26
        h.append(f'<ellipse cx="{side_x - 4}" cy="{cy}" rx="7" ry="11" fill="#fff" stroke="{ink}" stroke-width="2"/>')
        lead_x, lead_y = side_x, cy
        label = "closed chock (in the bulwark)"
    else:
        cy = deck_y - 22
        h.append(f'<rect x="{side_x - 40}" y="{deck_y - 10}" width="30" height="10" fill="#c7ced3" stroke="{ink}"/>')
        for rx_ in (side_x - 34, side_x - 18):
            h.append(f'<circle cx="{rx_}" cy="{cy}" r="9" fill="#fff" stroke="{ink}" stroke-width="2"/>')
        lead_x, lead_y = side_x - 9, cy - 9
        label = "roller fairlead (deck edge)"
    h.append(_t(ox + 10, 62, label, 13, "start", 600))
    # line: bitt -> lead (horizontal on deck) -> shore fitting
    sx, sy = ox + 420, wl_y - 40
    h.append(f'<path d="M{bx + 30} {deck_y - 26} L{lead_x} {lead_y} L{sx} {sy}" fill="none" stroke="{line}" stroke-width="3"/>')
    h.append(f'<rect x="{sx - 8}" y="{sy}" width="26" height="{wl_y - sy}" fill="#d8c7a6" stroke="{shore}"/>')
    h.append(f'<path d="M{sx - 4} {sy} q-6 -10 4 -12" fill="none" stroke="{shore}" stroke-width="3"/>')
    h.append(_t(sx - 14, sy + 20, "shore fitting", 11, "end", fill="#6b5328"))
    h.append(_t(sx - 14, sy + 34, "(hook or bitt)", 11, "end", fill="#6b5328"))
    # angle construction at the leaving point
    h.append(f'<line x1="{lead_x}" y1="{lead_y}" x2="{sx}" y2="{lead_y}" stroke="{ink}" stroke-dasharray="5 4"/>')
    h.append(f'<line x1="{sx + 22}" y1="{lead_y}" x2="{sx + 22}" y2="{sy}" stroke="{ink}"/>')
    h.append(_t(sx + 16, (lead_y + sy) / 2 + 4, f"drop {g.drop_m:.1f} m", 12, "end"))
    ang = math.atan2(sy - lead_y, sx - lead_x)
    r = 70
    ex, ey = lead_x + r * math.cos(ang), lead_y + r * math.sin(ang)
    h.append(f'<path d="M{lead_x + r} {lead_y} A{r} {r} 0 0 1 {ex:.1f} {ey:.1f}" fill="none" stroke="#b03068" stroke-width="2"/>')
    h.append(_t(lead_x + r + 10, lead_y + 14, f"{g.vertical_angle_deg:.1f}°", 15, weight=700, fill="#b03068"))
    h.append(_t((lead_x + sx) / 2, lead_y - 6, f"plan length {g.horizontal_m + g.hull_run_m:.1f} m", 12, "middle"))
    h.append(f'<circle cx="{lead_x}" cy="{lead_y}" r="4" fill="#b03068"/>')
    h.append(_t(side_x + 8, deck_y + 62, "angle measured at the dot", 11, fill="#b03068"))
    # heights
    h.append(f'<line x1="{ox + 128}" y1="{deck_y}" x2="{ox + 128}" y2="{wl_y}" stroke="{ink}"/>')
    h.append(_t(ox + 124, (deck_y + wl_y) / 2, f"freeboard {g.freeboard_m:.1f} m", 12, "end"))
    h.append(_t(side_x - (14 if kind == "closed_chock" else 44), lead_y - 10, f"{'opening' if kind == 'closed_chock' else 'roller'} {g.lead_above_deck_m:.1f} m above deck", 11, "end"))
    return "".join(h)


def chock_schematic_svg(chock: LeadGeometry | None = None, fairlead: LeadGeometry | None = None,
                        bulwark_m: float = LOAD_LINE_MIN_BULWARK_M, bitt_m: float = 0.7,
                        title: str = "Where the line leaves the ship, and how its angle is measured") -> str:
    """Two elevation panels (closed chock, roller fairlead) as one self-contained SVG string.

    Defaults are a generic example: 8.0 m freeboard, shore fitting 2.0 m above the water,
    18.0 m plan length. Pass the project's own LeadGeometry to label its values.
    """
    chock = chock or LeadGeometry(8.0, 0.7, 2.0, 18.0)
    fairlead = fairlead or LeadGeometry(8.0, 0.4, 2.0, 18.0)
    body = _panel(10, "closed_chock", chock, bulwark_m, bitt_m) + _panel(500, "roller_fairlead", fairlead, bulwark_m, bitt_m)
    return ('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 980 380" role="img" '
            f'aria-label="{escape(title)}" style="width:100%;font-family:Segoe UI,Arial,sans-serif">'
            f'<title>{escape(title)}</title>{_t(490, 22, title, 15, "middle", 600)}{body}'
            + _t(490, 372, "Not to scale. Typical heights; take the ship's fittings drawing for a project.", 11,
                 "middle", fill="#555")
            + "</svg>")


__all__ = ["LeadGeometry", "LOAD_LINE_MIN_BULWARK_M", "chock_schematic_svg", "vertical_angle_deg"]
