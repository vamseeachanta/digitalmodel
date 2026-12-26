"""Horizontal slices and a side elevation of a symmetric station-offset hull."""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
import re
from xml.etree import ElementTree as ET

import numpy as np

from .hull_surface_brep_sampling import station_sections
from .profile_schema import HullProfile


@dataclass
class DeckPlan:
    """Closed (x, y) rings and clipped segments in metres, bay areas in m²."""

    name: str
    elevation: float
    outlines: list[np.ndarray]
    bulkheads: np.ndarray
    bay_areas: np.ndarray


@dataclass
class DeckPlans:
    """Profile (x, z) in baseline metres; each bay lies between adjacent edges."""

    decks: list[DeckPlan]
    profile: np.ndarray
    profile_bulkheads: np.ndarray
    bay_edges: np.ndarray
    frames: np.ndarray


def _ring(x, upper, lower):
    side = np.column_stack((x, upper))
    return np.vstack((side, np.column_stack((x, lower))[::-1], side[:1]))


def _segments(x, lower, upper):
    return np.stack((np.column_stack((x, lower)), np.column_stack((x, upper))), axis=1)


def _slice(name, height, x, keel, half_width, bulkheads, edges):
    # Split at exact keel crossings so a bay never gains area outside the hull.
    crossing = np.flatnonzero(
        (keel[:-1] < height) & (keel[1:] > height)
        | (keel[:-1] > height) & (keel[1:] < height)
    )
    fraction = (height - keel[crossing]) / (keel[crossing + 1] - keel[crossing])
    grid = np.union1d(x, x[crossing] + fraction * np.diff(x)[crossing])
    widths = np.interp(grid, x, half_width)
    mid = (grid[:-1] + grid[1:]) / 2
    inside = np.interp(mid, x, keel) <= height
    changes = np.flatnonzero(np.diff(np.r_[False, inside, False]))
    outlines = []
    for start, stop in changes.reshape(-1, 2):
        span = slice(start, stop + 1)
        outlines.append(_ring(grid[span], widths[span], -widths[span]))

    # Each strip lies in exactly one bay because grid contains every bulkhead.
    strips = np.diff(grid) * (widths[:-1] + widths[1:])
    bay = np.searchsorted(edges, grid[:-1], side="right") - 1
    areas = np.bincount(bay[inside], weights=strips[inside], minlength=len(edges) - 1)
    cuts = bulkheads[np.interp(bulkheads, x, keel) <= height]
    breadth = np.interp(cuts, grid, widths)
    return DeckPlan(name, height, outlines, _segments(cuts, -breadth, breadth), areas)


def build_deck_plans(
    profile: HullProfile, decks, bulkheads, frame_spacing=None
) -> DeckPlans:
    """Slice named horizontal decks at elevations above baseline.

    Distances are metres from AP or baseline. Hull sides interpolate linearly
    between source offsets and stations, retaining endpoint breadths vertically.
    The deck-at-side is level at moulded depth. An optional keel_profile supplies
    (x, z) ordinates; otherwise the keel lies on baseline. The footprint ends at
    the outermost stations. Frame ticks start at multiples of spacing from AP;
    layouts support up to 100,000 ticks (default spacing: one tenth of the span).
    """
    decks = sorted(decks, key=lambda deck: deck[1], reverse=True)
    if not decks:
        raise ValueError("at least one deck is required")
    names, heights = zip(*decks)
    for name in names:
        if (
            not isinstance(name, str)
            or not name.strip()
            or re.search(r"[\x00-\x08\x0b\x0c\x0e-\x1f\ud800-\udfff\ufffe\uffff]", name)
        ):
            raise ValueError("each deck needs a name containing valid XML characters")
    if any(isinstance(v, (bool, np.bool_)) for v in (*heights, *bulkheads, frame_spacing)):
        raise ValueError("deck elevation, bulkheads and frame spacing cannot be boolean")
    heights = np.asarray(heights, dtype=float)
    if not np.isfinite(profile.depth) or not np.all(
        (0 <= heights) & (heights <= profile.depth)
    ):
        raise ValueError(
            f"deck elevation must be between baseline and hull depth ({profile.depth:g} m)"
        )

    stations, widths = station_sections(profile, heights, linear=True)
    if not np.isfinite(stations).all() or np.any(np.diff(stations) <= 0):
        raise ValueError("station x positions must be finite and distinct")
    lo, hi = stations[[0, -1]]
    cuts = np.unique(np.asarray(bulkheads, dtype=float))
    if not np.all((lo <= cuts) & (cuts <= hi)):
        raise ValueError("bulkheads must lie within the sampled hull length")
    edges = np.unique(np.r_[lo, cuts, hi])
    keel_points = np.asarray(sorted(profile.keel_profile or [(lo, 0), (hi, 0)]))
    kx, kz = keel_points.T
    if (
        not np.isfinite(keel_points).all()
        or np.any(np.diff(kx) <= 0)
        or np.any(kz > profile.depth)
    ):
        raise ValueError(
            "keel profile needs finite, distinct x and heights at or below depth"
        )
    x = np.unique(np.r_[stations, edges, kx[(lo < kx) & (kx < hi)]])
    keel = np.interp(x, kx, kz)
    top = np.full_like(x, profile.depth)
    spacing = (hi - lo) / 10 if frame_spacing is None else float(frame_spacing)
    if not np.isfinite(spacing) or spacing <= 0:
        raise ValueError("frame spacing must be positive and finite")
    first = np.ceil(np.nextafter(float(lo) / spacing, -np.inf))
    last = np.floor(np.nextafter(float(hi) / spacing, np.inf))
    if not np.isfinite([first, last]).all() or last - first + 1 > 100_000:
        raise ValueError("frame spacing would produce more than 100,000 ticks")
    frames = np.clip(np.arange(first, last + 1) * spacing, lo, hi)
    plans = [
        _slice(name, h, x, keel, np.interp(x, stations, w), cuts, edges)
        for name, h, w in zip(names, heights, widths.T, strict=True)
    ]
    return DeckPlans(
        plans,
        _ring(x, top, keel),
        _segments(cuts, np.interp(cuts, x, keel), np.full_like(cuts, profile.depth)),
        edges,
        frames,
    )


def export_deck_plans_svg(plans: DeckPlans, path: str | Path) -> Path:
    """Write aligned profile, descending deck plans and frame ruler to one SVG."""
    lo, hi = plans.bay_edges[[0, -1]]
    scale = 800 / (hi - lo)
    root = ET.Element(
        "svg",
        xmlns="http://www.w3.org/2000/svg",
        width="880",
        attrib={"font-family": "sans-serif", "font-size": "14"},
    )

    def px(x):
        return 40 + (x - lo) * scale

    def label(group, x, y, value):
        ET.SubElement(
            group, "text", x=f"{x:g}", y=f"{y:g}", fill="#263747"
        ).text = value

    def line(group, kind, x1, y1, x2, y2):
        ET.SubElement(
            group,
            "line",
            {
                "class": kind,
                "stroke": "#526878",
                "x1": f"{x1:.3f}",
                "x2": f"{x2:.3f}",
                "y1": f"{y1:.3f}",
                "y2": f"{y2:.3f}",
            },
        )

    cursor = 24
    views = [("profile", "Profile", [plans.profile], plans.profile_bulkheads)]
    views.extend(
        ("deck", f"{d.name}  ({d.elevation:g} m)", d.outlines, d.bulkheads)
        for d in plans.decks
    )
    for kind, title, rings, cuts in views:
        group = ET.SubElement(root, "g", {"class": kind})
        label(group, 40, cursor, title)
        ymax = max((r[:, 1].max() for r in rings), default=0)
        ymin = min((r[:, 1].min() for r in rings), default=0)
        origin = cursor + 12 + ymax * scale
        for ring in rings:
            points = " ".join(f"{px(x):.3f},{origin - y * scale:.3f}" for x, y in ring)
            ET.SubElement(
                group, "polygon", points=points, fill="#e9f2f5", stroke="#28485e"
            )
        for (x, a), (_, b) in cuts:
            line(
                group, "bulkhead", px(x), origin - a * scale, px(x), origin - b * scale
            )
        cursor = origin - ymin * scale + 30

    ruler = ET.SubElement(root, "g", {"class": "frames"})
    label(ruler, 40, cursor, "Frame positions from AP (m)")
    y = cursor + 12
    line(ruler, "axis", px(lo), y, px(hi), y)
    last_label = -np.inf
    for x in plans.frames:
        line(ruler, "tick", px(x), y, px(x), y + 6)
        if px(x) - last_label >= 48:
            label(ruler, px(x) - 4, y + 22, f"{x:g}")
            last_label = px(x)
    height = int(np.ceil(y + 38))
    root.set("height", str(height))
    root.set("viewBox", f"0 0 880 {height}")
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    ET.indent(root)
    ET.ElementTree(root).write(path, encoding="utf-8", xml_declaration=True)
    return path
