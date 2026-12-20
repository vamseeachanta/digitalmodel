"""Large-angle righting arm of a heeled section, and a topside-angle study (#4704).

The section is the parametric midship section below the waterline
(``hull_library.parametric_form.midship_section``) continued above it to the
deck at a topside angle: positive is flare (the side leans outward going up),
negative is tumblehome. The deck is flat; camber is not modelled.

The righting arm is found by direct integration of the heeled section of a
prismatic body (constant section over the length): at each heel the
waterline is moved until the immersed area equals the upright immersed area,
so displacement is constant, and ``GZ = y_B - KG sin(phi)`` in the earth
frame. Trim is not free; a ship whose ends differ from its midship section
has a different curve. This is a screening model for comparing topside
angles at equal displacement, draft and KG, not a hydrostatics calculation
of a real hull.

Checks in ``tests/naval_architecture/test_topside_gz.py``:

- box barge against the wall-sided formula
  ``GZ = sin(phi) (GM + BM tan^2(phi) / 2)`` up to deck-edge immersion;
- box barge heeled 90 degrees, worked by hand;
- circular section, whose centre of buoyancy stays below the centre, so
  ``GZ = (z_centre - KG) sin(phi)`` at every angle.

Criteria values come from ``damage_stability.check_imo_intact_stability``
(IMO IS Code 2008, Res. MSC.267(85), Part A 2.2). This module has no
downflooding angle for a generic section, so a criterion the curve meets is
reported as not evaluated, never as a pass.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from math import cos, isfinite, radians, sin, tan

import numpy as np
from scipy.optimize import brentq

RHO_SEAWATER_T_M3 = 1.025


def _area_centroid(points: np.ndarray) -> tuple[float, float, float]:
    """Signed area and centroid of a closed polygon (shoelace formula)."""
    y, z = points[:, 0], points[:, 1]
    y1, z1 = np.roll(y, -1), np.roll(z, -1)
    cross = y * z1 - y1 * z
    area = cross.sum() / 2
    if area == 0:
        return 0.0, 0.0, 0.0
    cy = ((y + y1) * cross).sum() / (6 * area)
    cz = ((z + z1) * cross).sum() / (6 * area)
    return float(area), float(cy), float(cz)


def _clip_below(points: np.ndarray, level: float) -> np.ndarray:
    """Part of a polygon with z <= level (one Sutherland-Hodgman pass).

    For one clipping line the output of a non-convex polygon may contain
    zero-width bridges, which add no area or moment.
    """
    out = []
    count = len(points)
    for i in range(count):
        p, q = points[i], points[(i + 1) % count]
        p_in, q_in = p[1] <= level, q[1] <= level
        if p_in:
            out.append(p)
        if p_in != q_in:
            t = (level - p[1]) / (q[1] - p[1])
            out.append(p + t * (q - p))
    return np.asarray(out) if out else np.empty((0, 2))


def _heel(points: np.ndarray, phi: float) -> np.ndarray:
    """Earth-frame coordinates for a heel ``phi`` (rad) to starboard (+y down)."""
    c, s = cos(phi), sin(phi)
    y, z = points[:, 0], points[:, 1]
    return np.column_stack((y * c + z * s, -y * s + z * c))


@dataclass(frozen=True)
class HeeledState:
    heel_deg: float
    gz_m: float
    waterline_m: float
    """Earth-frame waterline height above the heeled keel origin."""


@dataclass
class SectionStability:
    """Upright properties and heeled righting arms of one closed section."""

    section: np.ndarray
    draft_m: float
    kg_m: float
    immersed_area_m2: float = field(init=False)
    kb_m: float = field(init=False)
    bm_m: float = field(init=False)
    gm_m: float = field(init=False)

    def __post_init__(self):
        points = np.asarray(self.section, dtype=float)
        if points.ndim != 2 or points.shape[1] != 2 or len(points) < 3:
            raise ValueError("section must be an (n, 2) polygon of (y, z) points")
        if not np.isfinite(points).all():
            raise ValueError("section points must be finite")
        area, _, _ = _area_centroid(points)
        if area < 0:
            points = points[::-1]
        elif area == 0:
            raise ValueError("section polygon has zero area")
        if not (isfinite(self.draft_m) and isfinite(self.kg_m)):
            raise ValueError("draft_m and kg_m must be finite")
        z = points[:, 1]
        if not z.min() < self.draft_m < z.max():
            raise ValueError("draft_m must lie between the keel and the deck")
        self.section = points
        immersed = _clip_below(points, self.draft_m)
        self.immersed_area_m2, _, self.kb_m = _area_centroid(immersed)
        beam = self._waterline_breadth(self.draft_m)
        # Second moment of the waterline about the centreline, per metre.
        self.bm_m = beam**3 / 12 / self.immersed_area_m2
        self.gm_m = self.kb_m + self.bm_m - self.kg_m

    def _waterline_breadth(self, level: float) -> float:
        points = self.section
        crossings = []
        for i in range(len(points)):
            p, q = points[i], points[(i + 1) % len(points)]
            if (p[1] < level) != (q[1] < level):
                crossings.append(p[0] + (level - p[1]) / (q[1] - p[1]) * (q[0] - p[0]))
        if len(crossings) != 2:
            raise ValueError("waterline must cut the section side twice")
        return abs(crossings[1] - crossings[0])

    def waterline(self, heel_deg: float) -> float:
        """Earth-frame waterline level that keeps the upright immersed area."""
        heeled = _heel(self.section, radians(heel_deg))
        lo, hi = heeled[:, 1].min(), heeled[:, 1].max()
        target = self.immersed_area_m2

        def residual(level):
            return _area_centroid(_clip_below(heeled, level))[0] - target

        if residual(hi) < 0:
            raise ValueError("section cannot float at this displacement")
        return float(brentq(residual, lo, hi, xtol=1e-12, rtol=1e-14))

    def state(self, heel_deg: float) -> HeeledState:
        phi = radians(heel_deg)
        heeled = _heel(self.section, phi)
        level = self.waterline(heel_deg)
        _, y_b, _ = _area_centroid(_clip_below(heeled, level))
        return HeeledState(heel_deg, y_b - self.kg_m * sin(phi), level)

    def gz_curve(self, angles_deg) -> list[float]:
        return [self.state(float(a)).gz_m for a in angles_deg]

    def immersion_angle(self, point, angles_deg) -> float | None:
        """First heel (deg) at which a body point reaches the waterline."""
        point = np.asarray([point], dtype=float)

        def freeboard(heel):
            return float(_heel(point, radians(heel))[0, 1]) - self.waterline(heel)

        angles = [float(a) for a in angles_deg]
        previous = angles[0]
        if freeboard(previous) <= 0:
            return previous
        for angle in angles[1:]:
            if freeboard(angle) <= 0:
                return float(brentq(freeboard, previous, angle, xtol=1e-9))
            previous = angle
        return None


def box_section(beam_m: float, depth_m: float) -> np.ndarray:
    for name, value in (("beam_m", beam_m), ("depth_m", depth_m)):
        if not (isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    half = beam_m / 2
    return np.array([[-half, 0.0], [half, 0.0], [half, depth_m], [-half, depth_m]])


def circle_section(radius_m: float, n: int = 3600) -> np.ndarray:
    """Circle of the given radius with its lowest point at z = 0."""
    if not (isfinite(radius_m) and radius_m > 0.0):
        raise ValueError(f"radius_m must be finite and > 0, got {radius_m}")
    t = np.linspace(-np.pi / 2, 3 * np.pi / 2, n, endpoint=False)
    return np.column_stack((radius_m * np.cos(t), radius_m * (1 + np.sin(t))))


def topside_section(params, topside_deg: float, n_below: int = 61) -> np.ndarray:
    """Parametric midship section continued to the deck at ``topside_deg``.

    Args:
        params: ``MonohullFormParameters``; its draft, depth and beam are used.
        topside_deg: Side angle above the waterline knuckle, from vertical;
            positive flare, negative tumblehome.
        n_below: Points on each side between keel and waterline.
    """
    from digitalmodel.hydrodynamics.hull_library.parametric_form import (
        midship_section,
    )

    if not isfinite(topside_deg) or not -45 < topside_deg < 45:
        raise ValueError("topside_deg must be finite and within (-45, 45) degrees")
    draft, depth = params.draft, params.depth
    if depth <= draft:
        raise ValueError("depth must exceed draft to have a topside")
    deck_half = params.beam / 2 + tan(radians(topside_deg)) * (depth - draft)
    if deck_half <= 0:
        raise ValueError(
            "tumblehome closes the deck: deck half-breadth is not positive"
        )
    z = np.linspace(0, draft, n_below)
    y = midship_section(params, z)
    starboard = [(0.0, 0.0)] + list(zip(y.tolist(), z.tolist())) + [(deck_half, depth)]
    port = [(-yy, zz) for yy, zz in reversed(starboard)]
    points = np.array(starboard + [(0.0, depth)] + port[:-1], dtype=float)
    keep = np.r_[True, np.any(np.abs(np.diff(points, axis=0)) > 1e-12, axis=1)]
    return points[keep]


def topside_kg_shift(
    params,
    topside_deg: float,
    kg_m: float,
    *,
    side_mass_t_per_m2: float,
    deck_mass_t_per_m2: float,
) -> float:
    """KG after the topside steel change at equal displacement, per metre run.

    The side shell above the waterline has a slant height
    ``(D - T) / cos(theta)`` per side, centred at ``(T + D) / 2``, and the
    deck breadth is ``B + 2 (D - T) tan(theta)`` at height ``D``. Their change
    from the vertical-sided section is added at those heights and the same
    mass removed at G, so displacement is unchanged. The plate masses per
    unit area are study inputs, not derived here.
    """
    for name, value in (
        ("side_mass_t_per_m2", side_mass_t_per_m2),
        ("deck_mass_t_per_m2", deck_mass_t_per_m2),
    ):
        if not isfinite(value) or value < 0:
            raise ValueError(f"{name} must be finite and non-negative")
    draft, depth = params.draft, params.depth
    theta = radians(topside_deg)
    side = 2 * (depth - draft) * (1 / cos(theta) - 1)
    deck = 2 * (depth - draft) * tan(theta)
    displacement = (
        RHO_SEAWATER_T_M3
        * SectionStability(topside_section(params, 0.0), draft, kg_m).immersed_area_m2
    )
    moment = side_mass_t_per_m2 * side * (
        (draft + depth) / 2 - kg_m
    ) + deck_mass_t_per_m2 * deck * (depth - kg_m)
    return kg_m + moment / displacement


def topside_case(params, topside_deg: float, kg_m: float, angles_deg) -> dict:
    """GZ curve, upright properties and IS Code Part A 2.2 values for one angle."""
    from digitalmodel.naval_architecture.damage_stability import (
        check_imo_intact_stability,
    )

    section = topside_section(params, topside_deg)
    stability = SectionStability(section, params.draft, kg_m)
    angles = [float(a) for a in angles_deg]
    gz = stability.gz_curve(angles)
    deck_half = params.beam / 2 + tan(radians(topside_deg)) * (
        params.depth - params.draft
    )
    criteria = check_imo_intact_stability(angles, gz, stability.gm_m)
    return {
        "topside_deg": topside_deg,
        "kg_m": kg_m,
        "gm_m": stability.gm_m,
        "kb_m": stability.kb_m,
        "bm_m": stability.bm_m,
        "immersed_area_m2": stability.immersed_area_m2,
        "deck_breadth_m": 2 * deck_half,
        "deck_edge_immersion_deg": stability.immersion_angle(
            (deck_half, params.depth), angles
        ),
        "angles_deg": angles,
        "gz_m": gz,
        "max_gz_m": max(gz),
        "angle_of_max_gz_deg": angles[int(np.argmax(gz))],
        "imo_part_a_2_2": criteria,
    }


def topside_study(config: dict) -> dict:
    """Sweep topside angles at equal displacement, draft and KG (YAML layout).

    ``config`` keys: ``hull`` (``MonohullFormParameters`` fields), ``kg_m``,
    ``topside_deg`` (list), ``angles_deg`` (``start``, ``stop``, ``step``) and
    optionally ``topside_weight`` (``side_mass_t_per_m2``,
    ``deck_mass_t_per_m2``) for a second set at adjusted KG.
    """
    from digitalmodel.hydrodynamics.hull_library.parametric_form import (
        MonohullFormParameters,
    )

    params = MonohullFormParameters(**config["hull"])
    span = config["angles_deg"]
    angles = np.arange(span["start"], span["stop"] + span["step"] / 2, span["step"])
    kg = float(config["kg_m"])
    fixed = [topside_case(params, float(t), kg, angles) for t in config["topside_deg"]]
    result = {"hull": params.model_dump(), "equal_kg": fixed}
    weight = config.get("topside_weight")
    if weight:
        result["adjusted_kg"] = [
            topside_case(
                params,
                float(t),
                topside_kg_shift(params, float(t), kg, **weight),
                angles,
            )
            for t in config["topside_deg"]
        ]
    return result
