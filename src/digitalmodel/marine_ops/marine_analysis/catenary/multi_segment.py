"""Elastic multi-segment catenary between an anchor on the seabed and a fairlead.

A mooring line made up of segments (for example chain, polyester, chain), each
with its own unstretched length, submerged weight per length, axial stiffness
and minimum breaking load. The anchor lies on a flat, frictionless seabed and the
fairlead is above it. Units are SI: m, N, N/m.

Formula. Each suspended segment follows the elastic catenary with the horizontal
force H constant along the line and the vertical force rising by the segment's
weight, V_top = V_bottom + w L (Jonkman, NREL/TP-500-41958 (2007), Eqs. 2-38 and
Irvine, Cable Structures (1981), Sec. 2.2):

    x = H/w [asinh(V_top/H) - asinh(V_bot/H)] + H L / EA
    z = H/w [sqrt(1 + (V_top/H)^2) - sqrt(1 + (V_bot/H)^2)]
        + (V_top^2 - V_bot^2) / (2 w EA)

The segments are joined end to end with H and V continuous. Where the vertical
force walked down from the fairlead reaches zero, the rest of the line lies on
the bed with tension H and stretch H L / EA (Jonkman Eq. 2-38 with C_B = 0, no
friction). The same equations with one segment are those of
:class:`~digitalmodel.marine_ops.marine_analysis.catenary.solver.CatenarySolver`.

Limits: 2D in the vertical plane through anchor and fairlead; static; no
current or wave load on the line; flat seabed at the anchor elevation without
friction; every segment must sink (w > 0); a line that would need the anchor to
pull down (fully suspended with a negative anchor vertical force) is refused.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from functools import lru_cache

import numpy as np
from scipy.optimize import brentq

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import _finite

FORMULA = (
    "elastic catenary per segment with H constant and V rising by w L; "
    "grounded part frictionless at tension H"
)
SOURCE = (
    "Jonkman, NREL/TP-500-41958 (2007), Eqs. 2-38 (C_B = 0); "
    "Irvine, Cable Structures (1981), Sec. 2.2"
)
LIMITS = (
    "quasi-static; 2D per line in its vertical plane; flat frictionless seabed at "
    "the anchor elevation; no current or wave load on the line; segments must sink"
)


@dataclass(frozen=True)
class LineSegment:
    """One uniform segment, listed from the anchor end."""

    name: str
    length: float  # unstretched length [m]
    weight_per_length: float  # submerged weight [N/m]
    ea: float  # axial stiffness [N]
    mbl: float  # minimum breaking load [N]

    def __post_init__(self) -> None:
        for attr in ("length", "weight_per_length", "ea", "mbl"):
            value = getattr(self, attr)
            if _finite(attr, value) <= 0:
                raise ValueError(f"segment {self.name!r}: {attr} must be a positive number, got {value!r}")


@dataclass
class SegmentState:
    name: str
    tension_top: float  # [N], at the fairlead end of the segment
    tension_bottom: float  # [N], at the anchor end of the segment
    grounded_length: float  # unstretched length on the seabed [m]
    safety_factor: float  # MBL / largest tension in the segment


@dataclass
class MultiSegmentResult:
    horizontal_tension: float  # H [N]
    vertical_tension_fairlead: float  # [N]
    fairlead_tension: float  # [N]
    anchor_tension: float  # [N]
    anchor_vertical_force: float  # [N], 0 when line is grounded at the anchor
    grounded_length: float  # unstretched length on the seabed [m]
    segments: list[SegmentState]
    min_safety_factor: float
    governing_segment: str
    slack: bool  # span shorter than the zero-tension span; surplus on the bed
    profile_x: np.ndarray = field(repr=False)  # from the anchor [m]
    profile_z: np.ndarray = field(repr=False)  # above the anchor [m]


def _rise(h: float, v_bot: float, v_top: float, w: float, ea: float) -> float:
    """Vertical displacement of the suspended part of one segment."""
    return h / w * (math.hypot(1.0, v_top / h) - math.hypot(1.0, v_bot / h)) + (
        v_top**2 - v_bot**2
    ) / (2.0 * w * ea)


def _suspended(h: float, v_bot: float, seg: LineSegment, length: float, n: int = 0):
    """Integrate the suspended length using the original segment's material properties."""
    w, ea = seg.weight_per_length, seg.ea
    v_top = v_bot + w * length
    x = h / w * (math.asinh(v_top / h) - math.asinh(v_bot / h)) + h * length / ea
    z = _rise(h, v_bot, v_top, w, ea)
    if not n:
        return x, z
    s = np.linspace(0.0, length, n)
    v = v_bot + w * s
    xs = h / w * (np.arcsinh(v / h) - math.asinh(v_bot / h)) + h * s / ea
    zs = h / w * (np.sqrt(1.0 + (v / h) ** 2) - math.hypot(1.0, v_bot / h)) + (v**2 - v_bot**2) / (
        2.0 * w * ea
    )
    return x, z, xs, zs


def _pieces(segments, v_fairlead):
    """Split the line at touchdown, walking down from the fairlead."""
    v_top = v_fairlead
    pieces = []  # from fairlead down: (seg, v_bot, suspended_len, grounded_len)
    for seg in reversed(segments):
        w = seg.weight_per_length
        if v_top <= 0.0:
            pieces.append((seg, 0.0, 0.0, seg.length))
            continue
        v_bot = v_top - w * seg.length
        if v_bot >= 0.0:
            pieces.append((seg, v_bot, seg.length, 0.0))
            v_top = v_bot
        else:
            suspended = v_top / w
            pieces.append((seg, 0.0, suspended, seg.length - suspended))
            v_top = 0.0
    anchor_v = v_top if pieces and pieces[-1][3] == 0.0 else 0.0
    return pieces, anchor_v


def forward(segments: list[LineSegment], h: float, v_fairlead: float, profile_points: int = 0):
    """Fairlead position relative to the anchor for forces (h, v_fairlead) at the fairlead.

    Returns (x, z, anchor_vertical_force, per-segment states as tuples, profile).
    The line is walked from the fairlead down; once the vertical force is used
    up, the rest lies on the bed.
    """
    if not segments:
        raise ValueError("segments: at least one segment is required")
    if _finite("h", h) <= 0 or _finite("v_fairlead", v_fairlead) < 0:
        raise ValueError("forward requires h > 0 and v_fairlead >= 0")
    pieces, anchor_v = _pieces(segments, v_fairlead)
    # integrate from the anchor up
    x = z = 0.0
    px: list[np.ndarray] = []
    pz: list[np.ndarray] = []
    states = []
    for seg, v_bot, s_len, g_len in reversed(pieces):
        if g_len > 0.0:
            dx = g_len * (1.0 + h / seg.ea)
            if profile_points:
                px.append(np.array([x, x + dx]))
                pz.append(np.array([z, z]))
            x += dx
        if s_len > 0.0:
            if profile_points:
                dx, dz, xs, zs = _suspended(h, v_bot, seg, s_len, profile_points)
                px.append(x + xs)
                pz.append(z + zs)
            else:
                dx, dz = _suspended(h, v_bot, seg, s_len)
            x += dx
            z += dz
        v_top_seg = v_bot + seg.weight_per_length * s_len
        states.append((seg, math.hypot(h, v_top_seg), math.hypot(h, v_bot), g_len))
    profile = (np.concatenate(px), np.concatenate(pz)) if profile_points else None
    return x, z, anchor_v, states, profile


@lru_cache(maxsize=256)
def _vertical_force(segments: tuple[LineSegment, ...], h: float, vertical_span: float,
                    total_w: float, tolerance: float) -> float:
    """Solve the rise constraint, shared by spans with the same line and force.

    The outer solves revisit bracket ends and trial forces across offsets. Only
    the scalar force is cached. Profiles and segment states belong to each call.
    """
    def rise_error(v: float) -> float:
        # Sum from the anchor up in the same order as forward(). The vertical
        # solve needs neither horizontal displacement nor end tensions.
        pieces, _ = _pieces(segments, v)
        z = 0.0
        for seg, v_bot, length, _ in reversed(pieces):
            if length > 0.0:
                w = seg.weight_per_length
                z += _rise(h, v_bot, v_bot + w * length, w, seg.ea)
        return z - vertical_span

    hi = total_w
    while rise_error(hi) < 0.0:
        hi *= 2.0
        if hi > 1e6 * total_w:
            raise ValueError("no vertical force reaches the fairlead height")
    # At zero vertical force the whole line is grounded and the rise is zero.
    return brentq(rise_error, 0.0, hi, xtol=tolerance * total_w, rtol=1e-14, maxiter=500)


def solve_line(
    segments: list[LineSegment],
    horizontal_span: float,
    vertical_span: float,
    tolerance: float = 1e-9,
    profile_points: int = 50,
    allow_slack: bool = False,
) -> MultiSegmentResult:
    """Static shape and tensions of a multi-segment line between fixed ends.

    Args:
        segments: segments from the anchor end to the fairlead end.
        horizontal_span: anchor to fairlead, horizontal [m].
        vertical_span: fairlead height above the anchor (seabed) [m].
        allow_slack: when the span is shorter than that of the line with no
            horizontal tension, return that slack state (H about zero, the
            surplus on the bed, ``slack`` True) instead of refusing.
    """
    if not segments:
        raise ValueError("segments: at least one segment is required")
    if _finite("horizontal_span", horizontal_span) <= 0:
        raise ValueError(f"horizontal_span must be positive, got {horizontal_span!r}")
    if _finite("vertical_span", vertical_span) <= 0:
        raise ValueError(f"vertical_span must be positive, got {vertical_span!r}")
    total_w = sum(s.weight_per_length * s.length for s in segments)
    total_len = sum(s.length for s in segments)
    if math.hypot(horizontal_span, vertical_span) >= total_len * 3.0:
        raise ValueError("line far too short for the span: more than 3x stretch would be needed")

    line = tuple(segments)

    def v_for_rise(h: float) -> float:
        return _vertical_force(line, h, vertical_span, total_w, tolerance)

    def span_error(h: float) -> float:
        return forward(segments, h, v_for_rise(h))[0] - horizontal_span

    h_lo = 1e-9 * total_w
    slack = span_error(h_lo) > 0.0
    if slack and not allow_slack:
        raise ValueError(
            "line is slack: with negligible tension it already spans more than "
            f"{horizontal_span} m; the grounded line would buckle on the bed"
        )
    if slack:
        # Frictionless bed: the surplus lies on the bed and carries no horizontal
        # force; the fairlead holds only the weight of the hanging part.
        h = h_lo
    else:
        h_hi = total_w
        while span_error(h_hi) < 0.0:
            h_hi *= 2.0
            if h_hi > 1e9 * total_w:
                raise ValueError("no horizontal tension reaches the span")
        h = brentq(span_error, h_lo, h_hi, xtol=tolerance * total_w, rtol=1e-14, maxiter=500)
    v_f = v_for_rise(h)
    x, z, anchor_v, raw, profile = forward(segments, h, v_f, profile_points)
    px, pz = profile if profile is not None else (np.array([]), np.array([]))
    if anchor_v < -1e-9 * total_w:
        raise ValueError("anchor would need to pull down: line is fully suspended with uplift reversed")
    states = []
    for seg, t_top, t_bot, g_len in raw:
        states.append(
            SegmentState(
                name=seg.name,
                tension_top=t_top,
                tension_bottom=t_bot,
                grounded_length=g_len,
                safety_factor=seg.mbl / max(t_top, t_bot),
            )
        )
    governing = min(states, key=lambda s: s.safety_factor)
    grounded = sum(s.grounded_length for s in states)
    if slack and profile is not None:
        # The bed path is non-unique. Show one fold with two equal legs
        # taking up the surplus, then a vertical hang at the fairlead.
        turn = (grounded + horizontal_span) / 2
        hanging = pz[pz > 0]
        px = np.r_[0., turn, horizontal_span, np.full(hanging.size, horizontal_span)]
        pz = np.r_[0., 0., 0., hanging]
    return MultiSegmentResult(
        horizontal_tension=h,
        vertical_tension_fairlead=v_f,
        fairlead_tension=math.hypot(h, v_f),
        anchor_tension=math.hypot(h, anchor_v),
        anchor_vertical_force=anchor_v,
        grounded_length=grounded,
        segments=states,
        min_safety_factor=governing.safety_factor,
        governing_segment=governing.name,
        slack=slack,
        profile_x=px,
        profile_z=pz,
    )


def span_for_fairlead_tension(
    segments: list[LineSegment], vertical_span: float, fairlead_tension: float
) -> float:
    """Horizontal anchor-to-fairlead span at which the fairlead tension equals the target."""
    if not segments:
        raise ValueError("segments: at least one segment is required")
    _finite("vertical_span", vertical_span)
    if _finite("fairlead_tension", fairlead_tension) <= 0:
        raise ValueError(f"pretension must be positive, got {fairlead_tension!r}")
    total_len = sum(s.length for s in segments)
    total_w = sum(s.weight_per_length * s.length for s in segments)

    def error(span: float) -> float:
        return solve_line(segments, span, vertical_span, profile_points=0).fairlead_tension - fairlead_tension

    # Span of the slack line (negligible H): just beyond it the tension is the
    # hanging weight of the suspended part.
    h0 = 1e-9 * total_w

    def rise_error(v: float) -> float:
        return forward(segments, h0, v)[1] - vertical_span

    hi_v = total_w
    while rise_error(hi_v) < 0.0:  # a rise beyond the line length needs stretch
        hi_v *= 2.0
        if hi_v > 1e6 * total_w:
            raise ValueError("no vertical force reaches the fairlead height")
    lo_v = brentq(rise_error, 0.0, hi_v)
    lo = forward(segments, h0, lo_v)[0] * (1.0 + 1e-7) + 1e-6
    if error(lo) > 0.0:
        raise ValueError(
            f"pretension {fairlead_tension} N is below the weight of the hanging line"
        )
    hi = lo * 1.01
    while error(hi) < 0.0:
        hi *= 1.05
        if hi > 3.0 * total_len:
            raise ValueError(f"pretension {fairlead_tension} N cannot be reached")
    return brentq(error, lo, hi, xtol=1e-9, rtol=1e-13, maxiter=500)
