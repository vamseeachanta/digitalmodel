"""Level three-leg jack-up planning arithmetic only.

No site-specific assessment or move procedure. See the method and open
references in docs/domains/marine_ops/jackup-rig-move.md. All elevations
are positive up from chart datum (CD). Tip penetrations are positive down
from the local mudline. Plan coordinates use a common right-handed frame.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass
from typing import Literal

from digitalmodel.common import validate
from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit
from digitalmodel.geotechnical.spudcan import LayeredProfile, Spudcan, penetration_curve
from digitalmodel.marine_ops.jackup_screening import three_leg_equilibrium
from digitalmodel.marine_ops.preload_tide import Tide, TideWindow, preload_window


@dataclass(frozen=True)
class Weight:
    """Effective downward force at its horizontal centre of gravity."""

    force_kn: float
    x_m: float
    y_m: float


@dataclass(frozen=True)
class Rack:
    """Three (x m, y m, reading mm) tuples with a common horizontal datum."""

    chords: Sequence[tuple[float, float, float]]
    guide_height_m: float
    manual_limit_mm: float | None


@dataclass(frozen=True)
class RackCheck:
    difference_mm: float
    inclination_deg: float
    guide_offset_mm: float
    manual_limit_mm: float | None
    margin_mm: float | None


def rack_phase(rack: Rack) -> RackCheck:
    """Fit the chord elevation plane. Its normal gives apparent leg tilt.

    Accepted inputs: a positive finite guide height, three noncollinear
    (x, y, reading) triples of finite reals, and a positive finite manual
    limit or None. Python and NumPy real scalars are converted to float.
    """
    guide = validate.positive("guide height", rack.guide_height_m)
    if len(rack.chords) != 3 or any(len(chord) != 3 for chord in rack.chords):
        raise ValueError("three chord readings required")
    (x, y, z), (x1, y1, z1), (x2, y2, z2) = [
        [validate.finite("chord coordinate or reading", value) for value in chord]
        for chord in rack.chords
    ]
    a, b, c, d = x1 - x, y1 - y, x2 - x, y2 - y
    det = a * d - b * c
    if abs(det) <= 1e-12 * max(abs(a), abs(b), abs(c), abs(d)) ** 2:
        raise ValueError("chords must be noncollinear and well separated")
    gx = ((z1 - z) * d - (z2 - z) * b) / det
    gy = ((z2 - z) * a - (z1 - z) * c) / det
    slope_mm_m = math.hypot(gx, gy)
    validate.non_negative("rack gradient", slope_mm_m)
    difference = max(z, z1, z2) - min(z, z1, z2)
    limit = margin = None
    if rack.manual_limit_mm is not None:
        limit = validate.positive("manual RPD limit", rack.manual_limit_mm)
        # A spread equal to the limit up to rounding is at the limit, not over it.
        exact = within_limit(difference, limit) and within_limit(limit, difference)
        margin = 0.0 if exact else limit - difference
    return RackCheck(
        difference,
        math.degrees(math.atan(slope_mm_m / 1000)),
        guide * slope_mm_m,
        limit,
        margin,
    )


@dataclass(frozen=True)
class Leg:
    """A mark increases with deployment. Flush means bearing plane at keel."""

    name: str
    xy_m: tuple[float, float]
    depth_cd_m: float
    contact_tide_cd_m: float | None
    current_mark_m: float
    mark_at_bearing_flush_m: float
    tip_to_bearing_m: float
    draft_tip_m: float
    zero_gap_tip_m: float
    final_tip_m: float | Literal["retain_preload"]
    diameter_m: float
    profile: LayeredProfile
    rack: Rack
    lowering_history: Sequence[tuple[float, float, float]] | None = None


@dataclass(frozen=True)
class Stage:
    hull_cd_m: float
    tide_cd_m: float
    gap_m: float
    penetration_m: float | None
    below_hull_to_tip_m: float | None
    mark_m: float | None


def hull_elevation_cd_m(reference_cd_m: float, height_above_keel_m: float) -> float:
    """Convert a waterline (draft) or a deck (hull depth) to keel elevation.

    Accepted inputs: a finite real reference and a finite nonnegative height.
    """
    reference = validate.finite("reference elevation", reference_cd_m)
    return reference - validate.non_negative("height above keel", height_above_keel_m)


def _stage(leg: Leg, tide: float, hull: float, tip: float | None) -> Stage:
    validate.finite("tide", tide)
    validate.finite("hull", hull)
    length = mark = None
    if tip is not None:
        validate.non_negative("tip penetration", tip)
        length = hull + leg.depth_cd_m + tip
        validate.positive("length below hull", length)
        mark = leg.mark_at_bearing_flush_m + length - leg.tip_to_bearing_m
    return Stage(hull, tide, hull - tide, tip, length, mark)


def _contact(leg: Leg, draft_m: float) -> tuple[float | None, Stage]:
    """First crossing of bottom clearance on a piecewise-linear lowering trace."""

    def at(tide):
        return _stage(leg, tide, hull_elevation_cd_m(tide, draft_m), 0)

    if leg.lowering_history is None:
        if leg.contact_tide_cd_m is None:
            raise ValueError("contact tide or lowering history required")
        return None, at(leg.contact_tide_cd_m)
    if leg.contact_tide_cd_m is not None:
        raise ValueError("supply only one of contact tide and lowering history")

    previous = -math.inf
    for t, tide, mark in leg.lowering_history:
        if validate.finite("history hour", t) <= previous:
            raise ValueError("history hours must be strictly increasing")
        validate.finite("history tide", tide)
        validate.finite("history mark", mark)
        previous = t
    last = None
    for t, tide, mark in leg.lowering_history:
        stage = at(tide)
        assert stage.mark_m is not None
        clearance = stage.mark_m - mark
        # Judge touchdown to rounding of the terms that form the contact mark.
        scale = max(
            abs(tide), abs(draft_m), abs(leg.depth_cd_m),
            abs(leg.mark_at_bearing_flush_m), abs(leg.tip_to_bearing_m), abs(mark),
        )
        if abs(clearance) <= LIMIT_REL_TOL * scale:
            return t, stage
        if clearance < 0:
            if last is None:
                break
            t0, tide0, above = last
            fraction = above / (above - clearance)
            return t0 + fraction * (t - t0), at(tide0 + fraction * (tide - tide0))
        last = t, tide, clearance
    raise ValueError("first contact not established within lowering history")


@dataclass(frozen=True)
class LegRow:
    name: str
    contact_hour: float | None
    lowering_to_contact_m: float
    stages: dict[str, Stage]
    still_water_kn: float
    preload_kn: float
    still_water_margin_kn: float
    punch_through: bool | None
    support_gap: str | None
    rack: RackCheck


@dataclass(frozen=True)
class MoveSheet:
    legs: tuple[LegRow, ...]
    tide: TideWindow
    gap_limits_m: tuple[float, float]
    still_water_contact: bool
    preload_contact: bool


def _reactions(legs: Sequence[Leg], weights: Sequence[Weight]):
    for weight in weights:
        if not isinstance(weight, Weight):
            raise TypeError(f"expected a Weight, got {type(weight).__name__}")
    checked = [
        (
            validate.positive("weight", w.force_kn),
            validate.finite("CG x", w.x_m),
            validate.finite("CG y", w.y_m),
        )
        for w in weights
    ]
    return three_leg_equilibrium(
        sum(f for f, _, _ in checked),
        [leg.xy_m for leg in legs],
        -sum(f * y for f, _, y in checked),
        sum(f * x for f, x, _ in checked),
    )


def jackup_rig_move(
    *,
    legs: Sequence[Leg],
    operating: Weight,
    ballast: Sequence[Weight],
    draft_m: float,
    draft_tide_cd_m: float,
    zero_gap_tide_cd_m: float,
    preload_hull_cd_m: float,
    tide: Tide,
    min_gap_m: float,
    max_gap_m: float,
    final_tide_cd_m: float,
    final_gap_m: float,
) -> MoveSheet:
    """Join the five levels, fixed-hull tide windows, rack checks and reactions.

    The operating load excludes preload ballast. Both weight states are fully
    elevated. A noncompressive preload invalidates the entire support solution.
    The layered curve evaluates from full bearing engagement to the investigated
    tip limit. Its returned depth already includes the tip offset.

    Accepted inputs: ``ballast`` is a list or tuple of ``Weight`` (empty for
    no added ballast); each weight has a finite positive force and finite
    plan coordinates. ``draft_m`` and leg chart depth are finite and positive;
    ``final_gap_m``, tip offsets and the draft and zero-gap penetrations are
    finite and nonnegative; ``final_tide_cd_m`` and leg marks are finite reals.
    Booleans, NaN, None, complex, timedelta and text are refused.

    When an earlier supplied penetration lies below the first static support,
    the preload depth stays open and the capacity-drop flag is re-evaluated on
    the curve remaining below that earlier penetration (open at the profile base).
    """
    if (
        len(legs) != 3
        or any(not isinstance(leg.name, str) or not leg.name.strip() for leg in legs)
        or len({leg.name.strip() for leg in legs}) != 3
    ):
        raise ValueError("three distinct leg names required")
    if not isinstance(operating, Weight):
        raise TypeError("operating must be a Weight")
    if not isinstance(ballast, (list, tuple)):
        raise TypeError("ballast must be a list of Weight; use an empty list for none")
    validate.positive("draft", draft_m)
    validate.non_negative("final gap", final_gap_m)
    validate.finite("final tide", final_tide_cd_m)
    draft_hull = hull_elevation_cd_m(draft_tide_cd_m, draft_m)
    window = preload_window(tide, preload_hull_cd_m, min_gap_m, max_gap_m)
    still, still_contact = _reactions(legs, [operating])
    loaded, preload_contact = _reactions(legs, [operating, *ballast])
    # Reactions carry solver rounding of the total load; a leg that ballast
    # leaves unchanged has a zero margin, not a small negative one.
    residue = LIMIT_REL_TOL * max(abs(r) for r in (*still, *loaded))
    rows = []
    for leg, sw, load in zip(legs, still, loaded, strict=True):
        validate.positive("depth below CD", leg.depth_cd_m)
        validate.finite("current mark", leg.current_mark_m)
        validate.finite("flush mark", leg.mark_at_bearing_flush_m)
        validate.non_negative("tip offset", leg.tip_to_bearing_m)
        validate.non_negative("draft penetration", leg.draft_tip_m)
        validate.non_negative("zero gap penetration", leg.zero_gap_tip_m)
        contact_hour, contact = _contact(leg, draft_m)
        assert contact.mark_m is not None
        if not leg.profile.layers:
            raise ValueError("soil profile required")
        can = Spudcan(leg.diameter_m, leg.tip_to_bearing_m)
        curve = penetration_curve(
            leg.profile,
            can,
            [leg.tip_to_bearing_m, leg.profile.layers[-1].bottom_m],
            preload_kn=load if preload_contact else None,
        )
        tip = curve.preload_support_depth_m
        punch = curve.punch_through_flag
        gap = None
        if not preload_contact:
            gap = "loss of three-leg contact"
        elif tip is None:
            gap = "no static support within investigated tip depths"
        else:
            # A shallow first crossing cannot explain a deeper observed tip.
            # Allow only the depth tolerance of the layered root solver.
            prior = max(leg.draft_tip_m, leg.zero_gap_tip_m)
            if tip < prior and not math.isclose(tip, prior, rel_tol=1e-12, abs_tol=1e-12):
                tip = None
                gap = "first support is shallower than a supplied earlier penetration"
                # The can already sits below the first crossing. Re-read the
                # hazard on the curve that remains below the earlier tip.
                bottom = leg.profile.layers[-1].bottom_m
                punch = None
                if prior < bottom:
                    punch = penetration_curve(
                        leg.profile, can, [prior, bottom], preload_kn=load
                    ).punch_through_flag
        final = tip if leg.final_tip_m == "retain_preload" else leg.final_tip_m
        stages = {
            "contact": contact,
            "draft": _stage(leg, draft_tide_cd_m, draft_hull, leg.draft_tip_m),
            "zero gap": _stage(leg, zero_gap_tide_cd_m, zero_gap_tide_cd_m, leg.zero_gap_tip_m),
            "preload": _stage(leg, window.start_tide_cd_m, preload_hull_cd_m, tip),
            "final": _stage(leg, final_tide_cd_m, final_tide_cd_m + final_gap_m, final),
        }
        rows.append(
            LegRow(
                leg.name,
                contact_hour,
                contact.mark_m - leg.current_mark_m,
                stages,
                sw,
                load,
                0.0 if abs(load - sw) <= residue else load - sw,
                punch,
                gap,
                rack_phase(leg.rack),
            )
        )
    return MoveSheet(tuple(rows), window, (min_gap_m, max_gap_m), still_contact, preload_contact)
