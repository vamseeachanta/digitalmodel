# ABOUTME: Closed-form loading computer / loadicator for a parametric box hull.
# ABOUTME: Equilibrium, intact + damage stability, and longitudinal strength.
"""Loading computer ("loadicator") — screening tier, license-free.

Given a parametric box / barge hull and a loading condition (a set of weight
items), this module returns:

* **Equilibrium** — mean draft and trim so that buoyancy balances total weight
  and the longitudinal centre of buoyancy lines up under the centre of gravity.
* **Intact stability** — transverse ``GM`` and a wall-sided (Scribanti) ``GZ``
  righting-arm curve, checked against IMO IS Code 2008 criteria.
* **Damage stability** — lost-buoyancy method for one flooded compartment
  (parallel sinkage + the loss of waterplane inertia reduces ``GM``).
* **Longitudinal strength** — the still-water shear-force and bending-moment
  distribution from the weight − buoyancy load curve along the length, reported
  against an allowable.

Everything is closed-form for a rectangular (box) hull, so the capability is
self-contained and testable without an external 3-D mesh. The hydrostatic
relations for a box hull are::

    V (displaced volume)  = W / rho
    T (mean draft)        = V / (L * B)
    KB                    = T / 2
    BM_T (transverse)     = I_T / V = (L * B^3 / 12) / V = B^2 / (12 T)
    BM_L (longitudinal)   = I_L / V = (B * L^3 / 12) / V = L^2 / (12 T)
    KM                    = KB + BM
    GM                    = KM - KG

The GZ curve uses the wall-sided / Scribanti formula up to first deck-edge
immersion or bilge emergence at either end::

    GZ(phi) = (GM + 0.5 * BM_T * tan^2(phi)) * sin(phi)

This module REUSES the SI-unit primitives in
``digitalmodel.naval_architecture.damage_stability`` for the IMO criteria and lost-buoyancy
parallel sinkage. The GZ areas use the analytic wall-sided integral.

Units are SI throughout: lengths in metres, mass / weight in tonnes (t),
forces reported as tonnes-force (t) and bending moments as tonne-metres (t·m)
(plus kN·m), water density in t/m^3 (1.025 for seawater).

References:
- IMO Resolution MSC.267(85) — International Code on Intact Stability, 2008.
- Lewis (ed.), *Principles of Naval Architecture*, Vol. I (Stability and
  Strength), SNAME — hydrostatics, wall-sided GZ, lost-buoyancy method, and the
  still-water shear-force / bending-moment load-curve integration.
- D.R. Derrett & C.B. Barrass, *Ship Stability for Masters and Mates* —
  box-barge worked relations (BM = B^2/12T, lost buoyancy, trim).
"""

from __future__ import annotations

import json
import math
from bisect import bisect_right
from collections import defaultdict
from collections.abc import Mapping
from dataclasses import asdict, dataclass, field, replace
from pathlib import Path
from typing import Any

# REUSE: SI-unit stability primitives already in the naval_architecture package.
from digitalmodel.naval_architecture.damage_stability import (
    check_imo_intact_stability,
    lost_buoyancy_sinkage,
)
from digitalmodel.common import validate as v
from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit

RHO_SEAWATER_T_M3 = 1.025  # t/m^3
RHO_FRESHWATER_T_M3 = 1.000  # t/m^3
G_M_S2 = 9.81  # m/s^2 (for tonnes-force -> kN)


# --------------------------------------------------------------------------- #
# Inputs
# --------------------------------------------------------------------------- #
@dataclass
class BoxHull:
    """A rectangular (box / barge) hull form.

    The longitudinal coordinate ``x`` runs from the aft end (x = 0) to the
    forward end (x = length_m). Midship is at length_m / 2.
    """

    length_m: float
    beam_m: float
    depth_m: float

    def __post_init__(self) -> None:
        """All hull dimensions are positive finite lengths."""
        self.length_m = v.positive("length_m", self.length_m)
        self.beam_m = v.positive("beam_m", self.beam_m)
        self.depth_m = v.positive("depth_m", self.depth_m)


@dataclass
class WeightItem:
    """A single weight in the loading condition.

    ``lcg_m`` is the longitudinal centre of gravity measured from the aft end
    (x = 0). ``vcg_m`` is the vertical centre of gravity above the keel.
    ``length_m`` is the longitudinal extent over which the weight is spread for
    the longitudinal-strength load curve. Omit it for a point load at ``lcg_m``.
    Use the full hull length for uniformly distributed lightship.
    """

    name: str
    weight_t: float
    lcg_m: float
    vcg_m: float
    length_m: float | None = None

    def __post_init__(self) -> None:
        """Require a named nonnegative mass, finite centres and optional positive length."""
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("weight name must be nonblank text")
        self.weight_t = v.non_negative("weight_t", self.weight_t)
        self.lcg_m = v.finite("lcg_m", self.lcg_m)
        self.vcg_m = v.finite("vcg_m", self.vcg_m)
        if self.length_m is not None:
            self.length_m = v.positive("length_m", self.length_m)


@dataclass
class DamageCase:
    """One flooded compartment for the lost-buoyancy method."""

    name: str
    length_m: float  # longitudinal extent of the compartment
    x_center_m: float  # longitudinal centre of the compartment from aft end
    permeability: float = 0.95  # fraction of volume floodable
    breadth_m: float | None = None  # defaults to full beam

    def __post_init__(self) -> None:
        """Require a named, positive-size compartment with a finite centre and fraction."""
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("damage case name must be nonblank text")
        self.length_m = v.positive("length_m", self.length_m)
        self.x_center_m = v.finite("x_center_m", self.x_center_m)
        self.permeability = v.in_range("permeability", self.permeability, 0, 1)
        if self.breadth_m is not None:
            self.breadth_m = v.positive("breadth_m", self.breadth_m)


# --------------------------------------------------------------------------- #
# Results
# --------------------------------------------------------------------------- #
@dataclass
class Equilibrium:
    displacement_t: float
    volume_m3: float
    draft_m: float
    trim_m: float  # positive = by the bow, negative = by the stern
    trim_direction: str
    lcg_m: float
    lcb_m: float
    kg_m: float
    kb_m: float
    bm_t_m: float  # transverse BM
    bm_l_m: float  # longitudinal BM
    km_m: float
    gm_t_m: float  # transverse metacentric height
    gm_l_m: float  # longitudinal metacentric height
    # Hull section used for the wall-sided GZ validity limit (NA-02). ``None``
    # when an Equilibrium is constructed without them; the limit is then
    # unknown and the intact verdict cannot be "pass".
    beam_m: float | None = None
    depth_m: float | None = None

    def __post_init__(self) -> None:
        """Finite box hydrostatics, with positive displacement, draft and dimensions."""
        for name in ("displacement_t", "volume_m3", "draft_m", "bm_t_m", "bm_l_m"):
            setattr(self, name, v.positive(name, getattr(self, name)))
        for name in ("trim_m", "lcg_m", "lcb_m", "kg_m", "kb_m", "km_m", "gm_t_m", "gm_l_m"):
            setattr(self, name, v.finite(name, getattr(self, name)))
        if self.beam_m is not None:
            self.beam_m = v.positive("beam_m", self.beam_m)
        if self.depth_m is not None:
            self.depth_m = v.positive("depth_m", self.depth_m)
        if not isinstance(self.trim_direction, str) or not self.trim_direction.strip():
            raise ValueError("trim_direction must be nonblank text")


@dataclass
class IntactStability:
    gm_m: float
    angles_deg: list[float]
    gz_m: list[float]
    max_gz_m: float
    angle_max_gz_deg: float
    area_0_30_m_rad: float | None
    area_0_40_m_rad: float | None
    imo_check: dict
    screening_status: str
    # NA-02: heel at which the wall-sided formula stops being valid
    # (min of deck-edge immersion and bilge emergence); None if unknown.
    wall_sided_limit_deg: float | None = None
    notes: list[str] = field(default_factory=list)


@dataclass
class DamageStability:
    case: str
    sinkage_m: float
    damaged_draft_m: float
    intact_gm_m: float
    damaged_gm_m: float
    lost_waterplane_inertia_m4: float
    gm_reduction_m: float
    screening_status: str
    notes: list[str] = field(default_factory=list)


@dataclass
class LongitudinalStrength:
    n_stations: int
    x_m: list[float]
    weight_per_m_t: list[float]
    buoyancy_per_m_t: list[float]
    shear_force_t: list[float]
    bending_moment_t_m: list[float]
    max_shear_t: float
    x_max_shear_m: float
    max_bending_t_m: float
    x_max_bending_m: float
    max_bending_kn_m: float
    allowable_bending_t_m: float | None
    shear_end_residual_t: float  # should be ~0 in equilibrium
    moment_end_residual_t_m: float  # should be ~0 in equilibrium
    screening_status: str


# --------------------------------------------------------------------------- #
# Core calculations
# --------------------------------------------------------------------------- #
#: Largest heel (deg) used by the IMO IS Code 2008 GZ criteria (area 0-40 deg).
IMO_MAX_CRITERION_ANGLE_DEG = 40.0


def _require_items_within_hull(
    hull: BoxHull, items: list[WeightItem]
) -> tuple[BoxHull, list[WeightItem]]:
    """Refuse a weight item whose centre or extent lies outside the hull (NA-03).

    The load curve runs from x = 0 to L only. Weight outside it was dropped or
    compressed onto the hull while its full moment still entered the trim, which
    understated the bending moment.
    """
    if not isinstance(hull, BoxHull) or not isinstance(items, (list, tuple)) or not items:
        raise ValueError("a box hull and a nonempty sequence of weights are required")
    # Records are editable. Re-run the constructors on a snapshot before
    # using the measurements, without modifying the caller's objects.
    hull = replace(hull)
    checked = []
    tol = 1e-9 * hull.length_m
    for it in items:
        if not isinstance(it, WeightItem):
            raise TypeError("items must contain WeightItem records")
        it = replace(it)
        checked.append(it)
        half = 0.0 if it.length_m is None else it.length_m / 2.0
        x0, x1 = it.lcg_m - half, it.lcg_m + half
        if x0 < -tol or x1 > hull.length_m + tol:
            raise ValueError(
                f"weight item {it.name!r}: extent [{x0:g}, {x1:g}] m lies outside "
                f"the hull length [0, {hull.length_m:g}] m"
            )
    return hull, checked


def total_weight_and_centroids(items: list[WeightItem]) -> tuple[float, float, float]:
    """Total weight, longitudinal CG and vertical CG (KG) of the condition."""
    w = sum(it.weight_t for it in items)
    if w <= 0.0:
        raise ValueError("total weight must be positive")
    lcg = sum(it.weight_t * it.lcg_m for it in items) / w
    kg = sum(it.weight_t * it.vcg_m for it in items) / w
    return w, lcg, kg


def solve_equilibrium(
    hull: BoxHull,
    items: list[WeightItem],
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> Equilibrium:
    """Solve floating equilibrium (draft + trim) for a box hull.

    Buoyancy = weight fixes the mean draft; the hull then trims until the
    longitudinal centre of buoyancy lies under the centre of gravity. For a box
    hull the closed forms above apply. Require in-hull weights with positive
    total mass and positive finite water density.
    """
    rho_t_m3 = v.positive("rho_t_m3", rho_t_m3)
    hull, items = _require_items_within_hull(hull, items)
    w, lcg, kg = total_weight_and_centroids(items)
    volume = w / rho_t_m3
    draft = volume / (hull.length_m * hull.beam_m)
    if draft > hull.depth_m:
        raise ValueError(
            f"draft {draft:.3f} m exceeds hull depth {hull.depth_m} m — vessel sinks"
        )

    kb = draft / 2.0
    bm_t = hull.beam_m**2 / (12.0 * draft)
    bm_l = hull.length_m**2 / (12.0 * draft)
    km = kb + bm_t
    gm_t = km - kg
    gm_l = kb + bm_l - kg

    # Trim: LCB at midship for a box on even keel. The trimming lever (LCG-LCB)
    # is resisted by the longitudinal metacentric height. Trim over the length:
    #   tan(theta) = (LCG - LCB) / GM_L ;  trim = L * tan(theta)
    lcb = hull.length_m / 2.0
    trim = hull.length_m * (lcg - lcb) / gm_l
    if draft - abs(trim) / 2 < 0 or draft + abs(trim) / 2 > hull.depth_m:
        raise ValueError("trim places an end draft outside the hull")
    if abs(trim) < 1e-9:
        direction = "even keel"
    elif trim > 0:
        direction = "by the bow"
    else:
        direction = "by the stern"

    return Equilibrium(
        displacement_t=w,
        volume_m3=volume,
        draft_m=draft,
        trim_m=trim,
        trim_direction=direction,
        lcg_m=lcg,
        lcb_m=lcb,
        kg_m=kg,
        kb_m=kb,
        bm_t_m=bm_t,
        bm_l_m=bm_l,
        km_m=km,
        gm_t_m=gm_t,
        gm_l_m=gm_l,
        beam_m=hull.beam_m,
        depth_m=hull.depth_m,
    )


def wall_sided_validity_limit_deg(eq: Equilibrium) -> float | None:
    """Heel (deg) at which the wall-sided GZ formula stops being valid.

    For a box section of beam B, upright draft T and depth D the waterline at
    heel phi reaches the deck edge at ``tan(phi) = 2 (D - T) / B`` and the bilge
    emerges at ``tan(phi) = 2 T / B``; the smaller angle governs. Returns
    ``None`` when the Equilibrium does not carry the beam and depth.
    """
    if eq.beam_m is None or eq.depth_m is None:
        return None
    clearance = min(eq.draft_m, eq.depth_m - eq.draft_m) - abs(eq.trim_m) / 2
    return math.degrees(math.atan(2.0 * clearance / eq.beam_m))


def gz_wall_sided(gm_m: float, bm_t_m: float, heel_deg: float) -> float:
    """Wall-sided (Scribanti) righting arm.

    GZ = (GM + 0.5 * BM_T * tan^2(phi)) * sin(phi)

    Valid until the deck edge immerses or the bilge emerges; adequate for a
    box-hull screening curve. See PNA Vol. I, statical stability at large angles.
    """
    for name, value in (("gm_m", gm_m), ("bm_t_m", bm_t_m), ("heel_deg", heel_deg)):
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")
    if bm_t_m < 0.0:
        raise ValueError(f"bm_t_m must be >= 0 (BM = I / V), got {bm_t_m}")
    phi = math.radians(heel_deg)
    return (gm_m + 0.5 * bm_t_m * math.tan(phi) ** 2) * math.sin(phi)


def intact_stability(
    eq: Equilibrium,
    max_heel_deg: float = 60.0,
    step_deg: float = 5.0,
    downflooding_angle_deg: float | None = None,
    downflooding_not_limiting: str | None = None,
) -> IntactStability:
    """Build the GZ curve and check IMO IS Code 2008 intact criteria.

    Use a box equilibrium, maximum heel in (0, 90) degrees and a positive
    step. Give a positive downflooding angle or a nonblank reason that no
    opening limits the curve. Without either, a pass is withheld (#2597).
    Fixed-angle areas use the full interval regardless of plot length.
    They are unavailable beyond the wall-sided or supplied downflooding
    limit, or when wall-sided validity is unknown. Only the valid portion
    of the requested plot supports the IMO criteria.
    """
    if not isinstance(eq, Equilibrium):
        raise TypeError("eq must be an Equilibrium")
    eq = replace(eq)
    max_heel_deg = v.in_range("max_heel_deg", max_heel_deg, 0, 90,
                              low_inclusive=False, high_inclusive=False)
    step_deg = v.positive("step_deg", step_deg)
    if downflooding_angle_deg is not None:
        downflooding_angle_deg = v.positive("downflooding_angle_deg", downflooding_angle_deg)
    n = math.ceil(max_heel_deg / step_deg)
    angles = [i * step_deg for i in range(n)] + [max_heel_deg]
    gz = [gz_wall_sided(eq.gm_t_m, eq.bm_t_m, a) for a in angles]

    max_gz = max(gz)
    angle_max = angles[gz.index(max_gz)]

    def area_to(angle_deg: float) -> float:
        # Integrate the wall-sided arm in radians, independent of plot spacing.
        c = math.cos(math.radians(angle_deg))
        return eq.gm_t_m * (1 - c) + 0.5 * eq.bm_t_m * (1 / c + c - 2)

    limit = wall_sided_validity_limit_deg(eq)
    area_limit = limit or 0.0
    if downflooding_angle_deg is not None:
        area_limit = min(area_limit, downflooding_angle_deg)
    area_30 = area_to(30) if within_limit(30, area_limit) else None
    area_40 = area_to(40) if within_limit(40, area_limit) else None

    # Evaluate the valid curve independently of the plotting grid. In
    # particular, interpolating at 30 degrees must never use an invalid arm.
    valid_end = min(max_heel_deg, area_limit)
    check_angles = [a for a in (0.0, 30.0, 40.0) if a < valid_end] + [valid_end]
    if valid_end <= 0:
        # No usable heel interval. The checker still supplies the GM row
        # and validates the downflooding inputs. Discard all GZ rows below.
        check_angles = angles
    imo = check_imo_intact_stability(
        check_angles,
        [gz_wall_sided(eq.gm_t_m, eq.bm_t_m, a) for a in check_angles],
        eq.gm_t_m,
        _area_to=area_to,
        downflooding_angle_deg=downflooding_angle_deg,
        downflooding_not_limiting=downflooding_not_limiting,
    )

    notes = [imo["reason"]] if imo["reason"] else []
    if limit is None or not within_limit(IMO_MAX_CRITERION_ANGLE_DEG, limit):
        reason = (
            "wall-sided GZ validity limit is not established"
            if limit is None else
            f"wall-sided GZ is valid only to {limit:.2f} deg (deck-edge immersion / bilge emergence)"
        )
        notes.append(reason)
        # The checker already withholds areas outside the supplied curve.
        # Its last valid arm cannot locate a peak beyond the cut-off.
        rows = imo["criteria"]
        for row in rows[:-1]:
            if valid_end <= 0 or row["name"] == "Angle of max GZ":
                row.update({"value": None, "status": "not_evaluated", "pass": False})
        imo["overall_pass"] = False
        imo["status"] = "fail" if any(r["status"] == "fail" for r in rows) else "not_evaluated"
        imo["reason"] = ". ".join(notes)

    return IntactStability(
        gm_m=eq.gm_t_m,
        angles_deg=angles,
        gz_m=gz,
        max_gz_m=max_gz,
        angle_max_gz_deg=angle_max,
        area_0_30_m_rad=area_30,
        area_0_40_m_rad=area_40,
        imo_check=imo,
        screening_status=imo["status"],
        wall_sided_limit_deg=limit,
        notes=notes,
    )


def damage_stability(
    hull: BoxHull,
    eq: Equilibrium,
    damage: DamageCase,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> DamageStability:
    """Lost-buoyancy assessment for one flooded compartment.

    Apply USNA EN400 (Summer 2020), sections 2.9.5 and 4.7.1. Parallel
    sinkage over the remaining waterplane restores the lost buoyancy.
    At the final waterline, subtract the permeable portion of the
    compartment from both the vertical first moment and the transverse
    waterplane inertia. KB' applies only the change in that moment from
    the intact hull at the same trim, so it shares the intact KB = T / 2
    basis and a sealed compartment returns the intact GM::

        sinkage   = mu * v_compartment / (A_wp - mu*l*b)     (parallel rise)
        KB'       = KB + (M_hull - mu*M_compartment - M_intact) / V
        I_lost    = mu * (l * b^3 / 12)                        (own-centroid)
        GM_damage = KB' + (I_T - I_lost)/V - KG

    Displacement and KG are unchanged. Require a positive-size box, its
    finite intact equilibrium, positive finite water density and an in-hull
    compartment of positive length and breadth with permeability in [0, 1].
    Some effective waterplane must remain. Parallel sinkage preserves the
    intact trim and cannot predict additional trim.
    """
    if not (isinstance(hull, BoxHull) and isinstance(eq, Equilibrium)
            and isinstance(damage, DamageCase)):
        raise TypeError("expected a BoxHull, Equilibrium and DamageCase")
    hull, eq, damage = replace(hull), replace(eq), replace(damage)
    v.positive("rho_t_m3", rho_t_m3)
    breadth = damage.breadth_m if damage.breadth_m is not None else hull.beam_m
    if breadth > hull.beam_m:
        raise ValueError("damaged breadth cannot exceed the hull beam")
    # NA-04: the compartment must lie within the hull length.
    half = damage.length_m / 2.0
    tol = 1e-9 * hull.length_m
    if damage.x_center_m - half < -tol or damage.x_center_m + half > hull.length_m + tol:
        raise ValueError(
            f"damage case {damage.name!r}: compartment extent "
            f"[{damage.x_center_m - half:g}, {damage.x_center_m + half:g}] m lies "
            f"outside the hull length [0, {hull.length_m:g}] m"
        )

    hull_area = hull.length_m * hull.beam_m
    lost_area = damage.permeability * damage.length_m * breadth
    a_wp = hull_area - lost_area
    if a_wp <= 0:
        raise ValueError("flooding leaves no effective waterplane")
    # A linear waterline has its average height at the compartment centre.
    # Positive trim increases immersion toward the bow (x = L).
    local_draft = eq.draft_m + eq.trim_m * (damage.x_center_m / hull.length_m - 0.5)
    comp_volume = damage.length_m * breadth * local_draft
    # REUSE: parallel sinkage from the lost-buoyancy helper.
    sinkage = lost_buoyancy_sinkage(comp_volume, damage.permeability, a_wp)
    damaged_draft = eq.draft_m + sinkage

    # Lost waterplane transverse inertia (compartment's own contribution).
    i_intact = hull.length_m * hull.beam_m**3 / 12.0
    i_lost = damage.permeability * (damage.length_m * breadth**3 / 12.0)
    i_damaged = i_intact - i_lost

    # Integrate depth² / 2 over each plan area at the same fixed trim.
    # A linear depth has mean square = midpoint depth² + end difference² / 12.
    # Apply only the change from the same integral of the intact hull, so
    # KB' stays on the intact KB = T / 2 basis and mu -> 0 returns eq.kb_m.
    local_trim = eq.trim_m * damage.length_m / hull.length_m
    trim_term = eq.trim_m**2 / 12
    hull_moment = hull_area * (damaged_draft**2 + trim_term) / 2
    lost_moment = lost_area * ((local_draft + sinkage)**2 + local_trim**2 / 12) / 2
    intact_moment = hull_area * (eq.draft_m**2 + trim_term) / 2
    kb_damaged = eq.kb_m + (hull_moment - lost_moment - intact_moment) / eq.volume_m3
    bm_damaged = i_damaged / eq.volume_m3
    gm_damaged = kb_damaged + bm_damaged - eq.kg_m
    gm_reduction = eq.gm_t_m - gm_damaged

    notes: list[str] = []
    status = "pass"
    if gm_damaged <= 0.0:
        status = "fail"
        notes.append("damaged GM <= 0 — vessel is unstable after flooding")
    elif not within_limit(0.05, gm_damaged):
        status = "fail"
        notes.append("damaged GM below 0.05 m residual-stability floor")
    for end, offset in (("aft", -eq.trim_m / 2), ("forward", eq.trim_m / 2)):
        draft = damaged_draft + offset
        if not within_limit(draft, hull.depth_m):
            status = "fail"
            notes.append(f"damaged {end} draft {draft:.5f} m exceeds hull depth {hull.depth_m:g} m")
    if not (math.isfinite(gm_damaged) and math.isfinite(damaged_draft)):
        status = "fail"
        notes.append("damaged GM or draft is not finite — damage case not evaluated")
    # Additional trim from an off-centre compartment is unknown.
    if status == "pass" and abs(damage.x_center_m - hull.length_m / 2.0) > tol:
        status = "not_evaluated"
        notes.append(
            "compartment is off midship. Additional trim from end flooding "
            "is not evaluated by the parallel-sinkage method"
        )

    return DamageStability(
        case=damage.name,
        sinkage_m=sinkage,
        damaged_draft_m=damaged_draft,
        intact_gm_m=eq.gm_t_m,
        damaged_gm_m=gm_damaged,
        lost_waterplane_inertia_m4=i_lost,
        gm_reduction_m=gm_reduction,
        screening_status=status,
        notes=notes,
    )


def _cumulative_trapz(y: list[float], x: list[float]) -> list[float]:
    """Cumulative trapezoidal integral, same length as inputs, starting at 0."""
    out = [0.0]
    for i in range(1, len(x)):
        dx = x[i] - x[i - 1]
        out.append(out[-1] + 0.5 * (y[i] + y[i - 1]) * dx)
    return out


def longitudinal_strength(
    hull: BoxHull,
    items: list[WeightItem],
    eq: Equilibrium,
    n_stations: int = 201,
    allowable_bending_t_m: float | None = None,
) -> LongitudinalStrength:
    """Still-water shear-force and bending-moment distribution.

    Each block has constant weight per unit length over its stated extent.
    The buoyancy per unit length is a linear (trapezoidal)
    distribution whose total equals the displacement and whose centroid equals
    the LCG — i.e. the trimmed buoyancy of a box hull. The net load is
    integrated twice::

        q(x)  = b(x) - w(x)          [t/m]   (load curve)
        SF(x) = integral_0^x q dx    [t]     (shear force)
        BM(x) = integral_0^x SF dx   [t·m]   (bending moment)

    In equilibrium total weight = total buoyancy and the first moments match, so
    both SF and BM vanish at the free ends (PNA Vol. I, longitudinal strength).

    Supply a positive-size box and finite in-hull weights of positive total
    mass. Their displacement and longitudinal centroid must agree with the
    supplied equilibrium. Use an integral station count of at least three
    and an optional positive finite bending limit.
    A weight without a length acts at its centre. Only the plot uses the
    station spacing. Peaks include block edges and both sides of point loads.
    """
    if not isinstance(eq, Equilibrium):
        raise TypeError("eq must be an Equilibrium")
    eq = replace(eq)
    count = v.positive("n_stations", n_stations)
    if not count.is_integer() or count < 3:
        raise ValueError("n_stations must be an integer >= 3")
    n_stations = int(count)
    if allowable_bending_t_m is not None:
        allowable_bending_t_m = v.positive("allowable_bending_t_m", allowable_bending_t_m)
    hull, items = _require_items_within_hull(hull, items)
    weight, lcg, _ = total_weight_and_centroids(items)
    if not (
        math.isclose(weight, eq.displacement_t, rel_tol=LIMIT_REL_TOL)
        and math.isclose(lcg, eq.lcg_m, rel_tol=LIMIT_REL_TOL)
    ):
        raise ValueError("solve equilibrium again for the current weight and LCG")

    # Use the same snapshot on both sides of the balance even within roundoff.
    L = hull.length_m
    x = [i * L / (n_stations - 1) for i in range(n_stations - 1)] + [L]
    dx = x[1]
    a = weight / L
    c = 12.0 * weight * (lcg - L / 2.0) / L**3
    b_per_m = [a + c * (xi - L / 2) for xi in x]

    # Record jumps in distributed load and shear. For the weight plot only,
    # split each cell's mass between its ends by the centroid lever arms.
    block_starts = defaultdict(dict)
    block_ends = defaultdict(list)
    point_loads = defaultdict(float)
    w_per_m = [0.0] * n_stations
    for index, item in enumerate(items):
        centre = min(L, max(0.0, item.lcg_m))
        half = (item.length_m or 0.0) / 2
        left, right = max(0.0, centre - half), min(L, centre + half)
        if left == right:  # point load, including a numerically unresolved width
            point_loads[centre] += item.weight_t
            i = max(1, min(bisect_right(x, centre), n_stations - 1))
            fraction = (centre - x[i - 1]) / dx
            w_per_m[i - 1] += item.weight_t * (1 - fraction) / dx
            w_per_m[i] += item.weight_t * fraction / dx
            continue
        # Use the represented width so even a very short block integrates
        # to its full mass. Re-sum active blocks after each edge to prevent
        # cancellation of lighter loads when a dense block ends.
        density = v.non_negative("block density", item.weight_t / (right - left))
        block_starts[left][index] = density
        block_ends[right].append(index)
        for i in range(1, n_stations):
            start, end = max(x[i - 1], left), min(x[i], right)
            if start < end:
                mass = density * (end - start)
                fraction = ((start + end) / 2 - x[i - 1]) / dx
                w_per_m[i - 1] += mass * (1 - fraction) / dx
                w_per_m[i] += mass * fraction / dx
    w_per_m[0] *= 2
    w_per_m[-1] *= 2

    # Between consecutive boundaries the net load is q + c*t, where t is
    # distance from the left boundary. Shear is quadratic and moment cubic.
    edges = sorted({0.0, L, *block_starts, *block_ends, *point_loads})
    shear = moment = max_sf = max_bm = x_max_sf = x_max_bm = 0.0
    sf, bm = [0.0], [0.0]
    active = {}
    for left, right in zip(edges, edges[1:]):
        width = right - left
        shear -= point_loads[left]
        for index in block_ends[left]:
            del active[index]
        active.update(block_starts[left])
        q = b_per_m[0] + c * left - math.fsum(active.values())

        # V(t) = shear + q*t + c*t²/2. Compute both roots without
        # subtracting nearly equal numbers. V itself turns at q + c*t = 0.
        candidates = [0.0, width]
        if c:
            candidates.append(-q / c)
            discriminant = q * q - 2 * c * shear
            if discriminant >= 0:
                numerator = -q - math.copysign(math.sqrt(discriminant), q)
                if numerator:
                    candidates.extend((numerator / c, 2 * shear / numerator))
        elif q:
            candidates.append(-shear / q)

        for t in candidates:
            if 0 <= t <= width:
                force = shear + t * (q + t * c / 2)
                bending = moment + t * (shear + t * (q / 2 + t * c / 6))
                if abs(force) > abs(max_sf):
                    max_sf, x_max_sf = force, left + t
                if abs(bending) > abs(max_bm):
                    max_bm, x_max_bm = bending, left + t

        # Sample the same polynomials without feeding plotting roundoff
        # back into the next interval. Store shear just aft of a point load.
        while len(sf) < n_stations and x[len(sf)] <= right:
            t = x[len(sf)] - left
            sf.append(shear + t * (q + t * c / 2))
            bm.append(moment + t * (shear + t * (q / 2 + t * c / 6)))
        moment += width * (shear + width * (q / 2 + width * c / 6))
        shear += width * (q + width * c / 2)
    sf[-1] -= point_loads[L]

    if allowable_bending_t_m is None:
        status = "not_evaluated"
    elif not math.isfinite(max_bm) or not within_limit(abs(max_bm), allowable_bending_t_m):
        status = "fail"
    else:
        status = "pass"

    return LongitudinalStrength(
        n_stations=n_stations,
        x_m=x,
        weight_per_m_t=w_per_m,
        buoyancy_per_m_t=b_per_m,
        shear_force_t=sf,
        bending_moment_t_m=bm,
        max_shear_t=max_sf,
        x_max_shear_m=x_max_sf,
        max_bending_t_m=max_bm,
        x_max_bending_m=x_max_bm,
        max_bending_kn_m=max_bm * G_M_S2,
        allowable_bending_t_m=allowable_bending_t_m,
        shear_end_residual_t=sf[-1],
        moment_end_residual_t_m=bm[-1],
        screening_status=status,
    )


# --------------------------------------------------------------------------- #
# Router
# --------------------------------------------------------------------------- #
def _parse_items(raw: list[dict]) -> list[WeightItem]:
    """Read named weight records without coercing measurements before validation."""
    return [
        WeightItem(
            name=it["name"], weight_t=it["weight_t"], lcg_m=it["lcg_m"],
            vcg_m=it["vcg_m"], length_m=it.get("length_m"),
        )
        for it in raw
    ]


def run_loading_computer(settings: dict) -> dict:
    """Screen a mapping of positive hull dimensions and in-hull weight records.

    Use finite measurements, positive total mass and water density, maximum
    heel in (0, 90) degrees and a positive heel step. Downflooding accepts a
    positive angle or a nonblank reason. Strength accepts an integral station
    count >= 3 and an optional positive limit. Supply damage records as a list
    or tuple. A missing or null damage_cases field means no cases.
    """
    if not isinstance(settings, Mapping):
        raise TypeError("loading settings must be a mapping")
    hull_cfg = settings["hull"]
    ls_cfg = settings.get("longitudinal_strength", {})
    if not isinstance(hull_cfg, Mapping) or not isinstance(ls_cfg, Mapping):
        raise TypeError("hull and longitudinal_strength must be mappings")
    damage_cases = settings.get("damage_cases")
    if damage_cases is None:
        damage_cases = ()
    if not isinstance(damage_cases, (list, tuple)):
        raise TypeError("damage_cases must be a list or tuple of damage records or null")
    hull = BoxHull(
        length_m=hull_cfg["length_m"],
        beam_m=hull_cfg["beam_m"],
        depth_m=hull_cfg["depth_m"],
    )
    rho = v.positive("water_density_t_m3", settings.get("water_density_t_m3", RHO_SEAWATER_T_M3))
    items = _parse_items(settings["weight_items"])

    eq = solve_equilibrium(hull, items, rho)
    intact = intact_stability(
        eq,
        max_heel_deg=settings.get("max_heel_deg", 60.0),
        step_deg=settings.get("heel_step_deg", 5.0),
        downflooding_angle_deg=settings.get("downflooding_angle_deg"),
        downflooding_not_limiting=settings.get("downflooding_not_limiting"),
    )

    strength = longitudinal_strength(
        hull,
        items,
        eq,
        n_stations=ls_cfg.get("n_stations", 201),
        allowable_bending_t_m=ls_cfg.get("allowable_bending_t_m"),
    )

    damage_results: list[dict] = []
    for dmg in damage_cases:
        if not isinstance(dmg, Mapping):
            raise TypeError("each damage case must be a mapping")
        case = DamageCase(
            name=dmg["name"],
            length_m=dmg["length_m"],
            x_center_m=dmg["x_center_m"],
            permeability=dmg.get("permeability", 0.95),
            breadth_m=dmg.get("breadth_m"),
        )
        damage_results.append(asdict(damage_stability(hull, eq, case, rho)))

    statuses = [intact.screening_status, strength.screening_status]
    statuses += [d["screening_status"] for d in damage_results]
    # NA-01: "pass" only when every component was evaluated and passed.
    if "fail" in statuses:
        overall = "fail"
    elif all(s == "pass" for s in statuses):
        overall = "pass"
    else:
        overall = "not_evaluated"

    return {
        "hull": asdict(hull),
        "water_density_t_m3": rho,
        "equilibrium": asdict(eq),
        "intact_stability": asdict(intact),
        "damage_stability": damage_results,
        "longitudinal_strength": asdict(strength),
        "screening_status": overall,
    }


def _write_summary(cfg: dict, output_cfg: dict, payload: dict[str, Any]) -> Path:
    directory = Path(output_cfg.get("directory", "results/loading_computer"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get(
        "summary_json", "loading_computer_summary.json"
    )
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    return summary_path


def router(cfg: dict) -> dict:
    """Workflow entry point reading ``cfg["loading_computer"]``.

    Mirrors the self-contained router pattern used by ``inspection_planning``:
    runs the loadicator, writes a JSON summary, stamps ``screening_status`` on
    both the module payload and the top-level cfg, and returns cfg.
    """
    settings = cfg.get("loading_computer") or {}
    result = run_loading_computer(settings)

    payload = {**settings, "result": result}
    payload["screening_status"] = result["screening_status"]
    payload["summary_json"] = str(
        _write_summary(cfg, settings.get("outputs", {}), payload)
    )
    cfg["loading_computer"] = payload
    cfg["screening_status"] = result["screening_status"]
    return cfg
