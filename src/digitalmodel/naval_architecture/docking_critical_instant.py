"""Screen the critical instant of docking and of section float-out and float-in (#5868).

A ship trimmed by the stern lands on the keel blocks aft first. As the dock rises
(or the water level falls) the block reaction P at the after block grows and the
trim falls, until the keel touches the blocks along its length. That moment is
the critical instant: P is at its largest and the ship's effective metacentric
height is at its least under the fixed-KM assumption. The screen counts no
support from side shores.

The relations below follow from moment balance. Direct verification against
Barrass, Ship Stability for Masters and Mates (6th ed., ch. 35), and Rawson
and Tupper, Basic Ship Theory, is not established. For trim t by the stern:

- upthrust at the critical instant, P = MCTC * t(cm) / l, where l is the distance
  from the centre of flotation to the after block;
- method 1, virtual loss of GM = P * KM / W (KM unchanged, metacentric height
  reduced);
- method 2, virtual rise of G = (P * KG + FSM) / (W - P), including free surface.

The two methods give different GM numbers but the same righting moment:
W * GM_1 = (W - P) * GM_2 = (W - P) * KM - W * KG - FSM. The screen returns both and
the righting moment per radian, which is the comparable quantity.

The dock's own stability at the critical draught follows from splitting the
dock-plus-ship system at the blocks: the dock floats at its critical draught with
its lightship, ballast and a point load P at the top of the blocks; the ship floats
at its critical draught with weight W and buoyancy W - P. The block forces are
internal to the system, so the two righting moments add to the system moment.

Units: metres, tonnes (mass), tonne-metres; MCTC in tonne-metres per centimetre and
TPC in tonnes per centimetre, as the textbooks tabulate them. Ship heights are
above the ship's keel; dock heights are above the dock bottom.

Not covered, and not established by a pass here: block crushing and the
distribution of P along the keel, side-block and shore loads, hull or dock
bending, wind heel, and any acceptance limit. KM at the critical draught is a
caller input (from the ship's hydrostatic tables) except for box bodies, where
``box_hydrostatics`` gives it in closed form. Minimum GM limits come from the
dock's rules or operating manual and are caller inputs.
"""

from __future__ import annotations

from collections.abc import Iterator, Mapping
from dataclasses import dataclass
from fractions import Fraction
import math
from numbers import Real
from typing import Iterable

import numpy as np

from digitalmodel.common import validate
from digitalmodel.naval_architecture.floating_dock_screen import FloatingDock
from digitalmodel.naval_architecture.reference_constants import RHO_SEAWATER_T_M3

__all__ = [
    "BoxHydrostatics",
    "CriticalInstant",
    "DockAtCriticalInstant",
    "FloatOffSequence",
    "FloatOffStep",
    "LiftStage",
    "SectionOnBlocks",
    "VirtualGM",
    "ballasting_free_surface_moment",
    "box_hydrostatics",
    "critical_instant",
    "critical_instant_upthrust",
    "dock_at_critical_instant",
    "lift_before_critical_instant",
    "max_trim_for_critical_gm",
    "section_float_off_sequence",
    "section_on_blocks",
    "virtual_gm",
]


def _real(name: str, value: object) -> Fraction:
    """Preserve exact inputs and use each floating type's shortest decimal."""
    if isinstance(value, (bool, np.timedelta64, np.datetime64)) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")
    try:
        out = float(value)
    except (TypeError, OverflowError) as exc:
        raise ValueError(f"{name} must be a finite real number") from exc
    if not math.isfinite(out) or (out == 0 and value != 0):
        raise ValueError(f"{name} must be finite and in float range")
    if isinstance(value, Fraction):
        return value
    if isinstance(value, (int, np.integer)):
        return Fraction(int(value))
    if isinstance(value, np.floating):
        return Fraction(np.format_float_scientific(value, unique=True))
    return Fraction(repr(out))


def _result(value: Fraction) -> float:
    """Round once, refusing overflow and loss of a nonzero sign at underflow."""
    try:
        out = float(value)
    except OverflowError as exc:
        raise ValueError("calculated result exceeds float range") from exc
    if out == 0 and value:
        raise ValueError("calculated result is below float range")
    return out


def _positive(name: str, value: object) -> Fraction:
    out = _real(name, value)
    if out <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return out


def _nonnegative(name: str, value: object) -> Fraction:
    out = _real(name, value)
    if out < 0.0:
        raise ValueError(f"{name} must be nonnegative, got {value!r}")
    return out


# --------------------------------------------------------------------------
# Upthrust and virtual loss of GM
# --------------------------------------------------------------------------


def critical_instant_upthrust(mctc_t_m_per_cm: float, trim_m: float, lever_m: float) -> float:
    """Block reaction P (t) at the critical instant, P = MCTC * t(cm) / l.

    ``trim_m`` is the trim on arrival (positive by the stern) and ``lever_m`` the
    distance from the centre of flotation to the after block. A ship trimmed by the
    head lands forward first: pass the trim magnitude and the lever to the forward
    block instead. Zero trim lands the keel along its length at once, P = 0.
    """
    lever = _positive("lever_m", lever_m)
    return _result(_upthrust(mctc_t_m_per_cm, _real("trim_m", trim_m), lever))


def _upthrust(mctc_t_m_per_cm: float, trim: Fraction, lever: Fraction) -> Fraction:
    mctc = _positive("mctc_t_m_per_cm", mctc_t_m_per_cm)
    if trim < 0.0:
        raise ValueError(
            "trim_m must be nonnegative (by the stern); for trim by the head pass its "
            "magnitude and the lever from the centre of flotation to the forward block"
        )
    return mctc * trim * 100 / lever


@dataclass(frozen=True)
class VirtualGM:
    """Effective GM with a block reaction P at the keel, by both textbook methods."""

    upthrust_t: float
    gm_initial_m: float
    loss_method1_m: float
    gm_method1_m: float
    rise_of_g_method2_m: float
    gm_method2_m: float
    righting_moment_per_rad_t_m: float
    stable: bool


def virtual_gm(
    displacement_t: float,
    km_m: float,
    kg_m: float,
    upthrust_t: float,
    free_surface_moment_t_m: float = 0.0,
) -> VirtualGM:
    """Effective metacentric height of a ship carrying ``upthrust_t`` on its keel.

    ``km_m`` is KM at the draught considered (at the critical instant, the reduced
    draught). Free surface enters as a moment: GM_initial = KM - KG - FSM / W.

    Method 1: GM_1 = GM_initial - P * KM / W, righting moment W * GM_1.
    Method 2: G rises to (W * KG + FSM) / (W - P), GM_2 = KM - that height, righting
    moment (W - P) * GM_2. Both moments equal (W - P) * KM - W * KG - FSM.
    """
    w = _positive("displacement_t", displacement_t)
    km = _positive("km_m", km_m)
    kg = _nonnegative("kg_m", kg_m)
    p = _nonnegative("upthrust_t", upthrust_t)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    return _virtual_gm_exact(w, km, kg, p, fsm)[0]


def _virtual_gm_exact(
    W: Fraction, KM: Fraction, KG: Fraction, p: Fraction, FSM: Fraction,
) -> tuple[VirtualGM, Fraction]:
    """Keep the exact moment for the limit check, even when P is recurring."""
    if p >= W:
        raise ValueError("upthrust_t must be less than displacement_t: the ship would be "
                         "carried wholly by the blocks")
    gm0 = KM - KG - FSM / W
    loss1 = p * KM / W
    kg_virtual = (W * KG + FSM) / (W - p)
    moment = (W - p) * KM - W * KG - FSM
    return VirtualGM(
        upthrust_t=_result(p),
        gm_initial_m=_result(gm0),
        loss_method1_m=_result(loss1),
        gm_method1_m=_result(moment / W),
        rise_of_g_method2_m=_result(kg_virtual - KG),
        gm_method2_m=_result(moment / (W - p)),
        righting_moment_per_rad_t_m=_result(moment),
        stable=moment > 0,
    ), moment


@dataclass(frozen=True)
class CriticalInstant:
    """The ship at the instant its keel touches the blocks along its length."""

    upthrust_t: float
    draught_initial_aft_m: float
    draught_critical_m: float
    reduction_parallel_m: float
    reduction_trim_aft_m: float
    virtual: VirtualGM
    passes: bool | None


def critical_instant(
    displacement_t: float,
    kg_m: float,
    km_critical_m: float,
    mctc_t_m_per_cm: float,
    tpc_t_per_cm: float,
    trim_m: float,
    draught_aft_m: float,
    lcf_from_aft_m: float,
    length_bp_m: float,
    after_block_from_aft_m: float = 0.0,
    free_surface_moment_t_m: float = 0.0,
    gm_limit_m: float | None = None,
) -> CriticalInstant:
    """Upthrust, draught and effective GM at the critical instant of docking.

    Draught marks are at the perpendiculars and the after block is
    ``after_block_from_aft_m`` forward of the after perpendicular (0 for a block
    under the stern post). The level draught at the critical instant is the
    arrival draught aft less the parallel rise P / (100 * TPC) and less the trim change at
    the after perpendicular, t * LCF / L.

    ``km_critical_m`` is KM at that draught; the caller reads it from the
    hydrostatic tables once the draught is known (``box_hydrostatics`` for a box).
    ``gm_limit_m`` is the dock's or the ship's minimum GM. The check passes when
    the righting moment is positive and at least W * ``gm_limit_m`` (method-1 GM
    at or above the limit; for a positive moment, method 1 gives the lower GM).
    Without a limit, ``passes`` is None.
    """
    length = _positive("length_bp_m", length_bp_m)
    lcf = _real("lcf_from_aft_m", lcf_from_aft_m)
    block = _nonnegative("after_block_from_aft_m", after_block_from_aft_m)
    if not 0.0 < lcf < length:
        raise ValueError("lcf_from_aft_m must lie between the perpendiculars")
    if block >= lcf:
        raise ValueError("after_block_from_aft_m must lie aft of the centre of flotation")
    tpc = _positive("tpc_t_per_cm", tpc_t_per_cm)
    t_aft = _positive("draught_aft_m", draught_aft_m)
    trim = _real("trim_m", trim_m)
    p = _upthrust(mctc_t_m_per_cm, trim, lcf - block)
    w = _positive("displacement_t", displacement_t)
    km = _positive("km_critical_m", km_critical_m)
    kg = _nonnegative("kg_m", kg_m)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    v, moment = _virtual_gm_exact(w, km, kg, p, fsm)
    parallel = p / (tpc * 100)
    trim_aft = trim * lcf / length
    t_crit = t_aft - parallel - trim_aft
    if t_crit <= 0.0:
        raise ValueError("draught at the critical instant is not positive: the inputs are "
                         "inconsistent (trim or upthrust too large for the draught)")
    passes = None
    if gm_limit_m is not None:
        limit = _real("gm_limit_m", gm_limit_m)
        passes = v.stable and moment >= w * limit
    return CriticalInstant(
        upthrust_t=v.upthrust_t,
        draught_initial_aft_m=_result(t_aft),
        draught_critical_m=_result(t_crit),
        reduction_parallel_m=_result(parallel),
        reduction_trim_aft_m=_result(trim_aft),
        virtual=v,
        passes=passes,
    )


def max_trim_for_critical_gm(
    displacement_t: float,
    km_m: float,
    kg_m: float,
    mctc_t_m_per_cm: float,
    lever_m: float,
    gm_min_m: float,
    free_surface_moment_t_m: float = 0.0,
) -> float:
    """Largest arrival trim (m, by the stern) that keeps method-1 GM >= ``gm_min_m``.

    Inverts P = (GM_initial - GM_min) * W / KM and t = P * l / (100 * MCTC). KM is
    held at the value given. A nonpositive limit still requires positive GM.
    Return zero if no positive trim qualifies. Round down when necessary so
    the returned trim respects the same moment check as critical_instant.
    """
    w = _positive("displacement_t", displacement_t)
    km = _positive("km_m", km_m)
    kg = _nonnegative("kg_m", kg_m)
    mctc = _positive("mctc_t_m_per_cm", mctc_t_m_per_cm)
    lever = _positive("lever_m", lever_m)
    gm_min = _real("gm_min_m", gm_min_m)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    gm0 = km - kg - fsm / w
    margin = gm0 - max(gm_min, 0)
    if margin <= 0:
        return 0.0
    boundary = margin * w * lever / (100 * mctc * km)
    trim = _result(boundary)
    reported = Fraction(repr(trim))
    if reported > boundary or (gm_min <= 0 and reported == boundary):
        trim = math.nextafter(trim, 0.0)
    return trim


@dataclass(frozen=True)
class LiftStage:
    """The ship on its after block during the lift, before the critical instant."""

    rise_m: float
    rise_to_critical_m: float
    upthrust_t: float
    trim_m: float
    virtual: VirtualGM
    at_critical_instant: bool


def lift_before_critical_instant(
    displacement_t: float,
    kg_m: float,
    km_m: float,
    mctc_t_m_per_cm: float,
    tpc_t_per_cm: float,
    trim_m: float,
    lcf_from_aft_m: float,
    length_bp_m: float,
    rise_m: float,
    after_block_from_aft_m: float = 0.0,
    free_surface_moment_t_m: float = 0.0,
) -> LiftStage:
    """Upthrust, trim and effective GM after the blocks rise ``rise_m`` past first touch.

    ``rise_m`` is the rise of the after block relative to the water since it first
    touched the keel (dock rising, or water level falling). With the lever
    l = LCF - block, each tonne of P lifts the keel at the block by
    1 / (100 * TPC) (parallel rise) plus l**2 / (100 * MCTC * L) (trim change), so

        P = rise / (1 / (100 * TPC) + l**2 / (100 * MCTC * L)),
        trim = trim_m - P * l / (100 * MCTC).

    The rise to the critical instant is P_c / (100 * TPC) + trim_m * l / L, with
    P_c from ``critical_instant_upthrust``. KM is held at ``km_m`` over the lift
    (the caller's value; KM at the critical draught matches ``critical_instant``),
    so the effective GM falls steadily to its least value at the critical instant.

    Accepted domain: displacement, KM, MCTC, TPC and L positive; KG, trim, block
    position, free-surface moment and rise nonnegative; LCF strictly between the
    perpendiculars and forward of the block; rise at most the rise to the critical
    instant (a rise within a relative 1e-9 of it counts as on it). Booleans, NaN,
    infinities, None, text, complex, masked, datetime and timedelta values are refused.
    """
    raw = {
        "displacement_t": (displacement_t, validate.positive),
        "kg_m": (kg_m, validate.non_negative),
        "km_m": (km_m, validate.positive),
        "mctc_t_m_per_cm": (mctc_t_m_per_cm, validate.positive),
        "tpc_t_per_cm": (tpc_t_per_cm, validate.positive),
        "trim_m": (trim_m, validate.non_negative),
        "lcf_from_aft_m": (lcf_from_aft_m, validate.positive),
        "length_bp_m": (length_bp_m, validate.positive),
        "rise_m": (rise_m, validate.non_negative),
        "after_block_from_aft_m": (after_block_from_aft_m, validate.non_negative),
        "free_surface_moment_t_m": (free_surface_moment_t_m, validate.non_negative),
    }
    x = {}
    for name, (value, check) in raw.items():
        try:
            check(name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        x[name] = _real(name, value)
    length, lcf, block = x["length_bp_m"], x["lcf_from_aft_m"], x["after_block_from_aft_m"]
    if not lcf < length:
        raise ValueError("lcf_from_aft_m must lie between the perpendiculars")
    if block >= lcf:
        raise ValueError("after_block_from_aft_m must lie aft of the centre of flotation")
    lever, mctc, tpc, trim = lcf - block, x["mctc_t_m_per_cm"], x["tpc_t_per_cm"], x["trim_m"]
    p_crit = 100 * mctc * trim / lever
    rise_crit = p_crit / (100 * tpc) + trim * lever / length
    rise = x["rise_m"]
    at_critical = math.isclose(float(rise), float(rise_crit), rel_tol=1e-9)
    if at_critical:
        p, trim_now = p_crit, Fraction(0)
    elif rise > rise_crit:
        raise ValueError(
            f"rise_m {float(rise)!r} is past the critical instant at "
            f"{float(rise_crit)!r} m: the keel is on the blocks along its length"
        )
    else:
        p = rise / (1 / (100 * tpc) + lever**2 / (100 * mctc * length))
        trim_now = trim - p * lever / (100 * mctc)
    v, _ = _virtual_gm_exact(x["displacement_t"], x["km_m"], x["kg_m"], p,
                             x["free_surface_moment_t_m"])
    return LiftStage(
        rise_m=_result(rise),
        rise_to_critical_m=_result(rise_crit),
        upthrust_t=v.upthrust_t,
        trim_m=_result(trim_now),
        virtual=v,
        at_critical_instant=at_critical,
    )


# --------------------------------------------------------------------------
# Box hydrostatics (closed form) for sections and box ships
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class BoxHydrostatics:
    draught_m: float
    displacement_t: float
    tpc_t_per_cm: float
    kb_m: float
    bm_m: float
    km_m: float
    bml_m: float
    mctc_t_m_per_cm: float


def box_hydrostatics(
    length_m: float,
    breadth_m: float,
    draught_m: float,
    kg_m: float,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> BoxHydrostatics:
    """Even-keel hydrostatics of a box: KB = T/2, BM = B^2/12T, BML = L^2/12T.

    MCTC = W * GML / (100 L) with GML = KB + BML - KG. The centre of flotation is
    at mid-length.
    """
    length = _positive("length_m", length_m)
    breadth = _positive("breadth_m", breadth_m)
    t = _positive("draught_m", draught_m)
    kg = _nonnegative("kg_m", kg_m)
    rho = _positive("rho_t_m3", rho_t_m3)
    w = rho * length * breadth * t
    kb = t / 2
    bm = breadth**2 / (12 * t)
    bml = length**2 / (12 * t)
    gml = kb + bml - kg
    return BoxHydrostatics(
        draught_m=_result(t),
        displacement_t=_result(w),
        tpc_t_per_cm=_result(rho * length * breadth / 100),
        kb_m=_result(kb),
        bm_m=_result(bm),
        km_m=_result(kb + bm),
        bml_m=_result(bml),
        mctc_t_m_per_cm=_result(w * gml / (100 * length)),
    )


# --------------------------------------------------------------------------
# Section float-out and float-in
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class SectionOnBlocks:
    """A box section on even-keel blocks at one water depth over its keel."""

    water_over_keel_m: float
    lift_off_draught_m: float
    upthrust_t: float
    afloat: bool
    virtual: VirtualGM | None
    gm_afloat_m: float
    note: str


def section_on_blocks(
    length_m: float,
    breadth_m: float,
    mass_t: float,
    kg_m: float,
    water_over_keel_m: float,
    free_surface_moment_t_m: float = 0.0,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> SectionOnBlocks:
    """Block reaction and effective GM of a box hull section during float-out or float-in.

    The section (a cut aft part or a new block, closed by bulkheads at the cuts so it
    is watertight) sits level on the blocks. The input ``water_over_keel_m`` is
    the water depth h above the seated keel. While supported, buoyancy is
    rho * L * B * h and the block reaction P = mass - buoyancy. At lift-off
    the reaction vanishes and the returned ``water_over_keel_m`` stays at the
    floating draught mass / (rho * L * B).

    While on the blocks, the effective GM uses KM at the water depth (box closed form)
    and P by both methods. ``gm_afloat_m`` is the free-floating GM at the lift-off
    draught: the stability the section has once it leaves the blocks (float-out) or
    has just before it lands (float-in).
    """
    length = _positive("length_m", length_m)
    breadth = _positive("breadth_m", breadth_m)
    mass = _positive("mass_t", mass_t)
    kg = _nonnegative("kg_m", kg_m)
    h = _nonnegative("water_over_keel_m", water_over_keel_m)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    rho = _positive("rho_t_m3", rho_t_m3)
    tonnes_per_m = rho * length * breadth
    t_lift = mass / tonnes_per_m
    # Keep KM exact at both depths. A rounded KM can hide neutral stability.
    gm_afloat = _result(t_lift / 2 + breadth**2 / (12 * t_lift) - kg - fsm / mass)
    depth, lift = _result(h), _result(t_lift)
    notes = []
    if gm_afloat == 0:
        notes.append("free-floating GM at lift-off is not positive: neutral initial stability")
    elif gm_afloat < 0:
        notes.append("free-floating GM at lift-off is not positive: the section "
                     "would loll or capsize when it leaves the blocks")
    if h >= t_lift:
        return SectionOnBlocks(lift, lift, 0.0, True, None, gm_afloat, "; ".join(notes))
    if h == 0.0:
        notes.append("no water over the keel: the section is carried wholly by the "
                     "blocks; virtual GM is not defined")
        return SectionOnBlocks(depth, lift, _result(mass), False, None, gm_afloat, "; ".join(notes))
    p = mass - tonnes_per_m * h
    km = h / 2 + breadth**2 / (12 * h)
    v, _ = _virtual_gm_exact(mass, km, kg, p, fsm)
    if not v.stable:
        notes.append("righting moment on the blocks is not positive: side support is "
                     "needed at this water depth")
    return SectionOnBlocks(depth, lift, v.upthrust_t, False, v, gm_afloat, "; ".join(notes))


@dataclass(frozen=True)
class FloatOffStep:
    """One ballast step of the barge: its draught and the section on the grillage."""

    barge_draught_m: float
    water_over_deck_m: float
    section: SectionOnBlocks


@dataclass(frozen=True)
class FloatOffSequence:
    lift_off_draught_m: float
    required_barge_draught_m: float
    max_barge_draught_m: float
    margin_m: float
    passes: bool
    first_afloat_step: int | None
    steps: tuple[FloatOffStep, ...]
    note: str


def _edge(value: Fraction, edge: Fraction) -> Fraction:
    """Count a value within a relative 1e-9 of an edge as on it."""
    return edge if math.isclose(float(value), float(edge), rel_tol=1e-9) else value


def section_float_off_sequence(
    length_m: float,
    breadth_m: float,
    mass_t: float,
    kg_m: float,
    barge_deck_height_m: float,
    grillage_height_m: float,
    barge_draughts_m: Iterable[float],
    max_barge_draught_m: float,
    clearance_m: float = 0.0,
    free_surface_moment_t_m: float = 0.0,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> FloatOffSequence:
    """Float-off margin and the section's state at each ballast step of a submersible barge.

    A box section rests level on grillage ``grillage_height_m`` high on the barge
    deck, ``barge_deck_height_m`` above the barge keel. At barge draught T the water
    depth over the grillage is h = max(0, T - deck - grillage). Section immersion
    is min(h, lift-off draught), where lift-off draught = mass / (rho * L * B).
    Any excess depth is clearance beneath the keel. The barge needs the draught

        T_req = deck + grillage + lift-off draught + clearance,

    and the margin is ``max_barge_draught_m`` - T_req (the barge's submergence limit
    from its operating manual, a caller input). ``passes`` is margin >= 0. The steps
    may run in either order: ballasting down for float-off, deballasting for float-in
    (landing). A draught within a relative 1e-9 of an edge (the grillage top, the
    lift-off draught, the limit) counts as on it.

    Not covered: the barge's own stability with its deck awash (casing or tower
    waterplane), trim and heel of the barge, tide and swell, and guiding loads.

    Length, breadth, mass, deck height, the limit and density must be positive.
    KG, grillage height, clearance and free-surface moment must be nonnegative.
    Draughts must be a non-empty one-dimensional sequence or iterator of
    nonnegative values. For an iterator, step zero is the first remaining value.
    All inputs must be finite real numbers. Booleans, None, text, complex,
    masked, datetime and timedelta values are refused.
    """
    raw = {
        "length_m": (length_m, validate.positive),
        "breadth_m": (breadth_m, validate.positive),
        "mass_t": (mass_t, validate.positive),
        "kg_m": (kg_m, validate.non_negative),
        "barge_deck_height_m": (barge_deck_height_m, validate.positive),
        "grillage_height_m": (grillage_height_m, validate.non_negative),
        "max_barge_draught_m": (max_barge_draught_m, validate.positive),
        "clearance_m": (clearance_m, validate.non_negative),
        "free_surface_moment_t_m": (free_surface_moment_t_m, validate.non_negative),
        "rho_t_m3": (rho_t_m3, validate.positive),
    }
    x = {}
    for name, (value, check) in raw.items():
        try:
            check(name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        x[name] = _real(name, value)
    if isinstance(barge_draughts_m, (str, bytes)):
        raise ValueError("barge_draughts_m must be an array of draughts")
    # Array conversion of a flat iterator includes consumed steps. Capture
    # only the remaining values, keeping the scalar dtype of nditer's 0-D views.
    if isinstance(barge_draughts_m, Iterator):
        barge_draughts_m = tuple(
            value[()] if isinstance(value, np.ndarray) and value.ndim == 0 else value
            for value in barge_draughts_m
        )
    try:
        draughts = validate.non_negative_values("barge_draughts_m", barge_draughts_m)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if draughts.ndim != 1 or draughts.size == 0:
        raise ValueError("barge_draughts_m must be a non-empty one-dimensional array")

    seat = x["barge_deck_height_m"] + x["grillage_height_m"]
    lift = x["mass_t"] / (x["rho_t_m3"] * x["length_m"] * x["breadth_m"])
    required = seat + lift + x["clearance_m"]
    limit = _edge(x["max_barge_draught_m"], required)
    margin = limit - required
    steps, first, notes = [], None, []
    # The validation array widens float32 values. Read the original scalars
    # so the draughts use the same shortest decimals as the edge heights.
    for i, value in enumerate(barge_draughts_m):
        t = _real("barge_draughts_m", value if isinstance(value, np.floating) else draughts[i])
        h = max(t - seat, Fraction(0))
        if math.isclose(float(t), float(seat), rel_tol=1e-9):
            h = Fraction(0)
        h = _edge(h, lift)
        section = section_on_blocks(x["length_m"], x["breadth_m"], x["mass_t"], x["kg_m"], h,
                                    x["free_surface_moment_t_m"], x["rho_t_m3"])
        if section.afloat and first is None:
            first = i
        if _edge(t, limit) > limit:
            notes.append(f"step {i} draught {float(t)!r} m is past the maximum barge draught")
        steps.append(FloatOffStep(_result(t), _result(t - x["barge_deck_height_m"]), section))
    if first is None:
        notes.append("the section does not float off within these steps")
    return FloatOffSequence(
        lift_off_draught_m=_result(lift),
        required_barge_draught_m=_result(required),
        max_barge_draught_m=_result(x["max_barge_draught_m"]),
        margin_m=_result(margin),
        passes=margin >= 0,
        first_afloat_step=first,
        steps=tuple(steps),
        note="; ".join(notes),
    )


# --------------------------------------------------------------------------
# Dock's own stability at the critical draught
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class DockAtCriticalInstant:
    dock_draft_m: float
    waterplane: str
    displacement_t: float
    ballast_t: float
    block_load_height_m: float
    kb_m: float
    bm_m: float
    kg_m: float
    free_surface_correction_m: float
    gm_fluid_m: float
    righting_moment_per_rad_t_m: float
    system_righting_moment_per_rad_t_m: float | None
    feasible: bool
    note: str


def dock_at_critical_instant(
    dock: FloatingDock,
    block_height_m: float,
    ship_draught_critical_m: float,
    upthrust_t: float,
    ballast_kg_m: float,
    free_surface_moment_t_m: float = 0.0,
    ship_righting_moment_per_rad_t_m: float | None = None,
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> DockAtCriticalInstant:
    """Fluid GM of the dock alone at the critical draught, carrying P on the blocks.

    The waterline is at the ship's critical draught above the top of the blocks, so
    the dock draft is pontoon depth + block height + ship draught. The dock displaces
    its pontoon and walls only; the ship's buoyancy belongs to the ship. Ballast is
    that displacement less the dock lightship and P. P acts at the top of the blocks.

    GM_dock = KB + BM - (W_light*KG_light + ballast*KG_ballast + P*z_blocks) / Δ
    - FSM / Δ. With ``ship_righting_moment_per_rad_t_m`` (``VirtualGM``'s moment)
    the system moment, dock plus ship, is returned as well.
    """
    if not isinstance(dock, FloatingDock):
        raise ValueError("dock must be a FloatingDock")
    hb = _nonnegative("block_height_m", block_height_m)
    tc = _positive("ship_draught_critical_m", ship_draught_critical_m)
    p = _nonnegative("upthrust_t", upthrust_t)
    kg_b = _nonnegative("ballast_kg_m", ballast_kg_m)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    rho = _positive("rho_t_m3", rho_t_m3)

    dp = _positive("pontoon_depth_m", dock.pontoon_depth_m)
    z_blocks = dp + hb
    draft = z_blocks + tc
    if draft > _positive("wall_top_m", dock.wall_top_m):
        raise ValueError("critical dock draft is above the top of the wing walls")
    length = _positive("length_m", dock.length_m)
    b = _positive("breadth_m", dock.breadth_m)
    w = _positive("wall_width_m", dock.wall_width_m)
    light = _positive("lightship_t", dock.lightship_t)
    light_kg = _positive("lightship_kg_m", dock.lightship_kg_m)
    v_p = length * b * dp
    t_w = draft - dp
    v_w = 2 * length * w * t_w
    volume = v_p + v_w
    kb = (v_p * dp / 2 + v_w * (dp + t_w / 2)) / volume
    # Waterplane inertia of the full rectangle less the clear opening.
    bm = length * (b**3 - (b - 2 * w)**3) / (12 * volume)
    disp = rho * volume
    ballast = disp - light - p
    notes = []
    if ballast < 0.0:
        notes.append("negative ballast: the dock cannot float this deep with this load")
    weight_moment = (light * light_kg + max(ballast, 0) * kg_b
                     + p * z_blocks)
    kg = weight_moment / disp
    fsc = fsm / disp
    gm = kb + bm - kg - fsc
    moment = disp * gm
    if gm <= 0.0:
        notes.append("dock fluid GM is not positive at the critical draught")
    system = None
    if ship_righting_moment_per_rad_t_m is not None:
        ship_moment = _real("ship_righting_moment_per_rad_t_m", ship_righting_moment_per_rad_t_m)
        system = _result(moment + ship_moment)
    return DockAtCriticalInstant(
        dock_draft_m=_result(draft),
        waterplane="walls only",
        displacement_t=_result(disp),
        ballast_t=_result(ballast),
        block_load_height_m=_result(z_blocks),
        kb_m=_result(kb),
        bm_m=_result(bm),
        kg_m=_result(kg),
        free_surface_correction_m=_result(fsc),
        gm_fluid_m=_result(gm),
        righting_moment_per_rad_t_m=_result(moment),
        system_righting_moment_per_rad_t_m=system,
        feasible=ballast >= 0.0,
        note="; ".join(notes),
    )


# --------------------------------------------------------------------------
# Free surface during ballasting
# --------------------------------------------------------------------------


def ballasting_free_surface_moment(
    tanks: Iterable[tuple[float, float, float]],
    rho_t_m3: float = RHO_SEAWATER_T_M3,
) -> float:
    """Free-surface moment (t m) of the tanks being filled or emptied at one step.

    Each tank is (length, breadth across the dock, fill fraction). A wall-sided
    rectangular tank that is slack has the moment rho * l * b^3 / 12 whatever its
    fill; an empty tank (fill 0) or one pressed up full (fill 1) has none. Fill
    fractions outside [0, 1] are rejected.
    """
    rho = _positive("rho_t_m3", rho_t_m3)
    invalid = (str, bytes, bytearray, Mapping)
    if isinstance(tanks, invalid):
        raise ValueError("tanks must be an iterable of tank triples")
    try:
        rows = iter(tanks)
    except TypeError as exc:
        raise ValueError("tanks must be an iterable of tank triples") from exc
    total = Fraction(0)
    for tank in rows:
        if isinstance(tank, invalid):
            raise ValueError("each tank is (length_m, breadth_m, fill_fraction)")
        try:
            length_m, breadth_m, fraction = tank
        except (TypeError, ValueError) as exc:
            raise ValueError("each tank is (length_m, breadth_m, fill_fraction)") from exc
        length = _positive("tank length", length_m)
        breadth = _positive("tank breadth", breadth_m)
        fill = _real("fill_fraction", fraction)
        if not 0 <= fill <= 1:
            raise ValueError(f"fill_fraction must lie in [0, 1], got {fraction!r}")
        if 0 < fill < 1:
            total += length * breadth**3 / 12
    return _result(rho * total)
