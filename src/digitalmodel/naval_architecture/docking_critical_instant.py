"""Screen the critical instant of docking and of section float-out and float-in (#5868).

A ship trimmed by the stern lands on the keel blocks aft first. As the dock rises
(or the water level falls) the block reaction P at the after block grows and the
trim falls, until the keel touches the blocks along its length. That moment is
the critical instant: P is at its largest and the ship's effective metacentric
height is at its least. The screen assumes no side shore is yet bearing; Barrass
(ch. 35) has the shores tightened progressively from aft as the keel settles, so any
shore already set adds support that is not counted here.

Textbook relations (Rawson and Tupper, Basic Ship Theory, docking; Barrass,
Ship Stability for Masters and Mates, drydocking), trim t by the stern:

- upthrust at the critical instant, P = MCTC * t(cm) / l, where l is the distance
  from the centre of flotation to the after block;
- method 1, virtual loss of GM = P * KM / W (KM unchanged, metacentric height
  reduced);
- method 2, virtual rise of G = P * KG / (W - P) (displacement reduced to W - P).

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

from dataclasses import dataclass
from fractions import Fraction
import math
from numbers import Real
from typing import Iterable

import numpy as np

from digitalmodel.naval_architecture.floating_dock_screen import FloatingDock, _wall_second_moment
from digitalmodel.naval_architecture.reference_constants import RHO_SEAWATER_T_M3

__all__ = [
    "BoxHydrostatics",
    "CriticalInstant",
    "DockAtCriticalInstant",
    "SectionOnBlocks",
    "VirtualGM",
    "ballasting_free_surface_moment",
    "box_hydrostatics",
    "critical_instant",
    "critical_instant_upthrust",
    "dock_at_critical_instant",
    "max_trim_for_critical_gm",
    "section_on_blocks",
    "virtual_gm",
]


def _real(name: str, value: object) -> float:
    # np.timedelta64 subclasses np.signedinteger, so it passes the Real check;
    # a time value is not a length, mass or moment.
    if (isinstance(value, (bool, np.timedelta64, np.datetime64))
            or not isinstance(value, Real)):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        out = float(value)
    except (TypeError, OverflowError) as exc:
        raise ValueError(f"{name} must be a finite real number, got {repr(value):.40}") from exc
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return out


def _q(value: float) -> Fraction:
    """The decimal a float stands for, as an exact rational.

    Uses the shortest decimal that round-trips to the float (``repr``), so 0.2 is
    1/5 and 7.15 is 143/20, the values an engineer typed; a float that is already
    an exact binary value (5.25, 0.25) maps to itself.
    """
    return Fraction(repr(float(value)))


def _positive(name: str, value: object) -> float:
    out = _real(name, value)
    if out <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return out


def _nonnegative(name: str, value: object) -> float:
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
    mctc = _positive("mctc_t_m_per_cm", mctc_t_m_per_cm)
    trim = _real("trim_m", trim_m)
    if trim < 0.0:
        raise ValueError(
            "trim_m must be nonnegative (by the stern); for trim by the head pass its "
            "magnitude and the lever from the centre of flotation to the forward block"
        )
    lever = _positive("lever_m", lever_m)
    return mctc * trim * 100.0 / lever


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
    return _virtual_gm_exact(w, km, kg, _q(p), fsm)


def _virtual_gm_exact(w: float, km: float, kg: float, p: Fraction, fsm: float) -> VirtualGM:
    """``virtual_gm`` in exact rational arithmetic, each output rounded once.

    The righting moment is a difference of two large moments; subtracting after
    rounding P can leave a residue (a neutral ship showing 3.6e-12 t m) or a
    deficit (a ship exactly at its limit falling short by 4e-12 t m). Reading each
    input as the decimal it stands for (``_q``), the sign and the comparison with
    W * limit are decided exactly, and each reported value is rounded once from
    the exact result. P is checked against W here, in exact arithmetic, before
    any division by W - P. ``stable`` is the exact sign of the moment; a positive
    moment far below 1e-308 t m (inputs near 1e-200) still rounds to a reported 0.0.
    """
    W, KM, KG, FSM = _q(w), _q(km), _q(kg), _q(fsm)
    if p >= W:
        raise ValueError("upthrust_t must be less than displacement_t: the ship would be "
                         "carried wholly by the blocks")
    gm0 = KM - KG - FSM / W
    loss1 = p * KM / W
    kg_virtual = (W * KG + FSM) / (W - p)
    moment = (W - p) * KM - W * KG - FSM
    return VirtualGM(
        upthrust_t=float(p),
        gm_initial_m=float(gm0),
        loss_method1_m=float(loss1),
        gm_method1_m=float(moment / W),
        rise_of_g_method2_m=float(kg_virtual - KG),
        gm_method2_m=float(KM - kg_virtual),
        righting_moment_per_rad_t_m=float(moment),
        stable=moment > 0,
    )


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
    arrival draught aft less the parallel rise P / TPC and less the trim change at
    the after perpendicular, t * LCF / L (Barrass, drydocking).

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
    critical_instant_upthrust(mctc_t_m_per_cm, trim_m, lcf - block)  # validates MCTC, trim
    w = _positive("displacement_t", displacement_t)
    km = _positive("km_critical_m", km_critical_m)
    kg = _nonnegative("kg_m", kg_m)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    # P from the unrounded P = 100 * MCTC * t / l, so the P < W check, the sign
    # and the limit comparison are all exact.
    p_exact = 100 * _q(mctc_t_m_per_cm) * _q(trim_m) / (_q(lcf) - _q(block))
    v = _virtual_gm_exact(w, km, kg, p_exact, fsm)
    p = v.upthrust_t
    parallel = p / (tpc * 100.0)
    trim_aft = float(trim_m) * lcf / length
    t_crit = t_aft - parallel - trim_aft
    if t_crit <= 0.0:
        raise ValueError("draught at the critical instant is not positive: the inputs are "
                         "inconsistent (trim or upthrust too large for the draught)")
    passes = None
    if gm_limit_m is not None:
        limit = _real("gm_limit_m", gm_limit_m)
        # Compare the common righting moment, (W - P) * KM - W * KG - FSM, with
        # W * limit (method 1, GM_1 = moment / W) in exact arithmetic from the
        # unrounded P, and require a positive moment: a neutral ship does not pass.
        W = _q(w)
        moment = ((W - p_exact) * _q(km_critical_m) - W * _q(kg_m)
                  - _q(free_surface_moment_t_m))
        passes = moment > 0 and moment >= W * _q(limit)
    return CriticalInstant(
        upthrust_t=p,
        draught_initial_aft_m=t_aft,
        draught_critical_m=t_crit,
        reduction_parallel_m=parallel,
        reduction_trim_aft_m=trim_aft,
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
    held at the value given; the textbooks do the same. Returns 0.0 when the
    initial GM is already at or below the minimum. The result is the boundary in
    float arithmetic: fed back to ``critical_instant`` with the same limit it can
    fall short by a relative 1e-14, so round it down (to the millimetre, say)
    before use as an operating limit.
    """
    w = _positive("displacement_t", displacement_t)
    km = _positive("km_m", km_m)
    kg = _nonnegative("kg_m", kg_m)
    mctc = _positive("mctc_t_m_per_cm", mctc_t_m_per_cm)
    lever = _positive("lever_m", lever_m)
    gm_min = _real("gm_min_m", gm_min_m)
    fsm = _nonnegative("free_surface_moment_t_m", free_surface_moment_t_m)
    gm0 = km - kg - fsm / w
    if gm0 <= gm_min:
        return 0.0
    p_allowed = (gm0 - gm_min) * w / km
    return p_allowed * lever / (100.0 * mctc)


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
    kb = t / 2.0
    bm = breadth**2 / (12.0 * t)
    bml = length**2 / (12.0 * t)
    gml = kb + bml - kg
    return BoxHydrostatics(
        draught_m=t,
        displacement_t=w,
        tpc_t_per_cm=rho * length * breadth / 100.0,
        kb_m=kb,
        bm_m=bm,
        km_m=kb + bm,
        bml_m=bml,
        mctc_t_m_per_cm=w * gml / (100.0 * length),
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
    is watertight) sits level on the blocks. With water ``water_over_keel_m`` above
    its keel, buoyancy is rho * L * B * h and the block reaction P = mass - buoyancy.
    The section lifts off at the draught mass / (rho * L * B). Above that the section
    floats and the returned upthrust is zero.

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
    t_lift = mass / (rho * length * breadth)
    afloat_hs = box_hydrostatics(length, breadth, t_lift, kg, rho)
    gm_afloat = afloat_hs.km_m - kg - fsm / mass
    notes = []
    if gm_afloat <= 0.0:
        notes.append("free-floating GM at lift-off is not positive: the section "
                     "would loll or capsize when it leaves the blocks")
    if h >= t_lift:
        return SectionOnBlocks(h, t_lift, 0.0, True, None, gm_afloat, "; ".join(notes))
    if h == 0.0:
        notes.append("no water over the keel: the section is carried wholly by the "
                     "blocks; virtual GM is not defined")
        return SectionOnBlocks(h, t_lift, mass, False, None, gm_afloat, "; ".join(notes))
    p = mass - rho * length * breadth * h
    km = box_hydrostatics(length, breadth, h, kg, rho).km_m
    v = virtual_gm(mass, km, kg, p, fsm)
    if not v.stable:
        notes.append("righting moment on the blocks is not positive: side support is "
                     "needed at this water depth")
    return SectionOnBlocks(h, t_lift, p, False, v, gm_afloat, "; ".join(notes))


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

    dp = dock.pontoon_depth_m
    z_blocks = dp + hb
    draft = z_blocks + tc
    if draft > dock.wall_top_m:
        raise ValueError("critical dock draft is above the top of the wing walls")
    length, b, w = dock.length_m, dock.breadth_m, dock.wall_width_m
    v_p = length * b * dp
    t_w = draft - dp
    v_w = 2.0 * length * w * t_w
    volume = v_p + v_w
    kb = (v_p * dp / 2.0 + v_w * (dp + t_w / 2.0)) / volume
    waterplane = "walls only"
    bm = _wall_second_moment(dock) / volume
    disp = rho * volume
    ballast = disp - dock.lightship_t - p
    notes = []
    if ballast < 0.0:
        notes.append("negative ballast: the dock cannot float this deep with this load")
    weight_moment = (dock.lightship_t * dock.lightship_kg_m + max(ballast, 0.0) * kg_b
                     + p * z_blocks)
    kg = weight_moment / disp
    fsc = fsm / disp
    gm = kb + bm - kg - fsc
    moment = disp * gm
    if gm <= 0.0:
        notes.append("dock fluid GM is not positive at the critical draught")
    system = None
    if ship_righting_moment_per_rad_t_m is not None:
        system = moment + _real("ship_righting_moment_per_rad_t_m",
                                ship_righting_moment_per_rad_t_m)
    return DockAtCriticalInstant(
        dock_draft_m=draft,
        waterplane=waterplane,
        displacement_t=disp,
        ballast_t=ballast,
        block_load_height_m=z_blocks,
        kb_m=kb,
        bm_m=bm,
        kg_m=kg,
        free_surface_correction_m=fsc,
        gm_fluid_m=gm,
        righting_moment_per_rad_t_m=moment,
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
    total = 0.0
    for tank in tanks:
        if len(tank) != 3:
            raise ValueError("each tank is (length_m, breadth_m, fill_fraction)")
        length = _positive("tank length", tank[0])
        breadth = _positive("tank breadth", tank[1])
        fill = _real("fill_fraction", tank[2])
        if not 0.0 <= fill <= 1.0:
            raise ValueError(f"fill_fraction must lie in [0, 1], got {tank[2]!r}")
        if 0.0 < fill < 1.0:
            total += length * breadth**3 / 12.0
    return rho * total
