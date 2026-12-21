"""Project-basis examples of the fender design guide (revision 7, Sections 8 and 9).

Each function takes the computed case (:class:`fender_case.CaseResult`) and
the case file's ``practice`` block, and returns numbers only; the study
script formats them into the guide. Every value is computed with
:mod:`digitalmodel.hydrodynamics.fender_design` for the generic case, so the
guide carries no hand-typed result.

The topics are the choices that differ from project to project and that a
review of project fender calculations showed to move the answer: the
velocity basis and navigation conditions, the approach angle and angular
compression, the berthing point, the abnormal factor, hull pressure, one
fender or two, derating, pneumatic fender practice and the grouping of
sensitivities.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, replace

from digitalmodel.hydrodynamics import fender_design as fd

#: Brolsma curves of PIANC WG33 (2002) Fig. 4.2.1, with the printed description.
BROLSMA_CURVES = (
    ("a", "good berthing, sheltered"),
    ("b", "difficult berthing, sheltered"),
    ("c", "easy berthing, exposed"),
    ("d", "good berthing, exposed"),
    ("e", "navigation conditions difficult, exposed"),
)
#: PIANC WG211 (2024) navigation condition classes in the module.
WG211_CLASSES = ("monitored", "favourable", "moderate", "unfavourable")
WG211_DESCRIPTION = {
    "monitored": "berthing velocity monitored (derived from the published fit, not a printed value)",
    "favourable": "favourable (derived from the published fit, not a printed value)",
    "moderate": "moderate: the background paper's value without site data",
    "unfavourable": "unfavourable: the background paper's value without site data",
}


def _kw(res) -> dict:
    """The method keywords of the case (overrides of velocity and factor, factor position)."""
    d = res.case["design"]
    return dict(velocity_m_s=d.get("velocity_m_s"), factor=d.get("factor"),
                factor_position=d.get("factor_position", "smallest"), citations="off")


def _n(res) -> int:
    return res.case["design"].get("fenders_in_contact", 1)


def practice_block(res) -> dict:
    """The case file's ``practice`` block (generic project-basis inputs)."""
    p = res.case.get("practice")
    if not p:
        raise KeyError("the case has no 'practice' block (guide revision 7, Section 8)")
    required = ("contact_x_over_lbp", "derating", "fender_spacing_m", "floating_berth")
    missing = [key for key in required if key not in p]
    if missing:
        raise KeyError(f"practice block missing required inputs: {', '.join(missing)}")
    return p


# --------------------------------------------------------------------------
# 8.1 Velocity basis and navigation conditions
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class VelocityBasis:
    basis: str
    condition: str
    description: str
    velocity_m_s: float
    design_energy_knm: float
    utilisation: float
    flags: tuple[str, ...]
    selected: bool


def velocity_bases(res) -> list[VelocityBasis]:
    """The selected ship and berth under each Brolsma curve (PIANC 2002, its own
    factor) and each WG211 class (its own partial factor and capacity divisor).
    Each row keeps one method's velocity with that method's factors."""
    out = []
    kw = _kw(res)
    kw.pop("velocity_m_s")
    sel = res.selected
    for cond, text in BROLSMA_CURVES:
        case = replace(res.fcase, berth=replace(res.berth, navigation=cond))
        r = fd.energy_by_method(case, method="pianc2002", **kw)
        flags = tuple(fd.velocity_flags(r.velocity_m_s.value))
        if cond in ("d", "e"):
            flags += ("curves d and e to be used with caution (PIANC WG33 (2002) Fig. 4.2.1)",)
        out.append(VelocityBasis("PIANC WG33 (2002), Brolsma", cond, text, r.velocity_m_s.value,
                                 r.design_energy_knm, res.method_utilisation(r), flags,
                                 sel.method == "pianc2002" and res.berth.navigation == cond))
    for cls in WG211_CLASSES:
        case = replace(res.fcase, condition=cls)
        r = fd.energy_by_method(case, method="wg211", **kw)
        out.append(VelocityBasis("PIANC WG211 (2024)", cls, WG211_DESCRIPTION[cls],
                                 r.velocity_m_s.value, r.design_energy_knm, res.method_utilisation(r),
                                 tuple(x for x in r.flags if x.startswith("below 0.")),
                                 sel.method == "wg211" and res.fcase.condition == cls))
    return out


def velocity_reading_effect(res, reading_m_s: float = 0.005) -> float:
    """Change of design energy (%) for a velocity read ``reading_m_s`` higher than
    the selected value (energy proportional to v squared)."""
    v = res.selected.velocity_m_s.value
    return ((v + reading_m_s) ** 2 / v ** 2 - 1.0) * 100.0


# --------------------------------------------------------------------------
# 8.2 Approach angle and angular compression
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class Angular:
    angle_deg: float
    fender_length_m: float | None
    rated_deflection_m: float | None
    end_difference_m: float | None
    end_difference_pct_of_rated: float | None
    angular_factor: float
    utilisation_at_unit_angular: float
    min_angular_factor: float


def rated_deflection_m(fender) -> float | None:
    """Rated deflection (m): diameter (or height) x rated deflection %."""
    if fender.diameter_mm is None or fender.rated_deflection_pct is None:
        return None
    return fender.diameter_mm / 1000.0 * fender.rated_deflection_pct / 100.0


def angular(res) -> Angular:
    """Uneven compression of the base fender when the hull meets it at the
    berthing angle: over a fender length L laid along the berth the hull
    compresses one end L tan(angle) more than the other. The energy check needs
    an angular factor of at least the utilisation at an angular factor of 1."""
    f = res.base_fender
    a = res.berth.berthing_angle_deg
    L = None if f.length_mm is None else f.length_mm / 1000.0
    dr = rated_deflection_m(f)
    diff = None if L is None else L * math.tan(math.radians(a))
    ang = res.design.factors["angular_factor"]
    u = res.energy_per_fender_knm / res.capacity_knm
    u1 = u * ang
    return Angular(a, L, dr, diff, None if diff is None or not dr else diff / dr * 100.0, ang, u1, u1)


# --------------------------------------------------------------------------
# 8.3 Berthing point and eccentricity
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class ContactPoint:
    x_over_lbp: float
    x_m: float
    r_m: float
    phi_deg: float
    ce: float
    design_energy_knm: float
    utilisation: float
    change_pct: float
    is_base: bool


def contact_points(res, xs) -> list[ContactPoint]:
    """The selected method with the first contact moved along the hull (angle and
    every other input at base): R, phi, C_e, design energy and utilisation."""
    L = res.ship.lbp_m
    base = res.selected.design_energy_knm
    x0 = res.berth.contact_x_from_bow_m / L
    pts = sorted(set([round(x, 6) for x in xs] + [round(x0, 6)]))
    out = []
    for x in pts:
        case = replace(res.fcase, berth=replace(res.berth, contact_x_from_bow_m=x * L))
        r = fd.energy_by_method(case, method=res.selected.method, **_kw(res))
        g = fd.eccentricity(res.ship, case.berth)
        out.append(ContactPoint(x, x * L, g["r_m"], g["phi_deg"], r.ce.value, r.design_energy_knm,
                                res.method_utilisation(r), (r.design_energy_knm / base - 1.0) * 100.0,
                                abs(x - x0) < 1e-9))
    return out


# --------------------------------------------------------------------------
# 8.4 Abnormal factor
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class FactorReading:
    position: str
    factor: float
    design_energy_knm: float
    utilisation: float
    selected: bool


def factor_readings(res) -> list[FactorReading]:
    """PIANC 2002 Table 4.2.5 at its largest- and smallest-ship ends for the ship type."""
    out = []
    kw = _kw(res)
    pos0 = kw.pop("factor_position")
    kw.pop("factor")
    for pos in ("largest", "smallest"):
        r = fd.energy_by_method(res.fcase, method="pianc2002", factor_position=pos, **kw)
        out.append(FactorReading(pos, r.factor.value, r.design_energy_knm, res.method_utilisation(r),
                                 res.selected.method == "pianc2002" and pos == pos0))
    return out


# --------------------------------------------------------------------------
# 8.6 One fender or two
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class OneOrTwo:
    spacing_m: float
    angle_deg: float
    gap_m: float
    design_energy_knm: float
    deflection_at_design_m: float | None
    rated_deflection_m: float | None
    angle_two_at_design_deg: float | None
    angle_two_at_rated_deg: float
    one_fender: bool
    margin_m: float | None
    reaction_one_kn: float | None
    reaction_two_each_kn: float | None
    reaction_two_sum_kn: float | None
    utilisation_one: float
    utilisation_two: float
    energy_two_knm: tuple[float, float]
    hull_pressure_kpa: float | None


def _energy_at(fender, curve, deflection_m: float) -> float:
    """Energy (kNm) absorbed at a deflection, on the case curve."""
    pct = max(0.0, deflection_m) / (fender.diameter_mm / 1000.0) * 100.0
    pts = curve.points
    for (d0, _, e0), (d1, _, e1) in zip(pts, pts[1:]):
        if pct <= d1:
            return fender.rated_energy_knm * (e0 + (e1 - e0) * (pct - d0) / (d1 - d0)) / 100.0
    return fender.rated_energy_knm * pts[-1][2] / 100.0


def _shared_energy(fender, curve, energy_knm: float, gap_m: float, limit_m: float) -> tuple[float, float]:
    """Energy of the first and second fender when the second is ``gap_m`` behind."""
    low, high = gap_m, limit_m
    for _ in range(80):
        d = (low + high) / 2.0
        total = _energy_at(fender, curve, d) + _energy_at(fender, curve, d - gap_m)
        low, high = (d, high) if total < energy_knm else (low, d)
    first = _energy_at(fender, curve, high)
    return first, energy_knm - first


def one_or_two(res, spacing_m: float) -> OneOrTwo:
    """Whether the hull reaches the next fender before the first has absorbed the
    design energy: spacing x tan(angle) against the deflection of the first
    fender at the design energy (read on the case curve), straight hull side
    and angle held during the impact. Reactions are read on the nominal curve
    The energy split follows the two compressions: the second fender is the gap
    behind the first, so it absorbs less. Where only one fender is reached, the
    two-fender figures are the equal split of the guide's comparison.
    Reactions are multiplied by the reaction factor (+ tolerance); a pneumatic fender's
    hull pressure is its internal pressure and is the same for one or two."""
    f, curve, rf = res.base_fender, res.curve, res.reaction_factor
    a = res.berth.berthing_angle_deg
    s = float(spacing_m)
    if not s > 0:
        raise ValueError("practice.fender_spacing_m must be positive")
    e = res.selected.design_energy_knm
    gap = s * math.tan(math.radians(abs(a)))  # bow-first or stern-first
    dr = rated_deflection_m(f)
    r1, d1 = fd.reaction_at_energy(f, e, curve)
    d_e = None if d1 is None or f.diameter_mm is None else f.diameter_mm / 1000.0 * d1 / 100.0
    a_e = None if d_e is None else math.degrees(math.atan(d_e / s))
    a_r = math.degrees(math.atan((dr or 0.0) / s))
    governing = d_e if d_e is not None else dr
    one = gap > governing
    # Without a deflection the split is unknown: the first fender is given it all.
    share = (e / 2.0, e / 2.0) if one else (e, 0.0) if d_e is None else _shared_energy(f, curve, e, gap, d_e)
    r2a, r2b = (fd.reaction_at_energy(f, x, curve)[0] for x in share)
    cap = res.capacity_knm
    p = None if f.hull_pressure_kpa is None else f.hull_pressure_kpa * rf
    return OneOrTwo(s, a, gap, e, d_e, dr, a_e, a_r, one, gap - governing,
                    None if r1 is None else r1 * rf, None if r2a is None else r2a * rf,
                    None if r2a is None or r2b is None else (r2a + r2b) * rf, e / cap, max(share) / cap, share, p)


# --------------------------------------------------------------------------
# 8.7 Derating
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class Derating:
    rated_energy_knm: float
    rated_reaction_kn: float
    # the case fender as the case derates it
    energy_tolerance: float
    reaction_tolerance: float
    angular_factor: float
    capacity_knm: float
    design_reaction_kn: float
    # the same rating derated as a moulded rubber fender (illustration)
    compound: str
    rubber_tolerance: float
    v_slow_m_s: float
    v_fast_m_s: float
    t_slow_s: float
    t_fast_s: float
    vf_energy: float
    vf_reaction: float
    t_high_c: float
    t_low_c: float
    tf_energy: float
    tf_reaction: float
    rubber_capacity_knm: float
    rubber_reaction_kn: float
    utilisation_case: float
    utilisation_rubber: float


def derating(res, block: dict) -> Derating:
    """The derating chain of the base fender as the case gives it, and the same
    rating derated as if it were a moulded rubber fender: velocity factor at the
    slowest credible velocity for the minimum energy and at the design velocity
    for the maximum reaction, temperature factor at the highest and lowest site
    temperatures (TFADM pp. 30, 35, 39-40)."""
    f = res.base_fender
    fac = res.design.factors
    dr = rated_deflection_m(f)
    if dr is None:
        raise ValueError("the base fender needs a diameter and a rated deflection for the derating example")
    compound = block.get("compound", "blend")
    tol = float(block.get("rubber_tolerance", 0.10))
    v_fast = res.selected.velocity_m_s.value
    v_slow = float(res.case["sweeps"]["velocity_m_s"]["low"])
    t_slow = fd.compression_time_s(dr * 1000.0, v_slow)
    t_fast = fd.compression_time_s(dr * 1000.0, v_fast)
    vf_e = fd.velocity_factor(t_slow, compound, use="energy")
    vf_r = fd.velocity_factor(t_fast, compound, use="reaction")
    lo, hi = (float(x) for x in block["temperature_range_c"])
    tf_e = fd.temperature_factor(hi, compound)
    tf_r = fd.temperature_factor(lo, compound)
    rub = fd.design_performance(f, energy_tolerance=tol, reaction_tolerance=tol,
                                angular_factor=fac["angular_factor"], velocity_factor_energy=vf_e,
                                velocity_factor_reaction=vf_r, temperature_factor_energy=tf_e,
                                temperature_factor_reaction=tf_r)
    per = res.energy_per_fender_knm
    div = res.selected.capacity_divisor  # WG211 gamma_m; 1.0 for the other methods
    return Derating(f.rated_energy_knm, f.reaction_kn, fac["energy_tolerance"], fac["reaction_tolerance"],
                    fac["angular_factor"], res.design.energy_knm, res.design.reaction_kn, compound, tol,
                    v_slow, v_fast, t_slow, t_fast, vf_e, vf_r, hi, lo, tf_e, tf_r, rub.energy_knm,
                    rub.reaction_kn, per / (res.design.energy_knm / div), per / (rub.energy_knm / div))


# --------------------------------------------------------------------------
# 8.8 Pneumatic fenders
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class PneumaticRow:
    fender_id: str
    diameter_mm: float
    length_mm: float
    internal_pressure_kpa: float | None
    rated_energy_knm: float
    reaction_kn: float
    hull_pressure_kpa: float | None
    energy_per_volume: float
    is_base: bool


def pneumatic_rows(res) -> list[PneumaticRow]:
    """Pneumatic rows of the catalogue with the energy per unit of envelope
    volume (kNm per m3 of the cylinder D x L), to show the effect of the initial
    internal pressure at a similar size."""
    out = []
    for f in res.catalogue:
        if f.fender_type != "pneumatic" or f.diameter_mm is None or f.length_mm is None:
            continue
        vol = math.pi / 4.0 * (f.diameter_mm / 1000.0) ** 2 * (f.length_mm / 1000.0)
        out.append(PneumaticRow(f.fender_id, f.diameter_mm, f.length_mm, f.internal_pressure_kpa,
                                f.rated_energy_knm, f.reaction_kn, f.hull_pressure_kpa,
                                f.rated_energy_knm / vol, f.fender_id == res.base_fender.fender_id))
    return out


#: PIANC WG33 (2002) Table 6.5.2, vessel-to-vessel closing velocities in good weather:
#: (displacement from t, to t or None, low m/s, high m/s).
STS_CLOSING_VELOCITY = (
    (500.0, 8_000.0, 0.30, 0.50), (10_000.0, 45_000.0, 0.25, 0.40), (50_000.0, 85_000.0, 0.20, 0.30),
    (100_000.0, 200_000.0, 0.20, 0.25), (330_000.0, None, 0.15, 0.25),
)


def sts_closing_velocity(displacement_t: float) -> tuple[float, float, float, float | None] | None:
    """(low, high, band from, band to) of PIANC 2002 Table 6.5.2 for a displacement; None
    where the displacement falls between the printed bands (the table is not interpolated)."""
    for lo, hi, v1, v2 in STS_CLOSING_VELOCITY:
        if displacement_t >= lo and (hi is None or displacement_t <= hi):
            return v1, v2, lo, hi
    return None


@dataclass(frozen=True)
class CurveCheck:
    curve: str
    integral_knm: float
    rated_energy_knm: float
    difference_pct: float
    tabulated_mid_pct: float
    integral_mid_pct: float
    mid_deflection_pct: float


def curve_consistency(res) -> CurveCheck | None:
    """Energy of the case curve against the integral of its reaction over deflection
    (trapezoid rule), scaled by the base fender: diameter x rated reaction. A vendor table
    whose energy column departs from the integral of its reaction column is queried."""
    c, f = res.curve, res.base_fender
    if c is None or f.diameter_mm is None:
        return None
    dmax = f.diameter_mm / 1000.0
    pts = c.points
    cum = [0.0]
    for (d0, r0, _), (d1, r1, _) in zip(pts, pts[1:]):
        cum.append(cum[-1] + (d1 - d0) / 100.0 * dmax * (r0 + r1) / 200.0 * f.reaction_kn)
    i100 = next(i for i, p in enumerate(pts) if p[2] >= 100.0)
    mid = min(range(1, i100), key=lambda i: abs(pts[i][2] - 50.0)) if i100 > 1 else i100
    integ = cum[i100]
    return CurveCheck(c.name, integ, f.rated_energy_knm, (integ / f.rated_energy_knm - 1.0) * 100.0,
                      pts[mid][2], cum[mid] / f.rated_energy_knm * 100.0, pts[mid][0])


def ship_to_ship_mass_t(m1_t: float, cm1: float, m2_t: float, cm2: float) -> float:
    """Equivalent mass of two floating bodies in contact (ship-to-ship, or a
    ship against a floating berth): (M1 Cm1 x M2 Cm2) / (M1 Cm1 + M2 Cm2)."""
    a, b = m1_t * cm1, m2_t * cm2
    if not (a > 0 and b > 0):
        raise ValueError("masses and added-mass factors must be positive")
    return a * b / (a + b)


@dataclass(frozen=True)
class FloatingBerth:
    berth_mass_t: float
    berth_cm: float
    ship_mass_t: float
    ship_cm: float
    equivalent_mass_t: float
    energy_ratio: float
    design_energy_fixed_knm: float
    design_energy_floating_knm: float


def floating_berth(res, berth_mass_t: float, berth_cm: float) -> FloatingBerth:
    """Design energy if the berth were a floating body of ``berth_mass_t`` free to
    move in sway: the ship's virtual mass M C_m is replaced by the equivalent
    mass of the two bodies (the selected method's other terms held)."""
    cm = res.selected.cm.value
    m = res.ship.displacement_t
    meq = ship_to_ship_mass_t(m, cm, berth_mass_t, berth_cm)
    ratio = meq / (m * cm)
    e = res.selected.design_energy_knm
    return FloatingBerth(berth_mass_t, berth_cm, m, cm, meq, ratio, e, e * ratio)
