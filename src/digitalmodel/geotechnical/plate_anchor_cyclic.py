"""Plate anchor cyclic loading factor and design resistance, DNV-RP-E302 (December 2002) (#7320).

Builds on the static resistance Rs of ``plate_anchors`` (Sec. 3.2.1-3.2.4).

- Ucy, Sec. 3.2.5.1: Ucy,Drammen = a0 + a1 x + a2 x^2 + a3 x^3 with x = tau_a / su,D,
  Eq. (3.11); a0..a3 from ln(Neqv), Eq. (3.13); Ucy0,Drammen = a0, Eq. (3.12).
  The printed Eq. (3.13) shows "-05795" for the a2 slope; -0.5795 is the reading
  that reproduces Figure 3-4 (peak about 1.49 near x = 0.55 for Neqv = 3).
- OCR, Sec. 3.2.5.2: KOCR = 1 - B (2 / pi) arctan[A (OCR - 1)], Eq. (3.16), with
  A = 0.359 exp(-0.543 x) and B = 0.429 ln[1 + 1.496 (1 - x)]. The printed A shows
  "0543" and a lower-case "a" inside the arctan; 0.543 and A reproduce Figure 3-5
  (0.945 at OCR = 40 for x = 0.9, 0.775 for x = 0.5). OCR from the DSS strength
  ratio, Eq. (3.15), with m = 0.82 given there for guidance.
- Characteristic Ucy, Sec. 3.2.5.3: Eq. (3.19)
  Ucy = KOCR Ucy,Drammen [(Ucy0 / Ucy0,Drammen)(1 - x) + x], with x = (Td,mean / Td) Ucy,
  Eq. (3.18), iterated to a fixed point (Steps 1-5). Ucy0 is the clay's own mean
  Ucy in purely two-way cyclic loading; it is an input, never a default. Every root of
  g(x) = x - (Td,mean / Td) Ucy(x) on [0, 1] is isolated first with interval bounds on g
  and g'; Ucy is given only when exactly one root exists, because the RP gives no rule
  to choose between several.
- Design, Sec. 3.3: Rd = Rs Ucy / gamma_m, Eq. (3.20); Rd - Td >= 0, Eq. (3.21);
  minimum depth for one layer, Eq. (3.24). Td = TC,mean gamma_mean + TC,dyn gamma_dyn,
  Eq. (2.2). Partial factors from Table 3-1.

Not covered: the guidance that Ucy = 1.0 is normally on the safe side (Sec. 3.2.5.1
Guidance Note) is a choice for the user, not applied here; keying loss remains not
established. Units: kN, kPa, m.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from numbers import Integral

from digitalmodel.common.validate import finite, in_range, non_negative, positive

SOURCE = "DNV-RP-E302 (December 2002)"
# Eq. (3.13): (slope on ln Neqv, intercept) for a0, a1, a2, a3.
DRAMMEN_COEFFICIENTS = ((-0.1401, 1.2415), (0.0995, 1.0588), (-0.5795, 0.3426), (0.6170, -1.6048))
# Figure 3-4 plots Neqv = 3, 6, 10 and 25 (assumed: the figure was not checked
# against the published RP; see NEQV_LIMIT_SOURCE).
NEQV_PLOTTED = (3.0, 25.0)
# The upper limit Neqv <= 25 is a screening limit of this module, not a rule of
# the RP. Its link to Figure 3-4 is assumed pending a check of that figure.
NEQV_LIMIT_SOURCE = ("screening limit Neqv <= 25, the largest count taken as plotted in "
                     "DNV-RP-E302 (December 2002) Figure 3-4 (assumed, figure not verified)")
OCR_EXPONENT_GUIDANCE = 0.82
# Table 3-1: (gamma_mean, gamma_dyn, gamma_m) by (limit state, consequence class).
PARTIAL_FACTORS = {
    ("ULS", 1): (1.10, 1.50, 1.40),
    ("ULS", 2): (1.40, 2.10, 1.40),
    ("ALS", 1): (1.00, 1.10, 1.00),
    ("ALS", 2): (1.00, 1.25, 1.30),
}
_MAX_ITERATIONS = 500
_TOLERANCE = 1e-13
# Root isolation: boxes narrower than this that still may hold a root without a sign
# of g' are not resolved (a tangent or near-double root); the box budget bounds the work.
_MIN_BOX_WIDTH = 1e-12
_MAX_BOXES = 50_000
# Outward pad on every interval bound of g and g' (|g| <= about 2 on the domain, so
# floating-point error is below 1e-14).
_PAD = 1e-12
# a0 = Ucy0,Drammen of Eq. (3.12) is positive only for ln Neqv < 1.2415 / 0.1401.
NEQV_MAX = math.exp(DRAMMEN_COEFFICIENTS[0][1] / -DRAMMEN_COEFFICIENTS[0][0])


def _at_least_one(name: str, value: float) -> float:
    number = finite(name, value)
    if number < 1.0:
        raise ValueError(f"{name} must be at least 1, got {number!r}")
    return number


def _neqv(neqv: float) -> float:
    # Screening limit: the largest count taken as plotted in Fig. 3-4 (assumed,
    # NEQV_LIMIT_SOURCE).
    # Beyond it the reference a0 tends to zero and the correction diverges.
    return in_range("neqv", neqv, 1.0, NEQV_PLOTTED[1])


def _tau_ratio(tau_ratio: float) -> float:
    return in_range("tau_ratio", tau_ratio, 0.0, 1.0)


def drammen_coefficients(neqv: float) -> tuple[float, float, float, float]:
    """a0, a1, a2, a3 of Eq. (3.13) for 1 to 25 equivalent cycles."""
    log_n = math.log(_neqv(neqv))
    return tuple(slope * log_n + intercept for slope, intercept in DRAMMEN_COEFFICIENTS)


def ucy_drammen(neqv: float, tau_ratio: float) -> float:
    """Ucy,Drammen of Eq. (3.11) for 1 <= Neqv <= 25 and 0 <= tau_a / su,D <= 1."""
    a0, a1, a2, a3 = drammen_coefficients(neqv)
    x = _tau_ratio(tau_ratio)
    return a0 + a1 * x + a2 * x * x + a3 * x ** 3


def ocr_adjustment_factor(ocr: float, tau_ratio: float) -> float:
    """KOCR of Eq. (3.16) for OCR >= 1 and 0 <= tau_a / su,D <= 1."""
    ocr_value = _at_least_one("ocr", ocr)
    x = _tau_ratio(tau_ratio)
    a = 0.359 * math.exp(-0.543 * x)
    b = 0.429 * math.log(1.0 + 1.496 * (1.0 - x))
    return 1.0 - b * (2.0 / math.pi) * math.atan(a * (ocr_value - 1.0))


def ocr_from_strength_ratio(
    su_d_overconsolidated_kpa: float, su_d_normally_consolidated_kpa: float,
    m: float = OCR_EXPONENT_GUIDANCE,
) -> float:
    """OCR = [(su,D)OCR / (su,D)OCR=1]^(1/m), Eq. (3.15); m = 0.82 is the guidance value."""
    ratio = positive("su_d_overconsolidated_kpa", su_d_overconsolidated_kpa) / positive(
        "su_d_normally_consolidated_kpa", su_d_normally_consolidated_kpa)
    return ratio ** (1.0 / positive("m", m))


def cyclic_loading_factor(neqv: float, tau_ratio: float, *, ucy0: float, ocr: float = 1.0) -> float:
    """Ucy of Eq. (3.19) at a given tau_a / su,D; Ucy0 > 0 is the clay's two-way mean Ucy."""
    x = _tau_ratio(tau_ratio)
    u0 = positive("ucy0", ucy0)
    a0 = drammen_coefficients(neqv)[0]
    return ocr_adjustment_factor(ocr, x) * ucy_drammen(neqv, x) * ((u0 / a0) * (1.0 - x) + x)


def _imul(a: tuple[float, float], b: tuple[float, float]) -> tuple[float, float]:
    products = (a[0] * b[0], a[0] * b[1], a[1] * b[0], a[1] * b[1])
    return min(products), max(products)


def _iadd(*terms: tuple[float, float]) -> tuple[float, float]:
    return sum(t[0] for t in terms), sum(t[1] for t in terms)


def _iscale(k: float, a: tuple[float, float]) -> tuple[float, float]:
    return (k * a[0], k * a[1]) if k >= 0.0 else (k * a[1], k * a[0])


def _pad(a: tuple[float, float]) -> tuple[float, float]:
    eps = _PAD * (1.0 + max(abs(a[0]), abs(a[1])))
    return a[0] - eps, a[1] + eps


def _g_bounds(low: float, high: float, ratio: float, coefficients: tuple[float, ...],
              c: float, m: float) -> tuple[tuple[float, float], tuple[float, float]]:
    """Enclosures of g and g' on [low, high] within [0, 1] (all terms of Eq. (3.19))."""
    a0, a1, a2, a3 = coefficients
    x = (low, high)
    x2 = (low * low, high * high)
    x3 = (low ** 3, high ** 3)
    ud = _iadd((a0, a0), _iscale(a1, x), _iscale(a2, x2), _iscale(a3, x3))
    dud = _iadd((a1, a1), _iscale(2.0 * a2, x), _iscale(3.0 * a3, x2))
    lin = _iadd((c, c), _iscale(1.0 - c, x))
    # A and B of Eq. (3.16) both fall with x; arctan rises with A (m = OCR - 1 >= 0).
    a = (0.359 * math.exp(-0.543 * high), 0.359 * math.exp(-0.543 * low))
    d = (1.0 + 1.496 * (1.0 - high), 1.0 + 1.496 * (1.0 - low))
    b = (0.429 * math.log(d[0]), 0.429 * math.log(d[1]))
    t = (math.atan(a[0] * m), math.atan(a[1] * m))
    k = _iadd((1.0, 1.0), _iscale(-2.0 / math.pi, _imul(b, t)))
    db = _iscale(-0.429 * 1.496, (1.0 / d[1], 1.0 / d[0]))
    da = _iscale(-0.543, a)
    inv = (1.0 / (1.0 + (a[1] * m) ** 2), 1.0 / (1.0 + (a[0] * m) ** 2))
    dt = _iscale(m, _imul(da, inv))
    dk = _iscale(-2.0 / math.pi, _iadd(_imul(db, t), _imul(b, dt)))
    u = _imul(_imul(k, ud), lin)
    du = _iadd(_imul(_imul(dk, ud), lin), _imul(_imul(k, dud), lin),
               _iscale(1.0 - c, _imul(k, ud)))
    g = _iadd(x, _iscale(-ratio, u))
    dg = _iadd((1.0, 1.0), _iscale(-ratio, du))
    return _pad(g), _pad(dg)


def cyclic_loading_factor_roots(
    *, design_mean_tension_kn: float, design_tension_kn: float, neqv: float, ucy0: float,
    ocr: float = 1.0,
) -> list[float]:
    """Every tau_a / su,D in [0, 1] that solves Eqs. (3.18)-(3.19), in ascending order.

    Roots of g(x) = x - (Td,mean / Td) Ucy(x) are isolated by splitting [0, 1] into boxes:
    a box is dropped when the interval bound of g excludes 0, and holds at most one root
    when the bound of g' excludes 0 (the root then exists if g changes sign or is 0 at an
    end). Domain: 0 <= Td,mean <= Td, Td > 0 (kN); 1 <= Neqv < NEQV_MAX (about 7,051,
    where Ucy0,Drammen = a0 of Eq. (3.12) reaches 0); Ucy0 > 0; OCR >= 1.
    Raises ValueError when a box narrower than 1e-12 may hold a root and g' has no sign
    there (a tangent or near-double root), or the box budget runs out: the count of
    roots, and so Ucy, is then not established.
    """
    td = positive("design_tension_kn", design_tension_kn)
    td_mean = non_negative("design_mean_tension_kn", design_mean_tension_kn)
    if td_mean > td:
        raise ValueError(f"design_mean_tension_kn {td_mean} must not exceed design_tension_kn {td}")
    neqv_value = _neqv(neqv)
    if neqv_value >= NEQV_MAX:
        raise ValueError(f"neqv must be below {NEQV_MAX:.1f}, where Ucy0,Drammen of "
                         f"Eq. (3.12) reaches 0, got {neqv_value!r}")
    u0 = positive("ucy0", ucy0)
    ocr_value = _at_least_one("ocr", ocr)
    ratio = td_mean / td
    coefficients = drammen_coefficients(neqv_value)
    c, m = u0 / coefficients[0], ocr_value - 1.0

    def g(x: float) -> float:
        return x - ratio * cyclic_loading_factor(neqv_value, x, ucy0=u0, ocr=ocr_value)

    brackets: list[tuple[float, float]] = []
    stack, boxes = [(0.0, 1.0)], 0
    while stack:
        low, high = stack.pop()
        boxes += 1
        if boxes > _MAX_BOXES:
            raise ValueError("the roots of Eqs. (3.18)-(3.19) in [0, 1] were not isolated within "
                             f"{_MAX_BOXES} boxes: their number, and Ucy, is not established")
        g_box, dg_box = _g_bounds(low, high, ratio, coefficients, c, m)
        if g_box[0] > 0.0 or g_box[1] < 0.0:
            continue
        if dg_box[0] > 0.0 or dg_box[1] < 0.0:
            g_low, g_high = g(low), g(high)
            if min(g_low, g_high) <= 0.0 <= max(g_low, g_high):
                brackets.append((low, high))
            continue
        if high - low < _MIN_BOX_WIDTH:
            raise ValueError(f"near tau_a / su,D = {low:.9f}, g(x) = x - (Td,mean / Td) Ucy(x) "
                             "may touch 0 without crossing (a tangent or near-double root): "
                             "the number of roots of Eqs. (3.18)-(3.19) in [0, 1], and Ucy, "
                             "is not established")
        mid = 0.5 * (low + high)
        stack.extend(((mid, high), (low, mid)))
    brackets.sort()
    merged: list[tuple[float, float]] = []
    for low, high in brackets:
        # A root exactly on a shared box edge is found from both sides: count it once.
        if merged and merged[-1][1] == low and g(low) == 0.0:
            merged[-1] = (merged[-1][0], high)
        else:
            merged.append((low, high))
    roots = []
    for low, high in merged:
        g_low = g(low)
        if g_low == 0.0:
            roots.append(low)
            continue
        if g(high) == 0.0:
            roots.append(high)
            continue
        for _ in range(200):
            mid = 0.5 * (low + high)
            if mid in (low, high):
                break
            if (g(mid) < 0.0) == (g_low < 0.0):
                low = mid
            else:
                high = mid
        roots.append(0.5 * (low + high))
    return roots


@dataclass(frozen=True)
class CyclicLoadingFactor:
    """Characteristic Ucy at the fixed point of Eqs. (3.18) and (3.19)."""

    ucy: float
    tau_ratio: float
    ucy_drammen: float
    kocr: float
    iterations: int
    notes: tuple[str, ...]
    solver: str = "fixed point (Sec. 3.2.5.3 Steps 1-5)"
    uniqueness: str = ""
    locator: str = "Sec. 3.2.5.1 Eqs. (3.11)-(3.13), Sec. 3.2.5.2 Eq. (3.16), Sec. 3.2.5.3 Eqs. (3.18)-(3.19)"
    source: str = SOURCE


def characteristic_cyclic_loading_factor(
    *, design_mean_tension_kn: float, design_tension_kn: float, neqv: float, ucy0: float,
    ocr: float = 1.0,
) -> CyclicLoadingFactor:
    """Characteristic Ucy by the iteration of Sec. 3.2.5.3, starting from Ucy = 1.

    Finite real inputs require 0 <= Td,mean <= Td, Td > 0 (kN),
    1 <= Neqv <= 25, Ucy0 > 0 and OCR >= 1. The upper cycle count is a
    screening limit of this module to avoid extrapolation beyond the plotted
    range; that 25 is the largest count plotted in Figure 3-4 is assumed (the
    figure was not verified; ``NEQV_LIMIT_SOURCE``).
    The roots of g(x) = x - (Td,mean / Td) Ucy(x) on [0, 1] (where Eq. (3.11) is fitted)
    are isolated first by ``cyclic_loading_factor_roots``. Raises ValueError when [0, 1]
    holds no root or more than one, or their number is not established: the RP gives no
    rule to choose a root, and the result is then not established. With one root, the
    fixed-point iteration of the RP is tried; if a trial leaves [0, 1] or it does not
    converge, a bisection on [0, 1] finds that root. Domain: also Neqv < NEQV_MAX.
    """
    td = positive("design_tension_kn", design_tension_kn)
    td_mean = non_negative("design_mean_tension_kn", design_mean_tension_kn)
    if td_mean > td:
        raise ValueError(f"design_mean_tension_kn {td_mean} must not exceed design_tension_kn {td}")
    neqv_value = _neqv(neqv)
    positive("ucy0", ucy0)
    ratio = td_mean / td
    roots = cyclic_loading_factor_roots(
        design_mean_tension_kn=td_mean, design_tension_kn=td, neqv=neqv_value, ucy0=ucy0, ocr=ocr)
    if not roots:
        raise ValueError("no tau_a / su,D in [0, 1] solves Eqs. (3.18)-(3.19): Ucy is not "
                         "established")
    if len(roots) > 1:
        listed = ", ".join(f"{r:.6f}" for r in roots)
        raise ValueError(f"[0, 1] holds more than one root of Eqs. (3.18)-(3.19) ({len(roots)} "
                         f"at tau_a / su,D = {listed}); the RP gives no rule to choose a root "
                         "and Ucy is not established")

    def ucy_at(x: float) -> float:
        return cyclic_loading_factor(neqv_value, x, ucy0=ucy0, ocr=ocr)

    ucy, iteration, solver = None, 0, "fixed point (Sec. 3.2.5.3 Steps 1-5)"
    trial = 1.0
    for iteration in range(1, _MAX_ITERATIONS + 1):
        x = ratio * trial
        if x > 1.0:
            break  # a trial overshoot does not place the solution outside [0, 1]
        updated = ucy_at(x)
        if abs(updated - trial) <= _TOLERANCE * max(1.0, abs(updated)):
            ucy = updated
            break
        trial = updated
    if ucy is None:
        # Bracketed solve of g(x) = x - (Td,mean / Td) Ucy(x) = 0 on [0, 1]; g(0) <= 0.
        solver = "bisection on [0, 1] after the fixed-point iteration left the range"
        low, high = 0.0, 1.0
        if high - ratio * ucy_at(high) < 0.0:
            # g(0) and g(1) share a sign: [0, 1] holds no root or an even number of roots
            # (two found in #7320). The RP gives no rule for choosing one, so none is chosen.
            raise ValueError("g(x) = x - (Td,mean / Td) Ucy(x) has the same sign at "
                             "tau_a / su,D = 0 and 1, so [0, 1] holds no root or more than one "
                             "of Eqs. (3.18)-(3.19); the RP gives no rule to choose a root and "
                             "Ucy is not established")
        for iteration in range(iteration + 1, iteration + 201):
            mid = 0.5 * (low + high)
            if mid - ratio * ucy_at(mid) < 0.0:
                low = mid
            else:
                high = mid
            if high - low <= 1e-15:
                break
        ucy = ucy_at(high)
    x = ratio * ucy
    if x > 1.0 + 1e-12:
        raise ValueError(f"tau_a / su,D = {x:.6f} exceeds 1 at convergence: Ucy is not established")
    x = min(x, 1.0)
    if abs(x - roots[0]) > 1e-9:
        raise ValueError(f"the solve reached tau_a / su,D = {x:.9f}, not the unique root "
                         f"{roots[0]:.9f}: Ucy is not established")
    notes = []
    if not (NEQV_PLOTTED[0] <= neqv_value <= NEQV_PLOTTED[1]):
        notes.append(f"Neqv = {neqv_value:g} is outside the range plotted in Figure 3-4 (3 to 25, assumed)")
    notes.append("Eq. (3.11) is fitted to Drammen clay; Ucy0 sets the clay in question (Eq. (3.19))")
    return CyclicLoadingFactor(
        ucy=ucy, tau_ratio=x, ucy_drammen=ucy_drammen(neqv_value, x),
        kocr=ocr_adjustment_factor(ocr, x), iterations=iteration, notes=tuple(notes),
        solver=solver,
        uniqueness="unique root of Eqs. (3.18)-(3.19) in [0, 1] (interval bounds on g and g')",
    )


def partial_factors(limit_state: str, consequence_class: int) -> tuple[float, float, float]:
    """(gamma_mean, gamma_dyn, gamma_m) of Table 3-1 for ULS or ALS and class 1 or 2."""
    key = (limit_state, consequence_class)
    if (isinstance(consequence_class, bool) or not isinstance(consequence_class, Integral)
            or key not in PARTIAL_FACTORS):
        raise ValueError(f"no Table 3-1 factors for limit state {limit_state!r} and "
                         f"consequence class {consequence_class!r} (ULS or ALS, class 1 or 2)")
    return PARTIAL_FACTORS[key]


@dataclass(frozen=True)
class DesignLineTension:
    """Td of Eq. (2.2), Td,mean = TC,mean gamma_mean, and the Table 3-1 factors."""

    design_tension_kn: float
    design_mean_tension_kn: float
    gamma_mean: float
    gamma_dyn: float
    gamma_m: float
    locator: str = "Eq. (2.2), Table 3-1"
    source: str = SOURCE


def design_line_tension(
    *, mean_tension_kn: float, dynamic_tension_kn: float, limit_state: str, consequence_class: int,
) -> DesignLineTension:
    """Td = TC,mean gamma_mean + TC,dyn gamma_dyn, Eq. (2.2); tensions >= 0 kN."""
    t_mean = non_negative("mean_tension_kn", mean_tension_kn)
    t_dyn = non_negative("dynamic_tension_kn", dynamic_tension_kn)
    g_mean, g_dyn, g_m = partial_factors(limit_state, consequence_class)
    return DesignLineTension(
        design_tension_kn=t_mean * g_mean + t_dyn * g_dyn, design_mean_tension_kn=t_mean * g_mean,
        gamma_mean=g_mean, gamma_dyn=g_dyn, gamma_m=g_m,
    )


@dataclass(frozen=True)
class PlateAnchorDesignCheck:
    """Rd = Rs Ucy / gamma_m against Td, Eqs. (3.20) and (3.21)."""

    design_resistance_kn: float
    characteristic_resistance_kn: float
    design_tension_kn: float
    margin_kn: float
    utilisation: float
    passes: bool
    locator: str = "Sec. 3.3 Eqs. (3.20)-(3.22)"
    source: str = SOURCE


def plate_anchor_design_check(
    *, static_resistance_kn: float, ucy: float, gamma_m: float, design_tension_kn: float,
) -> PlateAnchorDesignCheck:
    """Design check Rd - Td >= 0 with Rd = Rs Ucy / gamma_m; all inputs > 0."""
    rs = positive("static_resistance_kn", static_resistance_kn)
    rc = rs * positive("ucy", ucy)
    rd = rc / positive("gamma_m", gamma_m)
    td = positive("design_tension_kn", design_tension_kn)
    return PlateAnchorDesignCheck(
        design_resistance_kn=rd, characteristic_resistance_kn=rc, design_tension_kn=td,
        margin_kn=rd - td, utilisation=td / rd, passes=rd - td >= 0.0,
    )


def minimum_plate_depth(
    *, design_tension_kn: float, gamma_m: float, bearing_capacity_factor: float,
    shape_factor: float, eta: float, plate_area_m2: float, ucy: float,
    su_seabed_kpa: float, su_gradient_kpa_per_m: float,
) -> float:
    """z_plate >= (1 / k1) [Td gamma_m / (Nc sc eta A Ucy) - su,0], Eq. (3.24), m.

    One clay layer with su = su,0 + k1 z and k1 > 0. Nc depends on z (Sec. 3.2.2), so
    the caller passes the Nc of the depth being checked. A value at or below 0 m means
    the strength at the seabed already meets Td.
    """
    td = positive("design_tension_kn", design_tension_kn)
    capacity_per_kpa = (positive("bearing_capacity_factor", bearing_capacity_factor)
                        * positive("shape_factor", shape_factor)
                        * in_range("eta", eta, 0.0, 1.0, low_inclusive=False)
                        * positive("plate_area_m2", plate_area_m2) * positive("ucy", ucy))
    su0 = non_negative("su_seabed_kpa", su_seabed_kpa)
    k1 = positive("su_gradient_kpa_per_m", su_gradient_kpa_per_m)
    depth = (td * positive("gamma_m", gamma_m) / capacity_per_kpa - su0) / k1
    return finite("minimum plate depth", depth)
