# ABOUTME: Pile axial load-displacement by integrating t-z and Q-z springs along the pile (#7316).
# ABOUTME: Tip-up marching of a compressible pile; head displacement at a given head load.
"""Axial load-displacement of a single pile from its t-z and Q-z springs.

The pile is an axial bar of stiffness EA (kN), embedded below the mudline and
resisted by shaft springs (t-z, kPa against displacement) on each segment and
a tip spring (Q-z, kN against displacement). Compression and downward
displacement are positive.

Method (load-transfer marching from the tip): choose a tip displacement
``z_b``; the tip carries ``Q(z_b)``. Going up one element of length h, the
axial force grows by the mobilised shaft friction ``t(z_mid) p h`` and the
displacement grows by the elastic shortening ``(P_bottom + P_top) / 2 * h / EA``.
On a two-point t-z spring (linear rise, then a plateau) the rising branch
is integrated exactly from the hyperbolic solution of EA w'' = k p w and the
element is split where the spring yields, so the result does not depend on
the element length. Other springs use the midpoint displacement, iterated to
convergence; an element too long for it to converge is refused.
The head load and displacement at each chosen tip displacement give one point of the
load-displacement curve, so the curve is traced without a stiffness matrix
and follows a softening (clay residual) branch.

Free length: an optional unsupported length ``free_length_m`` above the
mudline carries the head load without soil resistance and shortens by
``P L_f / EA`` (an axial bar in series with the embedded pile, same EA). The
result gives both ``mudline_displacement_m`` and ``head_displacement_m``.

Comparator: for linear springs t = k z and Q = K_b z the governing equation
EA w'' = k p w gives the head stiffness
P/w = EA lam (Omega + tanh(lam L)) / (1 + Omega tanh(lam L)),
lam = sqrt(k p / EA), Omega = K_b / (EA lam); the tests check the solver
against it.

The springs come from :mod:`digitalmodel.geotechnical.pile_load_transfer`
(API RP 2GEO (2011) Sec. 8.4). Not covered: cyclic degradation, residual driving stresses, group effects and tension
loading (tension capacity is not established in this package).
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.geotechnical.pile_axial_cases import DEFAULT_CATALOGUE
from digitalmodel.geotechnical.pile_load_transfer import _checked_curve, _interpolate, case_load_transfer

METHOD = ("Load-transfer marching from the tip over t-z and Q-z springs; "
          "springs by API RP 2GEO (2011) Sec. 8.4")
_MAX_ITERATIONS = 200
_TOLERANCE_M = 1e-14
_LOAD_MATCH_REL = 1e-9


def _curve(name: str, points: Any) -> list[tuple[float, float]]:
    values = validate.non_negative_values(name, points)
    if values.ndim != 2 or values.shape[0] < 1 or values.shape[1] != 2:
        raise ValueError(f"{name} must be (displacement, resistance) pairs")
    return _checked_curve(values)


def _tip_displacements(values: Any) -> list[float]:
    out = [validate.positive("tip_displacements_m", value) for value in values]
    if not out or any(b <= a for a, b in zip(out, out[1:])):
        raise ValueError("tip_displacements_m must be positive and increasing")
    return out


def _linear_elastic_step(curve: list[tuple[float, float]], p: float, ea: float, h: float,
                         force: float, z: float) -> tuple[float, float, float] | None:
    """Exact march over the rising branch of a two-point t-z spring.

    On ``t = a + k z`` (k > 0) the element obeys EA w'' = k p w with
    w = z + a / k, so from the element bottom (w0, F) the solution is
    w(x) = w0 cosh(lam x) + b sinh(lam x), F(x) = EA lam (w0 sinh + b cosh),
    lam = sqrt(k p / EA), b = F / (EA lam). The spring yields where w reaches
    w_y = z_y + a / k, at x_y = ln((w_y + sqrt(w_y^2 - w0^2 + b^2)) / (w0 + b)) / lam,
    and there F_y = EA lam sqrt(w_y^2 - w0^2 + b^2). The step covers
    min(h, x_y) whatever the element length; the plateau above x_y is constant
    friction, which the midpoint iteration then integrates exactly.

    Returns ``(length, force_top, z_top)``, or None when the curve is not two
    points rising from a non-negative intercept or ``z`` is not on its rising branch.
    """
    if len(curve) != 2:
        return None
    (z_0, t_0), (z_y, t_y) = curve
    if not (z_0 <= z < z_y) or t_0 < 0.0 or t_y <= t_0:
        return None
    k = (t_y - t_0) / (z_y - z_0)
    shift = (t_0 - k * z_0) / k
    w0 = z + shift
    w_y = z_y + shift
    lam = math.sqrt(k * p / ea)
    b = force / (ea * lam)
    if w0 + b <= 0.0:
        return h, force, z
    root = math.sqrt(w_y * w_y - w0 * w0 + b * b)
    crossing = math.log((w_y + root) / (w0 + b)) / lam
    if crossing < h:
        return crossing, ea * lam * root, z_y
    x = lam * h
    w = w0 * math.cosh(x) + b * math.sinh(x)
    force_top = ea * lam * (w0 * math.sinh(x) + b * math.cosh(x))
    return h, force_top, min(w - shift, z_y)


def _march(segments: list[dict[str, Any]], tip: list[tuple[float, float]],
           ea: float, tip_displacement: float, free_length: float = 0.0) -> dict[str, Any]:
    """Head load and displacement for one tip displacement (segments top to bottom)."""
    force = _interpolate(tip, tip_displacement)
    tip_force = force
    z = tip_displacement
    shaft = 0.0
    for segment in reversed(segments):
        h = segment["thickness_m"]
        p = segment["perimeter_m"]
        curve = segment["tz_kpa"]
        elastic = _linear_elastic_step(curve, p, ea, h, force, z)
        if elastic is not None:
            length, force_top, z_top = elastic
            shaft += force_top - force
            force, z = force_top, z_top
            h -= length
            if h <= 0.0:
                continue
        z_mid = z
        for _ in range(_MAX_ITERATIONS):
            friction = _interpolate(curve, z_mid) * p * h
            z_top = z + (2.0 * force + friction) / 2.0 * h / ea
            new_mid = 0.5 * (z + z_top)
            if abs(new_mid - z_mid) <= _TOLERANCE_M + 1e-12 * abs(new_mid):
                z_mid = new_mid
                break
            z_mid = new_mid
        else:
            raise RuntimeError("element displacement did not converge; "
                               "use shorter segments")
        friction = _interpolate(curve, z_mid) * p * h
        z = z + (2.0 * force + friction) / 2.0 * h / ea
        force += friction
        shaft += friction
    return {"tip_displacement_m": tip_displacement, "tip_kn": tip_force,
            "shaft_kn": shaft, "head_load_kn": force, "mudline_displacement_m": z,
            "head_displacement_m": z + force * free_length / ea}


def load_displacement_curve(
    segments: list[dict[str, Any]],
    tip_qz_kn: list[tuple[float, float]],
    axial_stiffness_kn: float,
    tip_displacements_m: list[float] | None = None,
    free_length_m: float = 0.0,
) -> dict[str, Any]:
    """Head load-displacement points of a pile.

    Args:
        segments: Pile elements from the head (mudline) down, each with
            ``thickness_m``, ``perimeter_m`` and ``tz_kpa`` (displacement m,
            unit friction kPa) points.
        tip_qz_kn: Tip (displacement m, resistance kN) points.
        axial_stiffness_kn: EA of the pile (kN); the caller gives it, there is
            no default material or section.
        tip_displacements_m: Increasing tip displacements to evaluate. Default:
            40 points spaced logarithmically from 1e-3 to 1 times the last
            ordinate of the tip curve.
        free_length_m: Unsupported pile length above the mudline (m), with
            the same EA and no soil resistance. Default 0 (head at mudline).

    Accepted inputs: ``axial_stiffness_kn``, every ``thickness_m``,
    ``perimeter_m`` and tip displacement finite and positive; ``free_length_m``
    finite and not negative; every spring a list of at least two finite,
    non-negative (displacement, resistance) pairs starting at (0, 0)
    with strictly increasing displacement. Python or NumPy real
    scalars are accepted; booleans, NaN, None, text, complex, masked and
    time values are refused (``digitalmodel.common.validate``).

    Returns:
        ``points`` (tip, mudline and head displacement m, tip, shaft and head load kN),
        ``peak_head_load_kn``, ``method`` and the ``model`` inputs used.
    """
    ea = validate.positive("axial_stiffness_kn", axial_stiffness_kn)
    free = validate.non_negative("free_length_m", free_length_m)
    if not segments:
        raise ValueError("segments must not be empty")
    segments = [{**segment,
                 "thickness_m": validate.positive("thickness_m", segment["thickness_m"]),
                 "perimeter_m": validate.positive("perimeter_m", segment["perimeter_m"]),
                 "tz_kpa": _curve("tz_kpa", segment["tz_kpa"])} for segment in segments]
    tip_qz_kn = _curve("tip_qz_kn", tip_qz_kn)
    if tip_displacements_m is None:
        last = tip_qz_kn[-1][0]
        tip_displacements_m = [last * 10.0 ** (-3.0 + 3.0 * i / 39) for i in range(40)]
    tips = _tip_displacements(tip_displacements_m)
    points = [_march(segments, tip_qz_kn, ea, z, free) for z in tips]
    return {
        "points": points,
        "peak_head_load_kn": max(point["head_load_kn"] for point in points),
        "method": METHOD,
        "model": {"segments": segments, "tip_qz_kn": tip_qz_kn, "axial_stiffness_kn": ea,
                  "free_length_m": free},
    }


def _softening_brackets(segments, tip, ea, samples):
    """Propagate spring knots from the tip, using the element law of the march.

    Midpoint elements are affine between knots. A two-point rising spring
    can yield partway along an element. Above it, locate knots by marching
    the lower pile again, since interpolation then misses the yield front.

    Inputs checked by head_displacement_at_load have finite positive stiffness,
    element lengths and perimeters, nonnegative spring pairs increasing in
    displacement from the origin, and increasing positive finite tip motions.
    """
    tip_z, tip_q = np.asarray(tip).T
    tips = np.union1d(tip_z[tip_z < samples[-1]], samples)
    force = np.interp(tips, tip_z, tip_q)
    z = tips
    nonlinear = False
    for index in reversed(range(len(segments))):
        segment = segments[index]
        h = segment["thickness_m"]
        area = segment["perimeter_m"] * h
        curve = segment["tz_kpa"]
        bilinear = len(curve) == 2 and curve[-1][1] > 0
        mid, friction = np.asarray(curve).T
        # A bilinear spring is fully yielded when its bottom reaches z_y.
        # Only midpoint springs need the transformation
        # z_bottom + F_bottom h/(2EA) = z_mid - t(z_mid) p h²/(4EA).
        compliance = 0.0 if bilinear else h / (2 * ea)
        bottom = z + force * compliance
        knots = mid - friction * area * compliance / 2
        if np.any(np.diff(knots) <= 0):
            raise ValueError("ambiguous spring branch, use shorter segments")
        # The element law must be invertible, but bottom can reverse after
        # softening. Split each interval in either direction. Flat
        # intervals and contacts at existing endpoints need no extra knot.
        left, right = bottom[:-1], bottom[1:]
        lower, upper = np.minimum(left, right), np.maximum(left, right)
        crossings = []
        for knot in knots:
            i = np.flatnonzero((lower < knot) & (knot < upper))
            if nonlinear and i.size:
                lower_pile = segments[index + 1:]
                roots = []
                for j in i:
                    lo, hi = float(tips[j]), float(tips[j + 1])
                    increasing = left[j] < right[j]
                    for _ in range(_MAX_ITERATIONS):
                        trial = (lo + hi) / 2
                        if trial == lo or trial == hi:
                            break
                        state = _march(lower_pile, tip, ea, trial)
                        value = state["mudline_displacement_m"] + state["head_load_kn"] * compliance
                        if (value < knot) == increasing:
                            lo = trial
                        else:
                            hi = trial
                    roots.append(hi)
                crossings.append(roots)
            elif i.size:
                fraction = (knot - left[i]) / (right[i] - left[i])
                crossings.append(tips[i] + fraction * (tips[i + 1] - tips[i]))
        refined = np.unique(np.concatenate([tips, *crossings])) if crossings else tips
        nonlinear = nonlinear or bilinear
        if nonlinear:
            tips = refined
            lower_pile = segments[index:]
            states = [_march(lower_pile, tip, ea, float(t)) for t in tips]
            z = np.array([state["mudline_displacement_m"] for state in states])
            force = np.array([state["head_load_kn"] for state in states])
            continue
        z = np.interp(refined, tips, z)
        force = np.interp(refined, tips, force)
        shaft = area * np.interp(z + force * h / (2 * ea), knots, friction)
        z = z + (2 * force + shaft) * h / (2 * ea)
        force = force + shaft
        tips = refined
    return tips.tolist(), force.tolist()


def head_displacement_at_load(result: dict[str, Any], head_load_kn: float) -> dict[str, Any]:
    """Head displacement at one compressive head load, on the rising branch.

    For softening springs, include intervening spring knots before selecting
    the first load bracket. Within that bracket the tip displacement
    is bisected until the head load matches. A load above the highest traced
    head load returns status ``not established``: the load-displacement
    curve does not reach it in the traced range.

    The answer is ``established`` only when the head load reached matches the
    target to a relative 1e-9 (``math.isclose``). Otherwise it is ``not
    established`` with ``reached_head_load_kn``. The bisection stops on a
    relative bracket width (1e-13 of the upper tip displacement) with no
    absolute floor, so a small head load on a compressible pile (large lam L,
    lam = sqrt(k p / EA), k the initial t-z slope), where the upper shaft
    carries the load with the tip almost at rest (1e-17 m in the #8324 case),
    is still resolved. The 1e-9 check is a guard for the most compressible
    piles, where the tip displacement needed is below what 200 halvings of
    the bracket reach (about 1e-125 m at lam = 2 /m over 150 m).

    ``result`` is a trace from ``load_displacement_curve`` with the same
    model domain, increasing positive tip motions and finite nonnegative
    sampled loads. ``head_load_kn`` must be a
    finite positive real scalar (Python or NumPy);
    booleans, NaN, None, text, complex and time values are refused.
    """
    target = validate.positive("head_load_kn", head_load_kn)
    model = result["model"]
    free = validate.non_negative("free_length_m", model.get("free_length_m", 0.0))
    ea = validate.positive("axial_stiffness_kn", model["axial_stiffness_kn"])
    tip = _curve("tip_qz_kn", model["tip_qz_kn"])
    segments = [{"thickness_m": validate.positive("thickness_m", s["thickness_m"]),
                 "perimeter_m": validate.positive("perimeter_m", s["perimeter_m"]),
                 "tz_kpa": _curve("tz_kpa", s["tz_kpa"])} for s in model["segments"]]
    if not segments:
        raise ValueError("segments must not be empty")
    points = result["points"]
    samples = _tip_displacements([point["tip_displacement_m"] for point in points])
    loads = [validate.non_negative("head_load_kn", point["head_load_kn"]) for point in points]
    if any(a[1] > b[1] for segment in segments
           for a, b in zip(segment["tz_kpa"], segment["tz_kpa"][1:])):
        samples, loads = _softening_brackets(segments, tip, ea, samples)
    peak = max(loads)
    if target > peak:
        return {"status": "not established", "head_load_kn": target,
                "head_displacement_m": None,
                "reason": (f"load exceeds the peak traced head load "
                           f"{peak:.1f} kN")}
    low = 0.0
    high = None
    for displacement, load in zip(samples, loads):
        if load >= target:
            high = displacement
            break
        low = displacement
    for _ in range(200):
        mid = 0.5 * (low + high)
        trial = _march(segments, tip, ea, mid, free)
        if trial["head_load_kn"] < target:
            low = mid
        else:
            high = mid
        if high - low <= 1e-13 * high:
            break
    answer = _march(segments, tip, ea, high, free)
    reached = answer["head_load_kn"]
    if not math.isclose(reached, target, rel_tol=_LOAD_MATCH_REL):
        return {"status": "not established", "head_load_kn": target,
                "head_displacement_m": None, "reached_head_load_kn": reached,
                "reason": (f"the march from the tip reaches {reached:.1f} kN, not the "
                           f"target; the pile is too compressible for this load "
                           f"(check the element length against lam = sqrt(k p / EA))")}
    answer["status"] = "established"
    return answer


def case_load_displacement(
    case: dict[str, Any],
    axial_stiffness_kn: float,
    residual_ratio: float | None = None,
    subdivisions: int = 4,
    tip_displacements_m: list[float] | None = None,
    catalogue_directory: str | Path = DEFAULT_CATALOGUE,
    free_length_m: float = 0.0,
) -> dict[str, Any]:
    """Load-displacement curve of one solver-neutral case spec.

    The springs are those of :func:`pile_load_transfer.case_load_transfer`;
    each soil slice is split into ``subdivisions`` elements. ``residual_ratio``
    is required for clay (0.70 to 0.90, API RP 2GEO Sec. 8.4). ``free_length_m``
    is the unsupported length above the mudline (see the module notes).
    """
    if isinstance(subdivisions, bool) or not isinstance(subdivisions, int) or subdivisions < 1:
        raise ValueError("subdivisions must be a positive integer")
    transfer = case_load_transfer(case, residual_ratio, catalogue_directory)
    perimeter = math.pi * case["geometry"]["outer_diameter_m"]
    segments = []
    for layer in transfer["slices"]:
        h = layer["thickness_m"] / subdivisions
        segments.extend({"thickness_m": h, "perimeter_m": perimeter, "tz_kpa": layer["tz_kpa"]}
                        for _ in range(subdivisions))
    result = load_displacement_curve(segments, transfer["tip"]["qz_kn"], axial_stiffness_kn,
                                     tip_displacements_m, free_length_m)
    result["case_id"] = case["case_id"]
    result["tip_basis"] = transfer["tip"]["tip_basis"]
    result["method"] = f"{METHOD}; {transfer['method']}"
    return result
