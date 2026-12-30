# ABOUTME: Pile axial load-displacement by integrating t-z and Q-z springs along the pile (#7316).
# ABOUTME: Tip-up marching of a compressible pile; head displacement at a given head load.
"""Axial load-displacement of a single pile from its t-z and Q-z springs.

The pile is an axial bar of stiffness EA (kN), embedded below the mudline and
resisted by shaft springs (t-z, kPa against displacement) on each segment and
a tip spring (Q-z, kN against displacement). Compression and downward
displacement are positive.

Method (load-transfer marching from the tip): choose a tip displacement
``z_b``; the tip carries ``Q(z_b)``. Going up the pile, the force F and displacement z
satisfy F' = p t(z) and z' = F / EA. For strictly rising t-z curves such as
sand, integrate each linear branch exactly up to the next knot or the end
of the element, then apply constant friction beyond the peak.
Other curves, including softening clay, use midpoint friction and the
mean of the end forces for shortening. An element too long for midpoint
iteration to converge is refused.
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
from itertools import pairwise
from pathlib import Path
from typing import Any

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


def _rising_step(curve: list[tuple[float, float]], p: float, ea: float, h: float,
                 force: float, z: float) -> tuple[float, float]:
    """Return top force and displacement on a strictly rising spring.

    The march supplies checked nonnegative (z, t) pairs from the origin,
    positive perimeter, stiffness and length, and nonnegative force and
    displacement. On each slope k, w = t/k satisfies w'' = (k p / EA) w.
    With b = F / (EA lambda), w + b grows as exp(lambda x) and
    b² - w² is constant. These give the distance and force at the next knot.
    """
    for (z0, t0), (end, t1) in pairwise(curve):
        if z >= end:
            continue
        k = (t1 - t0) / (end - z0)
        lam = math.sqrt(k * p / ea)
        w = t0 / k + (z - z0)
        b = force / (ea * lam)
        if w + b == 0:
            return force, z
        delta = end - z
        gain = delta * (2 * w + delta)
        b_end = math.sqrt(b * b + gain)
        # Rationalise b_end - b for a start just below the knot.
        crossing = math.log1p((delta + gain / (b_end + b)) / (w + b)) / lam
        if crossing >= h:
            x = lam * h
            dz = 2 * w * math.sinh(x / 2)**2 + b * math.sinh(x)
            return ea * lam * (w * math.sinh(x) + b * math.cosh(x)), min(z + dz, end)
        force, z = ea * lam * b_end, end
        h -= crossing
    friction = curve[-1][1] * p * h
    return force + friction, z + (force + friction / 2) * h / ea


def _march(segments: list[dict[str, Any]], tip: list[tuple[float, float]],
           ea: float, tip_displacement: float, free_length: float = 0.0) -> dict[str, Any]:
    """March the validated model from a finite nonnegative toe displacement.

    Both public callers validate positive lengths, perimeters and stiffness,
    nonnegative free length and nonnegative spring pairs increasing in
    displacement from the origin. A lower subpile may be empty at the toe.
    """
    force = _interpolate(tip, tip_displacement)
    tip_force = force
    z = tip_displacement
    shaft = 0.0
    for segment in reversed(segments):
        h = segment["thickness_m"]
        p = segment["perimeter_m"]
        curve = segment["tz_kpa"]
        if all(a[1] < b[1] for a, b in pairwise(curve)):
            force_top, z = _rising_step(curve, p, ea, h, force, z)
            shaft += force_top - force
            force = force_top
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


def _first_softening_bracket(segments, tip, ea, samples, target):
    """Search toe intervals left to right, discarding only unreachable loads.

    The caller checks positive finite EA, target, lengths and perimeters,
    increasing positive toe samples and nonnegative finite spring pairs
    increasing in displacement from the origin with common.validate.
    """
    elements = []
    for segment in reversed(segments):
        h, p, curve = segment["thickness_m"], segment["perimeter_m"], segment["tz_kpa"]
        # At a midpoint spring, z_bottom + c F_bottom = z_mid - c p h t(z_mid)/2.
        # Tabulate friction against the left side to bound it even across a peak.
        c = h / (2 * ea)
        law = None
        if not all(a[1] < b[1] for a, b in pairwise(curve)):
            law = [(z - c * p * h * t / 2, p * h * t) for z, t in curve]
            if any(a[0] >= b[0] for a, b in pairwise(law)):
                raise ValueError("ambiguous spring branch, use shorter segments")
        elements.append((h, p, curve, c, law))

    # Between toe spring knots the two endpoint forces bound the toe load.
    tips = sorted(set(samples).union(z for z, _ in tip if z < samples[-1]))
    pending = list(pairwise(tips))
    pending.reverse()
    while pending:
        lo, hi = pending.pop()
        z_min, z_max = lo, hi
        f_min, f_max = sorted((_interpolate(tip, lo), _interpolate(tip, hi)))
        for h, p, curve, c, law in elements:
            if law is None:
                # Rising friction preserves order in both force and displacement,
                # including when only part of the element has yielded.
                f_min, z_min = _rising_step(curve, p, ea, h, f_min, z_min)
                f_max, z_max = _rising_step(curve, p, ea, h, f_max, z_max)
            else:
                left, right = z_min + c * f_min, z_max + c * f_max
                shaft = [_interpolate(law, left), _interpolate(law, right)]
                shaft.extend(q for x, q in law if left < x < right)
                f_min += min(shaft)
                f_max += max(shaft)
                z_min, z_max = left + c * f_min, right + c * f_max
        if f_max < target:
            continue
        # Once the load range is within the matching tolerance, a real
        # crossing at the upper end lets ordinary bisection finish the solve.
        mid = lo + (hi - lo) / 2
        if f_max - f_min <= _LOAD_MATCH_REL * target or mid in (lo, hi):
            if _march(segments, tip, ea, hi)["head_load_kn"] >= target:
                return lo, hi
            if mid in (lo, hi):
                continue
        pending.extend(((mid, hi), (lo, mid)))
    return None


def head_displacement_at_load(result: dict[str, Any], head_load_kn: float) -> dict[str, Any]:
    """Head displacement at one compressive head load, on the rising branch.

    For softening springs, bound the load over each toe interval and
    bisect from the left. This includes smooth peaks between spring knots
    even when both sampled loads fall below the target. A load above the
    peak within the traced range returns status ``not established``.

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
    sampled loads. ``head_load_kn`` must be a finite positive real scalar
    (Python or NumPy). Booleans, masked entries, NaN, None, text, complex
    and time values are refused.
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
    if any(a[1] > b[1] for segment in segments for a, b in pairwise(segment["tz_kpa"])):
        bracket = _first_softening_bracket(segments, tip, ea, samples, target)
        reason = "load exceeds the peak head load within the traced range"
    else:
        bracket = next(((lo, hi) for lo, hi, load in zip([0.0, *samples], samples, loads)
                        if load >= target), None)
        reason = f"load exceeds the peak traced head load {max(loads):.1f} kN"
    if bracket is None:
        return {"status": "not established", "head_load_kn": target,
                "head_displacement_m": None, "reason": reason}
    low, high = bracket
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
