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
Every linear t-z branch (rising, flat, softening and the constant residual
beyond the last knot) is integrated exactly from the closed-form solution of
EA w'' = t(w) p, splitting the element at each knot it crosses, so a peak
inside an element is not averaged away (#9493). Only a displacement below
the first knot of a curve falls back to the midpoint displacement, iterated
to convergence; an element too long for it to converge is refused.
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
from digitalmodel.geotechnical.pile_load_transfer import case_load_transfer, mobilised

METHOD = ("Load-transfer marching from the tip over t-z and Q-z springs; "
          "springs by API RP 2GEO (2011) Sec. 8.4")
_MAX_ITERATIONS = 200
_TOLERANCE_M = 1e-14
_LOAD_MATCH_REL = 1e-9


def _curve(name: str, points: Any) -> list[tuple[float, float]]:
    values = validate.non_negative_values(name, points)
    if values.ndim != 2 or values.shape[0] < 1 or values.shape[1] != 2:
        raise ValueError(f"{name} must be (displacement, resistance) pairs")
    return [(float(z), float(v)) for z, v in values]


def _tip_displacements(values: Any) -> list[float]:
    out = [validate.positive("tip_displacements_m", value) for value in values]
    if not out or any(b <= a for a, b in zip(out, out[1:])):
        raise ValueError("tip_displacements_m must be positive and increasing")
    return out


def _linear_elastic_step(curve: list[tuple[float, float]], p: float, ea: float, h: float,
                         force: float, z: float) -> tuple[float, float, float] | None:
    """Exact march up to the next knot on the linear t-z branch holding ``z``.

    On ``t = a + k z`` the element obeys EA w'' = t p, so the step is solved
    in closed form for every branch and ends at the next knot or at ``h``,
    whichever comes first. With q = p / EA:

    * rising (k > 0): w = z + a / k obeys w'' = lam^2 w, lam = sqrt(k q), so
      from the element bottom (w0, F) w(x) = w0 cosh(lam x) + b sinh(lam x),
      F(x) = EA lam (w0 sinh + b cosh), b = F / (EA lam). The knot w_y is
      reached at x_y = ln((w_y + sqrt(w_y^2 - w0^2 + b^2)) / (w0 + b)) / lam,
      where F_y = EA lam sqrt(w_y^2 - w0^2 + b^2).
    * flat (k = 0, and beyond the last knot, where the resistance stays
      constant): z(x) = z + (F / EA) x + t q x^2 / 2, F(x) = F + t p x.
    * softening (k < 0): w = z + a / k <= 0 obeys w'' = -m^2 w,
      m = sqrt(-k q), so w(x) = R cos(m x - phi) with R = sqrt(w0^2 + b^2),
      phi = atan2(b, w0), b = F / (EA m), and F(x) = -EA m R sin(m x - phi).
      The knot w_y (w0 < w_y <= 0) is reached at
      x_y = (phi - acos(w_y / R)) / m, before w peaks at R.

    Returns ``(length, force_top, z_top)``, or None when ``z`` lies below the
    first knot or nothing moves (zero force and zero friction).
    """
    if z < curve[0][0]:
        return None
    for (z_0, t_0), (z_y, t_y) in pairwise(curve):
        if z_0 <= z < z_y:
            break
    else:
        z_y = math.inf
        k = 0.0
        t_0 = curve[-1][1]
        z_0 = z
    if math.isfinite(z_y):
        k = (t_y - t_0) / (z_y - z_0)
    q = p / ea
    if k == 0.0:
        t = t_0
        slope = force / ea
        curvature = t * q
        gap = z_y - z
        if curvature > 0.0:
            crossing = (gap / (0.5 * (slope + math.sqrt(slope * slope + 2.0 * curvature * gap)))
                        if math.isfinite(gap) else math.inf)
        elif slope > 0.0:
            crossing = gap / slope
        else:
            return None
        if crossing < h:
            return crossing, force + t * p * crossing, z_y
        return h, force + t * p * h, min(z + slope * h + 0.5 * curvature * h * h, z_y)
    shift = (t_0 - k * z_0) / k
    w0 = z + shift
    w_y = z_y + shift
    if k > 0.0:
        lam = math.sqrt(k * q)
        b = force / (ea * lam)
        if w0 + b <= 0.0:
            return None
        root = math.sqrt(w_y * w_y - w0 * w0 + b * b)
        crossing = max(0.0, math.log((w_y + root) / (w0 + b)) / lam)
        if crossing < h:
            return crossing, ea * lam * root, z_y
        x = lam * h
        w = w0 * math.cosh(x) + b * math.sinh(x)
        force_top = ea * lam * (w0 * math.sinh(x) + b * math.cosh(x))
        return h, force_top, min(w - shift, z_y)
    m = math.sqrt(-k * q)
    b = force / (ea * m)
    radius = math.hypot(w0, b)
    if radius == 0.0:
        return None
    phi = math.atan2(b, w0)
    crossing = max(0.0, (phi - math.acos(max(-1.0, min(1.0, w_y / radius)))) / m)
    if crossing < h:
        return crossing, -ea * m * radius * math.sin(m * crossing - phi), z_y
    x = m * h - phi
    return h, -ea * m * radius * math.sin(x), min(radius * math.cos(x) - shift, z_y)


def _march(segments: list[dict[str, Any]], tip: list[tuple[float, float]],
           ea: float, tip_displacement: float, free_length: float = 0.0) -> dict[str, Any]:
    """Head load and displacement for one tip displacement (segments top to bottom)."""
    force = mobilised(tip, tip_displacement)
    tip_force = force
    z = tip_displacement
    shaft = 0.0
    for segment in reversed(segments):
        h = segment["thickness_m"]
        p = segment["perimeter_m"]
        curve = segment["tz_kpa"]
        while h > 0:
            elastic = _linear_elastic_step(curve, p, ea, h, force, z)
            if elastic is None:
                break
            length, force_top, z_top = elastic
            shaft += force_top - force
            force, z = force_top, z_top
            h -= length
        if h <= 0.0:
            continue
        z_mid = z
        for _ in range(_MAX_ITERATIONS):
            friction = mobilised(curve, z_mid) * p * h
            z_top = z + (2.0 * force + friction) / 2.0 * h / ea
            new_mid = 0.5 * (z + z_top)
            if abs(new_mid - z_mid) <= _TOLERANCE_M + 1e-12 * abs(new_mid):
                z_mid = new_mid
                break
            z_mid = new_mid
        else:
            raise RuntimeError("element displacement did not converge; "
                               "use shorter segments")
        friction = mobilised(curve, z_mid) * p * h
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
    finite and not negative; every spring a non-empty list of finite,
    non-negative (displacement, resistance) pairs. Python or NumPy real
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


def head_displacement_at_load(result: dict[str, Any], head_load_kn: float) -> dict[str, Any]:
    """Head displacement at one compressive head load, on the rising branch.

    The load is bracketed between two traced points and the tip displacement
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

    ``head_load_kn`` must be a finite positive real scalar (Python or NumPy);
    booleans, NaN, None, text, complex and time values are refused.
    """
    target = validate.positive("head_load_kn", head_load_kn)
    model = result["model"]
    free = model.get("free_length_m", 0.0)
    points = result["points"]
    if target > result["peak_head_load_kn"]:
        return {"status": "not established", "head_load_kn": target,
                "head_displacement_m": None,
                "reason": (f"load exceeds the peak traced head load "
                           f"{result['peak_head_load_kn']:.1f} kN")}
    low = 0.0
    high = None
    for point in points:
        if point["head_load_kn"] >= target:
            high = point["tip_displacement_m"]
            break
        low = point["tip_displacement_m"]
    for _ in range(200):
        mid = 0.5 * (low + high)
        trial = _march(model["segments"], model["tip_qz_kn"], model["axial_stiffness_kn"], mid,
                       free)
        if trial["head_load_kn"] < target:
            low = mid
        else:
            high = mid
        if high - low <= 1e-13 * high:
            break
    answer = _march(model["segments"], model["tip_qz_kn"], model["axial_stiffness_kn"], high,
                    free)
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
