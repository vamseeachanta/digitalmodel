# ABOUTME: IMO IS Code 2008 Part A 2.3 severe wind and rolling (weather) criterion.
# ABOUTME: Reads a supplied GZ curve; missing inputs give NOT_EVALUATED, never PASS.
"""IMO IS Code 2008 Part A 2.3 weather criterion (severe wind and rolling).

Source: International Code on Intact Stability, 2008 (Res. MSC.267(85)),
Part A 2.3. The ship heels under a steady beam wind lever ``lw1`` to the
equilibrium angle ``phi0``, rolls to windward by ``phi1`` from there, and is
then struck by a gust lever ``lw2 = 1.5 lw1``:

* ``lw1 = P A Z / (1000 g Delta)`` [m], ``P = 504 N/m2`` unless the
  Administration accepts a reduced value (2.3.2).
* ``phi1 = 109 k X1 X2 sqrt(r s)`` [deg] (2.3.4) with Tables 2.3.4-1 to
  2.3.4-4 interpolated linearly, ``r = 0.73 + 0.6 OG/d`` and ``OG = KG - d``.
  Without a measured roll period ``T = 2 C B / sqrt(GM)`` with
  ``C = 0.373 + 0.023 (B/d) - 0.043 (Lwl/100)``.
* Area ``a``: between ``lw2`` and GZ from ``phi0 - phi1`` to the first
  intercept of ``lw2`` with GZ. Area ``b``: between GZ and ``lw2`` from that
  intercept to ``phi2``, the least of 50 deg, the downflooding angle
  ``phi_f`` and the second intercept ``phi_c`` (2.3.3).
* Requirements: ``b >= a`` (2.3.1.4) and ``phi0`` not more than 16 deg or
  80 % of the deck-edge immersion angle, whichever is less (2.3.1.2).

The GZ curve is used as piecewise linear in heel, so areas and intercepts are
exact for the tabulated points. ``phi0 - phi1`` is normally negative (heel to
windward). A curve that starts at 0 deg with ``GZ(0) = 0`` is extended to
windward by symmetry, ``GZ(-phi) = -GZ(phi)``; a curve with a heel offset
must supply its own windward points. Without a bracket for the steady
equilibrium, a curve already above the wind lever at its windward end
cannot establish a failure.

Every input is required. Missing, non-finite or out-of-domain data returns
``NOT_EVALUATED`` with the reason, consistent with the fail-closed audit
(#3284, #2597). This is a screening implementation of the criterion text; the
approved stability booklet governs.
"""

from __future__ import annotations

import math

from numpy.ma import MaskError

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.naval_architecture._checks import finite, non_negative, positive

STANDARD_WIND_PRESSURE_PA = 504.0
"""IS Code 2008 Part A 2.3.2 wind pressure for unrestricted service [N/m2]."""

G_M_S2 = 9.81
"""Gravity used in the IS Code 2008 lever formula [m/s2]."""

PHI0_LIMIT_DEG = 16.0
DECK_EDGE_FRACTION = 0.8
PHI2_CAP_DEG = 50.0
SHARP_BILGE_K = 0.7

NAME = "IMO weather criterion (Part A 2.3, severe wind and rolling)"
CODE = "IMO-IS-2008"
CLAUSE = "IS Code 2008 (Res. MSC.267(85)) Part A 2.3"

# Tables 2.3.4-1 to 2.3.4-4. End values hold beyond the tabulated range
# (the table rows read "<= first" and ">= last"); intermediate values are
# interpolated linearly.
TABLE_X1_B_OVER_D = (
    (2.4, 1.00), (2.5, 0.98), (2.6, 0.96), (2.7, 0.95), (2.8, 0.93),
    (2.9, 0.91), (3.0, 0.90), (3.1, 0.88), (3.2, 0.86), (3.4, 0.82),
    (3.5, 0.80),
)
TABLE_X2_CB = (
    (0.45, 0.75), (0.50, 0.82), (0.55, 0.89), (0.60, 0.95), (0.65, 0.97),
    (0.70, 1.00),
)
TABLE_K_AK_RATIO = (
    (0.0, 1.00), (1.0, 0.98), (1.5, 0.95), (2.0, 0.88), (2.5, 0.79),
    (3.0, 0.74), (3.5, 0.72), (4.0, 0.70),
)
TABLE_S_ROLL_PERIOD = (
    (6.0, 0.100), (7.0, 0.098), (8.0, 0.093), (12.0, 0.065), (14.0, 0.053),
    (16.0, 0.044), (18.0, 0.038), (20.0, 0.035),
)

_GZ_ZERO_TOL_M = 1e-9


def table_lookup(table: tuple[tuple[float, float], ...], x: float) -> float:
    """Linear interpolation in an IS Code 2.3.4 table, constant beyond ends."""
    if not math.isfinite(x):
        raise ValueError("table argument must be finite")
    if x <= table[0][0]:
        return table[0][1]
    if x >= table[-1][0]:
        return table[-1][1]
    for (x0, y0), (x1, y1) in zip(table, table[1:]):
        if x0 <= x <= x1:
            return y0 + (x - x0) / (x1 - x0) * (y1 - y0)
    raise AssertionError("unreachable: table is sorted")


def factor_x1(beam_m: float, draft_m: float) -> float:
    """Table 2.3.4-1: X1 from B/d."""
    positive(beam_m=beam_m, draft_m=draft_m)
    return table_lookup(TABLE_X1_B_OVER_D, beam_m / draft_m)


def factor_x2(block_coefficient: float) -> float:
    """Table 2.3.4-2: X2 from the block coefficient CB."""
    positive(block_coefficient=block_coefficient)
    return table_lookup(TABLE_X2_CB, block_coefficient)


def factor_k(
    bilge: str, bilge_keel_area_m2: float | None, lwl_m: float, beam_m: float
) -> float:
    """k: 1.0 round bilge without keels, 0.7 sharp bilge, else Table 2.3.4-3.

    ``bilge_keel_area_m2`` is Ak, the total overall area of bilge keels, the
    lateral projected area of a bar keel, or their sum.
    """
    positive(lwl_m=lwl_m, beam_m=beam_m)
    if bilge == "sharp":
        return SHARP_BILGE_K
    if bilge != "round":
        raise ValueError("bilge must be 'round' or 'sharp'")
    if bilge_keel_area_m2 is None:
        raise ValueError("round bilge needs bilge_keel_area_m2 (0 for none)")
    non_negative(bilge_keel_area_m2=bilge_keel_area_m2)
    return table_lookup(TABLE_K_AK_RATIO, 100.0 * bilge_keel_area_m2 / (lwl_m * beam_m))


def factor_s(roll_period_s: float) -> float:
    """Table 2.3.4-4: s from the natural roll period T [s]."""
    positive(roll_period_s=roll_period_s)
    return table_lookup(TABLE_S_ROLL_PERIOD, roll_period_s)


def roll_period_estimate_s(
    beam_m: float, draft_m: float, lwl_m: float, gm_m: float
) -> float:
    """Part A 2.3.4 estimate ``T = 2 C B / sqrt(GM)``."""
    positive(beam_m=beam_m, draft_m=draft_m, lwl_m=lwl_m, gm_m=gm_m)
    c = 0.373 + 0.023 * (beam_m / draft_m) - 0.043 * (lwl_m / 100.0)
    return 2.0 * c * beam_m / math.sqrt(gm_m)


def roll_factor_r(kg_m: float, draft_m: float) -> float:
    """``r = 0.73 + 0.6 OG/d`` with ``OG = KG - d``."""
    finite(kg_m=kg_m)
    positive(draft_m=draft_m)
    return 0.73 + 0.6 * (kg_m - draft_m) / draft_m


def roll_angle_phi1_deg(k: float, x1: float, x2: float, r: float, s: float) -> float:
    """``phi1 = 109 k X1 X2 sqrt(r s)`` [deg]."""
    positive(k=k, x1=x1, x2=x2)
    finite(r=r, s=s)
    if r * s < 0.0:
        raise ValueError("r * s must be >= 0")
    return 109.0 * k * x1 * x2 * math.sqrt(r * s)


def wind_lever_lw1_m(
    wind_pressure_pa: float, windage_area_m2: float, windage_lever_m: float,
    displacement_t: float,
) -> float:
    """``lw1 = P A Z / (1000 g Delta)`` [m]."""
    non_negative(
        wind_pressure_pa=wind_pressure_pa,
        windage_area_m2=windage_area_m2,
        windage_lever_m=windage_lever_m,
    )
    positive(displacement_t=displacement_t)
    return (wind_pressure_pa * windage_area_m2 * windage_lever_m
            / (1000.0 * G_M_S2 * displacement_t))


# -- piecewise-linear GZ helpers ------------------------------------------------


def _gz(angles: list[float], gz: list[float], phi: float) -> float:
    for i in range(len(angles) - 1):
        a0, a1 = angles[i], angles[i + 1]
        if a0 <= phi <= a1:
            return gz[i] + (phi - a0) / (a1 - a0) * (gz[i + 1] - gz[i])
    raise ValueError(f"angle {phi:g} deg outside the GZ curve")


def _integral(angles, gz, lever, lo, hi) -> float:
    """Exact integral of (GZ - lever) over [lo, hi] [m*rad]."""
    if hi <= lo:
        return 0.0
    nodes = [lo] + [a for a in angles if lo < a < hi] + [hi]
    values = [_gz(angles, gz, a) - lever for a in nodes]
    return sum(
        0.5 * (v0 + v1) * math.radians(b - a)
        for a, b, v0, v1 in zip(nodes, nodes[1:], values, values[1:])
    )


def _first_crossing(angles, gz, lever, start, upward=True) -> float | None:
    """First angle >= start where GZ - lever goes to >= 0 (upward) or < 0."""
    def f(phi):
        return _gz(angles, gz, phi) - lever

    # A positive ordinate at the first knot does not establish a crossing.
    # The downward search starts at lw2, allowing for roundoff there.
    nodes = [start] + [a for a in angles if a > start]
    for a, b in zip(nodes, nodes[1:]):
        fa, fb = f(a), f(b)
        if not upward and fa < 0.0:
            fa = 0.0
        crosses = (fa <= 0 <= fb and fa < fb) if upward else fb < 0
        if crosses:
            return a + (0.0 - fa) / (fb - fa) * (b - a)
    return None


# -- result helpers ---------------------------------------------------------------


def not_evaluated(reason: str, **values) -> dict:
    """NOT_EVALUATED result in this module's format."""
    return {"name": NAME, "code": CODE, "clause": CLAUSE, "pass": False,
            "status": "NOT_EVALUATED", "reason": reason, "values": values,
            "checks": []}


def _row(key, description, value, required, comparison, unit) -> dict:
    if comparison == "<=":
        passed = within_limit(value, required)
    else:
        passed = within_limit(required, value)
    return {"key": key, "description": description, "value": value,
            "required": required, "comparison": comparison, "unit": unit,
            "status": "PASS" if passed else "FAIL", "pass": bool(passed)}


def _curve(heel_deg, gz_m):
    """Require paired finite real vectors with at least three increasing angles."""
    try:
        heel = validate.finite_values("heel_deg", heel_deg)
        gz = validate.finite_values("gz_m", gz_m)
    except (TypeError, ValueError, MaskError):
        return "heel_deg and gz_m must be finite numbers"
    if heel.ndim != 1 or gz.ndim != 1 or heel.size != gz.size or heel.size < 3:
        return "heel_deg and gz_m need equal lengths and at least 3 points"
    angles, values = heel.tolist(), gz.tolist()
    if any(b <= a for a, b in zip(angles, angles[1:])):
        return "heel_deg must be strictly increasing"
    if angles[0] > 0.0:
        return "GZ curve must start at or below 0 deg"
    search_start = angles[0]
    if angles[0] == 0.0:
        if abs(values[0]) > _GZ_ZERO_TOL_M:
            return ("GZ(0) is not zero (heel offset): supply windward points "
                    "(negative heel) for the roll-back angle")
        mirrored = [(-a, -v) for a, v in zip(angles[1:], values[1:])][::-1]
        angles = [a for a, _ in mirrored] + angles
        values = [v for _, v in mirrored] + values
    return angles, values, search_start


# -- criterion ------------------------------------------------------------------------


def imo_weather_criterion(
    *,
    heel_deg,
    gz_m,
    displacement_t,
    windage_area_m2,
    windage_lever_m,
    lwl_m,
    beam_m,
    draft_m,
    block_coefficient,
    kg_m,
    gm_m,
    deck_edge_immersion_deg,
    downflooding_angle_deg,
    bilge=None,
    bilge_keel_area_m2=None,
    roll_period_s=None,
    wind_pressure_pa=STANDARD_WIND_PRESSURE_PA,
    wind_pressure_basis=None,
) -> dict:
    """Evaluate IS Code 2008 Part A 2.3 for one loading condition.

    Numeric inputs must be finite real values. Scalars must be positive
    except that keel area may be zero. CB cannot exceed one. The curve
    needs at least three paired ordinates in strictly increasing heel order.

    Args:
        heel_deg, gz_m: GZ curve [deg, m], free-surface corrected.
        displacement_t: displacement Delta [t].
        windage_area_m2: projected lateral area A above the waterline [m2].
        windage_lever_m: Z, from the centre of A to the centre of the
            underwater lateral area, or approximately to half the mean draught.
        lwl_m, beam_m, draft_m: waterline length, moulded breadth and mean
            moulded draught d [m].
        block_coefficient: CB.
        kg_m: KG above keel [m], for ``OG = KG - d``.
        gm_m: GM corrected for free surface [m]; used for the roll period
            when ``roll_period_s`` is not supplied, and must be > 0.
        deck_edge_immersion_deg: deck-edge immersion angle [deg].
        downflooding_angle_deg: phi_f [deg]. Give the governing opening; a
            value of 50 or more removes it from phi2.
        bilge: ``"round"`` or ``"sharp"``.
        bilge_keel_area_m2: Ak for a round bilge (0 when there are no bilge
            or bar keels). Optional for a sharp bilge.
        roll_period_s: natural roll period T [s]; estimated when None.
        wind_pressure_pa: P [N/m2]; a value other than 504 needs
            ``wind_pressure_basis`` naming the Administration acceptance.

    Returns:
        dict with ``status`` PASS, FAIL or NOT_EVALUATED, ``pass``, ``reason``,
        ``values`` (levers, factors, angles and areas) and ``checks`` (the
        phi0 limit and b >= a rows).
    """
    if not isinstance(bilge, str) or bilge not in ("round", "sharp"):
        return not_evaluated("bilge must be 'round' or 'sharp'")
    try:
        displacement_t = validate.positive("displacement_t", displacement_t)
        windage_area_m2 = validate.positive("windage_area_m2", windage_area_m2)
        windage_lever_m = validate.positive("windage_lever_m", windage_lever_m)
        lwl_m = validate.positive("lwl_m", lwl_m)
        beam_m = validate.positive("beam_m", beam_m)
        draft_m = validate.positive("draft_m", draft_m)
        block_coefficient = validate.in_range(
            "block_coefficient", block_coefficient, 0, 1, low_inclusive=False)
        kg_m = validate.positive("kg_m", kg_m)
        gm_m = validate.positive("gm_m", gm_m)
        deck_edge_immersion_deg = validate.positive(
            "deck_edge_immersion_deg", deck_edge_immersion_deg)
        downflooding_angle_deg = validate.positive(
            "downflooding_angle_deg", downflooding_angle_deg)
        wind_pressure_pa = validate.positive("wind_pressure_pa", wind_pressure_pa)
        if bilge == "round" or bilge_keel_area_m2 is not None:
            bilge_keel_area_m2 = validate.non_negative(
                "bilge_keel_area_m2", bilge_keel_area_m2)
        if roll_period_s is not None:
            roll_period_s = validate.positive("roll_period_s", roll_period_s)
    except (TypeError, ValueError) as exc:
        return not_evaluated(str(exc))
    if wind_pressure_basis is not None and (
        not isinstance(wind_pressure_basis, str) or not wind_pressure_basis.strip()
    ):
        return not_evaluated("wind_pressure_basis must be nonempty text")
    if wind_pressure_pa != STANDARD_WIND_PRESSURE_PA and wind_pressure_basis is None:
        return not_evaluated(
            f"wind_pressure_pa={wind_pressure_pa:g} differs from 504 N/m2 "
            "without a wind_pressure_basis (Administration acceptance)")
    curve = _curve(heel_deg, gz_m)
    if isinstance(curve, str):
        return not_evaluated(curve)
    angles, gz, search_start = curve

    # Levers and roll-back angle.
    lw1 = wind_lever_lw1_m(wind_pressure_pa, windage_area_m2, windage_lever_m,
                           displacement_t)
    lw2 = 1.5 * lw1
    if roll_period_s is None:
        period, period_source = roll_period_estimate_s(beam_m, draft_m, lwl_m, gm_m), "estimate 2CB/sqrt(GM)"
    else:
        period, period_source = float(roll_period_s), "supplied"
    x1 = factor_x1(beam_m, draft_m)
    x2 = factor_x2(block_coefficient)
    k = factor_k(bilge, bilge_keel_area_m2, lwl_m, beam_m)
    s = factor_s(period)
    r = roll_factor_r(kg_m, draft_m)
    values = {
        "wind_pressure_pa": wind_pressure_pa, "lw1_m": lw1, "lw2_m": lw2,
        "b_over_d": beam_m / draft_m, "x1": x1, "x2": x2, "k": k,
        "ak_ratio": (100.0 * bilge_keel_area_m2 / (lwl_m * beam_m)
                     if bilge == "round" else None),
        "og_m": kg_m - draft_m, "r": r, "roll_period_s": period,
        "roll_period_source": period_source, "s": s,
    }
    # 2.3.5: the phi1 data basis covers B/d < 3.5, -0.3 <= KG/d - 1 <= 0.5
    # and T < 20 s. Outside it the Administration may accept model tests
    # (MSC.1/Circ.1200); the formula result is still reported, with a warning.
    warnings = []
    if beam_m / draft_m >= 3.5:
        warnings.append("B/d >= 3.5 is outside the 2.3.5 data basis")
    if not -0.3 <= kg_m / draft_m - 1.0 <= 0.5:
        warnings.append("KG/d - 1 is outside [-0.3, 0.5] (2.3.5 data basis)")
    if period >= 20.0:
        warnings.append("T >= 20 s is outside the 2.3.5 data basis")
    values["warnings"] = warnings
    if r < 0.0:
        return not_evaluated("r = 0.73 + 0.6 OG/d is negative; check KG and d",
                              **values)
    phi1 = roll_angle_phi1_deg(k, x1, x2, r, s)
    values["phi1_deg"] = phi1
    phi0_limit = min(PHI0_LIMIT_DEG, DECK_EDGE_FRACTION * deck_edge_immersion_deg)
    values["phi0_limit_deg"] = phi0_limit
    phi2_cap = min(PHI2_CAP_DEG, downflooding_angle_deg)

    # phi0: first upward crossing of lw1. If none within the covered range,
    # the curve must cover the phi0 limit to show the limit is exceeded.
    # The mirrored side supplies roll-back area only. Beyond vanishing
    # stability it can have positive GZ even before the upright crossing.
    phi0 = _first_crossing(angles, gz, lw1, search_start)
    values["phi0_deg"] = phi0
    if phi0 is None:
        if _gz(angles, gz, search_start) >= lw1:
            return not_evaluated(
                "GZ curve does not bracket the steady-wind equilibrium. "
                "Supply more windward points.", **values)
        if angles[-1] < phi0_limit:
            return not_evaluated(
                f"GZ curve ends at {angles[-1]:g} deg below the phi0 limit "
                f"{phi0_limit:g} deg without reaching lw1", **values)
        row = {"key": "imo_weather_phi0", "description":
               "Steady-wind heel phi0 (no equilibrium: lw1 exceeds GZ)",
               "value": None, "required": phi0_limit, "comparison": "<=",
               "unit": "deg", "status": "FAIL", "pass": False}
        return {"name": NAME, "code": CODE, "clause": CLAUSE, "pass": False,
                "status": "FAIL", "reason": "lw1 exceeds GZ over the curve",
                "values": values, "checks": [row]}

    start = phi0 - phi1
    values["roll_start_deg"] = start
    if start < angles[0]:
        return not_evaluated(
            f"GZ curve does not cover the windward roll angle {start:g} deg",
            **values)

    phi_int = _first_crossing(angles, gz, lw2, phi0)
    phi_c = (None if phi_int is None
             else _first_crossing(angles, gz, lw2, phi_int, upward=False))
    if phi_c is None and angles[-1] < phi2_cap:
        return not_evaluated(
            f"GZ curve ends at {angles[-1]:g} deg, before phi2 is determined "
            f"(cap {phi2_cap:g} deg); extend the curve", **values)
    phi2 = phi2_cap if phi_c is None else min(phi2_cap, phi_c)
    values.update(lw2_intercept_deg=phi_int, phi_c_deg=phi_c, phi2_deg=phi2)

    if phi_int is None:
        area_a = -_integral(angles, gz, lw2, start, angles[-1])
        area_b = 0.0
    else:
        area_a = -_integral(angles, gz, lw2, start, phi_int)
        area_b = _integral(angles, gz, lw2, phi_int, phi2) if phi2 > phi_int else 0.0
    values.update(area_a_m_rad=area_a, area_b_m_rad=area_b,
                  b_over_a=(area_b / area_a if area_a > 0.0 else None))

    checks = [
        _row("imo_weather_phi0",
             "Steady-wind heel phi0 <= min(16 deg, 0.8 deck-edge immersion)",
             phi0, phi0_limit, "<=", "deg"),
        _row("imo_weather_area_b_ge_a", "Area b >= area a",
             area_b, area_a, ">=", "m*rad"),
    ]
    if phi_int is None:
        checks[1]["description"] += " (lw2 exceeds GZ: no area b)"
        checks[1].update(status="FAIL", **{"pass": False})
    passed = all(c["pass"] for c in checks)
    return {"name": NAME, "code": CODE, "clause": CLAUSE, "pass": passed,
            "status": "PASS" if passed else "FAIL",
            "reason": None if passed else "; ".join(
                c["description"] for c in checks if not c["pass"]),
            "values": values, "checks": checks}
