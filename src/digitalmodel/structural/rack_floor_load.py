"""Rack floor load screen (screening).

Engine of the planned Deckhand tool for issue #8061 (part of epic #8069):
a row of equipment racks on a one-way slab, compared with the floor's live
load allowance, with a span-to-depth flag for deflection.

Method and locators (values and clause numbers only)
----------------------------------------------------
- Racks of footprint ``(depth, width)`` stand side by side in rows at
  ``aisle_pitch_m`` centres (rack depth plus aisle). Each rack is tributary to
  ``width x aisle_pitch``, so the equivalent uniform load is
  ``q_eq = W / (width x aisle_pitch)``; uniform utilisation ``q_eq / q_allow``.
- Concentrated: the rack weight ``P`` at midspan of a simply supported slab
  strip of width ``aisle_pitch`` gives ``M = P L / 4``; the allowance gives
  ``M = q_allow aisle_pitch L^2 / 8``. Utilisation
  ``2 P / (q_allow aisle_pitch L)``. The rack footprint pressure
  ``W / (depth x width)`` is reported for information.
- Row moment uses the same strip and point loads, with as many adjacent
  racks as fit fully along the span. The row may shift between supports.
- ``live_load_allowance_kpa`` is a user input (for example the uniform live
  load of ASCE 7-16 Table 4.3-1 for the occupancy; not held here).
- Deflection flag: ACI 318-19 Table 7.3.1.1 minimum thickness of solid
  nonprestressed one-way slabs, ``l / 20`` simply supported, ``l / 24`` one
  end continuous, ``l / 28`` both ends continuous, ``l / 10`` cantilever, for
  normalweight concrete and fy = 60 000 psi; for other fy the limits are
  multiplied by ``0.4 + fy / 100 000`` (fy in psi, 7.3.1.1.1). Values read
  from secondary sources (ACI text not opened): treated as assumed.

Not established here: two-way action, punching under rack feet, vibration,
calculated deflection to ACI 318-19 7.3.2, and slab strength.
"""

from __future__ import annotations

import math
from typing import Any, Sequence

from digitalmodel.common.validate import positive

__all__ = ["ACI_318_ONE_WAY_SPAN_DEPTH", "rack_floor_load_screen"]

#: ACI 318-19 Table 7.3.1.1 divisor of span l for minimum one-way slab thickness.
ACI_318_ONE_WAY_SPAN_DEPTH = {
    "simply_supported": 20.0,
    "one_end_continuous": 24.0,
    "both_ends_continuous": 28.0,
    "cantilever": 10.0,
}

#: 1 psi = 0.45359237 kg x 9.80665 m/s^2 / 0.0254^2 m^2 [Pa]
PSI_TO_PA = 0.45359237 * 9.80665 / 0.0254**2

EDITION_BASIS = {
    "deflection": "ACI 318-19 Table 7.3.1.1 and 7.3.1.1.1 (assumed, secondary sources)",
    "loads": "statics; live load allowance is a user input (ASCE 7-16 Table 4.3-1 not held)",
}


def _exceeds(value: float, limit: float) -> bool:
    """True when ``value`` is above ``limit``; a value on the limit counts as on it."""
    return value > limit and not math.isclose(value, limit, rel_tol=1e-9)


def _row_moment(weight: float, width: float, span: float, count: int) -> float:
    """Peak simply supported moment under the middle rack or either central rack."""
    # For an even row the left central rack starts half a width left of
    # midspan. Peak moment occurs when it and the row centroid straddle
    # midspan equally, limited by the clearance to the end of the span.
    offset = 0.0 if count % 2 else width / 2
    shift = min(offset / 2, max(0.0, span - count * width) / 2)
    x = span / 2 - offset + shift
    reaction = count * weight * (0.5 - shift / span)
    left = (count - 1) // 2
    return reaction * x - weight * width * left * (left + 1) / 2


def rack_floor_load_screen(
    rack_weight_kn: float,
    footprint_m: Sequence[float],
    aisle_pitch_m: float,
    slab_span_m: float,
    live_load_allowance_kpa: float,
    slab_thickness_m: float | None = None,
    support: str = "simply_supported",
    fy_mpa: float | None = None,
) -> dict[str, Any]:
    """Uniform and concentrated utilisation of a rack row on a one-way slab.

    Accepted domain: every number real, finite and > 0 (bool, NaN, None,
    complex and text refused); ``footprint_m`` is ``(depth, width)`` with depth
    not greater than ``aisle_pitch_m`` and width fitting the span; ``support`` one of
    :data:`ACI_318_ONE_WAY_SPAN_DEPTH`. ``fy_mpa`` ``None`` means 60 000 psi.
    """
    w = positive("rack_weight_kn", rack_weight_kn)
    if isinstance(footprint_m, (str, bytes)) or not hasattr(footprint_m, "__len__") \
            or len(footprint_m) != 2:
        raise ValueError("footprint_m must be (depth, width)")
    depth = positive("footprint depth", footprint_m[0])
    width = positive("footprint width", footprint_m[1])
    pitch = positive("aisle_pitch_m", aisle_pitch_m)
    span = positive("slab_span_m", slab_span_m)
    q_allow = positive("live_load_allowance_kpa", live_load_allowance_kpa)
    if _exceeds(depth, pitch):
        raise ValueError("footprint depth must not exceed aisle_pitch_m")
    if not isinstance(support, str) or support not in ACI_318_ONE_WAY_SPAN_DEPTH:
        raise ValueError("support must be one of " + ", ".join(ACI_318_ONE_WAY_SPAN_DEPTH))
    h = None if slab_thickness_m is None else positive("slab_thickness_m", slab_thickness_m)
    fy = None if fy_mpa is None else positive("fy_mpa", fy_mpa)

    q_eq = w / (width * pitch)
    u_uniform = q_eq / q_allow
    u_conc = 2.0 * w / (q_allow * pitch * span)
    # Include exact fits such as 2.4 / 0.8 rounded just below three.
    count = math.floor(span / width + 1e-9)
    if count == 0:
        raise ValueError("footprint width must not exceed slab_span_m")
    u_row = u_conc
    if count >= 2:
        u_row = _row_moment(w, width, span, count) / (q_allow * pitch * span**2 / 8)

    factor = 1.0 if fy is None else 0.4 + fy * 1e6 / PSI_TO_PA / 100000.0
    h_min = span / ACI_318_ONE_WAY_SPAN_DEPTH[support] * factor
    if h is None:
        deflection = {"h_min_m": h_min, "slab_thickness_m": None, "passes": None,
                      "note": "not established: slab_thickness_m not given"}
    else:
        deflection = {"h_min_m": h_min, "slab_thickness_m": h,
                      "passes": not _exceeds(h_min, h)}
    deflection.update({"support": support, "fy_factor": factor,
                       "basis": EDITION_BASIS["deflection"]})

    reasons = []
    if _exceeds(u_uniform, 1.0):
        reasons.append("uniform load above allowance")
    elif count >= 2 and _exceeds(u_row, 1.0):
        reasons.append("rack row moment above allowance moment")
    if _exceeds(u_conc, 1.0):
        reasons.append("concentrated moment above allowance moment")
    if deflection["passes"] is False:
        reasons.append("slab thinner than ACI 318 Table 7.3.1.1 minimum")
    if deflection["passes"] is None:
        reasons.append("deflection not established")

    return {
        "equivalent_uniform_kpa": q_eq,
        "footprint_pressure_kpa": w / (depth * width),
        "uniform_utilisation": u_uniform,
        "concentrated_utilisation": u_conc,
        "row_utilisation": u_row,
        "deflection": deflection,
        "detailed_analysis_required": bool(reasons),
        "reasons": reasons,
        "edition_basis": dict(EDITION_BASIS),
        "notice": "Screening result, not a design or sign-off.",
    }
