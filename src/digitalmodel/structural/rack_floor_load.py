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
- Row moment takes the maximum over all positions of a row extending past
  both supports. Every rack centre inside the span applies its full point
  load, spaced one rack width from its neighbours. A load at a support
  contributes zero bending moment.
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

from collections.abc import Mapping
from typing import Any, Sequence

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite_values, positive

__all__ = ["ACI_318_ONE_WAY_SPAN_DEPTH", "rack_floor_load_screen", "rack_footprint"]

_OMITTED = object()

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
    """True when ``value`` is above ``limit``; equality to 1e-9 relative is on the limit."""
    return not within_limit(value, limit)


_FOOTPRINT_KEYS = frozenset({"depth", "width"})


def rack_footprint(footprint_m: object, *, allow_pair: bool = True) -> tuple[float, float]:
    """Return ``(depth, width)`` in metres of one rack footprint.

    ``footprint_m`` is a mapping with exactly the keys ``"depth"`` and
    ``"width"``, or, when ``allow_pair`` is true, a one-dimensional pair in the
    order ``(depth, width)``. Depth runs across the row (along the aisle
    pitch); width runs along the row (the rack centre spacing). Each value must
    be a positive finite real scalar; booleans, NaN, None, masked, time, complex
    and text values are refused (:mod:`digitalmodel.common.validate`).
    """
    if isinstance(footprint_m, Mapping):
        if set(footprint_m) != _FOOTPRINT_KEYS:
            raise ValueError("footprint_m mapping must have exactly the keys 'depth' and 'width'")
        return (positive("footprint depth", footprint_m["depth"]),
                positive("footprint width", footprint_m["width"]))
    if not allow_pair:
        raise TypeError("footprint_m must be a mapping {'depth': ..., 'width': ...}; "
                        "a bare pair is ambiguous")
    if isinstance(footprint_m, (str, bytes, bytearray, memoryview)):
        raise ValueError("footprint_m must be (depth, width)")
    footprint = finite_values("footprint_m", footprint_m)
    if footprint.shape != (2,):
        raise ValueError("footprint_m must be (depth, width)")
    return positive("footprint depth", footprint[0]), positive("footprint width", footprint[1])


def _row_moment(weight: float, width: float, span: float) -> float:
    """Peak simply supported moment (kN m) for a sliding row of equal loads.

    Weight (kN), centre spacing and span (m) must be positive finite reals.
    """
    weight = positive("weight", weight)
    width = positive("width", width)
    span = positive("span", span)

    # L = n widths + r. From a centred row of n racks, the next centre
    # enters after (width - r)/2. With n+1 racks an end centre leaves
    # after r/2. Reflection covers shifts in the opposite direction.
    whole, remainder = divmod(span, width)
    n = int(whole)
    peak = weight * span / 4  # A rack at midspan is always possible.
    for count, travel in ((n, (width - remainder) / 2), (n + 1, remainder / 2)):
        if count < 2 or travel == 0:
            continue
        # count * travel <= span / 2, so the reaction changes by at
        # most half a load. Shear changes sign at a central rack.
        # Its moment peaks when it and the resultant are equally far
        # from midspan (Udoeyo, Structural Analysis, §9.4.4, Eq. 9.10).
        # This takes zero shift for odd counts and width / 4 for even
        # counts, subject to the available travel.
        offset = 0.0 if count % 2 else width / 2
        shift = min(offset / 2, travel)
        x = span / 2 - offset + shift
        reaction = count * weight * (0.5 - shift / span)
        left = (count - 1) // 2
        moment = reaction * x - weight * width * left * (left + 1) / 2
        peak = max(peak, moment)
    return peak


def rack_floor_load_screen(
    rack_weight_kn: float,
    footprint_m: Sequence[float],
    aisle_pitch_m: float,
    slab_span_m: float,
    live_load_allowance_kpa: float,
    slab_thickness_m: float | object = _OMITTED,
    support: str = "simply_supported",
    fy_mpa: float | object = _OMITTED,
) -> dict[str, Any]:
    """Uniform, single-rack and peak row utilisation on a one-way slab.

    Only a simply supported slab can clear the screen. For continuous slabs
    and cantilevers the single-rack and row ratios are simple-span comparisons
    only. Detailed analysis is required even if the thickness check passes.

    Every supplied number must be a positive finite real scalar, including
    both footprint dimensions. ``footprint_m`` is ``{"depth": ..., "width": ...}``
    or the one-dimensional pair ``(depth, width)`` (see :func:`rack_footprint`).
    Depth must not exceed ``aisle_pitch_m``. The ``support`` string must be a key
    of :data:`ACI_318_ONE_WAY_SPAN_DEPTH`. Omit ``slab_thickness_m`` to report
    deflection as not established and ``fy_mpa`` to use 60 000 psi. Explicit
    ``None`` and masked entries are refused.
    """
    w = positive("rack_weight_kn", rack_weight_kn)
    depth, width = rack_footprint(footprint_m)
    pitch = positive("aisle_pitch_m", aisle_pitch_m)
    span = positive("slab_span_m", slab_span_m)
    q_allow = positive("live_load_allowance_kpa", live_load_allowance_kpa)
    if _exceeds(depth, pitch):
        raise ValueError("footprint depth must not exceed aisle_pitch_m")
    if not isinstance(support, str) or support not in ACI_318_ONE_WAY_SPAN_DEPTH:
        raise ValueError("support must be one of " + ", ".join(ACI_318_ONE_WAY_SPAN_DEPTH))
    h = None if slab_thickness_m is _OMITTED else positive("slab_thickness_m", slab_thickness_m)
    fy = None if fy_mpa is _OMITTED else positive("fy_mpa", fy_mpa)

    q_eq = w / (width * pitch)
    u_uniform = q_eq / q_allow
    u_conc = 2.0 * w / (q_allow * pitch * span)
    moment = _row_moment(w, width, span)
    u_row = u_conc if moment == w * span / 4 else moment / (q_allow * pitch * span**2 / 8)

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
    if support != "simply_supported":
        reasons.append("concentrated and row moments assume a simply supported slab")
    if _exceeds(u_uniform, 1.0):
        reasons.append("uniform load above allowance")
    elif u_row > u_conc and _exceeds(u_row, 1.0):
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
        "concentrated_moment_utilisation": u_conc,
        "row_utilisation": u_row,
        "deflection": deflection,
        "detailed_analysis_required": bool(reasons),
        "reasons": reasons,
        "edition_basis": dict(EDITION_BASIS),
        "notice": "Screening result, not a design or sign-off.",
    }
