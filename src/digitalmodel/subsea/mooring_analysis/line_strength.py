"""Ship design breaking load and number of mooring lines from side area.

Source: IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, section 3 (ships with an
equipment number above 2,000). It assumes a 1.0 m/s current at bow or stern and
a 30 s mean wind of 25 m/s, ships at solid piers, and the lines of a normal
layout. Berths with more wind, or open to a cross current, need their own
analysis.
"""

from __future__ import annotations

from math import isfinite

BULK_OR_TANKER = 4
OTHER = 6


def _positive(name: str, value: float) -> float:
    if isinstance(value, bool) or not isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a finite positive number")
    return float(value)


def ship_design_mbl(side_area_m2: float) -> float:
    """Ship design minimum breaking load in kN: 0.1 A1 + 350 (3.2.1).

    ``side_area_m2`` is the side area above water at ballast draft (3.1.2). The
    lowest 3 m may be left out only when a solid pier shields it.
    """
    return 0.1 * _positive("side_area_m2", side_area_m2) + 350.0


def head_stern_breast_lines(side_area_m2: float, *, bulk_or_tanker: bool) -> float:
    """Head, stern and breast lines together, before rounding (3.3.1, 3.3.2)."""
    if not isinstance(bulk_or_tanker, bool):
        raise ValueError("bulk_or_tanker must be a boolean")
    constant = BULK_OR_TANKER if bulk_or_tanker else OTHER
    return 8.3e-4 * _positive("side_area_m2", side_area_m2) + constant


def adjusted_mbl(mbl_kn: float, lines_required: float, lines_fitted: int) -> float:
    """Breaking load in kN when the ship carries another number of lines (3.3.4)."""
    mbl_kn = _positive("mbl_kn", mbl_kn)
    ratio = _positive("lines_required", lines_required) / _positive("lines_fitted", lines_fitted)
    if ratio >= 1:
        return mbl_kn * ratio
    return min(1.2 * mbl_kn * ratio, mbl_kn)
