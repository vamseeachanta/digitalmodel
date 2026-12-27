"""Qualification-gate evaluation: demand against reference at a fixed tolerance."""

from __future__ import annotations

import math
import numbers
from typing import Any
from digitalmodel.common import validate as _v


def _is_numpy_time(x: Any) -> bool:
    # NumPy registers timedelta64 as a signedinteger, so it passes numbers.Real; refuse time types by dtype kind.
    return getattr(getattr(x, "dtype", None), "kind", None) in ("m", "M")


def _usable(x: Any) -> bool:
    # numbers.Real covers NumPy integer and float scalars; bool (and numpy.bool_, not a Real) are refused.
    return (isinstance(x, numbers.Real) and not isinstance(x, bool) and not _is_numpy_time(x)
            and math.isfinite(x))


def evaluate_gate(gate_id: str, *, demand: float | None, reference: float | None, tolerance: float,
                  unit: str = "", note: str = "") -> dict[str, Any]:
    """deviation = (demand - reference) / |reference|; PASS when |deviation| <= tolerance + 1e-12.

    A missing, non-finite or zero reference gives NOT_EVALUATED, never PASS.
    """
    _v.non_negative("tolerance", tolerance)
    row: dict[str, Any] = {"gate": gate_id, "demand": demand, "reference": reference,
                           "tolerance": tolerance, "unit": unit, "deviation": None,
                           "status": "NOT_EVALUATED", "note": note}
    if not (_usable(demand) and _usable(reference)) or reference == 0:
        return row
    dev = (float(demand) - float(reference)) / abs(float(reference))
    row["deviation"] = dev
    row["status"] = "PASS" if abs(dev) <= tolerance + 1e-12 else "FAIL"
    return row
