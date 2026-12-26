"""FE acceptance by value (#6789): judge extracted FE stresses against a criteria table.

The criteria are input data (quantity, limit, unit, comparator, standard,
clause, edition and the mesh-size range the limit applies to); no rule text
is held here. A result whose mesh size or quantity has no criterion row is
``NOT_EVALUATED``, never a pass. Singular peaks leave the check only through
an :class:`Exclusion` record with a written reason, and every record is
listed in the output. Stresses are in MPa and mesh sizes in mm, as the
results schema of #6787 writes them.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import asdict, dataclass
from decimal import Decimal
from fractions import Fraction
from itertools import pairwise

import numpy as np

from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.verification import grid_convergence

__all__ = ["Criterion", "Exclusion", "assess_stresses", "mesh_convergence"]

UNITS = ("MPa",)
COMPARATORS = ("<=", "<")


def _number(name, value, validate=finite) -> float:
    """Keep a float conversion from turning distinct input values into equality."""
    result = validate(name, value)
    if isinstance(value, (np.ndarray, np.generic)):
        value = value.item()
    if isinstance(value, Decimal):
        changed = value != Decimal(str(result))
    else:
        changed = value != result
    if changed:
        raise ValueError(f"{name} loses precision when converted to float")
    return result


def _unit(where: str, unit: object) -> str:
    if not isinstance(unit, str) or unit not in UNITS:
        raise ValueError(f"{where} unit must be one of {UNITS}, got {unit!r}")
    return unit


def _text(where: str, value: object) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{where} must be non-empty text, got {value!r}")
    return value


@dataclass(frozen=True)
class Criterion:
    """One criteria-table row; applies to mesh sizes ``mesh_min_mm <= h < mesh_max_mm``."""

    quantity: str
    limit: float
    unit: str
    comparator: str
    standard: str
    clause: str
    edition: str
    mesh_min_mm: float
    mesh_max_mm: float

    def __post_init__(self):
        for name in ("quantity", "standard", "clause", "edition"):
            _text(f"criterion {name}", getattr(self, name))
        object.__setattr__(
            self, "limit", _number("criterion limit", self.limit, positive)
        )
        _unit("criterion", self.unit)
        if not isinstance(self.comparator, str) or self.comparator not in COMPARATORS:
            raise ValueError(
                f"criterion comparator must be one of {COMPARATORS}, got {self.comparator!r}"
            )
        lo = _number("criterion mesh_min_mm", self.mesh_min_mm, non_negative)
        hi = _number("criterion mesh_max_mm", self.mesh_max_mm, positive)
        if hi <= lo:
            raise ValueError(f"criterion mesh range is empty: [{lo}, {hi}) mm")
        object.__setattr__(self, "mesh_min_mm", lo)
        object.__setattr__(self, "mesh_max_mm", hi)


@dataclass(frozen=True)
class Exclusion:
    """An explicit record that removes one singular peak from the check."""

    location: str
    value: float
    reason: str

    def __post_init__(self):
        _text("exclusion location", self.location)
        object.__setattr__(self, "value", _number("exclusion value", self.value))
        _text("exclusion reason", self.reason)


def _table(name, rows):
    if isinstance(rows, (str, bytes, Mapping)):
        raise ValueError(f"{name} must be a sequence of rows")
    try:
        return list(rows)
    except TypeError as exc:
        raise ValueError(f"{name} must be a sequence of rows") from exc


def _checked_results(results, exclusions):
    """Match each explicit exclusion to exactly one result, including on readback."""
    records = {(e.location, e.value): e for e in exclusions}
    if len(records) != len(exclusions):
        raise ValueError("ambiguous exclusion records for the same location and value")
    used = set()
    for i, r in enumerate(results):
        where = f"result row {i}"
        if not isinstance(r, Mapping):
            raise ValueError(f"{where} must be a mapping")
        location = _text(f"{where} location", r.get("location"))
        quantity = _text(f"{where} quantity", r.get("quantity"))
        value = _number(f"{where} value", r.get("value"))
        _unit(where, r.get("unit"))
        h = _number(f"{where} mesh_size_mm", r.get("mesh_size_mm"), positive)
        record = records.get((location, value))
        if record is not None:
            if record in used:
                raise ValueError(
                    f"ambiguous exclusion at {location!r} matches multiple rows"
                )
            used.add(record)
        yield r, location, quantity, value, h, record
    if len(used) != len(records):
        raise ValueError("exclusion record matches no result row (location and value)")


def _exclusions(rows):
    return [
        e if isinstance(e, Exclusion) else Exclusion(**e)
        for e in _table("exclusions", rows)
    ]


def _criterion_for(quantity: str, h: float, criteria) -> Criterion | None:
    for c in criteria:
        if c.quantity == quantity and c.mesh_min_mm <= h < c.mesh_max_mm:
            return c
    return None


def assess_stresses(results, criteria, exclusions=()) -> dict:
    """Utilisation ``|value| / limit`` per result row against the matching criterion.

    ``results`` rows carry ``location``, ``quantity``, ``value``, ``unit`` and
    ``mesh_size_mm``. Status is PASS, FAIL, NOT_EVALUATED or EXCLUDED; the
    overall status is FAIL if any row fails, else NOT_EVALUATED if any row is
    unevaluated or all are excluded, else PASS.
    """
    results = _table("results", results)
    if not results:
        raise ValueError("results table is empty; nothing to assess")
    criteria = [
        c if isinstance(c, Criterion) else Criterion(**c)
        for c in _table("criteria", criteria)
    ]
    if not criteria:
        raise ValueError("criteria table is empty")
    criteria.sort(key=lambda c: (c.quantity, c.mesh_min_mm))
    for left, right in pairwise(criteria):
        if left.quantity == right.quantity and left.mesh_max_mm > right.mesh_min_mm:
            raise ValueError(f"criteria table is ambiguous for {left.quantity!r}")
    exclusions = _exclusions(exclusions)
    rows = []
    for _, location, quantity, value, h, record in _checked_results(
        results, exclusions
    ):
        row = {
            "location": location,
            "quantity": quantity,
            "value": value,
            "unit": "MPa",
            "mesh_size_mm": h,
            "utilisation": None,
            "criterion": None,
        }
        if record is not None:
            row.update(status="EXCLUDED", exclusion_reason=record.reason)
        elif (c := _criterion_for(quantity, h, criteria)) is None:
            row["status"] = "NOT_EVALUATED"
        else:
            stress = abs(value)
            u = finite("utilisation", stress / c.limit)
            if stress and not u:
                raise ValueError("utilisation underflows to zero")
            ok = stress <= c.limit if c.comparator == "<=" else stress < c.limit
            row.update(
                utilisation=u, criterion=asdict(c), status="PASS" if ok else "FAIL"
            )
        rows.append(row)
    statuses = {row["status"] for row in rows}
    overall = (
        "FAIL"
        if "FAIL" in statuses
        else "NOT_EVALUATED"
        if "NOT_EVALUATED" in statuses or "PASS" not in statuses
        else "PASS"
    )
    return {
        "status": overall,
        "rows": rows,
        "exclusions": [asdict(e) for e in exclusions],
    }


def mesh_convergence(
    assessment: dict, quantity: str, tolerance_pct: float = 2.0
) -> dict:
    """Governing non-excluded stress per mesh level and its change over the two finest meshes.

    Supply the full output of assess_stresses. Each of the two finest levels
    for this quantity needs a non-excluded value. A missing third value
    leaves the GCI unestablished.

    The change is ``|f_fine - f_next| / |f_fine|``; above ``tolerance_pct`` the
    verdict is ``refine``. With three or more levels the three finest also give
    the Roache grid convergence index (Fs 1.25) from
    :func:`digitalmodel.verification.grid_convergence`.
    """
    tol = _number("tolerance_pct", tolerance_pct, positive)
    _text("quantity", quantity)
    if not isinstance(assessment, Mapping):
        raise ValueError("assessment must be a mapping")
    rows = _table("assessment rows", assessment.get("rows"))
    exclusions = _exclusions(assessment.get("exclusions", ()))
    per_mesh: dict[float, float] = {}
    levels = set()
    for row, _, q, value, h, record in _checked_results(rows, exclusions):
        status = _text("status", row.get("status"))
        if record is not None:
            if status != "EXCLUDED" or row.get("exclusion_reason") != record.reason:
                raise ValueError("status or reason disagrees with exclusion")
        elif status not in ("PASS", "FAIL", "NOT_EVALUATED"):
            raise ValueError("invalid status or missing exclusion record")
        if q == quantity:
            levels.add(h)
            if record is None:
                per_mesh[h] = max(per_mesh.get(h, 0.0), abs(value))
    finest = sorted(levels)[:3]
    if any(h not in per_mesh for h in finest[:2]):
        raise ValueError("no non-excluded stress on one of the two finest meshes")
    if len(per_mesh) < 2:
        raise ValueError(
            f"mesh convergence needs at least two mesh levels for {quantity!r}, got {len(per_mesh)}"
        )
    governing = sorted(per_mesh.items(), reverse=True)  # coarse to fine
    (_, f_next), (_, f_fine) = governing[-2:]
    if f_fine == 0.0:
        raise ValueError(
            f"governing {quantity!r} on the finest mesh is zero; relative change undefined"
        )
    # Compare the decimal inputs exactly, e.g. 0.100 vs 0.098 is exactly 2%.
    fine = Fraction(str(f_fine))
    change = abs(fine - Fraction(str(f_next))) * 100 / fine
    out = {
        "quantity": quantity,
        "governing": governing,
        "change_pct": finite("change_pct", change),
        "tolerance_pct": tol,
        "verdict": "refine" if change > Fraction(str(tol)) else "converged",
        "gci_fine_pct": None,
        "gci_note": None,
    }
    if len(finest) == 3 and finest[2] not in per_mesh:
        out["gci_note"] = (
            "not established: no non-excluded stress on the third finest mesh"
        )
    elif len(governing) >= 3:
        (h3, f3), (h2, f2), (h1, f1) = governing[-3:]
        try:
            gci = grid_convergence((h1, h2, h3), (f1, f2, f3)).gci_fine_pct
            out["gci_fine_pct"] = positive("gci_fine_pct", gci)
        except (ValueError, ArithmeticError) as exc:
            out["gci_note"] = f"not established: {exc}"
    else:
        out["gci_note"] = "not established: three mesh levels are needed"
    return out
