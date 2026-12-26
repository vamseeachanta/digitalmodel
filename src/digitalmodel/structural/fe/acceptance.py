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

from dataclasses import asdict, dataclass

from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.verification import GridConvergenceError, grid_convergence

__all__ = ["Criterion", "Exclusion", "assess_stresses", "mesh_convergence"]

UNITS = ("MPa",)
COMPARATORS = ("<=", "<")


def _unit(where: str, unit: object) -> str:
    if unit not in UNITS:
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
        object.__setattr__(self, "limit", positive("criterion limit", self.limit))
        _unit("criterion", self.unit)
        if self.comparator not in COMPARATORS:
            raise ValueError(
                f"criterion comparator must be one of {COMPARATORS}, got {self.comparator!r}"
            )
        lo = non_negative("criterion mesh_min_mm", self.mesh_min_mm)
        hi = positive("criterion mesh_max_mm", self.mesh_max_mm)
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
        object.__setattr__(self, "value", finite("exclusion value", self.value))
        _text("exclusion reason", self.reason)


def _criterion_for(quantity: str, h: float, criteria) -> Criterion | None:
    rows = [
        c
        for c in criteria
        if c.quantity == quantity and c.mesh_min_mm <= h < c.mesh_max_mm
    ]
    if len(rows) > 1:
        raise ValueError(
            f"criteria table is ambiguous for {quantity!r} at mesh {h} mm: {len(rows)} rows"
        )
    return rows[0] if rows else None


def assess_stresses(results, criteria, exclusions=()) -> dict:
    """Utilisation ``|value| / limit`` per result row against the matching criterion.

    ``results`` rows carry ``location``, ``quantity``, ``value``, ``unit`` and
    ``mesh_size_mm``. Status is PASS, FAIL, NOT_EVALUATED or EXCLUDED; the
    overall status is FAIL if any row fails, else NOT_EVALUATED if any row is
    unevaluated, else PASS.
    """
    results = list(results)
    if not results:
        raise ValueError("results table is empty; nothing to assess")
    criteria = [c if isinstance(c, Criterion) else Criterion(**c) for c in criteria]
    exclusions = [e if isinstance(e, Exclusion) else Exclusion(**e) for e in exclusions]
    used: set[int] = set()
    rows = []
    for i, r in enumerate(results):
        where = f"result row {i}"
        location = _text(f"{where} location", r.get("location"))
        quantity = _text(f"{where} quantity", r.get("quantity"))
        value = finite(f"{where} value", r.get("value"))
        _unit(where, r.get("unit"))
        h = positive(f"{where} mesh_size_mm", r.get("mesh_size_mm"))
        row = {
            "location": location,
            "quantity": quantity,
            "value": value,
            "unit": "MPa",
            "mesh_size_mm": h,
            "utilisation": None,
            "criterion": None,
        }
        match = [
            k
            for k, e in enumerate(exclusions)
            if e.location == location and e.value == value
        ]
        if match:
            used.update(match)
            row.update(status="EXCLUDED", exclusion_reason=exclusions[match[0]].reason)
        elif (c := _criterion_for(quantity, h, criteria)) is None:
            row["status"] = "NOT_EVALUATED"
        else:
            u = abs(value) / c.limit
            ok = u <= 1.0 if c.comparator == "<=" else u < 1.0
            row.update(
                utilisation=u, criterion=asdict(c), status="PASS" if ok else "FAIL"
            )
        rows.append(row)
    unused = [asdict(e) for k, e in enumerate(exclusions) if k not in used]
    if unused:
        raise ValueError(
            f"exclusion record matches no result row (location and value): {unused}"
        )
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

    The change is ``|f_fine - f_next| / |f_fine|``; above ``tolerance_pct`` the
    verdict is ``refine``. With three or more levels the three finest also give
    the Roache grid convergence index (Fs 1.25) from
    :func:`digitalmodel.verification.grid_convergence`.
    """
    tol = positive("tolerance_pct", tolerance_pct)
    per_mesh: dict[float, float] = {}
    for row in assessment["rows"]:
        if row["quantity"] == quantity and row["status"] != "EXCLUDED":
            h = row["mesh_size_mm"]
            per_mesh[h] = max(per_mesh.get(h, 0.0), abs(row["value"]))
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
    change = abs(f_fine - f_next) / f_fine * 100.0
    out = {
        "quantity": quantity,
        "governing": governing,
        "change_pct": change,
        "tolerance_pct": tol,
        "verdict": "refine" if change > tol else "converged",
        "gci_fine_pct": None,
        "gci_note": None,
    }
    if len(governing) >= 3:
        (h3, f3), (h2, f2), (h1, f1) = governing[-3:]
        try:
            out["gci_fine_pct"] = grid_convergence(
                (h1, h2, h3), (f1, f2, f3)
            ).gci_fine_pct
        except GridConvergenceError as exc:
            out["gci_note"] = f"not established: {exc}"
    else:
        out["gci_note"] = "not established: three mesh levels are needed"
    return out
