"""Panel buckling from FE-extracted panel stresses (#6810).

Each stress row gives one panel's membrane stresses in MPa: ``sigma_x`` along
the stiffeners, ``sigma_y`` across them and ``tau`` in-plane shear, tension
positive (the usual FE sign convention). Rows are mapped to the existing
ABS (2024) 3-2-A4 check,
:func:`digitalmodel.structural.structural_analysis.abs_buckling_workflow.abs_panel_check`,
for a longitudinally framed bay:

- compression along the stiffeners = max(0, -sigma_x);
- shear = |tau|;
- the stress ratio is a property of the panel definition, not of the FE row.

That check has no mode for compression across the stiffeners, so a panel
with sigma_y < 0 gets a ``plate transverse compression`` row that is
NOT_EVALUATED, never a pass. Standard, clause and edition come from the
criteria input, one row per panel; a panel with no criterion row is
NOT_EVALUATED. Output rows follow the row shape of the FE acceptance check
of #6789 (location, quantity, value, unit, utilisation, criterion, status).
No rule text is held here; the mode clauses are those of the ABS module.
"""

from __future__ import annotations

from collections import Counter
from dataclasses import asdict, dataclass

from digitalmodel.common.validate import finite, in_range
from digitalmodel.structural.structural_analysis.abs_buckling_workflow import (
    abs_panel_check,
)
from digitalmodel.structural.structural_analysis.models import MaterialProperties
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
)

__all__ = ["PanelBucklingCriterion", "PanelDefinition", "assess_panel_buckling"]

UNIT = "MPa"
TRANSVERSE_MODE = "plate transverse compression"
_STRESS_KEYS = ("sigma_x", "sigma_y", "tau")
# Mode names of abs_panel_check, in its output order (a test pins the match).
ABS_MODES = (
    "plate compression",
    "plate shear",
    "stiffener column",
    "stiffener torsion",
    "stiffener web",
)


def _text(where: str, value: object) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{where} must be non-empty text, got {value!r}")
    return value


@dataclass(frozen=True)
class PanelDefinition:
    """Net scantlings and material of one panel (mm, MPa), as the ABS module takes them."""

    geometry: StiffenedPanelGeometry
    material: MaterialProperties
    stress_ratio: float = 1.0

    def __post_init__(self):
        if not isinstance(self.geometry, StiffenedPanelGeometry):
            raise ValueError("panel geometry must be a StiffenedPanelGeometry")
        if not isinstance(self.material, MaterialProperties):
            raise ValueError("panel material must be a MaterialProperties")
        object.__setattr__(
            self, "stress_ratio", in_range("stress_ratio", self.stress_ratio, 0, 1)
        )


@dataclass(frozen=True)
class PanelBucklingCriterion:
    """One criteria-table row: the panel it covers and its source reference."""

    panel: str
    standard: str
    clause: str
    edition: str

    def __post_init__(self):
        for name in ("panel", "standard", "clause", "edition"):
            _text(f"criterion {name}", getattr(self, name))


def _stress_row(i: int, r: object) -> tuple[str, dict[str, float]]:
    where = f"panel stress row {i}"
    if not isinstance(r, dict):
        raise ValueError(f"{where} must be a mapping, got {type(r).__name__}")
    panel = _text(f"{where} panel", r.get("panel"))
    if r.get("unit") != UNIT:
        raise ValueError(f"{where} unit must be {UNIT!r}, got {r.get('unit')!r}")
    stresses = {}
    for key in _STRESS_KEYS:
        if key not in r or r[key] is None:
            raise ValueError(f"{where} is missing {key}")
        stresses[key] = finite(f"{where} {key}", r[key])
    return panel, stresses


def _row(panel, mode, mode_clause, working, criterion, utilisation, status):
    return {
        "location": panel,
        "quantity": f"buckling {mode}",
        "mode": mode,
        "mode_clause": mode_clause,
        "value": working,
        "working_mpa": working,
        "unit": UNIT,
        "utilisation": utilisation,
        "criterion": criterion,
        "status": status,
    }


def assess_panel_buckling(stresses, panels, criteria) -> dict:
    """One utilisation row per panel and buckling mode from FE panel stresses.

    ``stresses``: rows with ``panel``, ``sigma_x``, ``sigma_y``, ``tau`` and
    ``unit`` (must be ``"MPa"``); a missing, non-numeric or non-finite stress
    is refused. ``panels``: mapping of panel id to :class:`PanelDefinition`.
    ``criteria``: :class:`PanelBucklingCriterion` rows (or dicts), at most one
    per panel. A panel with a criterion row but no definition is refused.

    Status per row is PASS, FAIL or NOT_EVALUATED; overall FAIL if any row
    fails, else NOT_EVALUATED if any row is unevaluated, else PASS.
    """
    stresses = list(stresses)
    if not stresses:
        raise ValueError("panel stress table is empty; nothing to assess")
    criteria = [
        c if isinstance(c, PanelBucklingCriterion) else PanelBucklingCriterion(**c)
        for c in criteria
    ]
    repeated = [p for p, n in Counter(c.panel for c in criteria).items() if n > 1]
    if repeated:
        raise ValueError(f"criteria table has more than one row for panel(s) {repeated}")
    by_panel = {c.panel: c for c in criteria}
    parsed = [_stress_row(i, r) for i, r in enumerate(stresses)]

    rows = []
    for panel, s in parsed:
        criterion = by_panel.get(panel)
        definition = panels.get(panel)
        if definition is None:
            if criterion is not None:
                raise ValueError(f"panel {panel!r} has a criterion row but no definition")
        elif not isinstance(definition, PanelDefinition):
            raise ValueError(f"panel {panel!r} definition must be a PanelDefinition")
        compression = max(0.0, -s["sigma_x"])
        shear = abs(s["tau"])
        if criterion is None or definition is None:
            for mode in ABS_MODES:
                working = shear if mode == "plate shear" else compression
                rows.append(_row(panel, mode, None, working, None, None, "NOT_EVALUATED"))
        else:
            check = _check(definition, compression, shear)
            ref = asdict(criterion)
            for m in check.modes:
                rows.append(
                    _row(panel, m.mode, m.clause, m.working_mpa, ref, m.utilisation,
                         "PASS" if m.passes else "FAIL")
                )
        if s["sigma_y"] < 0:
            rows.append(
                _row(panel, TRANSVERSE_MODE, None, -s["sigma_y"],
                     None if criterion is None else asdict(criterion), None,
                     "NOT_EVALUATED")
            )

    statuses = {r["status"] for r in rows}
    overall = (
        "FAIL"
        if "FAIL" in statuses
        else "NOT_EVALUATED" if "NOT_EVALUATED" in statuses else "PASS"
    )
    return {"status": overall, "rows": rows}


def _check(definition: PanelDefinition, compression: float, shear: float):
    return abs_panel_check(
        definition.geometry,
        definition.material,
        compression_mpa=compression,
        shear_mpa=shear,
        stress_ratio=definition.stress_ratio,
    )

