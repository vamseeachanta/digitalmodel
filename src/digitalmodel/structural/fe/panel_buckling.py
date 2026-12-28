"""Panel buckling from FE-extracted panel stresses (#6810).

Each stress row gives one panel's membrane stresses in MPa: ``sigma_x`` along
the stiffeners, ``sigma_y`` across them and ``tau`` in-plane shear, tension
positive (the usual FE sign convention). Rows are mapped to the existing
ABS (2024) 3-2-A4 check,
:func:`digitalmodel.structural.structural_analysis.abs_buckling_workflow.abs_panel_check`,
for a longitudinally framed bay:

- compression along the stiffeners = max(0, -sigma_x), raised to the
  3-2-A4/7.1 minimum working compression of 30/Q MPa, where Q is the
  material factor of 3-2-1/5.3 (1.0 for ordinary strength steel) given on
  the panel definition; without Q the compression modes are NOT_EVALUATED,
  never a pass (after-merge read of #6941, point 1);
- shear = |tau|;
- the stress ratio is a property of the panel definition, not of the FE row.

The 3-2-A4/3.3.3 flange rule (b_f/t_f <= 15, b_f half the flange width of a
tee, all of it for an angle, t_f as built) gives a ``stiffener flange`` row
for a tee or angle: PASS or FAIL when the panel definition gives the as-built
flange thickness, NOT_EVALUATED when it does not. A flat bar has no row
(after-merge read of #6941, point 2). Both clauses were checked against the
ABS 2023 text (Part 3, pp. 61, 410 and 412).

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
from collections.abc import Mapping
from dataclasses import asdict, dataclass

from digitalmodel.common.validate import finite, in_range, positive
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
FLANGE_MODE = "stiffener flange"
FLANGE_CLAUSE = "3-2-A4/3.3.3"
FLANGE_LIMIT = 15.0  # 3-2-A4/3.3.3: b_f/t_f <= 15
MINIMUM_WORKING_MPA = 30.0  # 3-2-A4/7.1: sigma_a = minimum 30/Q N/mm2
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
    """Net scantlings and material of one panel (mm, MPa), as the ABS module takes them.

    Domain: ``stress_ratio`` a finite real in [0, 1]; ``q_factor`` None or a
    finite real in (0, 1], the 3-2-1/5.3 material factor (1.0 ordinary
    strength steel, 0.78 H32, 0.72 H36, 0.68 or 0.66 H40);
    ``as_built_flange_thickness`` None or a finite real > 0 mm, for a tee or
    angle only. Booleans, NumPy booleans, masked values, NaN, infinities,
    complex, time values and text are refused.
    """

    geometry: StiffenedPanelGeometry
    material: MaterialProperties
    stress_ratio: float = 1.0
    q_factor: float | None = None
    as_built_flange_thickness: float | None = None

    def __post_init__(self):
        if not isinstance(self.geometry, StiffenedPanelGeometry):
            raise ValueError("panel geometry must be a StiffenedPanelGeometry")
        if not isinstance(self.material, MaterialProperties):
            raise ValueError("panel material must be a MaterialProperties")
        object.__setattr__(
            self, "stress_ratio", in_range("stress_ratio", self.stress_ratio, 0, 1)
        )
        if self.q_factor is not None:
            object.__setattr__(
                self, "q_factor",
                in_range("q_factor", self.q_factor, 0, 1, low_inclusive=False),
            )
        if self.as_built_flange_thickness is not None:
            if self.geometry.stiffener.section_type == "flatbar":
                raise ValueError("as_built_flange_thickness applies to a tee or angle, "
                                 "not a flat bar")
            object.__setattr__(
                self, "as_built_flange_thickness",
                positive("as_built_flange_thickness", self.as_built_flange_thickness),
            )

    @property
    def minimum_working_mpa(self) -> float | None:
        """3-2-A4/7.1 floor 30/Q MPa, or None when Q is not given."""
        return None if self.q_factor is None else MINIMUM_WORKING_MPA / self.q_factor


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
        # Only the reference the mapped ABS module cites is accepted:
        # ABS MVR 2024, 3-2-A4/9.1 (abs_buckling_workflow docstring). That
        # attribution is assumed: the clause number has not been confirmed
        # against the published 2024 text (the module's clauses were read
        # in the 2023 text). Any other standard is refused, not mapped.
        if (self.standard not in {"ABS", "ABS MVR", "ABS Rules for Building and Classing Marine Vessels"}
                or self.edition != "2024"
                or self.clause not in {"3-2-A4/9.1", "Part 3, 3-2-A4/9.1",
                                       "Part 3, Chapter 2, Appendix 4, 9.1"}):
            raise ValueError(f"unsupported panel criterion for {self.panel}: "
                             f"{self.standard} {self.edition} {self.clause} (accepted: "
                             f"ABS 2024 3-2-A4/9.1, clause attribution assumed)")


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


def _row(panel, mode, mode_clause, working, criterion, utilisation, status,
         minimum=None):
    return {
        "location": panel,
        "quantity": f"buckling {mode}",
        "mode": mode,
        "mode_clause": mode_clause,
        "value": working,
        "working_mpa": working,
        "minimum_working_mpa": minimum,
        "unit": UNIT,
        "utilisation": utilisation,
        "criterion": criterion,
        "status": status,
    }


def _flange_row(panel, definition, criterion, check):
    """The 3-2-A4/3.3.3 row of a tee or angle; None for a flat bar."""
    if definition is not None and definition.geometry.stiffener.section_type == "flatbar":
        return None
    row = {
        "location": panel,
        "quantity": "flange width-to-thickness b_f/t_f",
        "mode": FLANGE_MODE,
        "mode_clause": FLANGE_CLAUSE,
        "value": None,
        "working_mpa": None,
        "minimum_working_mpa": None,
        "limit": FLANGE_LIMIT,
        "unit": "-",
        "utilisation": None,
        "criterion": criterion,
        "status": "NOT_EVALUATED",
    }
    if check is not None and check.flange_complies is not None:
        row["value"] = check.flange_ratio
        row["utilisation"] = check.flange_ratio / FLANGE_LIMIT
        row["status"] = "PASS" if check.flange_complies else "FAIL"
    return row


def assess_panel_buckling(stresses, panels, criteria) -> dict:
    """One utilisation row per panel and buckling mode from FE panel stresses.

    ``stresses``: rows with ``panel``, ``sigma_x``, ``sigma_y``, ``tau`` and
    ``unit`` (must be ``"MPa"``); each stress a finite real (sign free), so a
    missing, None, NaN, infinite, boolean, masked, complex, time or text
    stress is refused. ``panels``: mapping of panel id to
    :class:`PanelDefinition`. ``criteria``: :class:`PanelBucklingCriterion`
    rows (or dicts), at most one per panel. A panel with a criterion row but
    no definition is refused.

    The compression modes use sigma_a = max(-sigma_x, 30/Q) (3-2-A4/7.1);
    a panel without Q gets them NOT_EVALUATED. A tee or angle gets a
    3-2-A4/3.3.3 flange row.

    Status per row is PASS, FAIL or NOT_EVALUATED; overall FAIL if any row
    fails, else NOT_EVALUATED if any row is unevaluated, else PASS.
    """
    if stresses is None or isinstance(stresses, (str, bytes, Mapping)):
        raise ValueError("panel stress table must be a sequence of rows")
    if not isinstance(panels, Mapping):
        raise ValueError("panels must be a mapping of panel id to PanelDefinition")
    if criteria is None or isinstance(criteria, (str, bytes, Mapping)):
        raise ValueError("criteria must be a sequence of criterion rows")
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
        minimum = None if definition is None else definition.minimum_working_mpa
        compression = max(0.0, -s["sigma_x"])
        if minimum is not None:
            compression = max(compression, minimum)
        shear = abs(s["tau"])
        check = None
        if criterion is None or definition is None:
            for mode in ABS_MODES:
                working = shear if mode == "plate shear" else compression
                rows.append(_row(panel, mode, None, working, None, None, "NOT_EVALUATED",
                                 None if mode == "plate shear" else minimum))
        else:
            check = _check(definition, compression, shear)
            ref = asdict(criterion)
            for m in check.modes:
                if m.mode != "plate shear" and minimum is None:
                    # The 7.1 floor cannot be applied without Q: not a pass.
                    rows.append(_row(panel, m.mode, m.clause, m.working_mpa, ref, None,
                                     "NOT_EVALUATED"))
                    continue
                rows.append(
                    _row(panel, m.mode, m.clause, m.working_mpa, ref, m.utilisation,
                         "PASS" if m.passes else "FAIL",
                         None if m.mode == "plate shear" else minimum)
                )
        flange = _flange_row(panel, definition,
                             None if criterion is None else asdict(criterion), check)
        if flange is not None:
            rows.append(flange)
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
        as_built_flange_thickness=definition.as_built_flange_thickness,
    )

