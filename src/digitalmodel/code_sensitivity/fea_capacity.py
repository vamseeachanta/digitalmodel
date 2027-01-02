"""Capacity beyond the code formulas: FEA methods beside the code spread.

A ``CapacityRow`` is one way of establishing the module's quantity other than the
code functions in the registry: a design-by-analysis FE method, or a code that
digitalmodel does not hold. A row carries a value only with the evidence that
produced it (a solved run, its program and its file or hash). Without that, the
value is ``None`` and the row states what is missing. No row is computed here.

``capacity_rows(module)`` returns the rows registered for a module; a caller that
has solved a model (in ANSYS, CalculiX, SACS or any other FE program) passes its
own rows to the report instead. ``fea_preparation(result)`` returns the FE input
that digitalmodel can write for the case without a licence, or ``None``.
"""
from __future__ import annotations

import hashlib
import math
import re
from dataclasses import dataclass
from typing import Any, Mapping

FEA = "FEA"
CODE_NOT_HELD = "code not held in digitalmodel"
KINDS = (FEA, CODE_NOT_HELD)
_SHA256 = re.compile(r"[0-9a-f]{64}")


def _text(value: Any) -> bool:
    """True for a string with at least one non-blank character."""
    return isinstance(value, str) and bool(value.strip())


@dataclass(frozen=True)
class CapacityRow:
    """One non-registry capacity basis for the module's quantity, in the module's unit.

    ``acceptance`` holds criterion values with their clause only (no transcribed text).
    A value requires ``evidence`` (program, run, file or hash); without a value,
    ``status`` names the missing evidence and the verdict stays ``None``.
    """

    kind: str
    basis: str  # standard, edition and clause
    method: str
    acceptance: str
    tool: str  # digitalmodel function, or the statement that none exists
    value: float | None = None
    verdict: bool | None = None
    evidence: str = ""
    status: str = ""
    deck_sha256: str | None = None

    def __post_init__(self) -> None:
        if self.kind not in KINDS:
            raise ValueError(f"kind must be one of {KINDS}")
        # Text fields of only blank space carry nothing, so they count as missing.
        if not all(_text(f) for f in (self.basis, self.method, self.acceptance, self.tool)):
            raise ValueError("basis, method, acceptance and tool are required")
        # The report prints PASS only for True and FAIL only for False (report._verdict).
        if self.verdict is not None and not isinstance(self.verdict, bool):
            raise ValueError("verdict must be True, False or None")
        if self.value is None:
            if not _text(self.status):
                raise ValueError("a row without a value must state the missing evidence in status")
            if self.verdict is not None:
                raise ValueError("a verdict requires a value")
            if self.deck_sha256 is not None:
                raise ValueError("deck_sha256 requires a value: a deck is evidence of a solved run")
        else:
            if isinstance(self.value, bool) or not isinstance(self.value, (int, float)) or not math.isfinite(self.value):
                raise ValueError("value must be a finite number")
            if not _text(self.evidence):
                raise ValueError("a value requires evidence: program, run and file or hash")
        # The report matches it against FeaPreparation.sha256, a lowercase hex digest.
        if self.deck_sha256 is not None and not (
                isinstance(self.deck_sha256, str) and _SHA256.fullmatch(self.deck_sha256)):
            raise ValueError("deck_sha256 must be a 64-character lowercase hex SHA-256 digest")

    @property
    def established(self) -> bool:
        return self.value is not None


_NO_SOLVER = "no solved FE model"
_ASME = "ASME BPVC VIII-2 (2021) Part 5"
_S_MISSING = "S for this steel is not in ASME II-D; S is an engineering input"

PADEYE_ROWS = (
    CapacityRow(
        FEA, f"{_ASME}, 5.2.2 elastic stress analysis",
        "Linear elastic FE; stresses linearised on classification lines through the "
        "net section beside and above the hole",
        "Pm <= S; PL <= 1.5S; PL + Pb <= 1.5S; PL + Pb + Q <= S_PS (5.2.2, 5.5.6)",
        "digitalmodel.solvers.calculix.stress_linearization.linearize and elastic_checks "
        "(run on supplied FE stresses)",
        status=f"{_NO_SOLVER}; {_S_MISSING}"),
    CapacityRow(
        FEA, f"{_ASME}, 5.2.3 limit-load analysis",
        "Small-displacement, elastic-perfectly-plastic FE with yield 1.5S",
        "Converged solution at 1.5 x design load combination (Table 5.4)",
        "none in digitalmodel: needs a non-linear FE solver",
        status=f"{_NO_SOLVER}; {_S_MISSING}"),
    CapacityRow(
        FEA, f"{_ASME}, 5.2.4 elastic-plastic analysis",
        "Large-displacement FE with true stress-strain curve (Annex 3-D)",
        "Global criterion: converged solution at 2.4 x design load combination (Table 5.5)",
        "none in digitalmodel: needs a non-linear FE solver",
        status=_NO_SOLVER),
    CapacityRow(
        FEA, "DNV-RP-C208 (edition not fixed in digitalmodel)",
        "Non-linear FE capacity (ULS) of the padeye plate, with pin contact",
        "Acceptance values and clause not held in digitalmodel; take them from the edition applied",
        "none in digitalmodel: needs a non-linear FE solver",
        status=_NO_SOLVER + "; acceptance values not transcribed"),
    CapacityRow(
        FEA, "DNV-ST-0378 (edition not fixed in digitalmodel)",
        "FE assessment of lifting-appliance structure, where the padeye is part of one",
        "Acceptance values and clause not held in digitalmodel; take them from the edition applied",
        "none in digitalmodel",
        status=_NO_SOLVER + "; applicability and acceptance values not established"),
    CapacityRow(
        FEA, "Screen only (not a code capacity): peak von Mises <= chosen code allowable stress",
        "Linear elastic plane-stress plate with the pin hole, bearing load on the upper hole "
        "edge, base fixed; rectangular idealisation of the round head",
        "Utilisation = peak von Mises / 'allowable stress' step of the chosen code; ranks "
        "options only, because the elastic peak at the hole exceeds the net-section stress",
        "digitalmodel.ansys.padeye.generate_padeye_apdl (input written, see appendix)",
        status=_NO_SOLVER + "; mesh convergence not established"),
    CapacityRow(
        CODE_NOT_HELD, "ASME BTH-1 (2023), 3-3.3 pinned connections",
        "Code formulas for tension, bearing, shear-out and dishing at the pin hole",
        "Design factor Nd = 2.00 (Design Category A) or 3.00 (Category B) (3-1.3)",
        "none in digitalmodel",
        status="ASME BTH-1 is not implemented in digitalmodel"),
)

_ROWS: dict[str, tuple[CapacityRow, ...]] = {"lifting_padeye": PADEYE_ROWS}


def capacity_rows(module: str) -> tuple[CapacityRow, ...]:
    """Rows registered for ``module``; an empty tuple means none are registered."""
    return _ROWS.get(module, ())


@dataclass(frozen=True)
class FeaPreparation:
    """FE input written for the case without a licence; it is not a solution."""

    tool: str
    filename: str
    text: str
    assumptions: tuple[str, ...]

    @property
    def sha256(self) -> str:
        return hashlib.sha256(self.text.encode("utf-8")).hexdigest()


def _chosen(result: Mapping[str, Any]) -> Mapping[str, Any]:
    return next(r for r in result["codes"] if r["code"] == result["chosen_code"])


def _padeye_preparation(result: Mapping[str, Any]) -> FeaPreparation:
    from digitalmodel.ansys.padeye import PadeyeGeometry, generate_padeye_apdl

    inputs = result["inputs"]
    steps = _chosen(result)["steps"]
    radius = inputs["outer_radius_mm"]
    height = 3.0 * radius
    allowable = steps["allowable stress"]["value"]
    geometry = PadeyeGeometry(
        plate_width_mm=2.0 * radius, plate_height_mm=height, thickness_mm=inputs["plate_thickness_mm"],
        hole_diameter_mm=inputs["hole_diameter_mm"], hole_center_x_mm=radius, hole_center_y_mm=height - radius,
        sling_load_kn=steps["design load"]["value"], sling_angle_deg=0.0,
        yield_strength_mpa=inputs["yield_strength_mpa"],
        design_factor=inputs["yield_strength_mpa"] / allowable, element_size_mm=5.0)
    assumptions = (
        f"Plate width 2 x outer radius = {2.0 * radius:g} mm; the round head is idealised as a rectangle, "
        "so corner material outside the radius is included.",
        f"Plate height 3 x outer radius = {height:g} mm, fixed along the base; this height is not a code input.",
        f"Load: the chosen code's design load, {steps['design load']['value']:.5g} kN, vertical, "
        "shared equally by the nodes on the upper hole edge; no pin or contact model.",
        f"Allowable stress {allowable:.5g} MPa from the chosen code; design factor = yield / allowable.",
        "Element size 5 mm, one level only: a 10 / 5 / 2.5 mm ladder is needed before any value is used.",
    )
    return FeaPreparation("digitalmodel.ansys.padeye.generate_padeye_apdl", "padeye_screen.inp",
                          generate_padeye_apdl(geometry), assumptions)


_PREPARATIONS = {"lifting_padeye": _padeye_preparation}


def fea_preparation(result: Mapping[str, Any]) -> FeaPreparation | None:
    """The FE input digitalmodel writes for this case, or ``None`` when it has none."""
    builder = _PREPARATIONS.get(result["module"])
    return builder(result) if builder else None
