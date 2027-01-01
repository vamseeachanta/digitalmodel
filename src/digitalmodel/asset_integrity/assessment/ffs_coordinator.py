# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Canonical FFS coordinator — one data model + one orchestration call
# ABOUTME: chaining the validated Phase-1 assessment modules end to end.
"""Canonical Fitness-For-Service coordinator (Phase-1 path).

This is the single entry point and unified data model for an FFS metal-loss
assessment. It chains the validated Phase-1 modules in one call:

    GridParser -> FFSRouter -> Level1Screener -> Level2Engine
                -> FFSDecision -> MeasurementSufficiency

so callers (engine, reports, dashboards, lookup/query layers) get one
`FFSAssessmentResult` instead of having to wire six modules and remember each
field name. No assessment physics is implemented here — every number comes from
the modules that already have golden tests; this layer only orchestrates and
normalises the result.

The legacy `asset_integrity/common/API579_components.py` (GML/LML via the
`API579` engine basename) remains for backward compatibility but is **not** the
path new code should build on — see
`docs/domains/asset-integrity/ffs-architecture.md`.

Units: inches and psi (consistent with the Phase-1 modules).
"""

from __future__ import annotations

from dataclasses import dataclass, field
import math
from pathlib import Path
from typing import Any, Mapping, Optional, Union

import numpy as np
import pandas as pd

from digitalmodel.asset_integrity.applicability import Applicability, flagged, merge
from digitalmodel.asset_integrity.composite_repair import (
    REQUIRED_CONTEXT_FIELDS,
    CompositeRepairParameters,
    recommend_composite_repair,
)
from digitalmodel.codes import API_579
from digitalmodel.common import validate
from .ffs_decision import FFSDecision
from .ffs_router import FFSRouter
from .grid_parser import AXIAL_COORDINATES_ATTR, SUPPLIED_COORDINATES, GridParser
from .level1_screener import Level1Screener
from .level2_engine import Level2Engine
from .measurement_sufficiency import MeasurementSufficiency
from .pitting import (
    assess_pitting_level2_equivalent_lta,
    characterize_pit_field,
    crack_examination_action,
    pit_couple_data,
    screen_pitting_level1,
)

GridLike = Union[pd.DataFrame, np.ndarray, str, Path]

# Component types whose geometry the Phase-1 chain models: a cylindrical shell
# (t_min per B31.4/B31.8 or ASME VIII UG-27(c)(1), Part 4/5 cylindrical
# Folias factor).  Other types are rejected, not given pipe calculations
# under another label (#3279 A10).
SUPPORTED_COMPONENT_TYPES = frozenset({"pipe", "cylindrical_shell"})


@dataclass
class FFSComponent:
    """The component under assessment (geometry, code, material, condition)."""

    component_id: str
    design_code: str  # e.g. "B31.8", "B31.4", "ASME_VIII_DIV1"
    nominal_od_in: float
    nominal_wt_in: float
    design_pressure_psi: float
    smys_psi: Optional[float] = None
    # Omission is absent evidence; supply zero explicitly to assume no corrosion.
    corrosion_rate_in_per_yr: Optional[float] = None
    fca_in: float = 0.0  # future corrosion allowance, deducted from the grid
    rsf_a: float = 0.90  # allowable remaining strength factor
    component_type: str = "pipe"  # one of SUPPORTED_COMPONENT_TYPES
    # Required for ASME_VIII_DIV1 (allowable stress at design temperature).
    allowable_stress_psi: Optional[float] = None


@dataclass
class FFSAssessmentResult:
    """Unified FFS result — the canonical record for downstream consumers."""

    component_id: str
    assessment_type: str  # "GML" | "LML" | "PITTING"
    level_reached: int  # 0 (pitting not evaluated), 1 (screening), 2 (RSF needed)
    t_nominal_in: float
    t_min_in: float
    t_measured_min_in: float
    t_measured_avg_in: float
    fca_in: float
    rsf: float
    rsf_a: float
    folias_factor: float
    remaining_life_yr: float
    verdict: str  # ACCEPT/MONITOR/RE_RATE/REPAIR/REPLACE/ESCALATE
    rerated_pressure_psi: float  # screening re-rate = P_design * min(1, rsf/rsf_a)
    sufficiency_status: str  # SUFFICIENT/TAKE_MORE/ESCALATE
    repair_recommendation: Optional[dict[str, Any]] = None
    sufficiency: Any = None  # SufficiencyResult
    level1: dict = field(default_factory=dict)
    level2: dict = field(default_factory=dict)
    decision: dict = field(default_factory=dict)
    details: dict = field(default_factory=dict)
    code_reference: str = API_579.label  # governing FFS code
    # Validity record merged from the strength methods (#1094).  Defaults to
    # all-clear so existing constructors are unaffected; any raised flag has
    # already turned ``verdict`` into ESCALATE.
    applicability: Applicability = field(default_factory=Applicability)
    # Actions still open whatever the verdict (e.g. crack examination at pits).
    required_actions: list = field(default_factory=list)

    @property
    def passes(self) -> bool:
        """True when the component is fit-for-service without re-rating.

        Clearance also requires the measurement-sufficiency evaluation to be
        ``SUFFICIENT`` and no withheld criterion in
        ``details["clearance_withheld"]``: an ACCEPT/MONITOR verdict with
        TAKE_MORE or ESCALATE sufficiency is provisional, not a clearance
        (#3279 A11).
        """
        return (self.verdict in ("ACCEPT", "MONITOR")
                and self.sufficiency_status == "SUFFICIENT"
                and not self.details.get("clearance_withheld"))

    def to_dict(self) -> dict:
        """JSON-serialisable summary (for lookup tables / query layers)."""
        payload = {
            "component_id": self.component_id,
            "assessment_type": self.assessment_type,
            "level_reached": self.level_reached,
            "t_nominal_in": self.t_nominal_in,
            "t_min_in": self.t_min_in,
            "t_measured_min_in": self.t_measured_min_in,
            "t_measured_avg_in": self.t_measured_avg_in,
            "fca_in": self.fca_in,
            "rsf": self.rsf,
            "rsf_a": self.rsf_a,
            "folias_factor": self.folias_factor,
            "remaining_life_yr": self.remaining_life_yr,
            "verdict": self.verdict,
            "rerated_pressure_psi": self.rerated_pressure_psi,
            "sufficiency_status": self.sufficiency_status,
            "passes": self.passes,
            "code_reference": self.code_reference,
        }
        if self.repair_recommendation is not None:
            payload["repair_recommendation"] = self.repair_recommendation
        if not self.applicability.ok:
            # Added only when raised so the indexed 16-key surface (#1066)
            # is unchanged for every in-range assessment.
            payload["applicability"] = self.applicability.to_dict()
        basis = self.details.get("router", {}).get("routing_basis", {})
        if basis.get("reference"):
            # Like the two keys above: present only when there is a paragraph
            # basis (single pit or isolated pair) or an open action to report.
            payload["routing_basis"] = basis
        if self.required_actions:
            payload["required_actions"] = self.required_actions
        for key, value in payload.items():
            if isinstance(value, float) and math.isnan(value):
                payload[key] = None
        return payload


def assess_component(
    component: FFSComponent,
    grid: GridLike,
    *,
    input_units: str = "in",
    force_type: Optional[str] = None,
    row_spacing_in: Optional[float] = None,
    repair_context: Optional[Mapping[str, Any]] = None,
) -> FFSAssessmentResult:
    """Run the full Phase-1 FFS chain and return one unified result.

    Args:
        component: pipe or cylindrical shell :class:`FFSComponent` with
            finite nonnegative future corrosion allowance in inches.
        grid: wall-thickness measurement grid — a pandas DataFrame, a 2-D numpy
            array, or a path to a CSV. GridParser normalizes finite nonnegative
            thicknesses and preserves gaps as unmeasured cells.
        input_units: ``"in"`` (default) or ``"mm"`` — passed to GridParser.
        force_type: override the auto-classification
            ("GML"/"LML"/"PITTING").
        row_spacing_in: Optional finite positive axial pitch in inches.
            When supplied it establishes the grid's physical row coordinates.
        repair_context: composite-repair screening context, used only for
            REPAIR verdicts.  Leak and through-wall state, service, pressure,
            temperature, axial load and repair life must all be stated; when
            any is missing the recommendation is a ``NOT_EVALUATED`` record
            naming the missing fields, never a candidate list (#3279 A32).

    The future corrosion allowance ``component.fca_in`` is deducted from every
    reading before the Level 1 wall screen and the Level 2 strength
    assessment; a ligament consumed by the FCA is not evaluated (#3279 A09).
    """
    component_type = str(component.component_type).strip().lower()
    if component_type not in SUPPORTED_COMPONENT_TYPES:
        raise ValueError(
            f"component_type {component.component_type!r} is not supported by the "
            f"cylindrical-shell FFS chain; choose from {sorted(SUPPORTED_COMPONENT_TYPES)}."
        )
    try:
        fca = validate.non_negative("fca_in", component.fca_in)
        if row_spacing_in is not None:
            row_spacing_in = validate.positive("row_spacing_in", row_spacing_in)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    _check_repair_context(repair_context)
    df = _to_grid_df(grid, input_units)
    if row_spacing_in is not None:
        df = df.copy()
        df.index = np.arange(len(df), dtype=float) * row_spacing_in
        df.attrs[AXIAL_COORDINATES_ATTR] = SUPPLIED_COORDINATES

    route = FFSRouter.classify(
        df, component.nominal_od_in, component.nominal_wt_in, force_type=force_type
    )
    atype = route["assessment_type"]

    screener = Level1Screener(
        design_code=component.design_code,
        nominal_od_in=component.nominal_od_in,
        design_pressure_psi=component.design_pressure_psi,
        smys_psi=component.smys_psi,
        allowable_stress_psi=component.allowable_stress_psi,
    )
    t_min = screener.t_min()
    t_mm = GridParser.min_thickness(df)
    t_am = GridParser.mean_thickness(df)
    net_mm = t_mm - fca
    consumed = net_mm <= 0 or math.isclose(t_mm, fca, rel_tol=1e-9)
    if not math.isfinite(t_mm):
        # No measured cell: the wall screen is not evaluated (the decision
        # raises ffs.wall_not_evaluated for the non-finite wall).
        l1 = {"verdict": "NOT_EVALUATED", "t_min_in": t_min, "t_mm_in": t_mm,
              "margin_in": float("nan"), "design_code": screener._code}
    elif consumed:
        l1 = {"verdict": "FAIL_LEVEL_1", "t_min_in": t_min, "t_mm_in": 0.0,
              "margin_in": -t_min, "design_code": screener._code}
    else:
        l1 = screener.evaluate(net_mm)
    l1 = {**l1, "fca_in": fca, "t_measured_min_in": t_mm}

    # Pits are characterized on every route: an isolated pit assessed under
    # Part 5 needs the same crack examination as a pit field.
    pit_char = characterize_pit_field(
        df, component.nominal_wt_in, row_spacing_in=row_spacing_in,
    )
    has_pits = (atype == "PITTING"
                or FFSRouter.pitting_morphology(pit_char)["sharp_pits"])
    if atype == "PITTING":
        # API 579-1 Part 6 (tracer): characterize the pit field, apply the
        # conservative closed-form Level 1 screen on top of the code t_min
        # check, and bound Level 2 by an equivalent LTA run through the
        # validated Part 5 engine (see assessment/pitting.py for the basis).
        pit_l1 = screen_pitting_level1(
            pit_char, t_min_in=t_min, fca_in=fca
        )
        combined_verdict = pit_l1["verdict"] if l1["verdict"] == "ACCEPT" else "FAIL_LEVEL_1"
        l1 = {**l1, "wall_screen_verdict": l1["verdict"],
              "verdict": combined_verdict, "pitting_screen": pit_l1}
        l2 = assess_pitting_level2_equivalent_lta(
            pit_char,
            nominal_od_in=component.nominal_od_in,
            nominal_wt_in=component.nominal_wt_in,
            t_min_in=t_min,
            rsf_a=component.rsf_a,
            fca_in=fca,
        )
    elif consumed:
        note = "FCA consumes the minimum measured ligament; strength is not evaluated."
        l2 = {"verdict": "NOT_EVALUATED", "rsf": float("nan"), "rsf_a": component.rsf_a,
              "t_am_in": t_am - fca, "t_mm_in": 0.0, "assessment_type": atype,
              "folias_factor": float("nan"),
              "applicability": flagged("ffs.consumed_ligament", note)}
    else:
        l2 = Level2Engine(
            assessment_type=atype,
            nominal_od_in=component.nominal_od_in,
            nominal_wt_in=component.nominal_wt_in,
            t_min_in=t_min,
            rsf_a=component.rsf_a,
            row_spacing_in=row_spacing_in,
            fca_in=fca,
        ).evaluate(df)  # future wall basis (#3279 A09): the engine deducts FCA (#5415)

    # Applicability flags raised by the Level 2 engine (Folias lambda cap);
    # any flag makes the decision ESCALATE instead of a numeric verdict.
    # The Level 2 engine raises ffs.row_spacing_assumed for a single LML row.
    applicability = merge(l1.get("applicability"), l2.get("applicability"))

    decision = FFSDecision.decide(
        level1_verdict=l1["verdict"],
        level2_verdict=l2["verdict"],
        rsf=l2["rsf"],
        rsf_a=component.rsf_a,
        t_mm_in=t_mm,
        t_min_in=t_min,
        corrosion_rate_in_per_yr=component.corrosion_rate_in_per_yr,
        design_pressure_psi=component.design_pressure_psi,
        applicability=applicability,
    )
    applicability = Applicability(**decision["applicability"])
    # GML's 1.0 placeholder is unused by that method, not a calculated factor.
    folias = l2.get("folias_factor", float("nan")) if atype != "GML" else float("nan")
    decision["folias_factor"] = folias if math.isfinite(folias) else None

    sufficiency = MeasurementSufficiency().evaluate(
        df,
        nominal_wt_in=component.nominal_wt_in,
        assessment_type=atype,
        level1_result=l1,
        level2_result=l2,
    )

    rsf = float(l2["rsf"])
    # single source: the decision layer's MAWP_r (API 579-1 §2.4.2.2, #1273)
    _rr = decision.get("rerated_mawp_psi")
    rerated = float(_rr) if _rr is not None else float("nan")
    strength_evaluated = l2["verdict"] != "NOT_EVALUATED" or math.isfinite(rsf)
    level_reached = (0 if not strength_evaluated
                     else 1 if l1["verdict"] == "ACCEPT" else 2)
    clearance_withheld = (
        [] if str(sufficiency.status) == "SUFFICIENT"
        else [f"Measurement sufficiency is {sufficiency.status}; resolve the listed "
              "field actions before component clearance."]
    )
    clearance_withheld += [str(note) for note in (l2.get("not_evaluated") or {}).values()]

    crack_action = crack_examination_action(pit_char) if has_pits else None
    required_actions = [crack_action] if crack_action else []
    # The report renders from the decision, so both travel with it.
    decision["required_actions"] = required_actions
    decision["routing_basis"] = route["routing_basis"]
    result = FFSAssessmentResult(
        component_id=component.component_id,
        assessment_type=atype,
        level_reached=level_reached,
        t_nominal_in=component.nominal_wt_in,
        t_min_in=float(t_min),
        t_measured_min_in=float(t_mm),
        t_measured_avg_in=float(t_am),
        fca_in=fca,
        rsf=rsf,
        rsf_a=component.rsf_a,
        folias_factor=float(folias),
        remaining_life_yr=float(decision.get("remaining_life_yr", float("nan"))),
        verdict=str(decision.get("verdict", "UNKNOWN")),
        rerated_pressure_psi=float(rerated),
        sufficiency_status=str(sufficiency.status),
        sufficiency=sufficiency,
        level1=l1,
        level2=l2,
        decision=decision,
        applicability=applicability,
        required_actions=required_actions,
        details={
            "router": route,
            "design_code": component.design_code,
            "component_type": component_type,
            "clearance_withheld": clearance_withheld,
            **(
                {
                    "pitting_characterization": pit_char.to_dict(),
                    "assessment_basis": l2.get("assessment_basis"),
                }
                if atype == "PITTING"
                else {}
            ),
            **({"pit_couples": pit_couple_data(pit_char)} if has_pits else {}),
        },
    )
    _repair_when_breached(result, repair_context)
    if str(result.verdict).upper() == "REPAIR":
        result.repair_recommendation = _repair_recommendation(atype, repair_context)
    return result


#: Verdicts that keep a component in service; a breached wall overrides them.
_IN_SERVICE_VERDICTS = ("ACCEPT", "MONITOR", "RE_RATE", "DERATE")


#: Leak and wall states of ``repair_context``: Python ``True`` or ``False`` only.
_REPAIR_CONTEXT_FLAGS = ("active_leak", "through_wall_now",
                         "through_wall_within_repair_life", "axial_load")
#: Services accepted by :class:`RepairContext`.
_REPAIR_CONTEXT_SERVICES = ("water", "oil", "gas", "steam")


def _check_repair_context(repair_context: Any) -> None:
    """Refuse a ``repair_context`` value outside its domain (#5415, #8589).

    Accepted: ``None`` (no context) or a mapping. A key that is absent is not
    stated. A stated value must be in its domain: the four flags
    (``_REPAIR_CONTEXT_FLAGS``) are Python ``bool``; ``pressure_psi`` is a
    finite real >= 0; ``repair_life_yr`` and ``temperature_f`` are finite
    reals > 0 (the :class:`RepairContext` limits); ``service`` is one of
    ``_REPAIR_CONTEXT_SERVICES`` (any case); ``defect_type`` is non-empty
    text. Refused: null, NaN, NumPy and Python booleans in a number, 1 or
    ``"yes"`` or ``np.True_`` for a flag, timedelta, datetime, complex and
    masked values. ``_repair_when_breached`` reads the flags with ``is True``,
    so before this check ``active_leak: "yes"`` kept an ACCEPT verdict.
    """
    if repair_context is None:
        return
    if not isinstance(repair_context, Mapping):
        raise TypeError(
            f"repair_context must be a mapping, got {type(repair_context).__name__}"
        )
    for name in _REPAIR_CONTEXT_FLAGS:
        if name in repair_context and type(repair_context[name]) is not bool:
            raise TypeError(
                f"repair_context.{name} must be true or false, got {repair_context[name]!r}"
            )
    if "pressure_psi" in repair_context:
        validate.non_negative("repair_context.pressure_psi", repair_context["pressure_psi"])
    for name in ("repair_life_yr", "temperature_f"):
        if name in repair_context:
            validate.positive(f"repair_context.{name}", repair_context[name])
    if "service" in repair_context:
        service = repair_context["service"]
        if not isinstance(service, str) or service.lower() not in _REPAIR_CONTEXT_SERVICES:
            raise ValueError(
                f"repair_context.service must be one of {list(_REPAIR_CONTEXT_SERVICES)}, "
                f"got {service!r}"
            )
    if "defect_type" in repair_context:
        defect_type = repair_context["defect_type"]
        if not isinstance(defect_type, str) or not defect_type.strip():
            raise ValueError(
                f"repair_context.defect_type must be non-empty text, got {defect_type!r}"
            )


def _repair_when_breached(
    result: FFSAssessmentResult, repair_context: Optional[Mapping[str, Any]],
) -> None:
    """An active leak or a through-wall defect is never accepted or re-rated.

    The wall-loss screens assume a pressure boundary that still holds. A stated
    leak or through-wall defect means it does not, so a verdict that keeps the
    component in service (ACCEPT, MONITOR, RE_RATE) becomes REPAIR, and no
    re-rated pressure is offered. REPLACE and ESCALATE stand (#5470, PRO-143).
    """
    if not repair_context or str(result.verdict).upper() not in _IN_SERVICE_VERDICTS:
        return
    breached = [key for key in ("active_leak", "through_wall_now")
                if repair_context.get(key) is True]
    if not breached:
        return
    previous = result.verdict
    note = (f"REPAIR: repair_context states {' and '.join(breached)}; a breached "
            f"pressure boundary cannot be accepted or re-rated (screen verdict {previous}).")
    result.verdict = "REPAIR"
    result.rerated_pressure_psi = float("nan")
    decision = result.decision
    decision["screen_verdict"] = previous
    decision["verdict"] = "REPAIR"
    decision["action"] = "REPAIR"
    decision["rerated_mawp_psi"] = None
    decision["derated"] = decision["derated_units"] = None
    decision["breached_by"] = breached
    decision["governing_criterion"] = f"{note} {decision.get('governing_criterion', '')}".strip()


#: Caller-stated repair context; none is defaulted from the component or the
#: practice parameters (#3279 A32).  Temperature is required as well because
#: a defaulted temperature would pass the class temperature screen.
COORDINATOR_REPAIR_CONTEXT_FIELDS = (*REQUIRED_CONTEXT_FIELDS, "temperature_f")


def _repair_recommendation(
    assessment_type: str, repair_context: Optional[Mapping[str, Any]],
) -> dict[str, Any]:
    """Screen composite repair classes, or record why they are not evaluated."""
    params = CompositeRepairParameters()
    context = _repair_context_from_component(assessment_type, repair_context)
    missing = [
        name for name in COORDINATOR_REPAIR_CONTEXT_FIELDS if context.get(name) is None
    ]
    if missing:
        return {
            "status": "NOT_EVALUATED",
            "missing_fields": missing,
            "candidate_classes": [],
            "excluded": {},
            "iso_defect_type": "Not evaluated",
            "standards_basis": params.basis_notes(),
            "reinspection_interval_yr": None,
            "summary": (
                "REPAIR - composite repair classes not evaluated: repair context "
                f"fields {missing} are not stated; leak state, through-wall "
                "state, service, pressure, temperature, axial load and a "
                "qualified repair life are required."
            ),
        }
    return recommend_composite_repair(context, params=params).to_dict()


def _to_grid_df(grid: GridLike, input_units: str) -> pd.DataFrame:
    """Normalise any supported grid input to a thickness DataFrame (inches)."""
    if isinstance(grid, pd.DataFrame):
        return GridParser.from_dataframe(grid, input_units=input_units)
    if isinstance(grid, np.ndarray):
        return GridParser.from_numpy(grid, input_units=input_units)
    if isinstance(grid, (str, Path)):
        return GridParser.from_csv(str(grid), input_units=input_units)
    raise TypeError(
        f"grid must be a DataFrame, numpy array, or CSV path; got {type(grid)!r}."
    )


def _repair_context_from_component(
    assessment_type: str,
    repair_context: Optional[Mapping[str, Any]],
) -> dict[str, Any]:
    """Overlay caller repair context on the defect type of the assessment.

    Only the defect type follows from the FFS route; leak state, service,
    pressure, temperature, axial load and repair life are never defaulted
    (#3279 A32).
    """
    context: dict[str, Any] = {"defect_type": _repair_defect_type(assessment_type)}
    if repair_context:
        context.update(repair_context)
    return context


def _repair_defect_type(assessment_type: str) -> str:
    mapping = {
        "GML": "external_metal_loss",
        "LML": "external_metal_loss",
        "PITTING": "pitting",
    }
    return mapping.get(assessment_type.upper(), assessment_type.lower())
