# ABOUTME: Composite repair candidate screening for FFS REPAIR verdicts.
# ABOUTME: Maps service/defect context to ISO 24817 / ASME PCC-2 repair classes.
"""Composite repair recommendation helper.

This module screens candidate composite repair classes for an FFS result that
already requires physical repair. It intentionally does not perform laminate
sizing or installation-provider selection; those remain project-specific
engineering tasks.
"""

from __future__ import annotations

from dataclasses import dataclass, field, replace
from typing import Any, Mapping

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite

# ASME PCC-2-2026 (7th edition), issue #4924. The standard text is not held; the
# notes below rest on public summaries of the 2026 changes (C. D. Rodery,
# PVP2026-174897, as summarised publicly in December 2026).
#
# The 2026 edition removed a required Article 401 (high-risk composite repair)
# laminate-thickness equation, which depended on a minimum installation pressure
# and was flagged as possibly non-conservative. No public replacement is
# known. This module maps repair classes only and implements no laminate-thickness
# equation, removed or otherwise; tests/asset_integrity/test_pcc2_2026_update.py
# pins that. Repairs sized with the removed equation are a re-evaluation item in
# the FFS offering catalogue.
PCC2_EDITION = "2026"
ARTICLE_401_THICKNESS_EQUATION_IMPLEMENTED = False
BASIS_NOTES = (
    "ISO 24817 (composite repairs for pipework)",
    f"ASME PCC-2-{PCC2_EDITION}, non-metallic composite repair articles",
)
EM_DASH = "\u2014"
REPAIR_CLASSES: dict[str, str] = {
    "A": "through-wall capable",
    "B": "axial reinforcement",
    "C": "hoop/pressure reinforcement",
    "D": "axial and structural reinforcement",
    "E": "structural-only reinforcement",
}
REPAIR_CLASS_ORDER = tuple(REPAIR_CLASSES)


@dataclass(frozen=True)
class CompositeRepairParameters:
    """Practice defaults for conservative candidate screening.

    These are operator-practice screening defaults, not values claimed from
    ISO 24817 or ASME PCC-2 tables.
    """

    default_temperature_f: float = 100.0
    default_repair_life_yr: float = 20.0
    reinspection_fraction_of_repair_life: float = 0.5
    max_pressure_psi_by_class: Mapping[str, float] = field(
        default_factory=lambda: {
            "A": 2500.0,
            "B": 2500.0,
            "C": 2500.0,
            "D": 2500.0,
            "E": 0.0,
        }
    )
    max_temperature_f_by_class: Mapping[str, float] = field(
        default_factory=lambda: {klass: 180.0 for klass in REPAIR_CLASS_ORDER}
    )
    allow_steam_service: bool = False

    def __post_init__(self) -> None:
        if type(self.allow_steam_service) is not bool:
            raise ValueError("allow_steam_service must be an explicit boolean")
        for name in (
            "default_temperature_f",
            "default_repair_life_yr",
            "reinspection_fraction_of_repair_life",
        ):
            value = getattr(self, name)
            if not _is_finite_number(value) or value <= 0:
                raise ValueError(f"{name} must be positive and finite")
        if self.reinspection_fraction_of_repair_life > 1.0:
            raise ValueError("reinspection_fraction_of_repair_life must be <= 1")
        _validate_class_limits(
            "max_pressure_psi_by_class", self.max_pressure_psi_by_class
        )
        _validate_class_limits(
            "max_temperature_f_by_class", self.max_temperature_f_by_class
        )

    def basis_notes(self) -> list[str]:
        """Document-level standards basis for public payloads."""
        return list(BASIS_NOTES)


#: Context fields that must be stated explicitly (issue #3279, A32). Leak
#: state, service, pressure, axial load and the repair-life basis have no
#: favourable default.
REQUIRED_CONTEXT_FIELDS = (
    "active_leak",
    "through_wall_now",
    "through_wall_within_repair_life",
    "service",
    "pressure_psi",
    "repair_life_yr",
    "axial_load",
)
_BOOLEAN_CONTEXT_FIELDS = (
    "active_leak",
    "through_wall_now",
    "through_wall_within_repair_life",
    "axial_load",
)


@dataclass(frozen=True)
class RepairContext:
    """Operating and defect context used to screen repair classes.

    Leak state, service, pressure, repair life and axial load are required;
    only the defect type and temperature carry defaults.
    """

    active_leak: bool
    through_wall_now: bool
    through_wall_within_repair_life: bool
    service: str
    pressure_psi: float
    repair_life_yr: float
    axial_load: bool
    defect_type: str = "external_metal_loss"
    temperature_f: float = 100.0

    @classmethod
    def from_mapping(
        cls,
        value: "RepairContext | Mapping[str, Any] | None",
        params: CompositeRepairParameters,
    ) -> "RepairContext":
        """Build a context from caller data.

        Raises:
            ValueError: A required confirmation (``REQUIRED_CONTEXT_FIELDS``)
                is missing; repair classes are then not evaluated.
        """
        if isinstance(value, cls):
            # A zero-dimensional measurement array can change after construction.
            return replace(value)
        if value is not None and not isinstance(value, Mapping):
            raise ValueError("repair_context must be a RepairContext or mapping")
        data = dict(value or {})
        missing = [name for name in REQUIRED_CONTEXT_FIELDS if data.get(name) is None]
        if missing:
            raise ValueError(
                "composite repair classes not evaluated: missing repair context "
                f"{missing}; leak state, service, pressure, axial load and a "
                "qualified repair life must be stated explicitly"
            )
        data.setdefault("temperature_f", params.default_temperature_f)
        return cls(**data)

    def __post_init__(self) -> None:
        for name in _BOOLEAN_CONTEXT_FIELDS:
            if type(getattr(self, name)) is not bool:
                raise TypeError(
                    f"{name} must be an explicit boolean, got {getattr(self, name)!r}"
                )
        if not isinstance(self.defect_type, str) or not self.defect_type.strip():
            raise ValueError("defect_type must be a nonempty string")
        if not isinstance(self.service, str):
            raise TypeError(f"service must be a string, got {self.service!r}")
        if self.service.lower() not in {"water", "oil", "gas", "steam"}:
            raise ValueError(f"unsupported service {self.service!r}")
        for name in ("pressure_psi", "temperature_f", "repair_life_yr"):
            if not _is_finite_number(getattr(self, name)):
                raise ValueError(f"{name} must be a finite number")
        if self.pressure_psi < 0:
            raise ValueError("pressure_psi must be non-negative")
        if self.temperature_f <= 0:
            raise ValueError("temperature_f must be positive")
        if self.repair_life_yr <= 0:
            raise ValueError("repair_life_yr must be positive")


@dataclass(frozen=True)
class CompositeRepairRecommendation:
    """Candidate classes and screening reasons for a composite repair."""

    candidate_classes: list[str]
    excluded: dict[str, str]
    iso_defect_type: str
    standards_basis: list[str]
    reinspection_interval_yr: float
    summary: str

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-friendly payload for FFS reports and APIs."""
        return {
            "candidate_classes": list(self.candidate_classes),
            "excluded": dict(self.excluded),
            "iso_defect_type": self.iso_defect_type,
            "standards_basis": list(self.standards_basis),
            "reinspection_interval_yr": float(self.reinspection_interval_yr),
            "summary": self.summary,
        }


def recommend_from_ffs_result(
    result: Any,
    repair_context: RepairContext | Mapping[str, Any] | None = None,
    *,
    params: CompositeRepairParameters | None = None,
) -> CompositeRepairRecommendation | None:
    """Return a recommendation only when the FFS verdict is ``REPAIR``.

    Raises:
        ValueError: The verdict is ``REPAIR`` and the repair context is
            missing required confirmations (see ``RepairContext.from_mapping``).
    """
    if str(getattr(result, "verdict", "")).upper() != "REPAIR":
        return None
    return recommend_composite_repair(repair_context, params=params)


def recommend_composite_repair(
    repair_context: RepairContext | Mapping[str, Any] | None = None,
    *,
    params: CompositeRepairParameters | None = None,
) -> CompositeRepairRecommendation:
    """Screen candidate repair classes from defect and operating context."""
    if params is None:
        params = CompositeRepairParameters()
    elif not isinstance(params, CompositeRepairParameters):
        raise ValueError("params must be CompositeRepairParameters")
    else:
        # Revalidate caller-owned class limits, even on a frozen dataclass.
        params = replace(params)
    context = RepairContext.from_mapping(repair_context, params)
    iso_type = _iso_defect_type(context)
    pool, excluded = _class_pool(context)
    candidates: list[str] = []

    for repair_class in pool:
        reason = _screening_exclusion(repair_class, context, params)
        if reason:
            excluded[repair_class] = reason
        else:
            candidates.append(repair_class)

    reinspection_interval = (
        context.repair_life_yr * params.reinspection_fraction_of_repair_life
    )
    summary = _summary(candidates, reinspection_interval)
    return CompositeRepairRecommendation(
        candidate_classes=candidates,
        excluded={k: excluded[k] for k in REPAIR_CLASS_ORDER if k in excluded},
        iso_defect_type=iso_type,
        standards_basis=params.basis_notes(),
        reinspection_interval_yr=reinspection_interval,
        summary=summary,
    )


def _iso_defect_type(context: RepairContext) -> str:
    if (
        context.active_leak
        or context.through_wall_now
        or context.through_wall_within_repair_life
    ):
        return "Type B"
    return "Type A"


def _class_pool(context: RepairContext) -> tuple[list[str], dict[str, str]]:
    if _is_through_wall(context):
        return ["A"], {
            "B": "load-transfer class does not seal active through-wall loss",
            "C": "pressure-only class does not seal active through-wall loss",
            "D": "load-transfer class does not seal active through-wall loss",
            "E": "structural class does not seal pressure boundary leaks",
        }
    if context.defect_type.strip().lower() == "structural_only":
        return ["E"], {
            "A": "through-wall leak repair class not required",
            "B": "axial pressure-boundary reinforcement not required",
            "C": "pressure-only reinforcement not required",
            "D": "combined pressure/axial reinforcement not required",
        }
    if context.axial_load:
        return ["B", "D"], {
            "A": "through-wall leak repair class not required",
            "C": "pressure-only class does not address axial load",
            "E": "structural-only class does not restore pressure boundary",
        }
    return ["C", "D"], {
        "A": "through-wall leak repair class not required",
        "B": "axial load-transfer class not required",
        "E": "structural-only class does not restore pressure boundary",
    }


def _is_through_wall(context: RepairContext) -> bool:
    return (
        context.active_leak
        or context.through_wall_now
        or context.through_wall_within_repair_life
    )


def _screening_exclusion(
    repair_class: str,
    context: RepairContext,
    params: CompositeRepairParameters,
) -> str | None:
    service = context.service.lower()
    if service == "steam" and not params.allow_steam_service:
        return "steam service requires project-specific laminate design"
    max_pressure = params.max_pressure_psi_by_class[repair_class]
    max_temperature = params.max_temperature_f_by_class[repair_class]
    if not within_limit(context.pressure_psi, max_pressure):
        return f"pressure {context.pressure_psi:g} psi exceeds screening default"
    if not within_limit(context.temperature_f, max_temperature):
        return f"temperature {context.temperature_f:g} F exceeds screening default"
    return None


def _summary(candidates: list[str], reinspection_interval_yr: float) -> str:
    classes = ", ".join(candidates) if candidates else "none"
    return (
        f"REPAIR {EM_DASH} candidate repair class(es): {classes}, "
        f"re-inspection interval {float(reinspection_interval_yr)} yr "
        "per repair-life design"
    )


def _validate_class_limits(name: str, values: Mapping[str, float]) -> None:
    if not isinstance(values, Mapping):
        raise ValueError(f"{name} must be a mapping of repair classes to limits")
    missing = set(REPAIR_CLASS_ORDER) - set(values)
    if missing:
        raise ValueError(f"{name} missing classes: {sorted(missing)}")
    for repair_class, value in values.items():
        if repair_class not in REPAIR_CLASSES:
            raise ValueError(f"{name} has unknown class {repair_class!r}")
        if not _is_finite_number(value) or value < 0:
            raise ValueError(
                f"{name}[{repair_class!r}] must be finite and non-negative"
            )


def _is_finite_number(value: Any) -> bool:
    try:
        finite("value", value)
    except (TypeError, ValueError):
        return False
    return True
