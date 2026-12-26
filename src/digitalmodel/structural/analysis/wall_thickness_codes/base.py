"""Base class for wall thickness code calculations."""

# ABOUTME: CodeStrategy Protocol and CODE_REGISTRY for design code strategy pattern
# ABOUTME: New codes register via @register_code decorator, auto-discovered on import

from __future__ import annotations

import logging
from typing import Dict, List, Protocol, Tuple, runtime_checkable

from digitalmodel.common._screening import require_finite, require_non_negative
from digitalmodel.structural.analysis.wall_thickness import (
    FabricationType,
    SafetyClass,
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
)

logger = logging.getLogger(__name__)


def validate_section(geometry: PipeGeometry, material: PipeMaterial) -> None:
    """Boolean flags pass the dataclasses' numeric comparisons as 0 or 1."""
    for name in ("outer_diameter", "wall_thickness", "corrosion_allowance", "fabrication_tolerance"):
        require_finite(name, getattr(geometry, name))
    require_finite("smys", material.smys)
    require_finite("smts", material.smts)
    require_finite("elastic collapse youngs_modulus", material.youngs_modulus)
    require_finite("elastic collapse poissons_ratio", material.poissons_ratio)


def validate_dnv_selectors(material: PipeMaterial, factors: DesignFactors) -> None:
    if not isinstance(factors.safety_class, SafetyClass):
        raise ValueError("safety_class must be a SafetyClass")
    # The F101 lookup supplies alpha_fab directly, without a route selector.
    if isinstance(material, PipeMaterial) and not isinstance(material.fabrication_type, FabricationType):
        raise ValueError("fabrication_type must be a FabricationType")


def pressure_difference(loads: DesignLoads) -> float:
    """Subtract in signed arithmetic even for unsigned pressure readings."""
    internal = require_non_negative("internal_pressure", loads.internal_pressure)
    external = require_non_negative("external_pressure", loads.external_pressure)
    return internal - external


@runtime_checkable
class CodeStrategy(Protocol):
    """Protocol for a design code check strategy."""

    code_name: str
    check_names: List[str]

    def run_checks(
        self,
        geometry: PipeGeometry,
        material: PipeMaterial,
        loads: DesignLoads,
        factors: DesignFactors,
    ) -> Dict[str, Tuple[float, Dict[str, float]]]:
        """Run all checks for this code. Returns {check_name: (utilisation, details)}."""
        ...

    def compute_plastic_moment(self, geometry: PipeGeometry, material: PipeMaterial) -> float:
        """Compute plastic moment capacity M_p in N*m."""
        ...

    def compute_plastic_tension(self, geometry: PipeGeometry, material: PipeMaterial) -> float:
        """Compute plastic axial capacity S_p in N."""
        ...


CODE_REGISTRY: Dict[DesignCode, type] = {}


def register_code(code_enum: DesignCode):
    """Class decorator to register a code strategy in the global registry."""
    def decorator(cls):
        CODE_REGISTRY[code_enum] = cls
        logger.debug("Registered code strategy %s for %s", cls.__name__, code_enum.value)
        return cls
    return decorator
