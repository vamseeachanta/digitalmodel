# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Subsea connectors and jumpers mechanics (API 17R / ISO 13628-1).

Native Python load/capacity checks for subsea jumper connectors:
end-cap pressure thrust, combined von-Mises body utilisation, seal/preload
margin, thermal-expansion loads, bend-radius stress, and native cyclic fatigue
damage/life from signed elastic bend-radius histories with a supplied SCF.

Delivered OrcaFlex export, both offline through the generic schema/builder
without a solver binding: ``build_jumper_line_type`` maps supplied effective
structural properties to a line type, and ``build_jumper_line`` assembles one
fixed-end line between supplied hub positions and end orientations.

Deferred: contents, hydrodynamic and damping inputs for a qualified dynamic
simulation, a worked tree-to-manifold example, and clause-level API 17R/17J/17B
citations remain tracked in GitHub issue 2007.
"""

from .section_properties import PipeSection
from .connector_design import (
    ConnectorType,
    ConnectorMaterial,
    ConnectorCheckResult,
    end_cap_force,
    verify_connector,
)
from .thermal_expansion import ThermalResult, thermal_expansion_load
from .bending_analysis import BendingResult, bending_from_radius
from .jumper_catalog import JumperType, JumperSpec, JUMPER_CATALOG, get_jumper_spec
from .fatigue import JumperFatigueResult, assess_jumper_fatigue
from .orcaflex_export import build_jumper_line, build_jumper_line_type

__all__ = [
    "PipeSection",
    "ConnectorType",
    "ConnectorMaterial",
    "ConnectorCheckResult",
    "end_cap_force",
    "verify_connector",
    "ThermalResult",
    "thermal_expansion_load",
    "BendingResult",
    "bending_from_radius",
    "JumperType",
    "JumperSpec",
    "JUMPER_CATALOG",
    "get_jumper_spec",
    "JumperFatigueResult",
    "assess_jumper_fatigue",
    "build_jumper_line",
    "build_jumper_line_type",
]
