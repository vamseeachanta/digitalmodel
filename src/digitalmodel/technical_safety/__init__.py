"""Cited offshore screening: ship-impact energy, fire heat flux and move-off.

See docs/domains/fire_safety/technical-safety-screens.html for worked examples
and the required distinction between test criteria and design inputs.
"""

from .accidental_loads import ShipImpactInputs, ShipImpactResult, screen_ship_impact
from .criteria import CitedValue, EditionCriteria, get_criteria
from .fire_heat_load import (
    FireHeatLoadResult,
    FireScenario,
    FireWaterEvidence,
    screen_fire_heat_load,
    select_fire_types,
)
from .impact_absorption import (
    TubularDentInput,
    dent_depth_for_energy,
    dent_energy_j,
    dent_resistance_n,
    fender_response,
)
from .move_off import MoveOffInputs, MoveOffResult, screen_move_off

__all__ = [
    "ShipImpactInputs",
    "ShipImpactResult",
    "screen_ship_impact",
    "CitedValue",
    "EditionCriteria",
    "get_criteria",
    "FireScenario",
    "FireWaterEvidence",
    "screen_fire_heat_load",
    "select_fire_types",
    "FireHeatLoadResult",
    "MoveOffInputs",
    "MoveOffResult",
    "screen_move_off",
    "TubularDentInput",
    "dent_resistance_n",
    "dent_energy_j",
    "dent_depth_for_energy",
    "fender_response",
]
