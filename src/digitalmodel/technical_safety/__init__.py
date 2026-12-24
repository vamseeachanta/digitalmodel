"""Cited offshore screening: ship impact, fire heat flux, move-off, blowdown, flare.

See docs/domains/fire_safety/technical-safety-screens.html for worked examples
and the required distinction between test criteria and design inputs.
"""

from .accidental_loads import ShipImpactInputs, ShipImpactResult, screen_ship_impact
from .blowdown_screen import (
    BlowdownNeedInputs,
    BlowdownNeedResult,
    RuptureInputs,
    RuptureResult,
    WallThermalInputs,
    screen_blowdown_need,
    screen_time_to_rupture,
)
from .criteria import CitedValue, EditionCriteria, get_criteria
from .fire_heat_load import (
    FireHeatLoadResult,
    FireScenario,
    FireWaterEvidence,
    screen_fire_heat_load,
    select_fire_types,
)
from .flare import (
    FlareSource,
    RadiationLocation,
    RadiationResult,
    point_source_flux_kw_m2,
    screen_flare_radiation,
)
from .impact_absorption import (
    TubularDentInput,
    dent_depth_for_energy,
    dent_energy_j,
    dent_resistance_n,
    fender_response,
    residual_axial_after_impact,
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
    "residual_axial_after_impact",
    "BlowdownNeedInputs",
    "BlowdownNeedResult",
    "screen_blowdown_need",
    "WallThermalInputs",
    "RuptureInputs",
    "RuptureResult",
    "screen_time_to_rupture",
    "FlareSource",
    "RadiationLocation",
    "RadiationResult",
    "point_source_flux_kw_m2",
    "screen_flare_radiation",
]
