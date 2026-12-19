# ABOUTME: Wind-assisted propulsion: sail/wing/rotor forces from apparent wind,
# ABOUTME: heel, speed against hull resistance, route saving, MEPC.1/Circ.896.
"""Wind-assisted ship propulsion (concept-design screening), issue #5012.

Lives beside the wind-load package proposed in #4976 (``digitalmodel.wind``);
it is to move to ``digitalmodel.wind.propulsion`` once that package is on main.

Every lift/drag polar and hull-resistance curve is a caller input carrying a
:class:`Source`. Code values used here are listed in
:data:`digitalmodel.wind_propulsion.sources.REFERENCES` with their clauses.
"""

from digitalmodel.wind_propulsion.aero import (
    ALPHA_CIRC896,
    RHO_AIR_CIRC896,
    AngleCoefficients,
    ApparentWind,
    Rig,
    RotorCoefficients,
    SailForces,
    apparent_wind,
    fold_angle,
    force_from_coefficient,
    heel_angle_deg,
    sail_forces,
    sail_forces_true_wind,
    wind_at_height,
)
from digitalmodel.wind_propulsion.performance import (
    ETA_D_CIRC896,
    KNOT_MPS,
    AvailableEffectivePower,
    ForceCell,
    HullResistance,
    RouteSaving,
    SpeedEstimate,
    WindBin,
    WindMatrixCell,
    available_effective_power,
    force_matrix,
    load_circ896_wind_matrix,
    route_saving,
    speed_estimate,
    thrust_per_m2_table,
    unit_coefficient_table,
    write_table_csv,
)
from digitalmodel.wind_propulsion.sources import REFERENCES, Source

__all__ = [
    "ALPHA_CIRC896", "RHO_AIR_CIRC896", "ETA_D_CIRC896", "KNOT_MPS",
    "AngleCoefficients", "ApparentWind", "AvailableEffectivePower", "ForceCell",
    "HullResistance", "REFERENCES", "Rig", "RotorCoefficients", "RouteSaving",
    "SailForces", "Source", "SpeedEstimate", "WindBin", "WindMatrixCell",
    "apparent_wind", "available_effective_power", "fold_angle", "force_matrix",
    "heel_angle_deg", "load_circ896_wind_matrix", "route_saving", "sail_forces",
    "sail_forces_true_wind", "speed_estimate", "thrust_per_m2_table",
    "wind_at_height", "write_table_csv", "force_from_coefficient",
    "unit_coefficient_table",
]
