# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Deterministic subsea-tree rating, liquid-flow and equipment-registry core.

Delivered modules:
- ``design_checks``: existing API 6A / API 17D rating-envelope check.
- ``tree_catalog``: source-bearing registry for single/dual-bore, HXT/VXT trees.
- ``pressure_control``: liquid Cv, ideal trim, series losses, choking
  differential without or with attached fittings (supplied FL, or FLP and Fp),
  the FF equation from vapour and critical pressure, Fp and FLP from fitting
  K values (reducer and Bernoulli coefficients), and the choking screen.
- ``flow_capacity``: caller-coefficient velocity limits and separate-port handoff.

No seeded public equipment catalogue or verified clause-level citation basis
is supplied by the new modules. They do not qualify an API design. Their
screening limits, SI coefficient requirement and mandatory capacities are
recorded in the module docstrings. A handoff is data, not a network solution.

Field wiring delivered: ``digitalmodel.subsea.field`` passes ``flow_handoff``
results through supplied jumper losses to the manifold gathering and pressure
balance screens and on to a proposed flowline inlet.

Deferred: full FEA / API 6A PSL/PR material qualification, combined bending and
external-pressure checks, and jumper mechanics derived from tree and manifold
hub geometry (issue 2006). Gas and transient multiphase network simulation
remain outside this core.
"""

from digitalmodel.subsea.trees.design_checks import (
    TreeRatingResult,
    select_rated_working_pressure,
    tree_rating_check,
)
from digitalmodel.subsea.trees.flow_capacity import (
    BoreCapacity,
    FlowHandoff,
    bore_capacity,
    flow_handoff,
)
from digitalmodel.subsea.trees.pressure_control import (
    ChokeFlow,
    bernoulli_coefficient,
    combined_recovery_factor,
    liquid_choke_flow,
    liquid_critical_drop,
    liquid_critical_drop_with_fittings,
    liquid_critical_pressure_ratio,
    piping_geometry_factor,
    reducer_resistance_coefficient,
    series_pressure_drop,
    trim_cv,
    valve_pressure_drop,
)
from digitalmodel.subsea.trees.tree_catalog import TreeCatalog, TreeEntry

__all__ = [
    "TreeRatingResult", "select_rated_working_pressure", "tree_rating_check",
    "BoreCapacity", "FlowHandoff", "bore_capacity", "flow_handoff",
    "ChokeFlow", "liquid_choke_flow", "liquid_critical_drop",
    "liquid_critical_drop_with_fittings", "liquid_critical_pressure_ratio",
    "reducer_resistance_coefficient", "bernoulli_coefficient",
    "piping_geometry_factor", "combined_recovery_factor",
    "series_pressure_drop", "trim_cv",
    "valve_pressure_drop", "TreeCatalog", "TreeEntry",
]
