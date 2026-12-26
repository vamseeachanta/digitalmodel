# ABOUTME: W7 well-access / intervention / lifecycle screening package.
# ABOUTME: Statistical/parametric; BSEE-anchored calibration is a worldenergydata-side input.
"""digitalmodel.well_access — parametric well-access / intervention / lifecycle model (W7).

Statistical/parametric reliability-and-logistics screening engine for the
access->recovery thesis (dry-tree continuous access vs subsea mobilisation-gated
access). NOT a reservoir/flow/downhole simulator. Calibration (intervention rates,
durations, uptime) is empirical/BSEE-anchored and supplied as an INPUT — the
empirical extraction lives on the worldenergydata side (cross-repo).
"""

from .models import (
    AccessClass,
    AgeBandRate,
    InterventionType,
    ResourcePool,
    WellProgram,
    EventExpectation,
    ResourceDemand,
    UptimeResult,
    LifecycleSummary,
)
from .intervention_rates import (
    expected_demand_per_well,
    expected_events,
    resolve_access_multiplier,
    build_intervention_types,
)
from .resource_queue import compute_resource_demand
from .demand_projection import (
    YearDemand,
    demand_by_pressure_class,
    load_demand_scenario,
    project_rig_days,
    scenario_rig_days,
)
from .uptime_rollup import rollup_uptime
from .lifecycle_summary import run_lifecycle, compare_architectures
from .wed_calibration import (
    WedCalibration,
    BandDemand,
    FleetSupply,
    load_wed_calibration,
)
from .recovery_comparison import (
    FieldOOIP,
    FieldRecord,
    RecoveryRow,
    RecoveryComparison,
    compare_recovery,
    field_ooip,
    recovery_table,
)
from .router import router

__all__ = [
    "AccessClass",
    "AgeBandRate",
    "InterventionType",
    "ResourcePool",
    "WellProgram",
    "EventExpectation",
    "ResourceDemand",
    "UptimeResult",
    "LifecycleSummary",
    "expected_demand_per_well",
    "expected_events",
    "resolve_access_multiplier",
    "build_intervention_types",
    "compute_resource_demand",
    "YearDemand",
    "demand_by_pressure_class",
    "project_rig_days",
    "load_demand_scenario",
    "scenario_rig_days",
    "rollup_uptime",
    "run_lifecycle",
    "compare_architectures",
    "WedCalibration",
    "BandDemand",
    "FleetSupply",
    "load_wed_calibration",
    "FieldRecord",
    "RecoveryRow",
    "RecoveryComparison",
    "compare_recovery",
    "field_ooip",
    "FieldOOIP",
    "recovery_table",
    "router",
]
