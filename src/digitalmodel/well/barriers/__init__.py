"""Permanent-barrier screening, pressure-test and cement-bond acceptance,
barrier-envelope count per well state, P&A plug placement per zone kind,
leak paths.

See ``docs/well-barrier-screening.html`` beside this package for limitations,
sources and the hand-checked example. No standard compliance is established.
"""

from .cement_bond import (
    CementBondCriteria, CementBondResult, assess_cement_bond,
)
from .leak_path import (
    ConsequencePolicy, FailureEvent, LeakConnection, LeakPath, Node,
    ProbabilityBand, RankedLeakRisk, RateBand, SinkConsequence,
    pfd_average, rank_leak_paths,
)
from .permanent import (
    BarrierCriteria, FlowZone, PermanentBarrier, PermanentScreen,
    ZoneScreen, screen_permanent_barriers,
)
from .plug_placement import (
    PlugPlacementResult, PlugRule, PlugZone, check_plug_placement, flow_zone,
    required_plug_interval,
)
from .pressure_test import (
    PressureTestCriteria, PressureTestResult, assess_pressure_test,
)
from .two_barrier import (
    BarrierElement, BarrierEnvelope, TwoBarrierCriteria, TwoBarrierResult,
    WellState, WellStateResult, assess_well_states,
)

__all__ = [
    "BarrierCriteria", "BarrierElement", "BarrierEnvelope", "CementBondCriteria", "CementBondResult",
    "ConsequencePolicy", "FailureEvent", "FlowZone",
    "LeakConnection", "LeakPath", "Node", "PermanentBarrier", "PermanentScreen",
    "PlugPlacementResult", "PlugRule", "PlugZone",
    "PressureTestCriteria", "PressureTestResult", "ProbabilityBand",
    "RankedLeakRisk", "RateBand", "SinkConsequence", "TwoBarrierCriteria",
    "TwoBarrierResult", "WellState", "WellStateResult", "ZoneScreen",
    "assess_cement_bond", "assess_pressure_test", "assess_well_states",
    "check_plug_placement", "flow_zone", "pfd_average", "required_plug_interval",
    "rank_leak_paths", "screen_permanent_barriers",
]
