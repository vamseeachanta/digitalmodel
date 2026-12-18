"""Subsea control topology, FMEA propagation, signal loss and availability.

``architecture`` holds the directed control graph; ``reliability`` propagates
failure modes through it, applies a signal-loss budget and rolls up
availability. Physical qualification and standards compliance are not claimed.
"""

from .architecture import ControlTopology, Link, Node
from .reliability import (
    COMPONENT_CLASSES,
    MAX_UNCERTAIN_COMPONENTS,
    AvailabilityResult,
    FailureMode,
    FmeaRow,
    SignalBudget,
    availability_rollup,
    propagate_failure_modes,
    signal_budget,
)

__all__ = [
    "COMPONENT_CLASSES",
    "MAX_UNCERTAIN_COMPONENTS",
    "AvailabilityResult",
    "ControlTopology",
    "FailureMode",
    "FmeaRow",
    "Link",
    "Node",
    "SignalBudget",
    "availability_rollup",
    "propagate_failure_modes",
    "signal_budget",
]
