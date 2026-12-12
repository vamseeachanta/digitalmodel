"""FMEA effect propagation, signal-loss budget and availability roll-up.

All three calculations act on a caller-supplied ``ControlTopology`` or on
caller-supplied values; no failure rates, availabilities, attenuation values,
signal levels or thresholds are built in.

* ``propagate_failure_modes`` maps each caller-declared failure mode of a
  component class onto every component of that class and reports the trees
  that lose host connectivity when that one component is disabled. A mode
  declared without loss of connectivity is recorded with no propagated effect.
* ``signal_budget`` applies the definition of an attenuation coefficient
  (loss in dB = attenuation in dB/km x length in km) plus lumped fixed losses
  in dB. Levels are in dB against one common reference (for example dBm).
  Frequency-dependent attenuation, noise, crosstalk and modem coding gain are
  not modelled; the caller supplies the attenuation at the operating frequency.
* ``availability_rollup`` enumerates every up/down state of the components
  with availability strictly between 0 and 1 and sums the probability of the
  states in which each tree is reachable. Component states are assumed
  statistically independent; common-cause failure is represented only by a
  shared node or link in the topology. Availabilities are dimensionless
  steady-state fractions in [0, 1].

Connectivity is not physical qualification: these results do not establish
hydraulic or electrical feasibility, safety integrity or standards compliance.
API 17F / ISO 13628-6 edition and clause mapping remain unverified; the
standard text is not available to this package, so no clause is cited.
"""

from __future__ import annotations

import math
from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from itertools import product

from .architecture import ControlTopology

COMPONENT_CLASSES = ("host", "manifold", "scm", "tree", "link")
MAX_UNCERTAIN_COMPONENTS = 16


def _finite(value: float, field: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{field} must be a real number")
    if not math.isfinite(value):
        raise ValueError(f"{field} must be finite")
    return float(value)


@dataclass(frozen=True)
class FailureMode:
    """A caller-declared failure mode for one component class.

    ``loses_connectivity`` states whether the mode removes the component from
    every control path. It is a caller judgement, not an inferred effect.
    """

    component_class: str
    mode: str
    loses_connectivity: bool

    def __post_init__(self) -> None:
        """Validate the component class, mode name and effect flag."""
        if self.component_class not in COMPONENT_CLASSES:
            raise ValueError(
                "component_class must be host, manifold, scm, tree or link"
            )
        if not isinstance(self.mode, str) or not self.mode.strip():
            raise ValueError("mode must be a nonblank string")
        if not isinstance(self.loses_connectivity, bool):
            raise ValueError("loses_connectivity must be a bool")


@dataclass(frozen=True)
class FmeaRow:
    """Propagated effect of one failure mode on one component."""

    component_id: str
    component_class: str
    mode: str
    loses_connectivity: bool
    lost_tree_ids: tuple[str, ...]

    @property
    def single_point(self) -> bool:
        """True when this single failure loses control of at least one tree."""
        return bool(self.lost_tree_ids)


def propagate_failure_modes(
    topology: ControlTopology, modes: Iterable[FailureMode]
) -> tuple[FmeaRow, ...]:
    """Return one FMEA row per (component, mode), sorted deterministically.

    Lost trees are those reachable with every component enabled and not
    reachable with only the failed component disabled.
    """
    modes = tuple(modes)
    keys = [(m.component_class, m.mode) for m in modes]
    if len(set(keys)) != len(keys):
        raise ValueError("duplicate failure mode for a component_class")
    healthy = set(topology.reachable_tree_ids())
    rows = []
    for failure in modes:
        if failure.component_class == "link":
            ids = [link.id for link in topology.links]
        else:
            ids = [n.id for n in topology.nodes if n.kind == failure.component_class]
        for component_id in ids:
            lost: tuple[str, ...] = ()
            if failure.loses_connectivity:
                if failure.component_class == "link":
                    remaining = topology.reachable_tree_ids(
                        disabled_links=(component_id,)
                    )
                else:
                    remaining = topology.reachable_tree_ids(
                        disabled_nodes=(component_id,)
                    )
                lost = tuple(sorted(healthy - set(remaining)))
            rows.append(
                FmeaRow(
                    component_id,
                    failure.component_class,
                    failure.mode,
                    failure.loses_connectivity,
                    lost,
                )
            )
    return tuple(
        sorted(
            rows,
            key=lambda r: (
                COMPONENT_CLASSES.index(r.component_class),
                r.component_id,
                r.mode,
            ),
        )
    )


@dataclass(frozen=True)
class SignalBudget:
    """Signal-loss budget result; levels and losses in dB, lengths in km."""

    received_level_db: float
    margin_db: float
    passes: bool
    max_length_km: float


def signal_budget(
    *,
    launch_level_db: float,
    attenuation_db_per_km: float,
    length_km: float,
    fixed_loss_db: float,
    receiver_threshold_db: float,
    required_margin_db: float,
) -> SignalBudget:
    """Return received level, margin over threshold and maximum reach.

    received = launch - attenuation x length - fixed loss (dB)
    margin = received - threshold (dB); passes when margin >= required margin
    max length = (launch - fixed loss - threshold - required margin) / attenuation,
    floored at 0 km.
    """
    launch = _finite(launch_level_db, "launch_level_db")
    alpha = _finite(attenuation_db_per_km, "attenuation_db_per_km")
    length = _finite(length_km, "length_km")
    fixed = _finite(fixed_loss_db, "fixed_loss_db")
    threshold = _finite(receiver_threshold_db, "receiver_threshold_db")
    required = _finite(required_margin_db, "required_margin_db")
    if alpha <= 0:
        raise ValueError("attenuation_db_per_km must be positive")
    for value, field in (
        (length, "length_km"),
        (fixed, "fixed_loss_db"),
        (required, "required_margin_db"),
    ):
        if value < 0:
            raise ValueError(f"{field} must be non-negative")
    received = launch - alpha * length - fixed
    margin = received - threshold
    reach = max(0.0, (launch - fixed - threshold - required) / alpha)
    # Inclusive limit with a 1e-9 dB rounding allowance, so that a run at the
    # reported max_length_km is not failed by floating-point residue.
    passes = margin >= required - 1e-9
    return SignalBudget(received, margin, passes, reach)


@dataclass(frozen=True)
class AvailabilityResult:
    """Availability roll-up for every tree of a topology (dimensionless)."""

    tree_availability: tuple[tuple[str, float], ...]
    expected_trees_controlled: float
    all_trees_availability: float
    enumerated_states: int


def _check_availability(values: Mapping[str, float], ids: set[str], field: str) -> dict:
    keys = set(values)
    if keys - ids:
        raise ValueError(f"{field} contains unknown IDs")
    if ids - keys:
        raise ValueError(f"{field} is missing IDs")
    checked = {key: _finite(value, field) for key, value in values.items()}
    if any(not 0.0 <= value <= 1.0 for value in checked.values()):
        raise ValueError(f"{field} values must lie in [0, 1]")
    return checked


def availability_rollup(
    topology: ControlTopology,
    node_availability: Mapping[str, float],
    link_availability: Mapping[str, float],
) -> AvailabilityResult:
    """Return exact per-tree and field availability by state enumeration.

    Every node and link ID requires an availability; 1 means always up and
    0 always down. At most ``MAX_UNCERTAIN_COMPONENTS`` values may lie
    strictly between 0 and 1. The expected count of controlled trees is the
    sum of per-tree availabilities; ``all_trees_availability`` is the
    probability that every tree is controlled at once.
    """
    trees = sorted(n.id for n in topology.nodes if n.kind == "tree")
    if not trees:
        raise ValueError("topology has no tree nodes")
    nodes = _check_availability(
        node_availability, {n.id for n in topology.nodes}, "node_availability"
    )
    links = _check_availability(
        link_availability, {k.id for k in topology.links}, "link_availability"
    )
    components = [("node", k, a) for k, a in sorted(nodes.items())]
    components += [("link", k, a) for k, a in sorted(links.items())]
    down_nodes = {k for kind, k, a in components if kind == "node" and a == 0.0}
    down_links = {k for kind, k, a in components if kind == "link" and a == 0.0}
    uncertain = [c for c in components if 0.0 < c[2] < 1.0]
    if len(uncertain) > MAX_UNCERTAIN_COMPONENTS:
        raise ValueError(
            f"more than {MAX_UNCERTAIN_COMPONENTS} uncertain components for enumeration"
        )
    per_tree = dict.fromkeys(trees, 0.0)
    all_up = 0.0
    states = 0
    for state in product((True, False), repeat=len(uncertain)):
        states += 1
        probability = 1.0
        failed_nodes, failed_links = set(down_nodes), set(down_links)
        for up, (kind, key, a) in zip(state, uncertain):
            probability *= a if up else 1.0 - a
            if not up:
                (failed_nodes if kind == "node" else failed_links).add(key)
        reached = topology.reachable_tree_ids(failed_nodes, failed_links)
        for tree in reached:
            per_tree[tree] += probability
        if len(reached) == len(trees):
            all_up += probability
    return AvailabilityResult(
        tree_availability=tuple(per_tree.items()),
        expected_trees_controlled=math.fsum(per_tree.values()),
        all_trees_availability=all_up,
        enumerated_states=states,
    )
