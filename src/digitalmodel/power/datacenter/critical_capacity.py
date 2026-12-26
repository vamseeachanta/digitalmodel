"""Critical power capacity, redundancy and path availability screens.

Two screens for the question the electrical postings keep asking: how much of
the installed megawatt is usable, and what the worst single failure leaves.

``critical_power_capacity_screen`` derates the rated paths by the caller's
factors, reports the firm capacity for the stated redundancy topology, walks
every single-path failure, and names the paths whose loss leaves the load
unserved. ``power_path_availability`` enumerates the capacity-outage states of
independent units with their forced outage rates, and returns the table, the
loss-of-load probability and the expected available capacity.

What the caller supplies, because this module ships no code or vendor values:

* ``path_ratings_kw``: the rating of each path, in the same unit throughout;
* ``derating_factors``: a named factor per effect, multiplied together. The NEC
  continuous-load rule (conductors and overcurrent devices sized at 125 % of a
  continuous load, i.e. a load at 80 % of the device rating, Article 210.19(A),
  215.2(A) and 215.3 with the panelboard rule of 408.36) is the usual first
  factor; its value, edition and clause are the caller's to state, and nothing
  is defaulted here;
* ``forced_outage_rates``: a rate per unit, from the project's own data or a
  published range such as IEEE 493, cited by the caller.

Topology labels follow the Uptime Institute concepts of concurrent
maintainability and fault tolerance by name only. This is a capacity screen
against those concepts, not a Tier certification or assessment: it carries no
distribution path independence, no compartmentation, no breaker coordination,
no selective-coordination study and no single-line-diagram review, and
``fault_tolerant`` is reported only for a 2N topology that also serves the load
after one failure.

Scope: steady-state kW capacity only. No transient, no step load, no harmonics,
no fault current, no battery autonomy and no generator start sequence.
Availability is a capacity-adequacy probability from independent units; it is
not a reliability model of the distribution system (no common-cause failure, no
repair logistics, no switching success probability).

Sources, locators only:

* Capacity-outage probability table and loss-of-load probability: Billinton and
  Allan, Reliability Evaluation of Power Systems, capacity-outage method; the
  two-unit form is reproduced by hand in the tests.
* Continuous-load sizing concept: NFPA 70 (NEC) Article 210.19(A), 215.2(A),
  215.3 and 408.36; clause values are caller input.
* Concurrent maintainability and fault tolerance as concepts: Uptime Institute
  Tier topology definitions, by name.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from itertools import product
from typing import Mapping, Optional, Sequence

__all__ = [
    "TOPOLOGIES",
    "MAX_UNITS",
    "FailureCase",
    "CapacityState",
    "CapacityScreen",
    "AvailabilityResult",
    "redundant_path_count",
    "capacity_outage_table",
    "critical_power_capacity_screen",
    "power_path_availability",
]

TOPOLOGIES = ("n", "n+1", "n+2", "2n", "block_redundant")
MAX_UNITS = 20

EDITION_BASIS = (
    "Capacity-outage method after Billinton and Allan; NEC continuous-load "
    "concept (Article 210.19(A), 215.2(A), 215.3, 408.36) with caller-supplied "
    "factors; Uptime Institute concurrent maintainability and fault tolerance "
    "by concept. No code table, edition value or vendor rating is built in."
)


@dataclass(frozen=True)
class FailureCase:
    name: str
    lost_capacity_kw: float
    remaining_capacity_kw: float
    shortfall_kw: float


@dataclass(frozen=True)
class CapacityState:
    capacity_available: float
    probability: float


@dataclass(frozen=True)
class CapacityScreen:
    topology: str
    maintenance_mode: bool
    design_it_load_kw: float
    derating_factors: Mapping[str, float]
    combined_derating_factor: float
    usable_kw_per_path: tuple[float, ...]
    installed_usable_kw: float
    available_capacity_kw: float
    redundant_paths: int
    firm_capacity_kw: float
    utilisation: float
    worst_single_failure_shortfall_kw: float
    failure_cases: tuple[FailureCase, ...]
    governing_failure: FailureCase
    single_points_of_failure: tuple[str, ...]
    concurrently_maintainable: bool
    fault_tolerant: bool
    adequate: bool
    edition_basis: str
    notes: tuple[str, ...]
    review_block: tuple[str, ...]


@dataclass(frozen=True)
class AvailabilityResult:
    table: tuple[CapacityState, ...]
    load_kw: float
    loss_of_load_probability: float
    availability: float
    cumulative_probability_at_load: float
    expected_available_capacity: float
    installed_capacity: float
    n_plus_k: Optional[int]
    contingency_capacity_kw: Optional[float]
    contingency_margin_kw: Optional[float]
    meets_contingency: Optional[bool]
    edition_basis: str
    notes: tuple[str, ...]
    review_block: tuple[str, ...]


def _positive(name: str, value: object) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite positive number")
    number = float(value)
    if not math.isfinite(number) or number <= 0:
        raise ValueError(f"{name} must be a finite positive number")
    return number


def _nonnegative(name: str, value: object) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite nonnegative number")
    number = float(value)
    if not math.isfinite(number) or number < 0:
        raise ValueError(f"{name} must be a finite nonnegative number")
    return number


def redundant_path_count(topology: str, paths: int) -> int:
    """Paths held in reserve by the topology, removed for the firm capacity.

    ``n`` reserves none, ``n+1`` one, ``n+2`` two, ``2n`` half (both sides
    equal, so the firm capacity is one side), ``block_redundant`` one shared
    reserve block.
    """
    if topology not in TOPOLOGIES:
        raise ValueError(f"topology must be one of {TOPOLOGIES}, got {topology!r}")
    if not isinstance(paths, int) or isinstance(paths, bool) or paths < 1:
        raise ValueError("paths must be a positive integer")
    if topology == "n":
        return 0
    if topology == "n+1" or topology == "block_redundant":
        return 1
    if topology == "n+2":
        return 2
    if paths % 2:
        raise ValueError("2n requires an even number of paths, one per side")
    return paths // 2


def critical_power_capacity_screen(
    *,
    design_it_load_kw: float,
    topology: str,
    path_ratings_kw: Sequence[float],
    derating_factors: Mapping[str, float],
    maintenance_mode: bool = False,
) -> CapacityScreen:
    """Usable capacity, firm capacity and the worst single failure.

    Firm capacity removes the largest paths the topology holds in reserve, so
    an unequal block is screened on its worst case rather than an average.
    With ``maintenance_mode`` the largest path is already out, and the failure
    walk runs over the paths that remain: maintenance plus one failure.
    """
    load = _nonnegative("design_it_load_kw", design_it_load_kw)
    ratings = tuple(path_ratings_kw)
    if not ratings:
        raise ValueError("path_ratings_kw must contain at least one path")
    usable_ratings = tuple(
        _positive(f"path_ratings_kw[{i}]", r) for i, r in enumerate(ratings)
    )
    if not derating_factors:
        raise ValueError(
            "derating_factors must name at least one factor; no value is defaulted"
        )
    factors = {}
    combined = 1.0
    for name, value in derating_factors.items():
        factor = _positive(f"derating_factors[{name}]", value)
        factors[name] = factor
        combined *= factor

    reserve = redundant_path_count(topology, len(usable_ratings))
    if reserve >= len(usable_ratings):
        raise ValueError(
            f"{topology} reserves {reserve} of {len(usable_ratings)} paths, "
            "leaving no capacity"
        )

    usable = tuple(r * combined for r in usable_ratings)
    installed = sum(usable)
    descending = sorted(usable, reverse=True)
    firm = installed - sum(descending[:reserve])

    largest_index = max(range(len(usable)), key=lambda i: usable[i])
    available = installed - (usable[largest_index] if maintenance_mode else 0.0)

    cases = []
    for index, value in enumerate(usable):
        if maintenance_mode and index == largest_index:
            continue
        remaining = available - value
        cases.append(
            FailureCase(
                name=f"path_{index}",
                lost_capacity_kw=value,
                remaining_capacity_kw=remaining,
                shortfall_kw=max(0.0, load - remaining),
            )
        )
    failure_cases = tuple(cases)
    governing = max(failure_cases, key=lambda c: (c.shortfall_kw, c.lost_capacity_kw))
    worst_shortfall = governing.shortfall_kw
    single_points = tuple(c.name for c in failure_cases if c.shortfall_kw > 0)

    concurrently_maintainable = (installed - usable[largest_index]) >= load
    fault_tolerant = topology == "2n" and worst_shortfall == 0.0

    notes = [
        "Capacity screen against the Uptime Institute concepts of concurrent "
        "maintainability and fault tolerance; not a Tier assessment, and no "
        "path independence, compartmentation or protection study is included.",
        "Derating factors are caller input. The NEC continuous-load rule "
        "(Article 210.19(A), 215.2(A), 215.3, 408.36) is the usual first "
        "factor; its value and edition are stated by the caller, not here.",
        "Firm capacity removes the largest reserved paths, so an unequal block "
        "is screened on its worst case.",
    ]
    if maintenance_mode:
        notes.append(
            "Maintenance mode: the largest path is already out, so each case "
            "is maintenance plus one failure."
        )
    if worst_shortfall > 0:
        notes.append(
            f"Worst single failure leaves {governing.remaining_capacity_kw:.6g} kW "
            f"against a {load:.6g} kW load: {worst_shortfall:.6g} kW short on "
            f"{governing.name}."
        )

    return CapacityScreen(
        topology=topology,
        maintenance_mode=maintenance_mode,
        design_it_load_kw=load,
        derating_factors=factors,
        combined_derating_factor=combined,
        usable_kw_per_path=usable,
        installed_usable_kw=installed,
        available_capacity_kw=available,
        redundant_paths=reserve,
        firm_capacity_kw=firm,
        utilisation=load / firm if firm > 0 else math.inf,
        worst_single_failure_shortfall_kw=worst_shortfall,
        failure_cases=failure_cases,
        governing_failure=governing,
        single_points_of_failure=single_points,
        concurrently_maintainable=concurrently_maintainable,
        fault_tolerant=fault_tolerant,
        adequate=worst_shortfall == 0.0 and load <= firm,
        edition_basis=EDITION_BASIS,
        notes=tuple(notes),
        review_block=(),
    )


def capacity_outage_table(
    unit_ratings: Sequence[float], forced_outage_rates: Sequence[float]
) -> tuple[CapacityState, ...]:
    """States of independent units, aggregated by available capacity.

    Every combination of up and down states is enumerated, so unequal ratings
    are handled exactly; equal ratings collapse to the binomial table. Returned
    highest capacity first, and the probabilities sum to one.
    """
    ratings = tuple(unit_ratings)
    rates = tuple(forced_outage_rates)
    if not ratings:
        raise ValueError("unit_ratings must contain at least one unit")
    if len(ratings) > MAX_UNITS:
        raise ValueError(f"unit_ratings is limited to {MAX_UNITS} units in this screen")
    if len(rates) != len(ratings):
        raise ValueError("forced_outage_rates must give one rate per unit")
    values = tuple(_positive(f"unit_ratings[{i}]", r) for i, r in enumerate(ratings))
    outage = []
    for index, rate in enumerate(rates):
        number = _nonnegative(f"forced_outage_rate[{index}]", rate)
        if number > 1:
            raise ValueError(f"forced_outage_rate[{index}] must be between 0 and 1")
        outage.append(number)

    aggregated: dict[float, float] = {}
    for state in product((True, False), repeat=len(values)):
        probability = 1.0
        capacity = 0.0
        for up, rating, rate in zip(state, values, outage):
            probability *= (1 - rate) if up else rate
            if up:
                capacity += rating
        if probability == 0.0:
            continue
        aggregated[capacity] = aggregated.get(capacity, 0.0) + probability
    return tuple(
        CapacityState(capacity_available=capacity, probability=probability)
        for capacity, probability in sorted(aggregated.items(), reverse=True)
    )


def power_path_availability(
    *,
    unit_ratings: Sequence[float],
    forced_outage_rates: Sequence[float],
    load_kw: float,
    n_plus_k: Optional[int] = None,
) -> AvailabilityResult:
    """Capacity-outage table, loss-of-load probability and expected capacity.

    The loss-of-load probability is the probability that the available
    capacity is below the load; availability here is its complement, a
    capacity-adequacy figure for independent units, not a reliability model of
    the distribution system. With ``n_plus_k`` the deterministic contingency
    capacity (installed less the k largest units) is reported beside it.
    """
    table = capacity_outage_table(unit_ratings, forced_outage_rates)
    load = _nonnegative("load_kw", load_kw)
    served = sum(s.probability for s in table if s.capacity_available >= load)
    lolp = sum(s.probability for s in table if s.capacity_available < load)
    expected = sum(s.capacity_available * s.probability for s in table)
    installed = sum(float(r) for r in unit_ratings)

    contingency: Optional[float] = None
    margin: Optional[float] = None
    meets: Optional[bool] = None
    if n_plus_k is not None:
        if not isinstance(n_plus_k, int) or isinstance(n_plus_k, bool) or n_plus_k < 0:
            raise ValueError("n_plus_k must be a nonnegative integer")
        if n_plus_k >= len(tuple(unit_ratings)):
            raise ValueError("n_plus_k must leave at least one unit in service")
        largest = sorted((float(r) for r in unit_ratings), reverse=True)[:n_plus_k]
        contingency = installed - sum(largest)
        margin = contingency - load
        meets = margin >= 0

    notes = [
        "Independent units: no common-cause failure, no repair logistics and "
        "no switching success probability is modelled.",
        "Forced outage rates are caller input, from project data or a "
        "published range such as IEEE 493, cited by the caller.",
        "Capacity adequacy only: a served state means the capacity covers the "
        "load, not that the distribution path to it is intact.",
    ]
    return AvailabilityResult(
        table=table,
        load_kw=load,
        loss_of_load_probability=lolp,
        availability=served,
        cumulative_probability_at_load=served,
        expected_available_capacity=expected,
        installed_capacity=installed,
        n_plus_k=n_plus_k,
        contingency_capacity_kw=contingency,
        contingency_margin_kw=margin,
        meets_contingency=meets,
        edition_basis=EDITION_BASIS,
        notes=tuple(notes),
        review_block=(),
    )
