# ABOUTME: W7 resource demand — deterministic M/D/1-style rig/vessel utilisation.
# ABOUTME: Screening-grade comparative queue, not a commitment-grade logistics model.
"""
digitalmodel.well_access.resource_queue
=======================================

Turns realized intervention events into resource-pool day-demand and a
deterministic M/D/1-style utilisation :math:`\\rho = \\text{demand-days} /
\\text{available-days}`. When :math:`\\rho > 1` the pool is oversubscribed and a
screening-grade waiting time is reported. Subsea pools add a mobilisation lead
:math:`L` and optional campaign batching.

This queue is **screening-grade and comparative** — it ranks architectures by
resource pressure; it is NOT a commitment-grade logistics/scheduling model.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import finite, non_negative, positive

from .models import EventExpectation, InterventionType, ResourceDemand, ResourcePool

# Demand within this relative distance of capacity counts as equal to it. The
# sum of a few products has an error of a few ulps (about 1e-16 relative):
# 0.1 events x 24 days is 2.4000000000000004 against 2.4 available. The
# smallest overload the tests keep is 0.001 in 192 days, about 5e-6 relative.
_EQUAL_REL_TOL = 1e-9


def _text(name: str, value: object) -> None:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be nonempty text, got {value!r}")


def compute_resource_demand(
    events: list[EventExpectation],
    intervention_types: list[InterventionType],
    pools: list[ResourcePool],
    field_life_years: float,
) -> list[ResourceDemand]:
    """Aggregate realized events into per-pool day-demand and utilisation.

    Parameters
    ----------
    events : list[EventExpectation]
        Realized (access-permitted) event counts per intervention type.
    intervention_types : list[InterventionType]
        Provides duration_days and resource_class per type.
    pools : list[ResourcePool]
        Resource pools (available days/yr, mobilisation lead, batching).
    field_life_years : float
        Used to scale available-days over the full life.

    Returns
    -------
    list[ResourceDemand]
        One per pool, sorted by resource_class for deterministic output.

    Notes
    -----
    Accepted domain: durations, annual pool capacity and life are finite and
    > 0; realized counts and leads are finite and >= 0; ``batch_campaign`` is a
    Python bool; intervention names and resource classes are nonempty text.
    Numbers are checked with ``digitalmodel.common.validate``, so booleans,
    None, NaN, text, complex, datetime and timedelta values raise ``TypeError``
    or ``ValueError``. A pool can include multiple vessels. An empty pool list
    requests no resource assessment.

    Pass unrounded realized counts: rounding them first can hide an overload.
    Demand within a relative 1e-9 of capacity is read as equal to it (rho = 1,
    no wait), so floating-point noise does not report a false overload.
    """
    life = positive("field_life_years", field_life_years)
    types = {}
    for intervention in intervention_types:
        name = intervention.name
        _text("intervention type name", name)
        _text(f"resource_class of {name}", intervention.resource_class)
        if name in types:
            raise ValueError(f"duplicate intervention type {name!r}")
        duration = positive(f"duration_days of {name}", intervention.duration_days)
        types[name] = (intervention.resource_class, duration)

    demand_days: dict[str, float] = {}
    event_counts: dict[str, float] = {}
    for event in events:
        name = event.intervention_type
        if name not in types:
            raise ValueError(f"unknown intervention type {name!r}")
        rclass, duration = types[name]
        realized = non_negative(f"realized events of {name}", event.realized)
        demand_days[rclass] = demand_days.get(rclass, 0.0) + realized * duration
        event_counts[rclass] = event_counts.get(rclass, 0.0) + realized

    for pool in pools:
        _text("resource_class", pool.resource_class)
    classes = {pool.resource_class for pool in pools}
    if len(classes) != len(pools):
        raise ValueError("duplicate resource_class in pools")
    if pools and (missing := demand_days.keys() - classes):
        raise ValueError(f"missing resource pools for {sorted(missing)}")

    results: list[ResourceDemand] = []
    for pool in sorted(pools, key=lambda p: p.resource_class):
        rclass = pool.resource_class
        annual = positive(f"available_days_per_year of {rclass}", pool.available_days_per_year)
        lead = non_negative(f"mobilisation_lead_days of {rclass}", pool.mobilisation_lead_days)
        if not isinstance(pool.batch_campaign, bool):
            raise ValueError(f"batch_campaign of {rclass} must be boolean")
        n_events = finite("event count", event_counts.get(rclass, 0.0))
        campaigns = min(n_events, life) if pool.batch_campaign else n_events
        mob_days = campaigns * lead
        demand = finite("demand_days", demand_days.get(rclass, 0.0) + mob_days)
        capacity = positive("available_days", annual * life)
        if math.isclose(demand, capacity, rel_tol=_EQUAL_REL_TOL, abs_tol=0.0):
            # Floating-point noise at exact equality is not an overload.
            demand = capacity
        rho = finite("rho", demand / capacity)
        wait = max(0.0, demand - capacity)

        # Keep the usual precision unless rounding would erase an overload.
        hides_excess = wait > 0 and (round(rho, 4) <= 1 or round(wait, 2) == 0)
        if not hides_excess and round(capacity, 2) > 0:
            demand, capacity = round(demand, 2), round(capacity, 2)
            rho, wait = round(rho, 4), round(wait, 2)
        results.append(
            ResourceDemand(
                resource_class=rclass,
                demand_days=demand,
                available_days=capacity,
                rho=rho,
                wait_days=wait,
                mobilisation_days=round(mob_days, 2),
            )
        )
    return results
