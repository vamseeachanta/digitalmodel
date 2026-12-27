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

from digitalmodel.common.validate import finite, non_negative, positive

from .models import EventExpectation, InterventionType, ResourceDemand, ResourcePool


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
    Durations, annual pool capacity and life must be positive. Realized
    counts and leads may be zero. A pool can include multiple vessels.
    An empty pool list requests no resource assessment.
    """
    life = positive("field_life_years", field_life_years)
    types = {}
    for intervention in intervention_types:
        name = intervention.name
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
