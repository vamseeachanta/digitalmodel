# ABOUTME: W7 lifecycle summary orchestrator — events + queue + uptime + dry-tree/subsea compare.
# ABOUTME: Deterministic; consumes a real-anchored calibration.yml. No fabricated rates.
"""
digitalmodel.well_access.lifecycle_summary
==========================================

Orchestrates the W7 engine for one or more architectures and emits a deterministic
lifecycle summary plus a dry-tree-vs-subsea **comparison block** (uptime delta,
backlog delta, mobilisation delta — the access->recovery thesis quantified).

All rates come from a calibration dict (``calibration.yml``). The empirical
extraction of those rates from BSEE history is the **worldenergydata-side input**
(cross-repo) — this engine consumes them but never invents them.
"""

from __future__ import annotations

from dataclasses import replace

from digitalmodel.common.validate import in_range

from .intervention_rates import (
    build_intervention_types,
    expected_events,
    resolve_access_multiplier,
    unrounded_realized_events,
)
from .models import (
    AccessClass,
    LifecycleSummary,
    ResourcePool,
    WellProgram,
)
from .resource_queue import compute_resource_demand
from .uptime_rollup import rollup_uptime


def _build_pools(resources_cfg: list[dict]) -> list[ResourcePool]:
    if not isinstance(resources_cfg, list):
        raise ValueError("resources_cfg must be a list of pools")
    pools: list[ResourcePool] = []
    for r in resources_cfg:
        if not isinstance(r, dict) or not {"resource_class", "available_days_per_year"} <= r.keys():
            raise ValueError("resources_cfg pools require resource_class and available_days_per_year")
        pools.append(
            ResourcePool(
                resource_class=str(r["resource_class"]),
                available_days_per_year=r["available_days_per_year"],
                mobilisation_lead_days=r.get("mobilisation_lead_days", 0.0),
                batch_campaign=r.get("batch_campaign", False),
            )
        )
    return pools


def run_lifecycle(
    well_program: WellProgram,
    calibration: dict,
    access_multiplier_table: dict[str, dict[str, float]],
    resources_cfg: list[dict],
    deferred_loss_per_event_days: float,
) -> LifecycleSummary:
    """Run the full W7 chain for ONE architecture and return its lifecycle summary.

    Accepted domain. ``well_program`` has ``n_wells`` > 0, ``field_life_years``
    > 0 and ``facility_availability`` in (0, 1]. ``calibration`` follows
    ``build_intervention_types`` and must hold at least one intervention type.
    Multipliers for the architecture lie in [0, 1]. Pools follow
    ``compute_resource_demand``, with nonempty text resource classes. The
    deferred loss is >= 0. Numbers are checked with
    ``digitalmodel.common.validate``: booleans, None, NaN, infinities, text,
    complex, datetime and timedelta values raise ``TypeError`` or ``ValueError``.

    The event table and uptime use the reported (rounded) counts. The resource
    queue uses unrounded realized counts, so display rounding cannot turn a
    small overload into a capacity pass (#8669 after-merge read, point 2).
    """
    in_range(
        "facility_availability", well_program.facility_availability, 0.0, 1.0,
        low_inclusive=False,
    )
    itypes = build_intervention_types(calibration)
    pools = _build_pools(resources_cfg)
    for spec in resources_cfg:
        rclass = spec["resource_class"]
        if not isinstance(rclass, str) or not rclass.strip():
            raise ValueError(f"resource_class must be nonempty text, got {rclass!r}")

    mult, basis = resolve_access_multiplier(
        well_program.access_class, access_multiplier_table
    )
    # Validates the well count, life and multipliers before expected_events.
    exact_events = unrounded_realized_events(well_program, itypes, mult)
    events = expected_events(well_program, itypes, mult)
    # WED supplies a single heavy fleet. Limit only the queue to that fleet,
    # keeping all interventions in the event totals and downtime calculation.
    queue_events = exact_events
    unassessed = sorted(
        {t.resource_class for t in itypes} - {p.resource_class for p in pools}
    )
    if len(pools) == 1 and resources_cfg[0].get("_wed_supply_scope") in (
        "gom_resident", "global"
    ):
        fleet = pools[0].resource_class
        covered = {t.name for t in itypes if t.resource_class == fleet}
        if not covered:
            raise ValueError(f"WED resource_class {fleet!r} matches no intervention")
        queue_events = [e for e in exact_events if e.intervention_type in covered]
    resources = compute_resource_demand(
        queue_events, itypes, pools, well_program.field_life_years
    )
    uptime = rollup_uptime(
        events, itypes, well_program, deferred_loss_per_event_days
    )

    notes: list[str] = [basis]
    if not resources:
        notes.append("Resource capacity NOT_EVALUATED. No pools were supplied.")
    elif unassessed:
        notes.append(
            f"Resource capacity and mobilisation NOT_EVALUATED for {', '.join(unassessed)}. "
            f"WED supply covers only {pools[0].resource_class}."
        )
    if any(e.low_confidence for e in events):
        notes.append(
            "Some intervention types are LOW-CONFIDENCE (sparse / pooled-analog "
            "calibration) — treat their counts as indicative only."
        )

    return LifecycleSummary(
        access_class=well_program.access_class,
        access_multiplier_basis=basis,
        events=events,
        resources=resources,
        uptime=uptime,
        total_demand_events=round(sum(e.demand for e in events), 4),
        total_realized_events=round(sum(e.realized for e in events), 4),
        total_deferred_events=round(sum(e.deferred for e in events), 4),
        notes=notes,
        unassessed_resource_classes=unassessed,
    )


def compare_architectures(
    base_program: WellProgram,
    dry_tree_class: AccessClass,
    subsea_class: AccessClass,
    calibration: dict,
    access_multiplier_table: dict[str, dict[str, float]],
    resources_cfg: list[dict] | dict[str, list[dict]],
    deferred_loss_per_event_days: float,
) -> dict:
    """Compare pool lists keyed by dry_tree and subsea, or one shared list.

    The legacy list represents a sensitivity with identical resource terms.
    Supply both lists to compare architecture-specific mobilisation leads.
    An empty shared list requests uptime and backlog only. The mobilisation
    delta is None without pool coverage for all intervention classes.
    """
    if dry_tree_class not in (AccessClass.DRY_TREE_TLP, AccessClass.DRY_TREE_SPAR,
                              AccessClass.DRY_TREE_FRPS):
        raise ValueError("dry_tree_class requires a dry-tree architecture")
    if subsea_class != AccessClass.SUBSEA_HUB_SPOKE:
        raise ValueError("subsea_class requires a subsea architecture")
    if isinstance(resources_cfg, dict):
        if set(resources_cfg) != {"dry_tree", "subsea"}:
            raise ValueError("resources_cfg requires exactly dry_tree and subsea")
        dry_pools, sub_pools = resources_cfg["dry_tree"], resources_cfg["subsea"]
        if not all(isinstance(p, list) and p for p in (dry_pools, sub_pools)):
            raise ValueError("resources_cfg requires nonempty pool lists for both architectures")
        basis = "Each architecture uses its own resource pools."
    else:
        dry_pools = sub_pools = resources_cfg
        basis = (
            "The pools and leads are shared. The mobilisation delta measures "
            "the effect of event counts alone. Architecture-specific leads are not evaluated."
        )

    dry = run_lifecycle(
        replace(base_program, access_class=dry_tree_class),
        calibration,
        access_multiplier_table,
        dry_pools,
        deferred_loss_per_event_days,
    )
    sub = run_lifecycle(
        replace(base_program, access_class=subsea_class),
        calibration,
        access_multiplier_table,
        sub_pools,
        deferred_loss_per_event_days,
    )

    def _mob(s: LifecycleSummary) -> float:
        return round(sum(r.mobilisation_days for r in s.resources), 2)

    missing = sorted(
        set(dry.unassessed_resource_classes) | set(sub.unassessed_resource_classes)
    )
    if missing or not dry.resources or not sub.resources:
        gap = f"No pools for {', '.join(missing)}." if missing else "No pools supplied."
        basis = f"Mobilisation delta NOT_EVALUATED. {gap}"
        mobilisation_delta = None
    else:
        mobilisation_delta = round(_mob(sub) - _mob(dry), 2)
        basis += " A positive mobilisation delta means more mobilisation days for subsea."

    return {
        "dry_tree": {"access_class": dry.access_class.value, "summary": dry},
        "subsea": {"access_class": sub.access_class.value, "summary": sub},
        "deltas": {
            "uptime_delta": round(
                (dry.uptime.field_uptime - sub.uptime.field_uptime), 4
            ),
            "deferred_backlog_delta_events": round(
                (sub.total_deferred_events - dry.total_deferred_events), 4
            ),
            "mobilisation_delta_days": mobilisation_delta,
        },
        "interpretation": (
            f"{basis} Positive uptime delta favours dry tree. "
            "A positive backlog delta means more deferred events for subsea."
        ),
    }
