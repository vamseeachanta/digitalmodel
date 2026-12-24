# ABOUTME: HP-MODU fleet supply in intervention rig-days by pressure class, and the
# ABOUTME: year intervention demand first exceeds it (#892). No fleet data is bundled.
"""High-pressure MODU supply and the demand crossover (issue #892).

Three screening steps, with every fleet number supplied by the caller:

1. ``intervention_rig_days``: rigs per year to intervention rig-days per year,
   ``rigs * (days_per_year - mob_demob_days_per_rig) * utilization * intervention_share``.
2. ``supply_at_or_above``: a rig rated for a higher pressure class (psi) can also
   work a lower-class well, so the supply for class P is the sum over classes >= P.
3. ``demand_crossover``: the first year demand exceeds supply, the shortfall in
   rig-days per year and, given rig-days per well, the wells deferred per year.

This module bundles no fleet counts, utilization or intervention share: those come
from sourced fleet data (issue #899) and the demand model (issue #891).
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import (
    finite_values, in_range, non_negative_values, positive, real,
)

PRESSURE_CLASSES_PSI = (10_000, 15_000, 20_000)


def _series(name: str, values: object) -> np.ndarray:
    array = non_negative_values(name, values)
    if array.ndim != 1 or array.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D series")
    return array


def intervention_rig_days(
    rig_count: object, *, utilization: object, intervention_share: object,
    mob_demob_days_per_rig: object = 0.0, days_per_year: object = 365.0,
) -> np.ndarray:
    """Intervention rig-days per year from rigs available per year.

    Domain: ``rig_count`` a non-empty 1-D series of finite counts >= 0 (fractional
    counts allowed, for part-year availability); ``utilization`` and
    ``intervention_share`` in [0, 1]; ``days_per_year`` in (0, 366];
    ``mob_demob_days_per_rig`` in [0, days_per_year).
    """
    rigs = _series("rig_count", rig_count)
    use = in_range("utilization", utilization, 0.0, 1.0)
    share = in_range("intervention_share", intervention_share, 0.0, 1.0)
    year = in_range("days_per_year", days_per_year, 0.0, 366.0, low_inclusive=False)
    mob = in_range("mob_demob_days_per_rig", mob_demob_days_per_rig, 0.0, year,
                   high_inclusive=False)
    return rigs * (year - mob) * use * share


def _pressure_class(key: object) -> int:
    psi = real("pressure class", key)
    if psi not in PRESSURE_CLASSES_PSI:
        raise ValueError(f"pressure class must be one of {PRESSURE_CLASSES_PSI} psi, got {key!r}")
    return int(psi)


def supply_at_or_above(fleet_rig_days: Mapping[object, object]) -> dict[int, np.ndarray]:
    """Rig-days per year that can work a well of each pressure class.

    Domain: keys among ``PRESSURE_CLASSES_PSI`` (psi; booleans and text refused);
    values non-empty 1-D series of finite rig-days >= 0, all the same length. A
    class absent from the mapping contributes zero. Returns every class.
    """
    if not isinstance(fleet_rig_days, Mapping) or not fleet_rig_days:
        raise ValueError("fleet_rig_days must be a non-empty mapping of class to rig-days")
    by_class: dict[int, np.ndarray] = {}
    for key, values in fleet_rig_days.items():
        psi = _pressure_class(key)
        if psi in by_class:
            raise ValueError(f"pressure class {psi} psi given twice")
        by_class[psi] = _series(f"rig-days for {psi} psi", values)
    if len({series.size for series in by_class.values()}) != 1:
        raise ValueError("every pressure class needs the same number of years")
    total = np.zeros(next(iter(by_class.values())).size)
    supply: dict[int, np.ndarray] = {}
    for psi in sorted(PRESSURE_CLASSES_PSI, reverse=True):
        total = total + by_class.get(psi, 0.0)
        supply[psi] = total
    return supply


@dataclass(frozen=True)
class Crossover:
    """First year demand exceeds supply (None if never) and the yearly shortfall."""

    year: int | None
    shortfall_rig_days: np.ndarray
    wells_deferred: np.ndarray | None


def demand_crossover(
    years: object, supply_rig_days: object, demand_rig_days: object,
    rig_days_per_well: object = None,
) -> Crossover:
    """Compare supply with demand year by year for one pressure class.

    Domain: ``years`` whole, finite, strictly increasing, at least two;
    ``supply_rig_days`` and ``demand_rig_days`` finite >= 0 and the same length
    as ``years``; ``rig_days_per_well`` None or finite > 0.
    """
    year = finite_values("years", years)
    if year.ndim != 1 or year.size < 2 or np.any(year != np.round(year)) or np.any(np.diff(year) <= 0):
        raise ValueError("years must be at least two whole, strictly increasing years")
    supply = _series("supply_rig_days", supply_rig_days)
    demand = _series("demand_rig_days", demand_rig_days)
    if supply.size != year.size or demand.size != year.size:
        raise ValueError("supply_rig_days and demand_rig_days need one value per year")
    per_well = None if rig_days_per_well is None else positive("rig_days_per_well", rig_days_per_well)
    shortfall = np.maximum(demand - supply, 0.0)
    over = np.flatnonzero(demand > supply)
    first = int(year[over[0]]) if over.size else None
    wells = None if per_well is None else shortfall / per_well
    return Crossover(first, shortfall, wells)
