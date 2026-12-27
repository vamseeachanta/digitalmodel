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
   Demand within a relative 1e-9 of supply counts as equal, not above it.
   The demand for class P is cumulated the same way as supply
   (``demand_at_or_above``: the sum over classes >= P). Comparing the
   cumulative supply with one class's demand counts a higher-class rig-day as
   free for a lower class as well, and can hide a fleet shortfall.

``plot_crossover`` draws supply against demand for each class, with the
crossover year and the shortfall marked. ``crossover_sensitivity`` sweeps utilization and intervention share; and
``load_scenario`` / ``run_scenario`` read the inputs from reviewable YAML, where
every fleet number must carry a ``source`` (issue #892: flag unsourced numbers).

This module bundles no fleet counts, utilization or intervention share: those come
from sourced fleet data (issue #899) and the demand model (issue #891).
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path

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
    counts allowed, for part-year availability; mob/demob days scale with the
    fractional count, so half a rig carries half a mob/demob); ``utilization`` and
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


def _at_or_above(what: str, by_class_in: Mapping[object, object]) -> dict[int, np.ndarray]:
    """Sum rig-days over classes >= P for each P; shared by supply and demand."""
    if not isinstance(by_class_in, Mapping) or not by_class_in:
        raise ValueError(f"{what} must be a non-empty mapping of class to rig-days")
    by_class: dict[int, np.ndarray] = {}
    for key, values in by_class_in.items():
        psi = _pressure_class(key)
        if psi in by_class:
            raise ValueError(f"pressure class {psi} psi given twice")
        by_class[psi] = _series(f"{what} for {psi} psi", values)
    if len({series.size for series in by_class.values()}) != 1:
        raise ValueError("every pressure class needs the same number of years")
    total = np.zeros(next(iter(by_class.values())).size)
    cumulative: dict[int, np.ndarray] = {}
    for psi in sorted(PRESSURE_CLASSES_PSI, reverse=True):
        total = total + by_class.get(psi, 0.0)
        cumulative[psi] = total
    return cumulative


def supply_at_or_above(fleet_rig_days: Mapping[object, object]) -> dict[int, np.ndarray]:
    """Rig-days per year that can work a well of each pressure class.

    Domain: keys among ``PRESSURE_CLASSES_PSI`` (psi; checked with
    ``validate.real``, so booleans, NumPy booleans, time values, complex values,
    None and text are refused); values non-empty 1-D series of finite rig-days
    >= 0 (``validate.non_negative_values``: NaN, None, booleans, masked, time and
    complex entries refused), all the same length. A class absent from the
    mapping contributes zero. Returns every class.
    """
    return _at_or_above("fleet_rig_days", fleet_rig_days)


def demand_at_or_above(demand_rig_days: Mapping[object, object]) -> dict[int, np.ndarray]:
    """Rig-days per year needed by wells of each pressure class or higher.

    The demand to compare with ``supply_at_or_above(...)[P]``: a rig rated for
    class P can serve every well at or below P, so supply for P is shared with
    the wells above P, and only the demand at or above P tests it fully.
    Comparing cumulative demand with cumulative supply class by class is both
    necessary and sufficient for the fleet to cover demand when rig-days are
    divisible and the classes nest.

    Domain: as ``supply_at_or_above``, with each value the demand of wells of
    that class alone. A class absent from the mapping contributes zero.
    """
    return _at_or_above("demand_rig_days", demand_rig_days)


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

    For nested pressure classes, ``supply_rig_days`` is the supply at or above
    class P (``supply_at_or_above``) and ``demand_rig_days`` must be the demand
    at or above P (``demand_at_or_above``), not the demand of class P alone.
    The shortfall is then the rig-days by which the demand at or above P
    exceeds the supply at or above P, and ``wells_deferred`` is that shortfall
    over ``rig_days_per_well``. Class shortfalls are not additive: the fleet's
    least unmet demand in a year is the largest class shortfall in that year,
    which need not be the lowest class's (wells at or above P can use only rigs
    at or above P).

    Domain: ``years`` whole, finite, strictly increasing, at least two
    (``validate.finite_values``); ``supply_rig_days`` and ``demand_rig_days``
    finite >= 0 (``validate.non_negative_values``) and the same length as
    ``years``; ``rig_days_per_well`` None or finite > 0 (``validate.positive``).
    Booleans, NaN, None, masked, time and complex values and text are refused.
    """
    year = finite_values("years", years)
    if year.ndim != 1 or year.size < 2 or np.any(year != np.round(year)) or np.any(np.diff(year) <= 0):
        raise ValueError("years must be at least two whole, strictly increasing years")
    supply = _series("supply_rig_days", supply_rig_days)
    demand = _series("demand_rig_days", demand_rig_days)
    if supply.size != year.size or demand.size != year.size:
        raise ValueError("supply_rig_days and demand_rig_days need one value per year")
    per_well = None if rig_days_per_well is None else positive("rig_days_per_well", rig_days_per_well)
    # Demand on supply (math.isclose, rel_tol=1e-9) is not a shortfall.
    above = (demand > supply) & ~np.isclose(demand, supply, rtol=1e-9, atol=0.0)
    shortfall = np.where(above, demand - supply, 0.0)
    over = np.flatnonzero(above)
    first = int(year[over[0]]) if over.size else None
    wells = None if per_well is None else shortfall / per_well
    return Crossover(first, shortfall, wells)


def _grid(name: str, values: object) -> list[float]:
    if not isinstance(values, (list, tuple, np.ndarray)):
        raise TypeError(f"{name} must be a list of fractions in [0, 1]")
    array = finite_values(name, values)
    if array.ndim != 1 or array.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D list")
    return [in_range(name, float(v), 0.0, 1.0) for v in array]


def crossover_sensitivity(
    years: object, rig_count: object, demand_rig_days: object, *,
    utilizations: object, intervention_shares: object,
    mob_demob_days_per_rig: object = 0.0, days_per_year: object = 365.0,
) -> dict[tuple[float, float], int | None]:
    """Crossover year for each (utilization, intervention share) pair.

    ``rig_count`` and ``demand_rig_days`` describe one pressure class (or a
    fleet of one class serving all demand); for several classes use
    ``run_scenario``, which cumulates demand as well as supply.

    Domain: as ``intervention_rig_days`` and ``demand_crossover``, with
    ``utilizations`` and ``intervention_shares`` non-empty lists of values in [0, 1].
    """
    uses = _grid("utilizations", utilizations)
    shares = _grid("intervention_shares", intervention_shares)
    return {
        (use, share): demand_crossover(years, intervention_rig_days(
            rig_count, utilization=use, intervention_share=share,
            mob_demob_days_per_rig=mob_demob_days_per_rig, days_per_year=days_per_year,
        ), demand_rig_days).year
        for use in uses for share in shares
    }


_SCENARIO_KEYS = {"years", "utilization", "intervention_share", "mob_demob_days_per_rig",
                  "days_per_year", "rig_days_per_well", "fleet_rigs", "demand_rig_days"}


def _sourced(name: str, entry: object) -> object:
    if not isinstance(entry, Mapping) or set(entry) != {"value", "source"}:
        raise ValueError(f"{name} must be {{value: ..., source: ...}}")
    if not isinstance(entry["source"], str) or not entry["source"].strip():
        raise ValueError(f"{name} needs a non-empty source")
    return entry["value"]


def load_scenario(path: str | Path) -> dict:
    """Read a scenario YAML file; ``run_scenario`` checks its contents."""
    import yaml

    from ._yaml import UniqueKeyLoader

    with open(path, encoding="utf-8") as fh:
        scenario = yaml.load(fh, Loader=UniqueKeyLoader)  # noqa: S506
    if not isinstance(scenario, dict):
        raise ValueError(f"{path} must hold a mapping")
    return scenario


def run_scenario(scenario: Mapping[str, object]) -> dict[int, Crossover]:
    """Crossover for each pressure class in ``fleet_rigs`` from a scenario mapping.

    Keys: ``years``, ``fleet_rigs`` (class psi to sourced rigs per year),
    ``demand_rig_days`` (class psi to rig-days per year, one entry per fleet
    class), sourced ``utilization`` and ``intervention_share``, and optional
    sourced ``mob_demob_days_per_rig``, plain ``days_per_year`` (default 365) and
    ``rig_days_per_well``. Unknown or missing keys are refused.

    Each class is compared at or above itself: ``supply_at_or_above`` of the
    fleet against ``demand_at_or_above`` of ``demand_rig_days``. The shortfall
    for class P is the rig-days of demand at or above P over the supply at or
    above P; the fleet's least unmet demand in a year is the largest class
    shortfall, not the sum and not always the lowest class's (see
    ``demand_crossover``). Domain of every value: as ``intervention_rig_days``,
    ``supply_at_or_above`` and ``demand_crossover``.
    """
    if not isinstance(scenario, Mapping):
        raise TypeError("scenario must be a mapping")
    unknown = set(scenario) - _SCENARIO_KEYS
    missing = {"years", "utilization", "intervention_share", "fleet_rigs",
               "demand_rig_days"} - set(scenario)
    if unknown or missing:
        raise ValueError(f"scenario keys: unknown {sorted(unknown)}, missing {sorted(missing)}")
    fleet, demand = scenario["fleet_rigs"], scenario["demand_rig_days"]
    if not isinstance(fleet, Mapping) or not isinstance(demand, Mapping):
        raise ValueError("fleet_rigs and demand_rig_days must be mappings by pressure class")
    kw = dict(
        utilization=_sourced("utilization", scenario["utilization"]),
        intervention_share=_sourced("intervention_share", scenario["intervention_share"]),
        days_per_year=scenario.get("days_per_year", 365.0),
    )
    if "mob_demob_days_per_rig" in scenario:
        kw["mob_demob_days_per_rig"] = _sourced(
            "mob_demob_days_per_rig", scenario["mob_demob_days_per_rig"])
    supply = supply_at_or_above({
        key: intervention_rig_days(_sourced(f"fleet_rigs {key}", entry), **kw)
        for key, entry in fleet.items()
    })
    classes = {_pressure_class(key) for key in fleet}
    if {_pressure_class(key) for key in demand} != classes:
        raise ValueError("demand_rig_days needs exactly the pressure classes in fleet_rigs")
    demand_cumulative = demand_at_or_above(demand)
    return {
        psi: demand_crossover(scenario["years"], supply[psi], demand_cumulative[psi],
                              scenario.get("rig_days_per_well"))
        for psi in sorted(classes)
    }


def plot_crossover(
    years: object, supply_rig_days: Mapping[object, object],
    demand_rig_days: Mapping[object, object], output_path: str | Path | None = None,
):
    """Supply against demand per pressure class, one panel per class (lowest first).

    Each panel draws supply and demand at or above the class in rig-days per
    year (the chart cumulates ``demand_rig_days`` with ``demand_at_or_above``;
    ``supply_rig_days`` is already the supply at or above), a vertical line at the
    crossover year and the shortfall shaded. Titles read ``"<class> psi: no
    crossover"`` or ``"<class> psi: demand exceeds supply from <year>"``. Saves a
    figure to ``output_path`` when given and returns the matplotlib Figure (the
    caller closes it).

    Domain: ``years`` as ``demand_crossover``; ``supply_rig_days`` (for example
    from ``supply_at_or_above``, the supply at or above each class) and
    ``demand_rig_days`` (the demand of each class alone) non-empty mappings with
    the same classes among ``PRESSURE_CLASSES_PSI``, each value a series of
    finite rig-days >= 0, one per year (checked as in ``demand_at_or_above``).
    """
    if not isinstance(supply_rig_days, Mapping) or not isinstance(demand_rig_days, Mapping):
        raise TypeError("supply_rig_days and demand_rig_days must be mappings by pressure class")
    supply = {_pressure_class(k): v for k, v in supply_rig_days.items()}
    classes = {_pressure_class(k) for k in demand_rig_days}
    if not classes or set(supply) != classes:
        raise ValueError("supply_rig_days and demand_rig_days need the same, non-empty classes")
    cumulative = demand_at_or_above(demand_rig_days)
    demand = {psi: cumulative[psi] for psi in classes}
    crossings = {psi: demand_crossover(years, supply[psi], demand[psi]) for psi in sorted(demand)}
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    year = finite_values("years", years)
    fig, axes = plt.subplots(1, len(crossings), figsize=(5 * len(crossings), 4), squeeze=False)
    for ax, (psi, cross) in zip(axes[0], crossings.items()):
        s, d = _series("supply", supply[psi]), _series("demand", demand[psi])
        ax.plot(year, s, color="#1f3a5f", label="supply")
        ax.plot(year, d, color="#b2182b", linestyle="--", label="demand")
        if cross.year is None:
            ax.set_title(f"{psi:,} psi: no crossover")
        else:
            ax.axvline(cross.year, color="#444444", linestyle=":", label="crossover")
            ax.fill_between(year, s, d, where=cross.shortfall_rig_days > 0,
                            color="#b2182b", alpha=0.2, label="shortfall")
            ax.set_title(f"{psi:,} psi: demand exceeds supply from {cross.year}")
        ax.set_xlabel("year")
        ax.set_ylabel("intervention rig-days per year")
        ax.legend()
    fig.tight_layout()
    if output_path is not None:
        fig.savefig(output_path, dpi=150)
    return fig
