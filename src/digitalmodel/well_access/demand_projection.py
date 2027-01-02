# ABOUTME: Forward intervention demand by calendar year (rig-days/yr), from a well
# ABOUTME: inventory by first-production year, an age-banded rate and a new-well pipeline.
"""
digitalmodel.well_access.demand_projection
==========================================

Scenario projection of intervention rig-days per calendar year (#891).

For each year ``Y`` in ``[start_year, end_year]`` every cohort of wells that
first produced in year ``F <= Y`` has age ``a = Y - F`` (whole years). Its
expected interventions that year are ``n_F * rate(a)``, where ``rate(a)`` is
the rate of the age band ``[age_min_yr, age_max_yr)`` that holds ``a`` and
zero when no band holds it (a band curve that ends at, say, 30 yr therefore
also models retirement). New wells are added at ``new_wells_per_year`` from
``start_year`` on, entering at age 0. Rig-days are interventions times
``duration_days``.

This is a forward-looking SCENARIO, not a measured trend: the rates and
durations are assumptions supplied by the caller (see
``wed_intervention_snapshot.yml`` for the cited planning values). Recent-year
BSEE WAR counts are a reporting-lag undercount and must not be read as falling
demand.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Mapping, Sequence

import yaml

from digitalmodel.common.validate import finite, in_range, non_negative, positive

from .models import AgeBandRate

_SCENARIO = (
    Path(__file__).resolve().parents[1]
    / "base_configs/modules/well_access/intervention_demand_scenario.yml"
)


@dataclass(frozen=True)
class YearDemand:
    """Projected intervention demand for one calendar year."""

    year: int
    wells_in_service: float
    interventions: float
    rig_days: float
    basis: str = "scenario"


def _year(name: str, value: object) -> int:
    number = finite(name, value)
    if not number.is_integer():
        raise ValueError(f"{name} must be a whole year, got {value!r}")
    return int(number)


def _checked_curve(age_curve: Sequence[AgeBandRate]) -> list[tuple[float, float, float]]:
    bands = []
    for i, band in enumerate(age_curve):
        lo = non_negative(f"age_curve[{i}].age_min_yr", band.age_min_yr)
        hi = finite(f"age_curve[{i}].age_max_yr", band.age_max_yr)
        rate = non_negative(f"age_curve[{i}].rate_per_well_year", band.rate_per_well_year)
        if hi <= lo:
            raise ValueError(f"age_curve[{i}] needs age_max_yr > age_min_yr, got {band!r}")
        bands.append((lo, hi, rate))
    if not bands:
        raise ValueError("age_curve must hold at least one age band")
    bands.sort()
    for (_, hi, _), (lo, _, _) in zip(bands, bands[1:]):
        if lo < hi:
            raise ValueError("age_curve bands must not overlap")
    return bands


def project_rig_days(
    cohorts: Mapping[object, object],
    age_curve: Sequence[AgeBandRate],
    duration_days: object,
    start_year: object,
    end_year: object,
    new_wells_per_year: object = 0.0,
) -> list[YearDemand]:
    """Project intervention events and rig-days per year, ``start_year..end_year``.

    Parameters
    ----------
    cohorts : mapping of first-production year -> well count
        Years are whole numbers; counts are finite and >= 0.
    age_curve : sequence of AgeBandRate
        Non-overlapping bands with finite ``0 <= age_min_yr < age_max_yr`` and a
        finite rate >= 0 (interventions per well-year).
    duration_days : float
        Rig-days per intervention; finite and > 0.
    start_year, end_year : int
        Whole years with ``start_year <= end_year``.
    new_wells_per_year : float
        Wells first producing in each projected year; finite and >= 0.

    Booleans, NaN, None, complex, time values, masked values and text are
    refused for every input (``digitalmodel.common.validate``).
    """
    bands = _checked_curve(age_curve)
    duration = positive("duration_days", duration_days)
    new_wells = non_negative("new_wells_per_year", new_wells_per_year)
    first = _year("start_year", start_year)
    last = _year("end_year", end_year)
    if last < first:
        raise ValueError(f"end_year {last} is before start_year {first}")
    inventory: dict[int, float] = {}
    for key, count in cohorts.items():
        year = _year("cohort year", key)
        inventory[year] = inventory.get(year, 0.0) + non_negative(
            f"cohort {year} well count", count
        )

    def rate(age: int) -> float:
        return next((r for lo, hi, r in bands if lo <= age < hi), 0.0)

    rows = []
    for year in range(first, last + 1):
        if new_wells:
            inventory[year] = inventory.get(year, 0.0) + new_wells
        live = [(year - f, n) for f, n in inventory.items() if f <= year]
        events = sum(n * rate(age) for age, n in live)
        rows.append(
            YearDemand(
                year=year,
                wells_in_service=sum(n for _, n in live),
                interventions=events,
                rig_days=events * duration,
            )
        )
    return rows


def load_demand_scenario(path: str | Path | None = None) -> dict[str, Any]:
    """Read the scenario YAML (default: the shipped ``intervention_demand_scenario.yml``)."""
    with open(path if path is not None else _SCENARIO, encoding="utf-8") as fh:
        return yaml.safe_load(fh)


def _need(table: Mapping[str, Any], key: str, where: str) -> Any:
    if not isinstance(table, Mapping) or key not in table:
        raise ValueError(f"{where} is missing {key!r}")
    return table[key]


def scenario_rig_days(
    scenario: Mapping[str, Any] | None = None,
    case: str = "central",
    min_water_depth_ft: object = None,
) -> list[YearDemand]:
    """Run one case of a demand scenario through :func:`project_rig_days`.

    ``scenario`` holds ``inventory`` (rows of whole-year ``first_year <=
    last_year`` and ``wells`` finite >= 0, spread evenly over those years),
    ``start_year``, ``end_year`` and ``cases``; each case holds ``age_curve``,
    ``duration_days`` and ``new_wells_per_year`` with the domains of
    :func:`project_rig_days`. ``None`` loads the shipped YAML. ``case`` must be
    a text key of ``cases``. Missing sections or columns raise ValueError.

    ``min_water_depth_ft`` ``None`` or 0 runs the all-depth ``inventory``. Any
    other value must be finite > 0 and equal (rel 1e-9) a key of
    ``depth_bands``; that band's ``inventory`` and its ``new_wells_per_year``
    for ``case`` then replace the all-depth ones, while the case keeps its
    ``age_curve`` and ``duration_days``. Booleans, NaN, complex, time values,
    masked values and text are refused.
    """
    s = load_demand_scenario() if scenario is None else scenario
    cases = _need(s, "cases", "scenario")
    if not isinstance(case, str) or isinstance(case, bool) or case not in cases:
        raise ValueError(f"case must be one of {sorted(cases)}, got {case!r}")
    spec = cases[case]
    inventory = _need(s, "inventory", "scenario")
    new_wells = _need(spec, "new_wells_per_year", f"case {case!r}")
    prefix = ""
    floor = 0.0 if min_water_depth_ft is None else non_negative(
        "min_water_depth_ft", min_water_depth_ft
    )
    if floor > 0:
        bands = _need(s, "depth_bands", "scenario")
        key = next(
            (k for k in bands if math.isclose(finite("depth_bands key", k), floor, rel_tol=1e-9)),
            None,
        )
        if key is None:
            raise ValueError(f"min_water_depth_ft must be one of {sorted(bands)}, got {floor!r}")
        prefix = f"depth_bands[{key}]."
        inventory = _need(bands[key], "inventory", prefix[:-1])
        new_wells = _need(
            _need(bands[key], "new_wells_per_year", prefix[:-1]), case, f"{prefix}new_wells_per_year"
        )
    cohorts: dict[int, float] = {}
    for i, row in enumerate(inventory):
        where = f"{prefix}inventory[{i}]"
        lo = _year(f"{where}.first_year", _need(row, "first_year", where))
        hi = _year(f"{where}.last_year", _need(row, "last_year", where))
        wells = non_negative(f"{where}.wells", _need(row, "wells", where))
        if hi < lo:
            raise ValueError(f"{where} needs last_year >= first_year")
        for year in range(lo, hi + 1):
            cohorts[year] = cohorts.get(year, 0.0) + wells / (hi - lo + 1)
    curve = [
        AgeBandRate(
            _need(b, "age_min_yr", "age band"),
            _need(b, "age_max_yr", "age band"),
            _need(b, "rate_per_well_year", "age band"),
        )
        for b in _need(spec, "age_curve", f"case {case!r}")
    ]
    return project_rig_days(
        cohorts,
        curve,
        _need(spec, "duration_days", f"case {case!r}"),
        _need(s, "start_year", "scenario"),
        _need(s, "end_year", "scenario"),
        new_wells,
    )


def demand_by_pressure_class(
    rows: Sequence[YearDemand], class_shares: Mapping[object, object]
) -> dict[str, Any]:
    """Split a rig-days curve by HP-MODU pressure class for the #892 crossover.

    Returns ``{"years": [...], "demand_rig_days": {psi: [...]}}``, the keys
    ``digitalmodel.field_development.hp_modu_supply.run_scenario`` reads. Each
    class gets ``rig_days * share`` every year: the demand of that class alone.
    ``run_scenario`` cumulates it over the classes at or above each class
    (``demand_at_or_above``) before comparing it with the supply at or above.

    The well inventory carries no HPHT or pressure tag (HPHT is not in OGOR),
    so the shares are a caller's [assumption], not data.

    Domain: ``rows`` a list or tuple of at least two :class:`YearDemand`, years
    strictly increasing, ``rig_days`` finite >= 0. ``class_shares`` a non-empty
    mapping of class (psi, one of ``PRESSURE_CLASSES_PSI``)
    to a share in [0, 1]; shares sum to 1 (within 1e-9). Booleans, NaN, None,
    complex, time values, masked values and text are refused.
    """
    from digitalmodel.field_development.hp_modu_supply import PRESSURE_CLASSES_PSI

    if not isinstance(rows, (list, tuple)) or len(rows) < 2:
        raise ValueError("rows must be a list of at least two YearDemand")
    years, rig_days = [], []
    for i, row in enumerate(rows):
        if not isinstance(row, YearDemand):
            raise TypeError(f"rows[{i}] must be a YearDemand, got {type(row).__name__}")
        years.append(_year(f"rows[{i}].year", row.year))
        rig_days.append(non_negative(f"rows[{i}].rig_days", row.rig_days))
    if any(b <= a for a, b in zip(years, years[1:])):
        raise ValueError("rows must have strictly increasing years")
    if not isinstance(class_shares, Mapping) or not class_shares:
        raise ValueError("class_shares must be a non-empty mapping of class psi to share")
    shares: dict[int, float] = {}
    for key, share in class_shares.items():
        psi = finite("pressure class", key)
        if psi not in PRESSURE_CLASSES_PSI:
            raise ValueError(f"pressure class must be one of {PRESSURE_CLASSES_PSI} psi, got {key!r}")
        shares[int(psi)] = in_range(f"share for {int(psi)} psi", share, 0.0, 1.0)
    if abs(sum(shares.values()) - 1.0) > 1e-9:
        raise ValueError(f"class shares must sum to 1, got {sum(shares.values())!r}")
    return {
        "years": years,
        "demand_rig_days": {
            psi: [days * share for days in rig_days] for psi, share in sorted(shares.items())
        },
    }
