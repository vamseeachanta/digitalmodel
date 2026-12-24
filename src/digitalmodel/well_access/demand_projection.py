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

from dataclasses import dataclass
from typing import Mapping, Sequence

from digitalmodel.common.validate import finite, non_negative, positive

from .models import AgeBandRate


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
