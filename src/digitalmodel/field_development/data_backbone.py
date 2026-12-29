# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Field development screening from monthly worldenergydata production.

Use canonical region keys in the field inventory and normalized SubseaIQ
projects. The unified rows have neither basin nor water depth. Use complete
histories for comparisons from first oil.

This example uses a client configured for observed production and a
field inventory covering the Norwegian Sea.

    from worldenergydata.production.unified import ProductionQuery

    query = ProductionQuery(regions=["ncs"])
    histories = load_production(query, inventory, projects=projects, client=client)
    matches = select_analogs(
        histories, basin="Norwegian Sea", water_depth_m=380, target_peak_bopd=150000
    )
    curve = build_type_curves(matches[:3])["Norwegian Sea", "300-800m"]
    profile = fit_profile(curve)
    rate = profile.rate_at_time(365)

Some upstream adapters default to synthetic benchmarks. For a SODIR
monthly production loader, use the adapter directly to supply observations.

    from worldenergydata.production.unified.adapters.sodir_adapter import SodirAdapter

    data = SodirAdapter(loader=loader).fetch(query)
    histories = field_histories(data, inventory, projects=projects)
"""

from __future__ import annotations

import math
from calendar import monthrange
from collections import defaultdict
from collections.abc import Callable, Iterable, Sequence
from dataclasses import asdict, dataclass
from datetime import date
from numbers import Integral, Real
from statistics import median
from typing import TYPE_CHECKING

import pandas as pd

from . import production_profile
from .benchmarks import SubseaProject, _classify_depth, _label_key
from .subsea_architecture import PlanarPoint

if TYPE_CHECKING:
    from worldenergydata.bsee.data.models.pipeline import (
        PipelineLocation,
        PipelinePermit,
    )
    from worldenergydata.bsee.data.models.platform import PlatformStructure
    from worldenergydata.production import UnifiedProductionClient
    from worldenergydata.production.unified import ProductionQuery


def _key(region: str, name: str) -> tuple[str, str]:
    if not all(isinstance(s, str) and s.strip() for s in (region, name)):
        raise ValueError("region and field name must be nonempty strings")
    return region.strip().casefold(), name.strip().casefold()


def _nonnegative(value: float) -> bool:
    return (
        isinstance(value, Real)
        and not isinstance(value, bool)
        and math.isfinite(value)
        and value >= 0
    )


def _band(depth: float | None) -> str:
    if depth is None:
        return "onshore"
    band = _classify_depth(depth) if _nonnegative(depth) else None
    if band is None:
        raise ValueError("water_depth_m must be finite and nonnegative")
    return band


@dataclass(frozen=True)
class FieldMetadata:
    """Caller-supplied basin and depth in metres. Reserve None for onshore fields."""

    region: str
    field_name: str
    basin: str
    water_depth_m: float | None

    def __post_init__(self) -> None:
        _key(self.region, self.field_name)
        if (
            not isinstance(self.basin, str)
            or not self.basin
            or self.basin.strip() != self.basin
        ):
            raise ValueError("basin must be a nonempty, trimmed label")
        _band(self.water_depth_m)


@dataclass(frozen=True)
class OilMonth:
    """Calendar-month mean oil rate, dated on the first of the month."""

    start: date
    bopd: float
    source: str

    def __post_init__(self) -> None:
        if not isinstance(self.start, date) or self.start.day != 1:
            raise ValueError("OilMonth start must be the first day of the month")
        if not pd.isna(self.bopd):
            if not _nonnegative(self.bopd):
                raise ValueError("bopd must be finite and nonnegative")
            object.__setattr__(self, "bopd", float(self.bopd))


def _calendar_month(month: OilMonth) -> tuple[int, int]:
    return month.start.year, month.start.month


@dataclass(frozen=True)
class FieldHistory:
    field: FieldMetadata
    months: tuple[OilMonth, ...]
    concept_type: str | None

    def __post_init__(self) -> None:
        """Keep observed months in calendar order.

        ``months`` holds :class:`OilMonth` records. A ``datetime`` start is a
        ``date`` but does not compare with one, so order and duplicates use
        the calendar month ``(year, month)``.
        """
        if not isinstance(self.field, FieldMetadata):
            raise ValueError("field must be FieldMetadata")
        months = tuple(self.months)  # read an iterator only once
        if not all(isinstance(m, OilMonth) for m in months):
            raise ValueError("months must be OilMonth records")
        if self.concept_type is not None and not isinstance(self.concept_type, str):
            raise ValueError("concept_type must be text or None")
        observed = tuple(sorted((m for m in months if not pd.isna(m.bopd)),
                                key=_calendar_month))
        if len({_calendar_month(m) for m in observed}) != len(observed):
            raise ValueError("duplicate field-month")
        object.__setattr__(self, "months", observed)

    @property
    def peak_bopd(self) -> float | None:
        """An observed zero is distinct from a field with no measurements."""
        return max((m.bopd for m in self.months), default=None)


def load_production(
    query: ProductionQuery,
    fields: Iterable[FieldMetadata],
    *,
    projects: Iterable[SubseaProject] = (),
    client: UnifiedProductionClient | None = None,
) -> tuple[FieldHistory, ...]:
    """Run one unified query. Only the default client needs worldenergydata."""
    if client is None:
        from worldenergydata.production import UnifiedProductionClient

        client = UnifiedProductionClient()
    return field_histories(client.query(query).data, fields, projects=projects)


def field_histories(
    data: pd.DataFrame,
    fields: Iterable[FieldMetadata],
    *,
    projects: Iterable[SubseaProject] = (),
) -> tuple[FieldHistory, ...]:
    """Join monthly volumes and normalized SubseaIQ concepts to the inventory.

    Match on region AND name, ignoring case and surrounding whitespace.
    Unscoped projects cannot resolve names across regions. Ignore rows outside
    the inventory and missing oil measurements. Reject ambiguous duplicates
    because each unified row represents a whole field-month.
    """
    inventory = {}
    for field in fields:
        key = _key(field.region, field.field_name)
        if key in inventory:
            raise ValueError(f"duplicate field {key}")
        inventory[key] = field

    concepts: dict[tuple[str, str], str] = {}
    for project in projects:
        concept = project.concept_type
        # A label that is not text (NaN from a blank cell, a number, a bool)
        # or is blank ignoring separators counts as missing, as in
        # benchmarks.concept_benchmark_bands.
        if not isinstance(concept, str) or not _label_key(concept):
            continue
        if not project.region:
            continue
        key = _key(project.region, project.name)
        if key not in inventory:
            continue
        if key in concepts and concepts[key] != concept:
            raise ValueError(f"conflicting SubseaIQ concepts for {key}")
        concepts[key] = concept

    months: dict[tuple[str, str], dict[date, OilMonth]] = {k: {} for k in inventory}
    columns = ["region", "field_name", "year", "month", "oil_bbl", "source"]
    for region, name, year, month, oil, source in data[columns].itertuples(
        index=False, name=None
    ):
        key = _key(region, name)
        if key not in inventory or pd.isna(oil):
            continue
        if not isinstance(source, str) or not source.strip():
            raise ValueError(f"missing production source for {key}")
        if any(tag in source.casefold() for tag in ("mock", "synthetic", "fixture")):
            raise ValueError(
                f"{source} is synthetic. Supply observed production for {key}"
            )
        if not _nonnegative(oil):
            raise ValueError(f"invalid oil_bbl for {key}")
        if any(isinstance(v, bool) or not isinstance(v, Integral) for v in (year, month)):
            raise ValueError("year and month must be integers")
        start = date(year, month, 1)
        if start in months[key]:
            raise ValueError(f"duplicate field-month for {key} at {start}")
        rate = float(oil) / monthrange(year, month)[1]
        months[key][start] = OilMonth(start, rate, source)

    return tuple(
        FieldHistory(
            field,
            tuple(months[key].values()),
            concepts.get(key),
        )
        for key, field in inventory.items()
    )


def _require_positive(value: float) -> None:
    if not _nonnegative(value) or value == 0:
        raise ValueError("peak oil rate must be finite and positive")


def _unique_histories(histories: Iterable[FieldHistory]) -> Iterable[FieldHistory]:
    seen = set()
    for history in histories:
        key = _key(history.field.region, history.field.field_name)
        if key in seen:
            raise ValueError(f"duplicate field history for {key}")
        seen.add(key)
        yield history


def select_analogs(
    histories: Iterable[FieldHistory],
    *,
    basin: str,
    water_depth_m: float | None,
    target_peak_bopd: float,
) -> list[FieldHistory]:
    """Rank producing fields in the same basin and depth band by peak-rate error."""
    _require_positive(target_peak_bopd)
    target_peak_bopd = float(target_peak_bopd)
    band = _band(water_depth_m)
    candidates = []
    for history in _unique_histories(histories):
        field = history.field
        if field.basin != basin or _band(field.water_depth_m) != band:
            continue
        peak = history.peak_bopd
        if peak:
            error = abs(peak - target_peak_bopd)
            candidates.append((error, _key(field.region, field.field_name), history))
    candidates.sort(key=lambda candidate: candidate[:2])
    return [history for _, _, history in candidates]


@dataclass(frozen=True)
class TypeCurvePoint:
    age_months: int
    median_bopd: float
    field_count: int


def build_type_curves(
    histories: Iterable[FieldHistory],
) -> dict[tuple[str, str], tuple[TypeCurvePoint, ...]]:
    """Median field rate by calendar month since first observed positive oil.

    Missing months contribute no sample and leave the age axis intact.
    Measured shut-ins after first oil contribute zero.
    """
    groups: dict[tuple[str, str], dict[int, list[float]]] = defaultdict(
        lambda: defaultdict(list)
    )
    for history in _unique_histories(histories):
        field = history.field
        group = field.basin, _band(field.water_depth_m)
        first = None
        for m in history.months:
            calendar_month = m.start.year * 12 + m.start.month
            if first is None:
                if not m.bopd:
                    continue
                first = calendar_month
            groups[group][calendar_month - first].append(m.bopd)
    return {
        key: tuple(
            TypeCurvePoint(age, median(rates), len(rates))
            for age, rates in sorted(samples.items())
        )
        for key, samples in groups.items()
    }


@dataclass(frozen=True)
class FittedProfile:
    """Parameters in the units of the scalar production profile generator."""

    ramp_duration_days: float
    plateau_duration_days: float
    plateau_rate_bbl_per_day: float
    decline_rate_per_day: float

    def rate_at_time(self, time_days: float) -> float:
        return production_profile.rate_at_time(time_days, **asdict(self))

    def cumulative_production(self, time_days: float) -> float:
        return production_profile.cumulative_production(time_days, **asdict(self))


def fit_profile(curve: Sequence[TypeCurvePoint]) -> FittedProfile:
    """Fit the positive post-peak tail with a peak-anchored exponential.

    Treat monthly means as samples at month starts, spaced 365.25/12 days
    on the shared field-age axis. Approximate ramp by time to first peak.
    Consecutive equal peaks form the plateau. Fit log(Q/q) = D*t by least
    squares through the origin, excluding shut-ins from the log fit.
    """
    if not curve:
        raise ValueError("cannot fit an empty curve")
    previous_age = -1
    for point in curve:
        if not _nonnegative(point.age_months) or point.age_months <= previous_age:
            raise ValueError("curve ages must be nonnegative and strictly increasing")
        if not _nonnegative(point.median_bopd):
            raise ValueError("curve rates must be finite and nonnegative")
        previous_age = point.age_months
    curve = [TypeCurvePoint(float(p.age_months), float(p.median_bopd), p.field_count)
             for p in curve]
    days = 365.25 / 12
    peak = max(curve, key=lambda p: p.median_bopd)
    _require_positive(peak.median_bopd)
    end = peak.age_months
    numerator = denominator = 0.0
    for point in curve:
        if point.age_months <= end or point.median_bopd == 0:
            continue
        if point.age_months == end + 1 and point.median_bopd == peak.median_bopd:
            end += 1
            continue
        t = (point.age_months - end) * days
        numerator += t * (math.log(peak.median_bopd) - math.log(point.median_bopd))
        denominator += t * t
    if not denominator:
        raise ValueError("decline requires positive production after the plateau")
    return FittedProfile(
        peak.age_months * days,
        (end - peak.age_months) * days,
        peak.median_bopd,
        numerator / denominator,
    )


@dataclass(frozen=True)
class BasinSuccess:
    successful: int
    observed: int
    missing: int

    @property
    def rate(self) -> float | None:
        return self.successful / self.observed if self.observed else None


def basin_success_rates(
    histories: Iterable[FieldHistory], *, minimum_peak_bopd: float
) -> dict[str, BasinSuccess]:
    """Fraction of observed fields reaching the caller's peak oil target.

    This measures production performance in the supplied window. Missing
    fields stay outside the denominator. No economic outcome is inferred.
    """
    _require_positive(minimum_peak_bopd)
    peaks: dict[str, list[float | None]] = defaultdict(list)
    for history in _unique_histories(histories):
        peaks[history.field.basin].append(history.peak_bopd)
    result = {}
    for basin, values in peaks.items():
        observed = [v for v in values if v is not None]
        result[basin] = BasinSuccess(
            sum(v >= minimum_peak_bopd for v in observed),
            len(observed),
            len(values) - len(observed),
        )
    return result


def bsee_tie_in_points(
    platforms: Iterable[PlatformStructure],
    permits: Iterable[PipelinePermit],
    locations: Iterable[PipelineLocation],
    *,
    project_m: Callable[[float, float], tuple[float, float]],
) -> tuple[PlanarPoint, ...]:
    """Build possible host endpoints for subsea_architecture.optimize_manifold.

    Pass field-scoped BSEE models and a projection from (longitude, latitude)
    to the wells' planar (x, y) metres. Include located active platforms and
    numbered survey points on active permitted segments. A survey location
    alone cannot establish feasibility or permission for a connection.
    """
    points = {}

    def add(identifier: str, lon: float | None, lat: float | None) -> None:
        if lon is None or lat is None:
            return
        if not (-180 <= lon <= 180 and -90 <= lat <= 90):
            raise ValueError(f"invalid geographic coordinates for {identifier}")
        if identifier in points:
            raise ValueError(f"duplicate BSEE point {identifier}")
        points[identifier] = PlanarPoint(identifier, project_m(lon, lat), "m")

    for platform in platforms:
        if platform.is_active is True:
            add(
                f"platform:{platform.structure_key}",
                platform.longitude,
                platform.latitude,
            )

    active = {p.segment_num for p in permits if p.segment_num and p.is_active is True}
    for location in locations:
        if location.segment_num in active and location.point_num is not None:
            add(
                f"pipeline:{location.segment_num}:{location.point_num}",
                location.longitude,
                location.latitude,
            )
    return tuple(points[k] for k in sorted(points))
