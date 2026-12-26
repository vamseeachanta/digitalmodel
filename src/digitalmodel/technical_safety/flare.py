"""Flare radiation at exposed locations: point-source screen against cited limits.

Incident flux at distance ``D`` [m] from the flame centre (point-source model,
heat released uniformly in all directions):

    q [kW/m2] = tau * F * Q / (4 * pi * D**2)

``Q`` is the heat release [kW] (mass rate times lower heating value), ``F``
the fraction of heat radiated and ``tau`` the atmospheric transmissivity.
``F`` and ``tau`` have no defaults: the caller cites their basis (for example
API RP 521, whose values are not bundled). Solar radiation, flame length,
tilt and the view factor of a real flame are not modelled; ``D`` is measured
from the assumed flame centre, not from the flare tip.

Each location is compared with the edition-keyed limit it names. The bundled
historical helideck value (1.9 kW/m2, NORSOK S-DP-001 Rev. 2, 1996, as supplied
in issue #3821) is superseded and tests-only. Knock-out drum sizing is not here.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from typing import Iterable

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.foam_system.sizing import Citation
from .criteria import CitedValue, EditionCriteria, validate_citation

RADIATION_LIMIT_KEYS = ("helideck_radiation_limit",)


@dataclass(frozen=True)
class FlareSource:
    """Q [kW] > 0; F and tau in (0, 1]; ``basis`` cites F and tau."""

    heat_release_kw: float
    radiant_fraction: float
    transmissivity: float
    basis: Citation

    def __post_init__(self) -> None:
        set_ = object.__setattr__
        set_(self, "heat_release_kw", validate.positive("heat_release_kw", self.heat_release_kw))
        for name in ("radiant_fraction", "transmissivity"):
            value = validate.in_range(name, getattr(self, name), 0.0, 1.0, low_inclusive=False)
            set_(self, name, value)
        if not isinstance(self.basis, Citation):
            raise TypeError("basis must be a Citation")
        validate_citation(self.basis)


@dataclass(frozen=True)
class RadiationLocation:
    """Named exposed location, distance D [m] > 0 from the flame centre."""

    name: str
    distance_m: float
    limit_key: str

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("location name must be a non-empty string")
        if not isinstance(self.limit_key, str) or self.limit_key not in RADIATION_LIMIT_KEYS:
            raise ValueError(f"limit_key must be one of {RADIATION_LIMIT_KEYS}")
        object.__setattr__(self, "limit_key", str(self.limit_key))
        object.__setattr__(self, "distance_m", validate.positive("distance_m", self.distance_m))


@dataclass(frozen=True)
class RadiationResult:
    source: FlareSource
    location: RadiationLocation
    limit: CitedValue
    flux_kw_m2: float

    @property
    def utilisation(self) -> float:
        return self.flux_kw_m2 / self.limit.value

    @property
    def within_limit(self) -> bool:
        """q <= limit (equality passes to 1e-9 relative)."""
        return within_limit(self.flux_kw_m2, self.limit.value)


def point_source_flux_kw_m2(source: FlareSource, distance_m: float) -> float:
    """q [kW/m2] = tau F Q / (4 pi D^2)."""
    if not isinstance(source, FlareSource):
        raise TypeError("source must be a FlareSource")
    distance = validate.positive("distance_m", distance_m)
    # Divide by D twice, not by D**2: D**2 underflows to 0 or overflows for
    # extreme D, while this form gives inf (fails) or a tiny flux instead.
    power = source.transmissivity * source.radiant_fraction * source.heat_release_kw
    return power / (4.0 * math.pi) / distance / distance


def screen_flare_radiation(
    source: FlareSource,
    locations: Iterable[RadiationLocation],
    criteria: EditionCriteria,
    *,
    allow_test_criteria: bool = False,
) -> tuple[RadiationResult, ...]:
    """One result per location, in input order, each with its cited limit."""
    locations = tuple(locations)
    if not locations:
        raise ValueError("at least one location is required")
    if not isinstance(source, FlareSource):
        raise TypeError("source must be a FlareSource")
    if not isinstance(criteria, EditionCriteria):
        raise TypeError("criteria must be EditionCriteria")
    results = []
    for location in locations:
        if not isinstance(location, RadiationLocation):
            raise TypeError("each location must be a RadiationLocation")
        limit = criteria.require(location.limit_key, allow_test_criteria=allow_test_criteria)
        flux = point_source_flux_kw_m2(source, location.distance_m)
        results.append(RadiationResult(source, location, limit, flux))
    return tuple(results)
