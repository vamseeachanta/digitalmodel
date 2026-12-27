# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Source-bearing tree registry without built-in equipment data.

API 17D and API 6A identify the equipment scope; verified editions and clause
locators are not available here. This registry is not a qualification check.
No licensed rating or temperature table is reproduced. Ratings, dimensions,
masses and valve counts are supplied from a public equipment source by callers.
There are deliberately no seeded catalogue entries pending public source data.
OneSubsea, Subsea trees (undated), provides product-family capability, but
not a complete model-specific envelope, mass and valve-count record:
https://www.onesubsea.slb.com/products-and-services/subsea-field-development/subsea-production-systems/subsea-trees
All geometry uses metres, mass uses kilograms, pressure uses pascals and
operating temperature uses degrees Celsius. Wet mass is an apparent mass.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from urllib.parse import urlsplit

import numpy as np

from digitalmodel.common.validate import finite, positive


def _text(name: str, value: object) -> str:
    if not isinstance(value, str):
        raise TypeError(f"{name} must be text, got {value!r}")
    return value


def _meets(value: float, limit: float) -> bool:
    """Count a value within a relative 1e-9 of the limit as meeting it."""
    return value >= limit or math.isclose(value, limit, rel_tol=1e-9)


@dataclass(frozen=True)
class TreeEntry:
    """Describe sourced equipment; the source is not independently verified."""

    key: str
    configuration: str
    orientation: str
    production_bore_m: float
    annulus_bore_m: float | None
    rwp_pa: float
    temperature_range_c: tuple[float, float]
    envelope_m: tuple[float, float, float]
    dry_mass_kg: float
    wet_mass_kg: float
    valve_count: int
    source: str

    def __post_init__(self) -> None:
        """Reject incomplete dimensions, invalid topology and missing sources.

        Domain: text key (not blank), configuration, orientation and source;
        positive finite real bores, rating, envelope and dry mass; finite real
        wet mass and temperature limits (lower <= upper); an integer valve
        count of at least one. NumPy real scalars are stored as Python numbers.
        Booleans, None, complex, masked, dates, times (np.timedelta64 too)
        and text numbers are refused.
        """
        if not _text("key", self.key).strip():
            raise ValueError("key must not be blank")
        if _text("configuration", self.configuration) not in ("single-bore", "dual-bore"):
            raise ValueError("unsupported configuration")
        if _text("orientation", self.orientation) not in ("horizontal", "vertical"):
            raise ValueError("unsupported orientation")
        if (self.annulus_bore_m is None) != (self.configuration == "single-bore"):
            raise ValueError("configuration and annulus bore disagree")
        envelope, temperatures = tuple(self.envelope_m), tuple(self.temperature_range_c)
        if len(envelope) != 3 or len(temperatures) != 2:
            raise ValueError("three envelope and two temperature values required")
        values = {
            "production_bore_m": positive("production_bore_m", self.production_bore_m),
            "annulus_bore_m": None if self.annulus_bore_m is None
            else positive("annulus_bore_m", self.annulus_bore_m),
            "rwp_pa": positive("rwp_pa", self.rwp_pa),
            "envelope_m": tuple(positive(f"envelope_m[{i}]", v) for i, v in enumerate(envelope)),
            "dry_mass_kg": positive("dry_mass_kg", self.dry_mass_kg),
            "wet_mass_kg": finite("wet_mass_kg", self.wet_mass_kg),
            "temperature_range_c": tuple(finite(f"temperature_range_c[{i}]", v)
                                         for i, v in enumerate(temperatures)),
        }
        if values["temperature_range_c"][0] < -273.15:
            raise ValueError("temperature_range_c extends below absolute zero")
        if values["temperature_range_c"][0] > values["temperature_range_c"][1]:
            raise ValueError("temperature limits are reversed")
        count = self.valve_count
        if isinstance(count, (bool, np.bool_, np.timedelta64)) or not isinstance(
            count, (int, np.integer)):
            raise TypeError(f"valve_count must be an integer, got {count!r}")
        if count < 1:
            raise ValueError("valve_count must be at least one")
        values["valve_count"] = int(count)
        locator = urlsplit(_text("source", self.source))
        if locator.scheme != "https" or not locator.hostname or locator.username:
            raise ValueError("a public HTTPS source is required")
        for name, value in values.items():
            object.__setattr__(self, name, value)


@dataclass(frozen=True)
class TreeCatalog:
    """Store immutable caller-sourced entries; duplicate keys are rejected."""

    entries: tuple[TreeEntry, ...] = ()

    def __post_init__(self) -> None:
        """Freeze the input collection and reject duplicate keys."""
        object.__setattr__(self, "entries", tuple(self.entries))
        if not all(isinstance(entry, TreeEntry) for entry in self.entries):
            raise TypeError("entries must be TreeEntry records")
        if len({entry.key for entry in self.entries}) != len(self.entries):
            raise ValueError("duplicate tree key")

    def get(self, key: str) -> TreeEntry:
        """Return an entry by its stable key, raising KeyError if absent."""
        for entry in self.entries:
            if entry.key == key:
                return entry
        raise KeyError(key)

    def select(self, orientation: str, bore_m: float, pressure_pa: float) -> tuple[TreeEntry, ...]:
        """Select by orientation and minimum production bore and pressure.

        Domain: orientation text; positive finite real bore (m) and pressure
        (Pa). An entry within a relative 1e-9 of a limit counts as meeting it.
        """
        bore = positive("bore_m", bore_m)
        pressure = positive("pressure_pa", pressure_pa)
        if _text("orientation", orientation) not in ("horizontal", "vertical"):
            raise ValueError("unsupported orientation")
        return tuple(entry for entry in self.entries
                     if entry.orientation == orientation
                     and _meets(entry.production_bore_m, bore)
                     and _meets(entry.rwp_pa, pressure))
