# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Explicit multi-zone YAML inputs for preliminary cathodic protection screening.

A request is a nonempty list of named zones, each a complete ``CPDesignSpec``
with its own units and basis description; nothing is defaulted. Each zone is
calculated by the same ``calculate_design`` as the single-zone input. Totals
are arithmetic sums of current demand, lifetime charge and net anode mass, and
require every zone to declare the same design life, electrochemical capacity
and utilisation; a mismatched common basis is rejected before any calculation.

The sums are not a complete multi-zone design: no electrical continuity,
current allocation, simultaneous anode output, anode count, distribution or
installation is assessed. Usage is shown in the package README.
"""

from __future__ import annotations

import math

from pydantic import BaseModel, ConfigDict, Field, field_validator

from digitalmodel.cathodic_protection.design_spec import (
    BasisDescription,
    CPDesignSpec,
    _UniqueKeySafeLoader,
    calculate_design,
)

_COMMON_BASIS = ("design_life_years", "electrochemical_capacity_Ah_kg", "utilisation")
_TOTALS = ("current_demand_A", "required_charge_Ah", "required_anode_mass_kg")


class CPDesignZone(BaseModel):
    """One named zone with its complete explicit design basis."""

    model_config = ConfigDict(extra="forbid", strict=True)

    name: BasisDescription
    design: CPDesignSpec


class MultiZoneCPDesignSpec(BaseModel):
    """A nonempty list of uniquely named zones; no defaults."""

    model_config = ConfigDict(extra="forbid", strict=True)

    zones: list[CPDesignZone] = Field(min_length=1)

    @field_validator("zones")
    @classmethod
    def _unique_names(cls, zones: list[CPDesignZone]) -> list[CPDesignZone]:
        names = [zone.name for zone in zones]
        if len(set(names)) != len(names):
            raise ValueError("zone names must be unique")
        return zones

    @classmethod
    def from_yaml(cls, path: str) -> MultiZoneCPDesignSpec:
        """Read one safe YAML mapping (duplicate keys rejected) and validate it."""
        with open(path, encoding="utf-8") as stream:
            loader = _UniqueKeySafeLoader(stream)
            try:
                data = loader.get_single_data()
            finally:
                loader.dispose()
        return cls.model_validate(data)


def design_zones_from_yaml(path: str) -> dict:
    """Calculate every zone and the arithmetic totals from one YAML request.

    Returns:
        ``zones`` (each zone's name plus its full single-zone result, in input
        order), ``totals``, ``units`` and a ``limitation``. No file is written.

    Raises:
        OSError, yaml.YAMLError, pydantic.ValidationError: as for the
        single-zone input.
        ValueError: A mismatched common basis, or a zone or total outside
        floating-point range.
    """
    spec = MultiZoneCPDesignSpec.from_yaml(path)
    first = spec.zones[0].design
    for field in _COMMON_BASIS:
        if any(getattr(zone.design, field) != getattr(first, field) for zone in spec.zones):
            raise ValueError(f"all zones must declare the same {field} to be summed")

    zones = [{"name": zone.name, **calculate_design(zone.design)} for zone in spec.zones]
    try:
        totals = {key: math.fsum(zone[key] for zone in zones) for key in _TOTALS}
    except OverflowError as exc:
        raise ValueError("aggregated totals exceed floating-point range") from exc
    if not all(math.isfinite(value) for value in totals.values()):
        raise ValueError("aggregated totals exceed floating-point range")
    return {
        "zones": zones,
        "totals": totals,
        "units": {key: zones[0]["units"][key] for key in _TOTALS},
        "limitation": (
            "Arithmetic aggregation of per-zone preliminary screening only; "
            "not a complete multi-zone design. No electrical continuity, current "
            "allocation, simultaneous anode output, anode count, distribution, "
            "interference or installation checks are made."
        ),
    }
