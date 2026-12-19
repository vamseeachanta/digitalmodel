# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""YAML input for several named zones, each with its own explicit CP design basis.

A file holds a ``zones`` list of ``{name, design}`` records. Each ``design`` is a
complete ``CPDesignSpec`` mapping with its own units and basis description; no
zone inherits a value from another one and nothing has a default::

    zones:
      - name: submerged
        design: {area_m2: 120.0, ..., units: {area_m2: m2, ...}}

Every zone is calculated with ``design_spec.calculate_design``. Totals are plain
sums, so they are formed only where a sum has one meaning: all zones must share
the design life, the electrochemical capacity and the utilisation. A sum does not
show that the zones are electrically connected, or how anodes are distributed.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Annotated

from pydantic import BaseModel, ConfigDict, Field, StringConstraints, model_validator

from digitalmodel.cathodic_protection.design_spec import (
    CPDesignSpec,
    calculate_design,
    load_unique_yaml,
)

ZoneName = Annotated[str, StringConstraints(strip_whitespace=True, min_length=1)]
_COMMON = ("design_life_years", "electrochemical_capacity_Ah_kg", "utilisation")
_TOTALS = ("current_demand_A", "required_charge_Ah", "required_anode_mass_kg")


class CPZone(BaseModel):
    """One named zone and its complete design basis."""

    model_config = ConfigDict(extra="forbid", strict=True)

    name: ZoneName
    design: CPDesignSpec


class MultiZoneCPDesignSpec(BaseModel):
    """A nonempty list of uniquely named zones on one anode basis."""

    model_config = ConfigDict(extra="forbid", strict=True)

    zones: list[CPZone] = Field(min_length=1)

    @model_validator(mode="after")
    def _check_zones(self) -> MultiZoneCPDesignSpec:
        names = [zone.name for zone in self.zones]
        repeated = sorted({name for name in names if names.count(name) > 1})
        if repeated:
            raise ValueError(f"zone names must be unique; repeated: {', '.join(repeated)}")
        for field in _COMMON:
            if len({getattr(zone.design, field) for zone in self.zones}) > 1:
                raise ValueError(f"all zones must share {field} for a summed result")
        return self

    @classmethod
    def from_yaml(cls, path: str | Path) -> MultiZoneCPDesignSpec:
        """Read and validate one file; errors are those of ``CPDesignSpec.from_yaml``."""
        return cls.model_validate(load_unique_yaml(path))


def design_zones_from_yaml(path: str | Path) -> dict:
    """Calculate every zone of a YAML file and the totals.

    Args:
        path: UTF-8 YAML file conforming to ``MultiZoneCPDesignSpec``.

    Returns:
        A JSON-compatible mapping: ``zones`` with the full ``calculate_design``
        result of each zone in file order, ``totals`` for current demand [A],
        charge [Ah] and net anode mass [kg], their units, and the limitation.

    Raises:
        OSError: The file cannot be read.
        yaml.YAMLError: The document is malformed, unsafe or ambiguous.
        pydantic.ValidationError: A zone or the common basis is invalid.
        ValueError: A result exceeds floating-point range.
    """
    spec = MultiZoneCPDesignSpec.from_yaml(path)
    zones = [{"name": zone.name, **calculate_design(zone.design)} for zone in spec.zones]
    totals = {}
    for quantity in _TOTALS:
        try:
            totals[quantity] = math.fsum(zone[quantity] for zone in zones)
        except OverflowError as exc:
            raise ValueError(f"Total {quantity} exceeds floating-point range") from exc
    return {
        "zones": zones,
        "totals": totals,
        "units": {quantity: zones[0]["units"][quantity] for quantity in _TOTALS},
        "limitation": (
            "Preliminary screening only: sums of separate mean-demand zones. "
            "Electrical continuity between zones is not checked. The limitation "
            "stated for each zone also applies to the totals."
        ),
    }
