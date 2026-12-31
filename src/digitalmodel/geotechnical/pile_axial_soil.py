# ABOUTME: Pile axial clay profiles resolved from the geotechnical database rows (#7316).
# ABOUTME: Gives pile_axial_cases soil profiles with row provenance; refuses profiles with gaps.
"""Pile axial clay profiles from the geotechnical database.

Profiles in ``data/pile_axial_soil/data.json`` name rows of the geotechnical
database (``data/geotechnical/geotech_database.yaml``). Each value is resolved
from its row with source, locator, depth range and confidence grade, through
the resolver of :mod:`digitalmodel.geotechnical.pipe_soil_inputs`.

:func:`pile_axial_soil_profile` turns a profile into a uniform clay soil
profile for :func:`digitalmodel.geotechnical.pile_axial_cases.expand_cases`:
Su = su_mudline + gradient * z. The API alpha method of
:func:`digitalmodel.geotechnical.piles.skin_friction_clay` then applies
(API RP 2GEO (2011) Sec. 8.1.3, locator assumed, not read).
The submerged unit weight is given by the caller with its source where no row
holds it: the module holds no unit weight of its own. A profile without an su
law over depth is refused with the gap named.
"""

from __future__ import annotations

import json
import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Mapping

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from .database import Database, load_database
from .pipe_soil_inputs import NOT_ESTABLISHED, PipeSoilInputError, TracedValue, _resolve

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "pile_axial_soil"

# Database parameter key -> pile_axial_cases profile key (Pa -> kPa).
_SU_LAW = {"su_mudline_pa": "su_mudline_kpa", "su_gradient_pa_per_m": "su_gradient_kpa_per_m"}


class PileAxialSoilError(ValueError):
    """Invalid pile axial soil dataset, profile or caller input."""


@dataclass(frozen=True)
class PileAxialSoilProfile:
    id: str
    description: str
    values: Mapping[str, TracedValue]
    gaps: Mapping[str, str] = field(default_factory=dict)


def load_pile_axial_soils(
    directory: str | Path = DATA_DIR, database: Database | None = None
) -> dict[str, PileAxialSoilProfile]:
    """Validate the pile axial soil dataset and resolve every value from its row."""
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise PileAxialSoilError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise PileAxialSoilError("cannot read the pile axial soil dataset files") from None
    db = database or load_database()
    known = (sources or {}).get("sources", {})
    profiles: dict[str, PileAxialSoilProfile] = {}
    for entry in data["soils"]:
        if entry["id"] in profiles:
            raise PileAxialSoilError(f"duplicate soil id {entry['id']}")
        try:
            values = {k: _resolve(db, k, r) for k, r in entry["parameters"].items()}
        except PipeSoilInputError as exc:
            raise PileAxialSoilError(f"{entry['id']}: {exc}") from None
        for key, value in values.items():
            if value.source_id not in known:
                raise PileAxialSoilError(
                    f"{entry['id']}.{key}: source {value.source_id} not in sources.yml")
            if known[value.source_id].get("locators", {}).get(value.row_id) != value.locator:
                raise PileAxialSoilError(
                    f"{entry['id']}.{key}: sources.yml locator for {value.row_id} "
                    f"does not match the database ({value.locator})")
        gaps = dict(entry["not_established"])
        gaps.update({k: v.reason for k, v in values.items() if v.value is None})
        profiles[entry["id"]] = PileAxialSoilProfile(
            entry["id"], entry["description"], values, gaps)
    return profiles


def pile_axial_soil_profile(
    soil_id: str,
    *,
    submerged_unit_weight_kn_m3: float,
    submerged_unit_weight_source: str,
    soils: Mapping[str, PileAxialSoilProfile] | None = None,
) -> dict[str, Any]:
    """Uniform clay profile for :func:`pile_axial_cases.expand_cases`.

    Args:
        soil_id: Profile id in ``data/pile_axial_soil/data.json``.
        submerged_unit_weight_kn_m3: Submerged unit weight of the clay (kN/m3),
            given by the caller.
        submerged_unit_weight_source: Where that unit weight comes from.
        soils: Profiles from :func:`load_pile_axial_soils` (loaded if omitted).

    Returns:
        A ``type: clay`` profile with ``su_mudline_kpa``,
        ``su_gradient_kpa_per_m`` and ``submerged_unit_weight_kn_m3``, plus
        ``provenance`` per value and the profile's ``gaps``.

    Raises:
        PileAxialSoilError: unknown profile, no su law over depth (gap named),
            an invalid unit weight or a missing unit weight source.
    """
    gamma = submerged_unit_weight_kn_m3
    if (isinstance(gamma, bool) or not isinstance(gamma, (int, float))
            or not math.isfinite(gamma) or gamma <= 0):
        raise PileAxialSoilError("submerged_unit_weight_kn_m3 must be a finite positive number")
    source = submerged_unit_weight_source
    if not isinstance(source, str) or not source.strip():
        raise PileAxialSoilError("submerged_unit_weight_source must name where the value comes from")
    soils = soils if soils is not None else load_pile_axial_soils()
    if soil_id not in soils:
        raise PileAxialSoilError(f"unknown soil profile {soil_id!r}")
    profile = soils[soil_id]
    missing = [k for k in _SU_LAW if k not in profile.values or profile.values[k].value is None]
    if missing:
        reasons = "; ".join(f"{k}: {profile.gaps.get(k, NOT_ESTABLISHED)}" for k in missing)
        raise PileAxialSoilError(f"{soil_id} is not evaluable, {NOT_ESTABLISHED}: {reasons}")
    for key in _SU_LAW:
        value = profile.values[key].value
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value < 0):
            raise PileAxialSoilError(f"{key} must be finite and nonnegative")
    su0, grad = (profile.values[k] for k in _SU_LAW)
    return {
        "name": soil_id,
        "status": "database",
        "basis": (f"geotechnical database rows {su0.row_id} ({su0.source_id} {su0.locator}) "
                  f"and {grad.row_id} ({grad.source_id} {grad.locator}); "
                  f"submerged unit weight: {source.strip()}"),
        "type": "clay",
        "submerged_unit_weight_kn_m3": float(gamma),
        "su_mudline_kpa": su0.value / 1000.0,
        "su_gradient_kpa_per_m": grad.value / 1000.0,
        "provenance": {
            "su_mudline_kpa": su0.as_dict(),
            "su_gradient_kpa_per_m": grad.as_dict(),
            "submerged_unit_weight_kn_m3": {"value": float(gamma), "unit": "kN/m**3",
                                            "source": source.strip()},
        },
        "gaps": dict(profile.gaps),
    }
