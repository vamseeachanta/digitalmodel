# ABOUTME: Mudmat soil profiles resolved from the geotechnical database rows (#7319).
# ABOUTME: Gives mudmat_vhm soil dicts with row provenance; refuses profiles with missing values.
"""Mudmat soil profiles from the geotechnical database.

Profiles in ``data/mudmat_soil/data.json`` name rows of the geotechnical
database (``data/geotechnical/geotech_database.yaml``). Each value is
resolved from its row with source, locator, depth range and confidence grade
(through the same resolver as :mod:`digitalmodel.geotechnical.pipe_soil_inputs`).
A value the database cannot convert (qualified, ranged or compound text) is
``not established`` and keeps its printed text.

:func:`mudmat_soil` turns a profile into the soil dict read by
:mod:`digitalmodel.geotechnical.mudmat_vhm` (``expand_cases``,
``evaluate_case``, ``vh_envelope``). The submerged unit weight is the total
unit weight of the row less the water unit weight, which the caller gives
with its source: the module holds no seawater value. A profile without a
value the calculator needs is refused with the gap named.

A profile given as su at the mudline with a gradient (the Gulf of Mexico
profile) gives ``su_mudline_kpa`` and ``su_gradient_kpa_per_m``, which
``mudmat_vhm`` evaluates with the linear-su form of
:mod:`digitalmodel.geotechnical.mudmat_linear_su`. That form has no
overburden term (skirted base), so such a profile needs no unit weight and
the water unit weight is not used.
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

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "mudmat_soil"

# Values each condition needs from the profile, and the mudmat_vhm key each feeds.
_NEEDED = {
    "undrained": ("total_unit_weight_n_per_m3", "su_pa"),
    "drained": ("total_unit_weight_n_per_m3", "friction_angle_deg"),
}
# A profile with an su gradient row is evaluated with the linear-su form.
_LINEAR_SU = ("su_mudline_pa", "su_gradient_pa_per_m")


class MudmatSoilError(ValueError):
    """Invalid mudmat soil dataset, profile or water unit weight."""


@dataclass(frozen=True)
class MudmatSoilProfile:
    id: str
    condition: str
    description: str
    values: Mapping[str, TracedValue]
    gaps: Mapping[str, str] = field(default_factory=dict)


def load_mudmat_soils(
    directory: str | Path = DATA_DIR, database: Database | None = None
) -> dict[str, MudmatSoilProfile]:
    """Validate the mudmat soil dataset and resolve every value from its row."""
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise MudmatSoilError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise MudmatSoilError("cannot read the mudmat soil dataset files") from None
    db = database or load_database()
    known = sources.get("sources") if isinstance(sources, Mapping) else None
    if not isinstance(known, Mapping):
        raise MudmatSoilError("sources.yml needs a sources mapping")
    profiles: dict[str, MudmatSoilProfile] = {}
    for entry in data["soils"]:
        if entry["id"] in profiles:
            raise MudmatSoilError(f"duplicate soil id {entry['id']}")
        try:
            values = {k: _resolve(db, k, r) for k, r in entry["parameters"].items()}
        except PipeSoilInputError as exc:
            raise MudmatSoilError(f"{entry['id']}: {exc}") from None
        for key, value in values.items():
            source = known.get(value.source_id)
            if not isinstance(source, Mapping):
                raise MudmatSoilError(
                    f"{entry['id']}.{key}: missing source mapping for {value.source_id} in sources.yml")
            locators = source.get("locators")
            if not isinstance(locators, Mapping) or locators.get(value.row_id) != value.locator:
                raise MudmatSoilError(
                    f"{entry['id']}.{key}: sources.yml locator for {value.row_id} "
                    f"does not match the database ({value.locator})")
        gaps = dict(entry["not_established"])
        gaps.update({k: v.reason for k, v in values.items() if v.value is None})
        profiles[entry["id"]] = MudmatSoilProfile(
            entry["id"], entry["condition"], entry["description"], values, gaps)
    return profiles


def _water_unit_weight(value: Any, source: Any) -> tuple[float, str]:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value <= 0):
        raise MudmatSoilError("water_unit_weight_kn_m3 must be a finite positive number")
    if not isinstance(source, str) or not source.strip():
        raise MudmatSoilError("water_unit_weight_source must name where the value comes from")
    return float(value), source.strip()


def mudmat_soil(
    soil_id: str,
    *,
    water_unit_weight_kn_m3: float,
    water_unit_weight_source: str,
    soils: Mapping[str, MudmatSoilProfile] | None = None,
) -> dict[str, Any]:
    """Soil dict for :mod:`mudmat_vhm` from one database-backed profile.

    Args:
        soil_id: Profile id in ``data/mudmat_soil/data.json``.
        water_unit_weight_kn_m3: Unit weight of the seawater (kN/m3), given
            by the caller; it is subtracted from the row's total unit weight.
        water_unit_weight_source: Where the water unit weight comes from.
        soils: Profiles from :func:`load_mudmat_soils` (loaded if omitted).

    Returns:
        ``name``, ``condition``, ``submerged_unit_weight_kn_m3`` and
        ``undrained_shear_strength_kpa`` or ``friction_angle_deg``, with
        ``provenance`` per value and the profile's ``gaps``. A profile with
        an su gradient gives ``su_mudline_kpa`` and ``su_gradient_kpa_per_m``
        instead, without a unit weight.

    Raises:
        MudmatSoilError: unknown profile, a needed value not established, an
            invalid water unit weight, or a submerged unit weight <= 0.
    """
    gamma_w, gamma_w_source = _water_unit_weight(water_unit_weight_kn_m3,
                                                 water_unit_weight_source)
    soils = soils if soils is not None else load_mudmat_soils()
    if soil_id not in soils:
        raise MudmatSoilError(f"unknown soil profile {soil_id!r}")
    profile = soils[soil_id]
    linear = profile.condition == "undrained" and "su_gradient_pa_per_m" in profile.values
    needed = _LINEAR_SU if linear else _NEEDED[profile.condition]
    missing = [key for key in needed
               if key not in profile.values or profile.values[key].value is None]
    if missing:
        reasons = "; ".join(f"{key}: {profile.gaps.get(key, NOT_ESTABLISHED)}" for key in missing)
        raise MudmatSoilError(f"{soil_id} is not evaluable, {NOT_ESTABLISHED}: {reasons}")
    if linear:
        su0, kappa = (profile.values[key] for key in _LINEAR_SU)
        return {
            "name": soil_id,
            "condition": "undrained",
            "su_mudline_kpa": su0.value / 1000.0,
            "su_gradient_kpa_per_m": kappa.value / 1000.0,
            "provenance": {"su_mudline_kpa": su0.as_dict(),
                           "su_gradient_kpa_per_m": kappa.as_dict()},
            "gaps": dict(profile.gaps),
        }
    gamma = profile.values["total_unit_weight_n_per_m3"]
    submerged = gamma.value / 1000.0 - gamma_w
    if submerged <= 0:
        raise MudmatSoilError(
            f"{soil_id}: submerged unit weight {submerged:g} kN/m3 is not positive")
    provenance: dict[str, Any] = {
        "total_unit_weight_n_per_m3": gamma.as_dict(),
        "water_unit_weight_kn_m3": {"value": gamma_w, "source": gamma_w_source},
    }
    soil: dict[str, Any] = {
        "name": soil_id,
        "condition": profile.condition,
        "submerged_unit_weight_kn_m3": submerged,
    }
    if profile.condition == "undrained":
        su = profile.values["su_pa"]
        soil["undrained_shear_strength_kpa"] = su.value / 1000.0
        provenance["undrained_shear_strength_kpa"] = su.as_dict()
    else:
        phi = profile.values["friction_angle_deg"]
        soil["friction_angle_deg"] = phi.value
        provenance["friction_angle_deg"] = phi.as_dict()
    soil["provenance"] = provenance
    soil["gaps"] = dict(profile.gaps)
    return soil
