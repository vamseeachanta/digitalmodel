# ABOUTME: Regional soil profiles resolved from the geotechnical database rows (#7315).
# ABOUTME: Groups cited rows by region and soil type; expands them into solver-neutral soil cases.
"""Regional soil profiles from the geotechnical database.

Profiles in ``data/regional_soil_profiles/data.json`` group rows of the
geotechnical database (``data/geotechnical/geotech_database.yaml``) by region
and soil type. Each value is resolved from its row with source, locator,
depth range and confidence grade. A printed range keeps its minimum and
maximum; a qualified, compound or formula value is ``not established`` and
keeps its printed text. Rows read after that database's research note live
in ``data/regional_soil_profiles/rows.yaml`` in the same format (ids RPnn and
RSnn); an id in both files is refused. A region with no row (North Sea
seabed) is listed with the gap named; no value is filled in.

:func:`expand_soil_cases` expands profiles, lower and upper estimates and
water depths into solver-neutral soil cases. The lower estimate takes the
minimum of a printed range and the upper estimate its maximum; a single
printed value is used for both. No midpoint or best estimate is formed. The
water depth is a caller input: the database rows state none. Geometry,
materials and load cases are added by the foundation case generators that
consume the soil block.
"""

from __future__ import annotations

import itertools
import json
import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Iterable, Mapping

from types import MappingProxyType

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from digitalmodel.common.validate import positive
from digitalmodel.units import ureg

from .database import Database, load_database

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "regional_soil_profiles"
NOT_ESTABLISHED = "not established"
ESTIMATES = ("lower", "upper")
METHOD = "regional soil profile: database rows resolved without interpolation"

# Parameter-key suffix -> unit of the value returned.
_UNIT_BY_SUFFIX = (
    ("_kpa_per_m", "kPa/m"),
    ("_kn_m3", "kN/m**3"),
    ("_kpa", "kPa"),
    ("_deg", "degree"),
    ("_percent", "percent"),
)


# The same site and units can describe different engineering quantities.
_PARAMETER_NAMES = {
    "total_unit_weight_kn_m3": ("Total unit weight",),
    "su_triaxial_compression_kpa": ("Undrained shear strength, triaxial compression",),
    "su_ratio_triaxial_compression": ("Strength ratio in triaxial compression, su/σ'v0",),
    "su_mudline_kpa": ("Undrained strength at mudline (intercept)",),
    "su_gradient_kpa_per_m": ("Undrained strength gradient",),
    "constant_volume_friction_angle_deg": ("Constant-volume friction angle",),
    "peak_friction_angle_deg": ("Peak friction angle",),
    "critical_state_friction_angle_deg": ("Critical-state friction angle",),
    "cone_factor_nkt": ("Cone factor Nkt (site-specific)", "Cone factor Nkt, recommended"),
    "t_bar_factor": ("T-bar factor, recommended",),
    "plasticity_index_percent": ("Plasticity index",),
    "plastic_limit_percent": ("Plastic limit",),
    "liquid_limit_percent": ("Liquid limit",),
    "relative_density_percent": ("Relative density",),
    "water_content_at_seabed_percent": ("Water content",),
    "water_content_at_8_m_percent": ("Water content",),
    "void_ratio": ("Void ratio",),
    "su_range_kpa": ("Undrained shear strength (test type not stated)",),
    "sensitivity": ("Sensitivity",),
}


class RegionalSoilError(ValueError):
    """Invalid regional soil dataset, selection or case-matrix input."""


@dataclass(frozen=True)
class SoilValue:
    """One soil value and its row; ``value`` is None for a range or a gap."""

    value: float | None
    minimum: float | None
    maximum: float | None
    unit: str
    printed: str
    row_id: str
    source_id: str
    locator: str
    depth_range: str
    confidence_grade: str
    reason: str = ""

    def __post_init__(self) -> None:
        for number in (self.value, self.minimum, self.maximum):
            if number is not None and not math.isfinite(number):
                raise RegionalSoilError(f"{self.row_id}: soil values and bounds must be finite")

    @property
    def established(self) -> bool:
        return self.value is not None or self.minimum is not None or self.maximum is not None

    def as_dict(self) -> dict[str, Any]:
        out: dict[str, Any] = {
            "value": self.value if self.value is not None else NOT_ESTABLISHED,
            "unit": self.unit, "printed": self.printed, "row_id": self.row_id,
            "source_id": self.source_id, "locator": self.locator,
            "depth_range": self.depth_range, "confidence_grade": self.confidence_grade,
        }
        if self.minimum is not None or self.maximum is not None:
            out["minimum"] = self.minimum if self.minimum is not None else NOT_ESTABLISHED
            out["maximum"] = self.maximum if self.maximum is not None else NOT_ESTABLISHED
        if self.reason:
            out["reason"] = self.reason
        return out


@dataclass(frozen=True)
class RegionalSoilProfile:
    id: str
    region: str
    soil_type: str
    description: str
    values: Mapping[str, SoilValue]
    gaps: Mapping[str, str] = field(default_factory=dict)


@dataclass(frozen=True)
class RegionalSoilCatalogue:
    regions: Mapping[str, Mapping[str, str]]
    profiles: Mapping[str, RegionalSoilProfile]


def _unit_for(key: str) -> str:
    for suffix, unit in _UNIT_BY_SUFFIX:
        if key.endswith(suffix):
            return unit
    return "dimensionless"


def _resolve(db: Database, key: str, row_id: str, sites: Iterable[str]) -> SoilValue:
    if row_id not in db.rows:
        raise RegionalSoilError(f"{key}: row {row_id} is not in the geotechnical database")
    row = db.rows[row_id]
    if row.site_or_region not in sites:
        raise RegionalSoilError(
            f"{key}: row {row_id} site {row.site_or_region!r} is not a site of this profile")
    if row.parameter not in _PARAMETER_NAMES[key.rsplit(".", 1)[-1]]:
        raise RegionalSoilError(f"{key}: row {row_id} describes {row.parameter!r}")
    quantities = db.quantities_for(row_id)
    if len(quantities) != 1:
        raise RegionalSoilError(f"{key}: row {row_id} does not hold exactly one quantity")
    q = quantities[0]
    unit = _unit_for(key)
    common = dict(
        unit=unit, printed=f"{row.value_or_range} {row.units_as_printed}".strip(),
        row_id=row_id, source_id=row.source_id, locator=row.locator,
        depth_range=row.depth_range, confidence_grade=row.confidence_grade,
    )
    if q.si is None:
        return SoilValue(value=None, minimum=None, maximum=None,
                         reason=q.unavailable_reason or NOT_ESTABLISHED, **common)

    def convert(number: float | None) -> float | None:
        if number is None:
            return None
        try:
            return float(ureg.Quantity(number, q.si.unit).to(unit).magnitude)
        except Exception:  # pint raises several error types for incompatible units
            raise RegionalSoilError(
                f"{key}: row {row_id} unit {q.si.unit} is not {unit}") from None

    return SoilValue(value=convert(q.si.value), minimum=convert(q.si.minimum),
                     maximum=convert(q.si.maximum), **common)


def _with_added_rows(db: Database, added: Database) -> Database:
    """``db`` with the rows and sources of ``added``; a repeated id is refused."""
    for kind, ours, theirs in (("row", db.rows, added.rows), ("source", db.sources, added.sources)):
        repeated = sorted(set(ours) & set(theirs))
        if repeated:
            raise RegionalSoilError(f"rows.yaml repeats {kind} id {repeated[0]} of the database")
    return Database(
        MappingProxyType({**db.sources, **added.sources}),
        MappingProxyType({**db.rows, **added.rows}),
        db.quantities + added.quantities, db.meta, db.gaps, db.excluded, db.indexes)


def load_regional_soil_profiles(
    directory: str | Path = DATA_DIR, database: Database | None = None
) -> RegionalSoilCatalogue:
    """Validate the regional dataset and resolve every value from its row.

    Rows come from ``database`` (the geotechnical database if omitted) and
    from ``rows.yaml`` in ``directory``.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise RegionalSoilError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise RegionalSoilError("cannot read the regional soil dataset files") from None
    regions: dict[str, Mapping[str, str]] = {}
    for region in data["regions"]:
        if region["id"] in regions:
            raise RegionalSoilError(f"duplicate region id {region['id']}")
        regions[region["id"]] = dict(region)
    try:
        added = load_database(directory / "rows.yaml")
    except (OSError, ValueError, yaml.YAMLError) as exc:
        raise RegionalSoilError(f"cannot read rows.yaml: {exc}") from None
    db = _with_added_rows(database or load_database(), added)
    known = (sources or {}).get("sources", {})
    profiles: dict[str, RegionalSoilProfile] = {}
    for entry in data["profiles"]:
        pid = entry["id"]
        if pid in profiles:
            raise RegionalSoilError(f"duplicate profile id {pid}")
        if entry["region"] not in regions:
            raise RegionalSoilError(f"{pid}: region {entry['region']} is not listed")
        values = {k: _resolve(db, f"{pid}.{k}", r, entry["sites"])
                  for k, r in entry["parameters"].items()}
        for key, value in values.items():
            if value.source_id not in known:
                raise RegionalSoilError(f"{pid}.{key}: source {value.source_id} not in sources.yml")
            if known[value.source_id].get("locators", {}).get(value.row_id) != value.locator:
                raise RegionalSoilError(
                    f"{pid}.{key}: sources.yml locator for {value.row_id} "
                    f"does not match the database ({value.locator})")
        gaps = dict(entry["not_established"])
        gaps.update({k: v.reason for k, v in values.items() if not v.established})
        profiles[pid] = RegionalSoilProfile(
            pid, entry["region"], entry["soil_type"], entry["description"], values, gaps)
    return RegionalSoilCatalogue(regions, profiles)


def select_profiles(
    catalogue: RegionalSoilCatalogue, *, region: str | None = None, soil_type: str | None = None
) -> list[RegionalSoilProfile]:
    """Profiles of one region and/or soil type, in dataset order.

    An empty list for a listed region means the database holds no row for it;
    the region's ``not_established`` text names the gap.
    """
    if region is not None and region not in catalogue.regions:
        raise RegionalSoilError(f"unknown region {region!r}")
    return [p for p in catalogue.profiles.values()
            if (region is None or p.region == region)
            and (soil_type is None or p.soil_type == soil_type)]


def _water_depths(values: Any) -> list[float]:
    if isinstance(values, (str, bytes)):
        raise RegionalSoilError("water_depths_m must be a list of numbers")
    try:
        depths = list(values)
    except TypeError:
        raise RegionalSoilError("water_depths_m must be a list of numbers") from None
    if not depths:
        raise RegionalSoilError("water_depths_m must not be empty")
    try:
        return [positive("water_depths_m", d) for d in depths]
    except (TypeError, ValueError):
        raise RegionalSoilError("water_depths_m must be finite positive numbers (m)") from None


def _bounded(value: SoilValue, estimate: str) -> dict[str, Any]:
    out = value.as_dict()
    out.pop("minimum", None)
    out.pop("maximum", None)
    if value.value is not None:
        out["bound"] = "single printed value"
        return out
    chosen = value.minimum if estimate == "lower" else value.maximum
    if chosen is None:
        out["value"] = NOT_ESTABLISHED
        if value.established:
            out["reason"] = f"the printed value gives no {'minimum' if estimate == 'lower' else 'maximum'}"
        return out
    out["value"] = chosen
    out["bound"] = f"{'minimum' if estimate == 'lower' else 'maximum'} of printed range"
    return out


def expand_soil_cases(
    profile_ids: Iterable[str],
    *,
    water_depths_m: Any,
    estimates: Iterable[str] = ESTIMATES,
    catalogue: RegionalSoilCatalogue | None = None,
) -> list[dict[str, Any]]:
    """Expand profiles x estimates x water depths into solver-neutral soil cases.

    Args:
        profile_ids: Profile ids in ``data/regional_soil_profiles/data.json``.
        water_depths_m: Water depths (m), caller inputs; the rows state none.
        estimates: ``lower`` and/or ``upper``. A range gives its minimum for
            ``lower`` and its maximum for ``upper``; a single value is used for both.
        catalogue: From :func:`load_regional_soil_profiles` (loaded if omitted).

    Returns:
        One dict per case with ``case_id``, ``environment``, ``soil``,
        ``method`` and ``not_covered``. Each soil parameter carries its row
        provenance and the bound used, or ``not established`` with the reason.
    """
    catalogue = catalogue if catalogue is not None else load_regional_soil_profiles()
    ids = list(profile_ids)
    if not ids:
        raise RegionalSoilError("profile_ids must not be empty")
    for pid in ids:
        if pid not in catalogue.profiles:
            raise RegionalSoilError(f"unknown soil profile {pid!r}")
    chosen = list(estimates)
    if not chosen or any(e not in ESTIMATES for e in chosen):
        raise RegionalSoilError(f"estimates must be drawn from {ESTIMATES}")
    depths = _water_depths(water_depths_m)
    cases = []
    for pid, estimate, depth in itertools.product(ids, chosen, depths):
        profile = catalogue.profiles[pid]
        cases.append({
            "case_id": f"{pid}-{estimate}-wd{repr(depth).removesuffix('.0')}",
            "environment": {"water_depth_m": depth,
                            "water_depth_source": "caller input; the database rows state no water depth"},
            "soil": {
                "profile_id": pid, "region": profile.region,
                "region_label": catalogue.regions[profile.region]["label"],
                "soil_type": profile.soil_type, "estimate": estimate,
                "parameters": {k: _bounded(v, estimate) for k, v in profile.values.items()},
                "not_established": dict(profile.gaps),
            },
            "method": METHOD,
            "not_covered": "geometry, materials and load case: added by the foundation case generator",
        })
    if len({case["case_id"] for case in cases}) != len(cases):
        raise RegionalSoilError("two soil cases share a case_id")
    return cases
