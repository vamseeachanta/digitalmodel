# ABOUTME: Regional metocean criteria in one schema for all regions; Gulf of Mexico (#7308), North Sea (#7309).
# ABOUTME: Loads cited extremes by return period and expands them into solver-neutral environment cases.
"""Regional metocean criteria.

``data/regional_metocean`` holds one schema shared by all regions: extremes by
return period, scatter diagrams and current profiles, each region with its
citation, table locator, bounds and water-depth applicability. The first
regions are the Western and West-Central Gulf of Mexico hurricane independent
extremes of API Bulletin 2INT-MET (2007), Tables 4.5.1-1A and 4.5.2-1A. The
North Sea region is the Hywind Buchan Deep site (Metocean Design Basis
RE2014-002 Rev 2, Tables 3.8 and 2.11), valid for its 100-140 m water depth.
A ``null`` entry in a series is a value the source does not give for that
return period; it is returned as ``not established`` with the reason.

:func:`extreme_values` returns the listed extremes of one region and return
period; a period that is not listed is refused (no interpolation).
:func:`expand_metocean_cases` expands regions x return periods x water depths
into solver-neutral environment cases. A component outside its listed water
depth range (waves below 1000 m, currents below 150 m in these tables) is
``not established`` with the reason. The values are independent extremes:
associated (non-governing) values for a combined load case are not given by
these tables and are left to :mod:`digitalmodel.data_systems.environmental_load_cases`
with caller inputs.
"""

from __future__ import annotations

import itertools
import json
import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Iterable, Mapping

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "regional_metocean"
NOT_ESTABLISHED = "not established"
METHOD = "regional metocean extremes: listed values, no interpolation"
COMPONENTS = {
    "wave": ("hs_m", "hmax_m", "crest_elevation_m", "tp_s", "tp_associated_mean_s",
             "tp_associated_p5_s", "tp_associated_p95_s"),
    "wind": ("wind_1h_10m_m_s", "wind_gust_3s_10m_m_s"),
    "current": ("surface_current_m_s",),
}


class RegionalMetoceanError(ValueError):
    """Invalid regional metocean dataset, selection or case-matrix input."""


@dataclass(frozen=True)
class RegionalMetocean:
    units: Mapping[str, str]
    regions: Mapping[str, Mapping[str, Any]]
    sources: Mapping[str, Mapping[str, Any]]
    not_established: Mapping[str, str]


def load_regional_metocean(directory: str | Path = DATA_DIR) -> RegionalMetocean:
    """Validate the dataset, its series lengths and its citations."""
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise RegionalMetoceanError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise RegionalMetoceanError("cannot read the regional metocean dataset files") from None
    known = (sources or {}).get("sources", {})
    regions: dict[str, Mapping[str, Any]] = {}
    for region in data["regions"]:
        rid = region["id"]
        if rid in regions:
            raise RegionalMetoceanError(f"duplicate region id {rid}")
        periods = region["return_periods_years"]
        if len(set(periods)) != len(periods) or periods != sorted(periods):
            raise RegionalMetoceanError(f"{rid}: return periods must be unique and increasing")
        for key, series in region["extremes"].items():
            if len(series) != len(periods):
                raise RegionalMetoceanError(
                    f"{rid}: {key} has {len(series)} values for {len(periods)} return periods")
            if key not in data["units"]:
                raise RegionalMetoceanError(f"{rid}: {key} has no unit")
            if all(value is None for value in series):
                raise RegionalMetoceanError(f"{rid}: {key} has no listed value")
        applicability = region["applicability"]
        maximum = applicability.get("max_water_depth_m")
        if maximum is not None and any(
                applicability[f"{c}_min_water_depth_m"] > maximum for c in COMPONENTS):
            raise RegionalMetoceanError(
                f"{rid}: max_water_depth_m {maximum:g} is below a minimum water depth")
        source = known.get(region["citation_id"])
        if source is None:
            raise RegionalMetoceanError(
                f"{rid}: citation {region['citation_id']} not in sources.yml")
        if source.get("locators", {}).get(rid) != region["locator"]:
            raise RegionalMetoceanError(
                f"{rid}: sources.yml locator does not match the region ({region['locator']})")
        regions[rid] = region
    return RegionalMetocean(dict(data["units"]), regions, known, dict(data["not_established"]))


def _region(catalogue: RegionalMetocean, region_id: str) -> Mapping[str, Any]:
    if region_id not in catalogue.regions:
        gap = catalogue.not_established.get(region_id)
        raise RegionalMetoceanError(
            f"unknown region {region_id!r}" + (f" ({NOT_ESTABLISHED}: {gap})" if gap else ""))
    return catalogue.regions[region_id]


def extreme_values(
    catalogue: RegionalMetocean, region_id: str, return_period_years: int
) -> dict[str, dict[str, Any]]:
    """Listed extremes of one region and return period, each with its citation."""
    region = _region(catalogue, region_id)
    periods = region["return_periods_years"]
    if return_period_years not in periods:
        raise RegionalMetoceanError(
            f"{region_id}: return period {return_period_years} years is not listed "
            f"({periods}); values are not interpolated")
    index = periods.index(return_period_years)
    source = catalogue.sources[region["citation_id"]]
    citation = f"{source['title']} ({source['edition_or_date']})"
    values = {}
    for key, series in region["extremes"].items():
        entry = {"value": series[index], "unit": catalogue.units[key],
                 "citation": citation, "locator": region["locator"],
                 "return_period_years": return_period_years}
        if series[index] is None:
            entry["value"] = NOT_ESTABLISHED
            entry["reason"] = (f"{region['locator']} gives no {return_period_years}-year "
                               f"value of {key}")
        values[key] = entry
    return values


def _positive(name: str, values: Any, integer: bool = False) -> list:
    try:
        items = list(values)
    except TypeError:
        raise RegionalMetoceanError(f"{name} must be a list of numbers") from None
    if not items:
        raise RegionalMetoceanError(f"{name} must not be empty")
    for item in items:
        kinds = (int,) if integer else (int, float)
        if (isinstance(item, bool) or not isinstance(item, kinds)
                or not math.isfinite(item) or item <= 0):
            raise RegionalMetoceanError(f"{name} must be finite positive numbers")
    return items


def expand_metocean_cases(
    region_ids: Iterable[str],
    *,
    return_periods_years: Iterable[int],
    water_depths_m: Any,
    catalogue: RegionalMetocean | None = None,
) -> list[dict[str, Any]]:
    """Expand regions x return periods x water depths into solver-neutral cases.

    Args:
        region_ids: Region ids in ``data/regional_metocean/data.json``.
        return_periods_years: Listed return periods; others are refused.
        water_depths_m: Water depths (m), caller inputs. A component is
            ``not established`` below its listed minimum water depth.
        catalogue: From :func:`load_regional_metocean` (loaded if omitted).

    Returns:
        One dict per case with ``case_id``, ``environment`` (water depth and
        wave, wind and current values with citation), ``load_case``,
        ``method`` and ``not_covered``.
    """
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    ids = list(region_ids)
    if not ids:
        raise RegionalMetoceanError("region_ids must not be empty")
    regions = {rid: _region(catalogue, rid) for rid in ids}
    periods = _positive("return_periods_years", return_periods_years, integer=True)
    depths = [float(d) for d in _positive("water_depths_m", water_depths_m)]
    cases = []
    for rid, period, depth in itertools.product(ids, periods, depths):
        region = regions[rid]
        values = extreme_values(catalogue, rid, period)
        environment: dict[str, Any] = {"water_depth_m": depth,
                                       "water_depth_source": "caller input"}
        for component, keys in COMPONENTS.items():
            minimum = region["applicability"][f"{component}_min_water_depth_m"]
            maximum = region["applicability"].get("max_water_depth_m")
            block = {}
            for key in keys:
                if key not in values:
                    continue
                if depth < minimum:
                    block[key] = {"value": NOT_ESTABLISHED, "unit": values[key]["unit"],
                                  "reason": f"{region['locator']} lists {component} values for "
                                            f"water depth >= {minimum:g} m only"}
                elif maximum is not None and depth > maximum:
                    block[key] = {"value": NOT_ESTABLISHED, "unit": values[key]["unit"],
                                  "reason": f"{region['locator']} gives site values for "
                                            f"water depth {minimum:g} m to {maximum:g} m only"}
                else:
                    block[key] = values[key]
            environment[component] = block
        cases.append({
            "case_id": f"{rid}-rp{period}-wd{depth:g}",
            "environment": environment,
            "load_case": {"region": rid, "return_period_years": period,
                          "combination": "independent extremes"},
            "method": METHOD,
            "not_covered": ("directions, associated values, surge and current profile: "
                            + region["not_established"]),
        })
    return cases
