# ABOUTME: Regional metocean criteria in one schema for all regions; Gulf of Mexico (#7308), North Sea (#7309),
# ABOUTME: US East Coast (#7312), Brazil (#7310). Loads extremes, scatter and wind statistics; expands solver-neutral cases.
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

US East Coast (#7312): the region ``us_east_nantucket_44008`` holds no
extremes. It references the NDBC 44008 (2023) Hs-Tp scatter of
``data/wave_scatter`` and carries long-term wind statistics computed by
:func:`compute_wind_resource` from the 18-year ISD 992790 buoy record held in
``src/digitalmodel/wind_energy/data``. :func:`operational_cases` gives one
solver-neutral sea-state case per scatter bin with the marginal wind
statistics attached. ``python -m digitalmodel.data_systems.regional_metocean
--check`` recomputes the wind statistics and fails when ``data.json`` differs.

A second US East Coast region, ``us_east_montauk_44017``, holds wind
statistics only, from the 2003 and 2004 ISD 996330 record of NDBC buoy 44017.

Brazil (#7310): the region ``brazil_campos_albacora_p25`` holds wind
statistics only, from the 2020 to 2024 ISD 868905 record of the Albacora P-25
platform (Campos Basin) held in ``data/regional_metocean``. The anemometer
height is ``null`` (not established) and is carried into cases as such.
"""

from __future__ import annotations

import argparse
import csv
import gzip
import itertools
import json
import math
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Iterable, Mapping

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

_ROOT = Path(__file__).resolve().parents[3]
DATA_DIR = _ROOT / "data" / "regional_metocean"
ISD_44008 = _ROOT / "src" / "digitalmodel" / "wind_energy" / "data" / "isd_992790_44008_hourly.csv.gz"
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
        if bool(periods) != bool(region["extremes"]):
            raise RegionalMetoceanError(
                f"{rid}: return periods and extremes must both be listed or both be empty")
        if not (region["extremes"] or region["scatter_diagrams"] or region.get("wind_resource")):
            raise RegionalMetoceanError(f"{rid}: region holds no extremes, scatter or wind statistics")
        _check_citation(known, rid, region["citation_id"], region["locator"])
        for ref in region["scatter_diagrams"]:
            _check_scatter_reference(rid, ref)
        wind = region.get("wind_resource")
        if wind is not None:
            _check_citation(known, rid, wind["citation_id"], wind["locator"])
            _check_wind_resource(rid, wind)
        regions[rid] = region
    return RegionalMetocean(dict(data["units"]), regions, known, dict(data["not_established"]))


def _check_citation(known: Mapping[str, Any], rid: str, citation_id: str, locator: str) -> None:
    source = known.get(citation_id)
    if source is None:
        raise RegionalMetoceanError(f"{rid}: citation {citation_id} not in sources.yml")
    if source.get("locators", {}).get(rid) != locator:
        raise RegionalMetoceanError(
            f"{rid}: sources.yml locator does not match the region ({locator})")


def _check_scatter_reference(rid: str, ref: Mapping[str, Any]) -> None:
    from digitalmodel.data_systems import wave_scatter

    try:
        wave_scatter.scatter_row(ref["record_id"])
    except ValueError:
        raise RegionalMetoceanError(
            f"{rid}: scatter reference {ref['record_id']!r} not in data/wave_scatter") from None


def _check_wind_resource(rid: str, wind: Mapping[str, Any]) -> None:
    frequencies = wind["sector_frequencies"]
    if len(frequencies) != wind["direction_sector_count"]:
        raise RegionalMetoceanError(
            f"{rid}: {len(frequencies)} sector frequencies for "
            f"{wind['direction_sector_count']} sectors")
    if abs(sum(frequencies) - 1.0) > 1e-3:
        raise RegionalMetoceanError(f"{rid}: sector frequencies sum to {sum(frequencies):.4f}, not 1")
    if wind["calm_hours"] >= wind["record_hours"]:
        raise RegionalMetoceanError(f"{rid}: calm hours must be fewer than record hours")


def compute_wind_resource(path: str | Path = ISD_44008, n_sectors: int = 12) -> dict[str, Any]:
    """Long-term statistics of an hourly wind series (``time_utc, wspd_ms, wdir_deg`` columns).

    Every hour with a speed counts, calms (0 m/s) included, for the mean,
    standard deviation and the method-of-moments Weibull. The maximum
    likelihood Weibull is fitted to the non-calm hours only (it cannot take a
    zero speed); the calm share is reported beside it. Direction sectors are
    centred on north and count the hours that carry a direction.
    """
    from digitalmodel.wind_energy.resource import (
        fit_weibull_mle,
        fit_weibull_moments,
        sector_frequencies,
    )

    speeds, directions, years = [], [], set()
    with gzip.open(Path(path), "rt", encoding="utf-8", newline="") as handle:
        for row in csv.DictReader(handle):
            if row["wspd_ms"] == "":
                continue
            speeds.append(float(row["wspd_ms"]))
            years.add(int(row["time_utc"][:4]))
            if row["wdir_deg"] != "":
                directions.append(float(row["wdir_deg"]))
    if len(speeds) < 2:
        raise RegionalMetoceanError("the wind series has fewer than two speeds")
    mle = fit_weibull_mle(speeds)
    moments = fit_weibull_moments(speeds)
    mean = sum(speeds) / len(speeds)
    std = math.sqrt(sum((u - mean) ** 2 for u in speeds) / len(speeds))
    return {
        "years_used": sorted(years),
        "record_hours": len(speeds),
        "calm_hours": sum(1 for u in speeds if u == 0.0),
        "mean_m_s": round(mean, 3),
        "std_m_s": round(std, 3),
        "max_m_s": round(max(speeds), 3),
        "weibull_mle_non_calm": {"k": round(float(mle.k), 4), "scale_m_s": round(float(mle.A), 3)},
        "weibull_moments_all": {"k": round(float(moments.k), 4),
                                "scale_m_s": round(float(moments.A), 3)},
        "direction_sector_count": n_sectors,
        "sector_frequencies": [round(float(f), 4)
                               for f in sector_frequencies(directions, n_sectors)],
    }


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
    if not periods:
        raise RegionalMetoceanError(
            f"{region_id}: no extremes listed ({NOT_ESTABLISHED}: {region['not_established']})")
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


def operational_cases(
    region_id: str,
    *,
    min_probability: float = 0.0,
    catalogue: RegionalMetocean | None = None,
) -> list[dict[str, Any]]:
    """One solver-neutral sea-state case per scatter bin of the region's scatter references.

    The cases come from :func:`digitalmodel.data_systems.wave_scatter.sea_state_cases`
    (bin centres, occurrence probability, station water depth). The region's
    long-term wind statistics are attached under ``environment.wind`` as a
    marginal distribution: the wind associated with each sea state is
    ``not established`` because the scatter and the wind record are not joint.
    """
    from digitalmodel.data_systems import wave_scatter

    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    region = _region(catalogue, region_id)
    if not region["scatter_diagrams"]:
        raise RegionalMetoceanError(
            f"{region_id}: no scatter diagram listed ({NOT_ESTABLISHED}: {region['not_established']})")
    wind = region.get("wind_resource")
    cases = []
    for ref in region["scatter_diagrams"]:
        for case in wave_scatter.sea_state_cases(ref["record_id"], min_probability=min_probability):
            case["case_id"] = f"{region_id}-{case['case_id']}"
            case["load_case"]["region"] = region_id
            if wind is None:
                case["environment"]["wind"] = {"value": NOT_ESTABLISHED,
                                               "reason": "the region holds no wind statistics"}
            else:
                source = catalogue.sources[wind["citation_id"]]
                case["environment"]["wind"] = {
                    "long_term_weibull_mle_non_calm": dict(wind["weibull_mle_non_calm"]),
                    "calm_fraction": wind["calm_hours"] / wind["record_hours"],
                    "mean_m_s": wind["mean_m_s"],
                    "height_m": wind["height_m"],
                    "height_status": wind["height_status"],
                    "averaging": wind["averaging"],
                    "citation": f"{source['title']} ({source['edition_or_date']})",
                    "associated_with_sea_state": (
                        f"{NOT_ESTABLISHED}: marginal wind statistics; the scatter "
                        "and the wind record are not a joint distribution"),
                }
            cases.append(case)
    return cases


def expand_operational_matrix(
    region_id: str,
    axes: Mapping[str, list[Any]],
    *,
    min_probability: float = 0.0,
    catalogue: RegionalMetocean | None = None,
) -> list[dict[str, Any]]:
    """Full-factorial matrix of the region's operational cases over the caller's axes.

    Axis values are study inputs, not catalogue values: each case keeps them in
    ``parameters`` and its basis status is ``synthetic``. A varied water depth
    means the station's depth no longer applies to the case.
    """
    from digitalmodel.parametrics.case_spec import full_factorial

    cases = []
    for base in operational_cases(region_id, min_probability=min_probability,
                                  catalogue=catalogue):
        base["basis"] = {"status": "synthetic", "statement": (
            f"parametric variation of cited sea state {base['case_id']}; the values in "
            f"parameters are study axes chosen by the caller. {base['basis']['statement']}")}
        cases.extend(full_factorial(base, dict(axes)))
    return cases


def check_wind_resources(
    catalogue: RegionalMetocean | None = None, series: Mapping[str, Path] | None = None
) -> list[str]:
    """Regions whose stored wind statistics differ from a recomputation."""
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    series = series if series is not None else {}
    drifted = []
    for rid, region in catalogue.regions.items():
        wind = region.get("wind_resource")
        if wind is None:
            continue
        path = series.get(rid, _ROOT / wind["series_file"])
        computed = compute_wind_resource(path, wind["direction_sector_count"])
        if any(wind[key] != value for key, value in computed.items()):
            drifted.append(rid)
    return drifted


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--check", action="store_true",
                        help="recompute stored wind statistics; exit 1 on drift (the default)")
    parser.parse_args(argv)
    drifted = check_wind_resources()
    if drifted:
        print("wind statistics differ from the series: " + ", ".join(drifted))
        return 1
    print("regional metocean: dataset valid; wind statistics match their series")
    return 0


if __name__ == "__main__":
    sys.exit(main())
