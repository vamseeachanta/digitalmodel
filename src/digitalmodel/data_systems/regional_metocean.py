# ABOUTME: Regional metocean criteria in one schema for all regions; Gulf of Mexico (#7308), North Sea (#7309),
# ABOUTME: US East Coast (#7312), North West Australia (#7311), WA buoy scatters (#7313), Brazil and West Africa (#7310). Loads extremes, scatter references, wind statistics
# ABOUTME: measured current profiles and joint wind-wave tables; expands solver-neutral cases.
"""Regional metocean criteria.

``data/regional_metocean`` holds one schema shared by all regions: extremes by
return period, scatter diagrams and current profiles, each region with its
citation, table locator, bounds and water-depth applicability. The first
regions are the Western and West-Central Gulf of Mexico hurricane independent
extremes of API Bulletin 2INT-MET (2007), Tables 4.5.1-1A and 4.5.2-1A. The
North Sea region is the Hywind Buchan Deep site (Metocean Design Basis
RE2014-002 Rev 2, Tables 3.8 and 2.11), valid for its 100-140 m water depth.
Its values are a transcription not yet confirmed against the source table
headers, so the region has ``basis_status`` ``assumed: ...`` and every value
:func:`extreme_values` returns for it carries that status.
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

Gulf of Mexico buoy (#7308): the region ``gom_west_ndbc_42002`` holds no
extremes, wind or current. It references the NDBC 42002 (West Gulf, 3208 m)
2019-2023 Hs-Tp scatter of ``data/wave_scatter``; the buoy lies 0.05 deg south
of the 26 N bound of the API 2INT-MET regions, so it is a point region of its own.
The regions ``gom_mid_ndbc_42001`` (Mid Gulf, 3195 m) and
``gom_shelf_edge_ndbc_42040`` (192 m) reference the NDBC 42001 and 42040
2019-2023 scatter rows in the same way; both lie east of the held API
West-Central region and hold no extremes, wind or current.

US East Coast (#7312): the region ``us_east_nantucket_44008`` holds no
extremes. It references the NDBC 44008 (2023) Hs-Tp scatter of
``data/wave_scatter`` and carries long-term wind statistics computed by
:func:`compute_wind_resource` from the 18-year ISD 992790 buoy record held in
``src/digitalmodel/wind_energy/data``. :func:`operational_cases` gives one
solver-neutral sea-state case per scatter bin with the marginal wind
statistics attached. ``python -m digitalmodel.data_systems.regional_metocean
--check`` recomputes the wind statistics and fails when ``data.json`` differs.

A second US East Coast region, ``us_east_montauk_44017``, holds wind
statistics from the 2003 and 2004 ISD 996330 record of NDBC buoy 44017 and
references the 2015-2022 NDBC 44017 Hs-Tp scatter of ``data/wave_scatter``
(48 m). The wind and wave years do not overlap, so no joint wind-wave
distribution is held.

A third US East Coast region, ``us_east_ny_bight_44025`` (#7312), holds no
wind, current or extremes. It references the 2015-2022 NDBC 44025 Hs-Tp
scatter of ``data/wave_scatter`` (New York Bight, 30 NM south of Islip, NY,
40.2 m), so :func:`operational_cases` gives one sea-state case per scatter bin
with the wind ``not established``.

Western Australia buoy scatters (#7313): the regions
``sw_australia_rottnest_island_02``, ``nw_australia_exmouth`` and
``sw_australia_cape_naturaliste_02`` hold no extremes, wind or current. Each
references one WA Department of Transport Hs-Tp scatter of
``data/wave_scatter`` (Rottnest Island 02, 2005-2010, 48 m; Exmouth,
2006-2009, 54 m; Cape Naturaliste 02, 2011-2020, 50 m), so :func:`operational_cases` gives one sea-state
case per scatter bin with the wind ``not established``.

North West Australia (#7311): the region ``nw_australia_pilbara_pil200`` holds
no extremes. It carries a measured current profile: speed statistics by 10 m
depth bin, computed by :func:`summarise_current_profile` from the IMOS ANMN
PIL200 hourly velocity product (2012-2014, CC BY 4.0) with
``scripts/data/imos_current_profile.py``. :func:`current_profile_cases` gives
one solver-neutral case per statistic and caller direction; the profile is
not a return-period extreme. The region ``nw_australia_pilbara_pil100`` holds
the PIL100 profile from the same programme in 8 m bins (one ADCP cell each).

Brazil (#7310): the region ``brazil_campos_albacora_p25`` holds wind
statistics only, from the 2020 to 2024 ISD 868905 record of the Albacora P-25
platform (Campos Basin) held in ``data/regional_metocean``. The anemometer
height is ``null`` (not established) and is carried into cases as such.

West Africa (#7310): the region ``west_africa_pirata_6s8e`` holds no extremes
or waves. It carries the daily current means of the PIRATA 6S 8E mooring
(:func:`summarise_daily_current_file`) and its daily 4 m wind means
(:func:`summarise_daily_wind_file`, 2,061 days in 2006-2019), both held in
``data/regional_metocean``. The wind block sets ``series_format`` to
``gtmba_erddap_daily_wind`` so the ``--check`` run reads it with the daily
reader. Hourly winds and gusts are not established.
"""

from __future__ import annotations

import argparse
import csv
import gzip
import itertools
import json
import math
import re
import sys
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Iterable, Iterator, Mapping

import numpy as np
import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from digitalmodel.common import validate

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
CURRENT_STATISTICS = ("mean_m_s", "p50_m_s", "p90_m_s", "p99_m_s", "max_m_s")


class RegionalMetoceanError(ValueError):
    """Invalid regional metocean dataset, selection or case-matrix input."""


@dataclass(frozen=True)
class RegionalMetocean:
    units: Mapping[str, str]
    regions: Mapping[str, Mapping[str, Any]]
    sources: Mapping[str, Mapping[str, Any]]
    not_established: Mapping[str, str]


def _refuse_constant(literal: str) -> float:
    raise RegionalMetoceanError(f"data.json: number must be finite, got {literal}")


def _finite_float(text: str) -> float:
    try:
        return validate.finite("data.json number", float(text))
    except ValueError:
        raise RegionalMetoceanError(f"data.json: number must be finite, got {text}") from None


def _non_finite_path(node: Any, path: tuple = ()) -> str | None:
    """Dotted path of the first non-finite number in a parsed JSON tree."""
    if isinstance(node, float) and not math.isfinite(node):
        return ".".join(str(p) for p in path) or "document"
    items = node.items() if isinstance(node, dict) else enumerate(node) if isinstance(
        node, list) else ()
    for key, child in items:
        found = _non_finite_path(child, path + (key,))
        if found is not None:
            return found
    return None


def _load_data_json(text: str) -> Any:
    """Parse data.json, refusing NaN, Infinity and overflow with the field's path."""
    try:
        return json.loads(text, parse_constant=_refuse_constant, parse_float=_finite_float)
    except RegionalMetoceanError as exc:
        try:
            where = _non_finite_path(json.loads(text))
        except ValueError:
            where = None
        if where is None:
            raise
        raise RegionalMetoceanError(f"{exc} at {where}") from None


def load_regional_metocean(directory: str | Path = DATA_DIR) -> RegionalMetocean:
    """Validate the dataset, its series lengths and its citations.

    Domain: ``directory`` is a path (``str`` or ``os.PathLike``) to a folder
    holding ``schema.json``, ``data.json`` and ``sources.yml``. Every number in
    ``data.json`` must be finite: the JSON literals ``NaN``, ``Infinity`` and
    ``-Infinity`` and a number that overflows a float (``1e400``) are refused
    (checked with :func:`digitalmodel.common.validate.finite`). Every listed
    series value and ``max_water_depth_m`` is a finite positive real
    (``validate.positive``). ``sources.yml`` must be a mapping with a
    ``sources`` mapping.
    """
    if isinstance(directory, bytes) or not isinstance(directory, (str, Path)) and not hasattr(
            directory, "__fspath__"):
        raise RegionalMetoceanError("directory must be a path")
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = _load_data_json((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except RegionalMetoceanError:
        raise
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise RegionalMetoceanError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise RegionalMetoceanError("cannot read the regional metocean dataset files") from None
    if not isinstance(sources, dict) or not isinstance(sources.get("sources", {}), dict):
        raise RegionalMetoceanError("sources.yml must be a mapping with a 'sources' mapping")
    known = sources.get("sources", {})
    for sid, source in known.items():
        if isinstance(source, dict) and "publisher_copy_checked" in source and not isinstance(
                source["publisher_copy_checked"], bool):
            raise RegionalMetoceanError(
                f"{sid}: publisher_copy_checked must be true or false")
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
            for value in series:
                if value is not None:
                    _data_positive(rid, key, value)
        applicability = region["applicability"]
        maximum = applicability.get("max_water_depth_m")
        if maximum is not None:
            _data_positive(rid, "max_water_depth_m", maximum)
        if maximum is not None and any(
                applicability[f"{c}_min_water_depth_m"] > maximum for c in COMPONENTS):
            raise RegionalMetoceanError(
                f"{rid}: max_water_depth_m {maximum:g} is below a minimum water depth")
        if bool(periods) != bool(region["extremes"]):
            raise RegionalMetoceanError(
                f"{rid}: return periods and extremes must both be listed or both be empty")
        if not (region["extremes"] or region["scatter_diagrams"] or region.get("wind_resource")
                or region["current_profiles"]):
            raise RegionalMetoceanError(
                f"{rid}: region holds no extremes, scatter, wind statistics or current profile")
        _check_citation(known, rid, region["citation_id"], region["locator"])
        if region["citation_id"] == "hywind_buchan_deep_mdb_rev2":
            region.setdefault("basis_status", "assumed: headers unconfirmed")
        scatter_ids = set()
        for ref in region["scatter_diagrams"]:
            if ref["record_id"] in scatter_ids:
                raise RegionalMetoceanError(f"{rid}: duplicate scatter record {ref['record_id']}")
            scatter_ids.add(ref["record_id"])
            _check_scatter_reference(rid, ref)
        wind = region.get("wind_resource")
        if wind is not None:
            _check_citation(known, rid, wind["citation_id"], wind["locator"])
            _check_wind_resource(rid, wind)
        joint = region.get("joint_wind_wave")
        if joint is not None:
            _check_joint_wind_wave(known, rid, joint)
        for profile in region["current_profiles"]:
            _check_citation(known, rid, profile["citation_id"], profile["locator"])
            _check_current_profile(rid, profile)
        regions[rid] = region
    return RegionalMetocean(dict(data["units"]), regions, known, dict(data["not_established"]))


def _data_positive(rid: str, key: str, value: Any) -> None:
    try:
        validate.positive(key, value)
    except (TypeError, ValueError) as exc:
        raise RegionalMetoceanError(f"{rid}: {exc}") from None


def _check_citation(known: Mapping[str, Any], rid: str, citation_id: str, locator: str) -> None:
    source = known.get(citation_id)
    if source is None:
        raise RegionalMetoceanError(f"{rid}: citation {citation_id} not in sources.yml")
    for field in ("title", "edition_or_date"):
        if not isinstance(source.get(field), str) or not source[field].strip():
            raise RegionalMetoceanError(f"{rid}: citation {citation_id} needs {field}")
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
    monthly = wind.get("monthly")
    if monthly is not None:
        if sum(monthly["record_hours"]) != wind["record_hours"]:
            raise RegionalMetoceanError(f"{rid}: monthly record hours do not sum to record_hours")
        if max(monthly["max_m_s"]) != wind["max_m_s"]:
            raise RegionalMetoceanError(f"{rid}: largest monthly maximum is not max_m_s")
        for month, (count, row) in enumerate(zip(monthly["direction_hours"], monthly["sector_frequencies"]), 1):
            if count > monthly["record_hours"][month - 1]:
                raise RegionalMetoceanError(f"{rid}: month {month} has more direction hours than record hours")
            if len(row) != wind["direction_sector_count"]:
                raise RegionalMetoceanError(f"{rid}: month {month} sector row does not match direction_sector_count")
            if abs(sum(row) - 1.0) > 1e-3:
                raise RegionalMetoceanError(f"{rid}: month {month} sector frequencies sum to {sum(row):.4f}, not 1")


def _joint_edges(values: Iterable[float], label: str) -> list[float]:
    edges = [float(e) for e in values]
    if (len(edges) < 2 or not all(map(math.isfinite, edges))
            or any(b <= a for a, b in zip(edges, edges[1:]))):
        raise RegionalMetoceanError(f"{label} edges need at least two finite, increasing values")
    return edges


def _check_joint_wind_wave(known: Mapping[str, Any], rid: str, joint: Mapping[str, Any]) -> None:
    for key in ("wind_citation_id", "wave_citation_id"):
        if joint[key] not in known:
            raise RegionalMetoceanError(f"{rid}: citation {joint[key]} not in sources.yml")
    _joint_edges(joint["wspd_edges_m_s"], "wind speed")
    _joint_edges(joint["hs_edges_m"], "Hs")
    counts = joint["counts"]
    rows, columns = len(joint["wspd_edges_m_s"]) - 1, len(joint["hs_edges_m"]) - 1
    if len(counts) != rows or any(len(row) != columns for row in counts):
        raise RegionalMetoceanError(f"{rid}: joint counts are not {rows} by {columns}")
    if sum(map(sum, counts)) != joint["joint_hours"]:
        raise RegionalMetoceanError(f"{rid}: joint counts sum to {sum(map(sum, counts))}, "
                                    f"not joint_hours {joint['joint_hours']}")


_UTC_DATE_TIME = re.compile(r"[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z")


def _utc_date_time(rid: str, key: str, value: Any) -> datetime:
    """An ISO 8601 UTC date-time ``YYYY-MM-DDThh:mm:ssZ`` (ASCII digits, a real calendar time)."""
    if not isinstance(value, str) or not _UTC_DATE_TIME.fullmatch(value):
        raise RegionalMetoceanError(
            f"{rid}: {key} must be an ISO 8601 UTC date-time YYYY-MM-DDThh:mm:ssZ, got {value!r}")
    try:
        return datetime.fromisoformat(value)
    except ValueError:
        raise RegionalMetoceanError(f"{rid}: {key} {value!r} is not a calendar date-time") from None


def _check_current_profile(rid: str, profile: Mapping[str, Any]) -> None:
    """Check one stored current profile beyond the schema.

    Domain: ``profile`` is a schema-valid ``current_profile`` mapping.
    ``record_start`` and ``record_end`` are ISO 8601 UTC date-times
    (``YYYY-MM-DDThh:mm:ssZ``) with the end after the start, and
    ``sample_hours`` (optional, default 1) is a positive integer: the hours
    each stored sample represents (1 for hourly means, 24 for daily means
    stamped 12:00Z). ``record_hours`` is a whole number of ``sample_hours``
    and at most the whole hours from start to end plus one ``sample_hours``.
    ``site_water_depth_m`` and every ``site_depths_at_deployment_m`` entry are
    finite positive reals (``validate.positive``); when the deployment depths
    are listed, the site depth lies within their range and a
    ``site_water_depth_basis`` states where the site depth comes from.
    """
    start = _utc_date_time(rid, "record_start", profile["record_start"])
    end = _utc_date_time(rid, "record_end", profile["record_end"])
    if end <= start:
        raise RegionalMetoceanError(
            f"{rid}: record_end {profile['record_end']} must be after record_start "
            f"{profile['record_start']}")
    sample_hours = profile.get("sample_hours", 1)
    _data_positive(rid, "sample_hours", sample_hours)
    if profile["record_hours"] % sample_hours:
        raise RegionalMetoceanError(
            f"{rid}: record_hours {profile['record_hours']} is not a whole number of "
            f"sample_hours {sample_hours}")
    # Each sample is stamped at the middle of the sample_hours it represents, so the
    # record covers the whole hours from the first to the last stamp plus one sample.
    span_hours = int((end - start).total_seconds() // 3600) + sample_hours
    if profile["record_hours"] > span_hours:
        raise RegionalMetoceanError(
            f"{rid}: record_hours {profile['record_hours']} exceeds the {span_hours} hours "
            f"from record_start to record_end ({sample_hours} h per sample)")
    site_depth = profile["site_water_depth_m"]
    _data_positive(rid, "site_water_depth_m", site_depth)
    deployed = profile.get("site_depths_at_deployment_m")
    if deployed is not None:
        for value in deployed:
            _data_positive(rid, "site_depths_at_deployment_m", value)
        if not min(deployed) <= site_depth <= max(deployed):
            raise RegionalMetoceanError(
                f"{rid}: site_water_depth_m {site_depth:g} is outside the deployment depths "
                f"{min(deployed):g} to {max(deployed):g} m")
        if not profile.get("site_water_depth_basis"):
            raise RegionalMetoceanError(
                f"{rid}: site_water_depth_basis is required when deployment depths are listed")
    depths = [b["depth_m"] for b in profile["bins"]]
    if depths != sorted(depths) or len(set(depths)) != len(depths):
        raise RegionalMetoceanError(
            f"{rid}: current profile bins must be unique and increasing in depth")
    if depths[-1] >= profile["site_water_depth_m"]:
        raise RegionalMetoceanError(f"{rid}: current profile bin below the site water depth")
    for b in profile["bins"]:
        order = [b[key] for key in CURRENT_STATISTICS[1:]]
        if order != sorted(order) or b["mean_m_s"] > b["max_m_s"]:
            raise RegionalMetoceanError(
                f"{rid}: current speed statistics must increase from p50 to max "
                f"at {b['depth_m']:g} m")


def summarise_current_profile(
    time_days: Any,
    depth_m: Any,
    u_m_s: Any,
    v_m_s: Any,
    *,
    bin_edges_m: Iterable[float],
    min_coverage: float = 0.9,
) -> tuple[list[dict[str, Any]], int]:
    """Current speed statistics by depth bin from hourly velocity samples.

    Speed is the magnitude of each hourly mean east and north component.
    Percentiles use linear interpolation between order statistics (the
    ``numpy.percentile`` default). A bin is kept only when it holds at least
    ``min_coverage`` times the sample count of the fullest bin, so sparse
    near-surface bins (side-lobe rejection) carry no statistic.

    Args:
        time_days: Sample times in days used only to count distinct hours.
            Times up to 5 s before an hour count toward that hour. A float32
            day indistinguishable from an exact hour counts toward that hour.
        depth_m: Sample depth below the surface (m).
        u_m_s: East velocity (m/s); NaN or masked means no data.
        v_m_s: North velocity (m/s); NaN or masked means no data.
        bin_edges_m: Increasing depth bin edges (m); bins are [lower, upper).
        min_coverage: Fraction of the fullest bin's sample count, in (0, 1].

    Accepted inputs: the four arrays are 1-D-able sequences, arrays or
    one-shot iterables of equal length whose entries are finite reals, NaN or
    masked (no data); ``bin_edges_m`` is two or more finite, strictly
    increasing reals (a one-shot iterable is read once); ``min_coverage`` a
    real in (0, 1]. Booleans, None, infinities, time values, complex values
    and text are refused (``digitalmodel.common.validate``).

    Returns:
        ``(bins, record_hours)``: one dict per kept bin with ``depth_m``
        (centre), ``samples`` and the :data:`CURRENT_STATISTICS` rounded to
        0.001 m/s, and the number of distinct hours holding a valid sample.
    """
    import numpy as np

    # A one-shot iterable (a generator, iter(list)) is read once into a list.
    if isinstance(bin_edges_m, Iterator):
        bin_edges_m = list(bin_edges_m)
    try:
        edges = validate.finite_values("bin_edges_m", bin_edges_m)
    except (TypeError, ValueError) as exc:
        raise RegionalMetoceanError(str(exc)) from exc
    if edges.ndim != 1 or edges.size < 2 or np.any(edges[1:] <= edges[:-1]):
        raise RegionalMetoceanError("bin_edges_m must be at least two increasing values")
    try:
        min_coverage = validate.in_range("min_coverage", min_coverage, 0.0, 1.0,
                                         low_inclusive=False)
    except (TypeError, ValueError) as exc:
        raise RegionalMetoceanError(f"min_coverage must be in (0, 1]: {exc}") from exc
    arrays = []
    for name, values in (("time_days", time_days), ("depth_m", depth_m),
                         ("u_m_s", u_m_s), ("v_m_s", v_m_s)):
        if isinstance(values, Iterator):
            values = list(values)
        raw = np.ma.asarray(values).ravel()
        if hasattr(values, "dtype"):
            present = raw.compressed()
            if present.dtype.kind == "f":
                present = present[~np.isnan(present)]
        else:
            # A plain list casts True to 1.0, so read its cells as objects.
            present = [x for x in np.ravel(np.array(values, dtype=object))
                       if not (isinstance(x, (float, np.floating)) and np.isnan(x))]
        # Masked and NaN entries mean no data; every other entry must be a
        # finite real number (booleans, None, time, complex and text refused).
        try:
            validate.finite_values(name, present)
        except (TypeError, ValueError) as exc:
            raise RegionalMetoceanError(str(exc)) from exc
        samples = np.ma.filled(raw.astype(float), np.nan)
        if name == "time_days" and raw.dtype.type is np.float32:
            # At day 20000 a float32 step is 168.75 s. Snap only if the
            # exact hour rounds back to the stored value at source precision.
            hourly = np.rint(samples * 24) / 24
            samples = np.where(hourly.astype(np.float32) == samples, hourly, samples)
        arrays.append(samples)
    if len({a.size for a in arrays}) != 1:
        raise RegionalMetoceanError("time, depth, u and v must have the same length")
    time, depth, u, v = arrays
    speed = np.hypot(u, v)
    valid = np.isfinite(speed) & np.isfinite(depth) & np.isfinite(time)
    # Rounding days to four decimals can shift an hour by 0.00005 d = 4.32 s.
    # Allow 5 s before flooring, plus one float step at the inclusive limit.
    seconds = np.nextafter(time[valid] * 86400.0 + 5.0, np.inf)
    record_hours = int(np.unique(np.floor_divide(seconds, 3600.0)).size)
    groups = []
    for lower, upper in zip(edges[:-1], edges[1:]):
        groups.append(((lower + upper) / 2.0, speed[valid & (depth >= lower) & (depth < upper)]))
    fullest = max(x.size for _, x in groups)
    if fullest == 0:
        raise RegionalMetoceanError("no valid velocity sample inside the bin edges")
    bins = []
    for centre, x in groups:
        if x.size < min_coverage * fullest:
            continue
        p50, p90, p99 = np.percentile(x, [50, 90, 99])
        bins.append({"depth_m": round(centre, 3), "samples": int(x.size),
                     "mean_m_s": round(float(x.mean()), 3), "p50_m_s": round(float(p50), 3),
                     "p90_m_s": round(float(p90), 3), "p99_m_s": round(float(p99), 3),
                     "max_m_s": round(float(x.max()), 3)})
    return bins, record_hours


def _text_free_list(name: str, values: Any) -> list:
    """A list from a non-text iterable; text, ``None`` and non-iterables are refused."""
    if isinstance(values, (str, bytes)) or values is None:
        raise RegionalMetoceanError(f"{name} must be a list, not {values!r}")
    try:
        return list(values)
    except TypeError:
        raise RegionalMetoceanError(f"{name} must be a list, not {values!r}") from None


def current_profile_cases(
    region_id: str,
    *,
    statistics: Iterable[str],
    directions_deg: Iterable[float],
    catalogue: RegionalMetocean | None = None,
) -> list[dict[str, Any]]:
    """One solver-neutral current case per profile x statistic x direction.

    The speeds are the stored measured statistics by depth bin, not
    return-period extremes. Direction is a caller input in degrees (the
    direction the current flows towards, 0 to 360): the profile holds speed
    only. The case water depth is the stored ``site_water_depth_m``; its
    ``water_depth_source`` carries the profile's ``site_water_depth_basis``
    when one is stored (for PIL200: assumed from the site code, deployments
    200-208 m).

    Domain: ``region_id`` is a region id string. ``statistics`` is a
    non-empty, non-text iterable of unique names from
    :data:`CURRENT_STATISTICS`. ``directions_deg`` is a non-empty, non-text
    iterable of unique real scalars in [0, 360) degrees, checked with
    :func:`digitalmodel.common.validate.in_range`: Python and NumPy integers
    and floats (and zero-dimensional numeric arrays) are accepted; booleans
    (also ``numpy.bool_``), NaN, infinity, ``None``, masked entries, text,
    complex values, ``timedelta``/``datetime`` and ``numpy.timedelta64``/
    ``numpy.datetime64`` are refused. ``catalogue`` is ``None`` (load the
    stored dataset) or a :class:`RegionalMetocean`. The ``case_id`` writes the
    direction with up to 15 significant figures and ``-0.0`` as ``0``.
    """
    if not isinstance(region_id, str):
        raise RegionalMetoceanError(f"region_id must be a region id string, got {region_id!r}")
    if catalogue is not None and not isinstance(catalogue, RegionalMetocean):
        raise RegionalMetoceanError("catalogue must be a RegionalMetocean or None")
    stats = _text_free_list("statistics", statistics)
    if not stats or any(not isinstance(s, str) or s not in CURRENT_STATISTICS for s in stats):
        raise RegionalMetoceanError(f"statistic must be one of {', '.join(CURRENT_STATISTICS)}")
    if len(set(stats)) != len(stats):
        raise RegionalMetoceanError("statistics holds a duplicate statistic")
    directions = []
    for d in _text_free_list("directions_deg", directions_deg):
        try:
            directions.append(validate.in_range("direction_deg", d, 0, 360,
                                                high_inclusive=False) + 0.0)
        except (TypeError, ValueError):
            raise RegionalMetoceanError(
                f"direction must be a real number in [0, 360) degrees, got {d!r}") from None
    if not directions:
        raise RegionalMetoceanError("directions_deg must not be empty")
    if len(set(directions)) != len(directions):
        raise RegionalMetoceanError("directions_deg holds a duplicate direction")
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    region = _region(catalogue, region_id)
    profiles = region["current_profiles"]
    if not profiles:
        raise RegionalMetoceanError(
            f"{region_id}: no current profile ({NOT_ESTABLISHED}: {region['not_established']})")
    cases = []
    for profile, stat, direction in itertools.product(profiles, stats, directions):
        source = catalogue.sources[profile["citation_id"]]
        cases.append({
            "case_id": (f"{region_id}-{profile['id']}-{stat.removesuffix('_m_s')}"
                        f"-dir{direction:.15g}"),
            "environment": {
                "water_depth_m": profile["site_water_depth_m"],
                "water_depth_source": (f"{profile['citation_id']}: "
                                       + profile.get("site_water_depth_basis",
                                                     "site nominal depth")),
                "current": {
                    "statistic": stat,
                    "profile": [{"depth_m": b["depth_m"], "speed_m_s": b[stat]}
                                for b in profile["bins"]],
                    "unit": "m/s",
                    "direction_deg": direction,
                    "direction_source": "caller input",
                    "citation": (f"{source['publisher']}: {source['title']} "
                                 f"({source['edition_or_date']})"),
                    "licence": source["licence"],
                    "locator": profile["locator"],
                    "record": f"{profile['record_start']} to {profile['record_end']}",
                },
            },
            "load_case": {"region": region_id, "profile": profile["id"],
                          "statistic": stat, "combination": "current only"},
            "method": "measured current profile: stored statistic by depth bin, no extrapolation",
            "not_covered": ("depths outside the listed bins, return-period extremes and "
                            "directions: " + profile["not_established"]),
        })
    return cases


def expand_current_profile_matrix(
    region_ids: Iterable[str],
    *,
    statistics: Iterable[str] = CURRENT_STATISTICS,
    directions_deg: Iterable[float],
    catalogue: RegionalMetocean | None = None,
) -> list[dict[str, Any]]:
    """:func:`current_profile_cases` over several regions."""
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    ids, stats, directions = list(region_ids), list(statistics), list(directions_deg)
    if not ids:
        raise RegionalMetoceanError("region_ids must not be empty")
    return [case for rid in ids for case in current_profile_cases(
        rid, statistics=stats, directions_deg=directions, catalogue=catalogue)]


def summarise_daily_current_file(
    path: str | Path, *, depth_m: float, bin_half_width_m: float = 1.0,
) -> tuple[list[dict[str, Any]], int]:
    """Current speed statistics at one depth from a GTMBA daily current CSV (ERDDAP).

    Reads a ``pmelTaoDyCur`` tabledap CSV response (columns ``time``,
    ``depth``, ``U_320``, ``V_321`` in cm/s and ``QCS_5300``; the second line
    holds the units). Only quality codes 1 to 3 are used, as the dataset's
    ``QCS_5300`` description advises. Velocities are converted to m/s and
    summarised by :func:`summarise_current_profile` in one bin of
    ``[depth_m - bin_half_width_m, depth_m + bin_half_width_m)``.

    Returns:
        ``(bins, valid_days)``: the bin statistics and the number of daily
        means used (each daily mean is stamped 12:00 UTC, so one per day).
    """
    lower, upper = depth_m - bin_half_width_m, depth_m + bin_half_width_m
    times, depths, us, vs = [], [], [], []
    seen = set()
    with Path(path).open("r", encoding="utf-8", newline="") as handle:
        rows = csv.DictReader(handle)
        units = next(rows, {})
        if (units.get("time") != "UTC" or units.get("depth") != "m"
                or any(units.get(key) != "cm s-1" for key in ("U_320", "V_321"))):
            raise RegionalMetoceanError("expected ERDDAP current units UTC, m and cm s-1")
        for row in rows:
            if not 1.0 <= float(row["QCS_5300"]) <= 3.0:
                continue
            depth = float(row["depth"])
            if not lower <= depth < upper:
                continue
            stamp = _utc_stamp(row["time"], "daily current")
            if stamp in seen:
                raise RegionalMetoceanError("duplicate daily current timestamp")
            seen.add(stamp)
            times.append(stamp.timestamp() / 86400.0)
            depths.append(depth)
            us.append(float(row["U_320"]) / 100.0)
            vs.append(float(row["V_321"]) / 100.0)
    if not times:
        raise RegionalMetoceanError(f"no valid daily current at {depth_m:g} m in {Path(path).name}")
    return summarise_current_profile(times, depths, us, vs, bin_edges_m=[lower, upper], min_coverage=1.0)


_FULL_TIMESTAMP = re.compile(r"\d{4}-\d{2}-\d{2}[T ]\d{2}:\d{2}")


def _utc_stamp(text: str, what: str) -> datetime:
    """A complete ISO date and time as an aware UTC datetime.

    Accepted: ``YYYY-MM-DDTHH:MM[:SS[.f]]`` with ``Z``, a UTC offset or no
    zone (read as UTC). A date without a time, or malformed text, is refused,
    so ``2020-01-01`` cannot stand in for midnight; a naive and a ``Z`` stamp
    of the same instant compare equal after normalisation.
    """
    if not isinstance(text, str) or not _FULL_TIMESTAMP.match(text.strip()):
        raise RegionalMetoceanError(f"{what} timestamp must hold a date and a time, got {text!r}")
    try:
        stamp = datetime.fromisoformat(text.strip().replace("Z", "+00:00"))
    except ValueError as exc:
        raise RegionalMetoceanError(f"invalid {what} timestamp {text!r}") from exc
    if stamp.tzinfo is None:
        return stamp.replace(tzinfo=timezone.utc)
    return stamp.astimezone(timezone.utc)


def _hourly_wind(path: str | Path) -> Iterable[tuple[datetime, float, float | None]]:
    seen = set()
    with gzip.open(Path(path), "rt", encoding="utf-8", newline="") as handle:
        for row in csv.DictReader(handle):
            if row["wspd_ms"] == "":
                continue
            try:
                stamp = _utc_stamp(row["time_utc"], "hourly wind")
                speed = float(row["wspd_ms"])
                bearing = float(row["wdir_deg"]) if row["wdir_deg"] != "" else None
            except ValueError as exc:
                raise RegionalMetoceanError("invalid hourly wind timestamp or value") from exc
            if stamp in seen:
                raise RegionalMetoceanError("duplicate hourly wind timestamp")
            seen.add(stamp)
            if not math.isfinite(speed) or speed < 0:
                raise RegionalMetoceanError("wind speeds must be finite and non-negative")
            if bearing is not None and not 0 <= bearing <= 360:
                raise RegionalMetoceanError("directions must contain bearings from 0 to 360 degrees")
            yield stamp, speed, bearing


def _sector_shares(directions: list[float], n_sectors: int) -> list[float]:
    from digitalmodel.wind_energy.resource import sector_frequencies

    shares = sector_frequencies(directions, n_sectors)
    # Four-place rounding can accumulate more than the catalogue's 0.001 tolerance.
    if n_sectors > 20:
        return shares.tolist()
    return [round(float(f), 4) for f in shares]


def compute_wind_resource(path: str | Path = ISD_44008, n_sectors: int = 12) -> dict[str, Any]:
    """Long-term statistics of an hourly wind series (``time_utc, wspd_ms, wdir_deg`` columns).

    Every hour with a speed counts, calms (0 m/s) included, for the mean,
    standard deviation and the method-of-moments Weibull. The maximum
    likelihood Weibull is fitted to the non-calm hours only (it cannot take a
    zero speed); the calm share is reported beside it. Direction sectors are
    centred on north and count the hours that carry a direction. Frequencies retain full
    precision above 20 sectors.
    """
    speeds, directions, years = [], [], set()
    for stamp, speed, bearing in _hourly_wind(path):
        speeds.append(speed)
        years.add(stamp.year)
        if bearing is not None:
            directions.append(bearing)
    return _wind_statistics(speeds, directions, years, n_sectors, hours_per_sample=1)


def _joint_bin(value: float, edges: list[float], label: str) -> int:
    if not math.isfinite(value) or value < edges[0] or value >= edges[-1]:
        raise RegionalMetoceanError(
            f"{label} {value} lies outside the bin edges [{edges[0]}, {edges[-1]})")
    return max(i for i, edge in enumerate(edges[:-1]) if value >= edge)


def _joint_series(handle: Iterable[str], column: str) -> dict[datetime, float]:
    values = {}
    seen = set()
    for row in csv.DictReader(handle):
        stamp = _utc_stamp(row["time_utc"], column)
        if stamp.minute or stamp.second or stamp.microsecond:
            raise RegionalMetoceanError(f"{column} timestamp must be on a UTC hour")
        if stamp in seen:
            raise RegionalMetoceanError(f"duplicate {column} timestamp {stamp}")
        seen.add(stamp)
        if row[column] == "":
            continue
        try:
            value = float(row[column])
        except (TypeError, ValueError) as exc:
            raise RegionalMetoceanError(f"invalid {column} at {stamp}") from exc
        if not math.isfinite(value):
            raise RegionalMetoceanError(f"{column} must be finite at {stamp}")
        values[stamp] = value
    return values


def compute_joint_wind_wave(
    wind_path: str | Path,
    wave_path: str | Path,
    wspd_edges_m_s: Iterable[float],
    hs_edges_m: Iterable[float],
) -> dict[str, Any]:
    """Joint counts of hourly wind speed and Hs, paired on the ``time_utc`` key.

    ``wind_path`` is an hourly gzip CSV with ``time_utc, wspd_ms`` (the
    ``isd_hourly_csv_gz`` layout); ``wave_path`` a plain CSV with
    ``time_utc, hs_m`` (the ``data/wave_scatter/series`` layout). An hour counts
    when both values are present. Each timestamp must identify a unique UTC
    hour in its file. Nonblank measurements must be finite. Bins are ``[edge_i, edge_i+1)``; a value
    outside the outer edges is refused, not dropped. ``pearson_r`` is the
    linear correlation of the paired values, to four decimals.
    """
    wspd_edges = _joint_edges(wspd_edges_m_s, "wind speed")
    hs_edges = _joint_edges(hs_edges_m, "Hs")
    with gzip.open(Path(wind_path), "rt", encoding="utf-8", newline="") as handle:
        wind = _joint_series(handle, "wspd_ms")
    with open(Path(wave_path), encoding="utf-8", newline="") as handle:
        wave = _joint_series(handle, "hs_m")
    keys = sorted(set(wind) & set(wave))
    counts = [[0] * (len(hs_edges) - 1) for _ in range(len(wspd_edges) - 1)]
    for key in keys:
        counts[_joint_bin(wind[key], wspd_edges, "wind speed")][
            _joint_bin(wave[key], hs_edges, "Hs")] += 1
    if len(keys) < 2:
        raise RegionalMetoceanError("a joint table needs at least two paired hours")
    u = [wind[k] for k in keys]
    v = [wave[k] for k in keys]
    if min(u) == max(u) or min(v) == max(v):
        raise RegionalMetoceanError(
            "pearson_r is undefined: the paired wind speeds or Hs values do not vary")
    mu, mv = sum(u) / len(u), sum(v) / len(v)
    suv = sum((a - mu) * (b - mv) for a, b in zip(u, v))
    suu = sum((a - mu) ** 2 for a in u)
    svv = sum((b - mv) ** 2 for b in v)
    return {
        "wspd_edges_m_s": wspd_edges,
        "hs_edges_m": hs_edges,
        "joint_hours": len(keys),
        "wind_only_hours": len(wind) - len(keys),
        "wave_only_hours": len(wave) - len(keys),
        "pearson_r": round(suv / math.sqrt(suu * svv), 4),
        "counts": counts,
    }


def check_joint_wind_wave(catalogue: RegionalMetocean | None = None) -> list[str]:
    """Regions whose stored joint wind-wave table differs from a recomputation."""
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    drifted = []
    for rid, region in catalogue.regions.items():
        joint = region.get("joint_wind_wave")
        if joint is None:
            continue
        computed = compute_joint_wind_wave(_ROOT / joint["wind_series_file"],
                                           _ROOT / joint["wave_series_file"],
                                           joint["wspd_edges_m_s"], joint["hs_edges_m"])
        if any(joint[key] != value for key, value in computed.items()):
            drifted.append(rid)
    return drifted


def summarise_daily_wind_file(path: str | Path, n_sectors: int = 12) -> dict[str, Any]:
    """Wind statistics from a GTMBA daily wind CSV (ERDDAP ``pmelTaoDyW``).

    Reads the tabledap CSV response (columns ``time``, ``WU_422``, ``WV_423``,
    ``WS_401`` in m/s and ``QWS_5401``, ``QWD_5410``; the second line holds the
    units). Only quality codes 1 to 3 are used, as the ``QWS_5401`` and
    ``QWD_5410`` descriptions advise. ``WD_410`` is the direction the wind
    blows toward (it equals ``atan2(WU_422, WV_423)``), so the sectors use the
    direction the wind blows from, ``atan2(-WU_422, -WV_423)``, as the hourly
    ISD series do. Each daily mean counts as 24 record hours; the statistics
    describe daily means, which smooth hourly peaks and gusts. The held format
    uses noon UTC stamps and 0.1 m/s precision. Calm vectors have no bearing.
    As for hourly wind, n_sectors is an integer from 1 to 10,000.
    """
    speeds, directions, days = [], [], set()
    with Path(path).open("r", encoding="utf-8", newline="") as handle:
        rows = csv.DictReader(handle)
        units = next(rows, {})
        if units.get("time") != "UTC" or any(
            units.get(key) != "m s-1" for key in ("WU_422", "WV_423", "WS_401")
        ):
            raise RegionalMetoceanError("expected ERDDAP wind units in UTC and m s-1")
        for row in rows:
            if float(row["QWS_5401"]) not in (1, 2, 3):
                continue
            day = datetime.strptime(row["time"], "%Y-%m-%dT12:00:00Z").date()
            if day in days:
                raise RegionalMetoceanError(f"duplicate daily wind speed for {day}")
            days.add(day)
            speed = float(row["WS_401"])
            speeds.append(speed)
            if float(row["QWD_5410"]) in (1, 2, 3):
                u, v = float(row["WU_422"]), float(row["WV_423"])
                # Each printed component and speed can round by 0.05 m/s.
                if not math.isclose(math.hypot(u, v), speed, rel_tol=0.0,
                                    abs_tol=0.05 * (1 + math.sqrt(2))):
                    raise RegionalMetoceanError(f"{day}: WU_422 and WV_423 disagree with WS_401")
                if speed > 0 and (u or v):
                    directions.append(math.degrees(math.atan2(-u, -v)) % 360.0)
    years = {day.year for day in days}
    return _wind_statistics(speeds, directions, years, n_sectors, hours_per_sample=24)


def _wind_statistics(
    speeds: list[float], directions: list[float], years: set[int], n_sectors: int,
    *, hours_per_sample: int,
) -> dict[str, Any]:
    from digitalmodel.wind_energy.resource import (
        fit_weibull_mle,
        fit_weibull_moments,
    )

    if type(hours_per_sample) is not int or hours_per_sample not in (1, 24):
        raise RegionalMetoceanError("hours_per_sample must be 1 or 24")
    if not years or any(type(y) is not int or not 1900 <= y <= 9999 for y in years):
        raise RegionalMetoceanError("years must contain calendar years from 1900 onwards")
    # At four decimal places a uniform sector share is 0.0001 for 10,000 sectors.
    if type(n_sectors) is not int or not 1 <= n_sectors <= 10_000:
        raise RegionalMetoceanError("n_sectors must be an integer from 1 to 10000")
    speed_values = validate.non_negative_values("speeds", speeds)
    bearings = validate.non_negative_values("directions", directions)
    if bearings.ndim != 1 or not bearings.size or (bearings > 360).any():
        raise RegionalMetoceanError("directions must contain bearings from 0 to 360 degrees")
    positive = speed_values[speed_values > 0]
    if speed_values.ndim != 1 or positive.size < 2 or positive.min() == positive.max():
        raise RegionalMetoceanError("the wind series needs two distinct positive speeds")
    try:
        with np.errstate(over="raise", invalid="raise", divide="raise"):
            mle = fit_weibull_mle(speed_values)
            moments = fit_weibull_moments(speed_values)
    except ArithmeticError as exc:
        raise RegionalMetoceanError("speeds outside the Weibull fit range") from exc
    mean = sum(speeds) / len(speeds)
    std = math.sqrt(sum((u - mean) ** 2 for u in speeds) / len(speeds))
    # The moments solver uses a finite search interval. A clipped shape
    # need not reproduce the observed spread. See scipy.stats.weibull_min
    # for the two-parameter raw moments with location fixed at zero.
    fitted_std = moments.A * math.sqrt(math.gamma(1 + 2 / moments.k)
                                      - math.gamma(1 + 1 / moments.k) ** 2)
    if not math.isclose(std, fitted_std, rel_tol=0.01):
        raise RegionalMetoceanError("speeds outside the Weibull moments fit range")
    if any(not math.isfinite(x) or round(float(x), 3) <= 0 for x in (mean, std, mle.A, moments.A)):
        raise RegionalMetoceanError("speeds cannot be represented at catalogue precision")
    return {
        "years_used": sorted(years),
        "record_hours": len(speeds) * hours_per_sample,
        "calm_hours": sum(1 for u in speeds if u == 0.0) * hours_per_sample,
        "mean_m_s": round(mean, 3),
        "std_m_s": round(std, 3),
        "max_m_s": round(max(speeds), 3),
        "weibull_mle_non_calm": {"k": round(float(mle.k), 4), "scale_m_s": round(float(mle.A), 3)},
        "weibull_moments_all": {"k": round(float(moments.k), 4),
                                "scale_m_s": round(float(moments.A), 3)},
        "direction_sector_count": n_sectors,
        "sector_frequencies": _sector_shares(directions, n_sectors),
    }


def compute_monthly_wind(path: str | Path, n_sectors: int = 12) -> dict[str, list]:
    """Calendar-month statistics of an hourly wind series (``time_utc, wspd_ms, wdir_deg`` columns).

    Every hour with a speed counts, calms included, in the month of its UTC
    time stamp, pooled over all years of the series. Returns 12-entry lists
    (January first) of ``record_hours``, ``mean_m_s`` (3 decimals) and
    ``max_m_s``; and ``direction_hours`` with ``sector_frequencies`` (one row of
    ``n_sectors`` fractions per month, 4 decimals, sectors centred on north as in
    :func:`compute_wind_resource`) over the hours that also carry a direction.
    A month with no hours, or no direction, is refused: its values are not
    established.
    """
    hours, sums, peaks = [0] * 12, [0.0] * 12, [0.0] * 12
    directions: list[list[float]] = [[] for _ in range(12)]
    for stamp, speed, bearing in _hourly_wind(path):
        month = stamp.month - 1
        hours[month] += 1
        sums[month] += speed
        peaks[month] = max(peaks[month], speed)
        if bearing is not None:
            directions[month].append(bearing)
    empty = [i + 1 for i, h in enumerate(hours) if h == 0]
    if empty:
        raise RegionalMetoceanError(f"no hours in month(s) {empty} of {Path(path).name}")
    undirected = [i + 1 for i, d in enumerate(directions) if not d]
    if undirected:
        raise RegionalMetoceanError(f"no direction in month(s) {undirected} of {Path(path).name}")
    return {
        "record_hours": hours,
        "mean_m_s": [round(total / h, 3) for total, h in zip(sums, hours)],
        "max_m_s": [round(peak, 3) for peak in peaks],
        "direction_hours": [len(d) for d in directions],
        "sector_frequencies": [_sector_shares(d, n_sectors) for d in directions],
    }


def _region(catalogue: RegionalMetocean, region_id: str) -> Mapping[str, Any]:
    if region_id not in catalogue.regions:
        gap = catalogue.not_established.get(region_id)
        raise RegionalMetoceanError(
            f"unknown region {region_id!r}" + (f" ({NOT_ESTABLISHED}: {gap})" if gap else ""))
    return catalogue.regions[region_id]


def _region_ids(values: Any) -> list[str]:
    """Region ids: a non-empty list (or other non-text iterable) of unique strings."""
    if isinstance(values, (str, bytes)) or values is None:
        raise RegionalMetoceanError("region_ids must be a list of region id strings")
    try:
        ids = list(values)
    except TypeError:
        raise RegionalMetoceanError("region_ids must be a list of region id strings") from None
    if not ids:
        raise RegionalMetoceanError("region_ids must not be empty")
    if any(not isinstance(rid, str) for rid in ids):
        raise RegionalMetoceanError("region_ids must be a list of region id strings")
    if len(set(ids)) != len(ids):
        raise RegionalMetoceanError("region_ids holds a duplicate region")
    return ids


def _return_period(value: Any, name: str = "return_period_years") -> int:
    """A finite positive integral number of years (Python or NumPy real scalar)."""
    try:
        number = validate.positive(name, value)
    except (TypeError, ValueError):
        raise RegionalMetoceanError(
            f"{name} must be a finite positive whole number of years, got {value!r}") from None
    if not number.is_integer() or value != int(number):
        raise RegionalMetoceanError(
            f"{name} must be a whole number of years, got {value!r}")
    return int(number)


NON_PUBLISHER_COPY = ("assumed: value taken from a non-publisher copy of the source, "
                      "not checked against a publisher copy")


def _citation(source: Mapping[str, Any]) -> str:
    citation = f"{source['title']} ({source['edition_or_date']})"
    if source.get("status"):
        citation += f"; status: {source['status']}"
    return citation


def extreme_values(
    catalogue: RegionalMetocean, region_id: str, return_period_years: int
) -> dict[str, dict[str, Any]]:
    """Listed extremes of one region and return period, each with its citation.

    Domain: ``catalogue`` from :func:`load_regional_metocean`; ``region_id`` a
    region id string of the catalogue; ``return_period_years`` a finite
    positive whole number (a Python or NumPy integer or integral float,
    checked with :func:`digitalmodel.common.validate.positive`) that the
    region lists. Booleans, NaN, None, text, complex, time and masked values
    are refused. The returned ``return_period_years`` is a Python ``int``.

    Each entry carries ``basis_status``: the region's status when it has one
    (for example ``assumed: ...`` when the source table was not re-read),
    otherwise ``cited``. ``cited`` names the source and table; it does not say
    the value was checked against a publisher copy. Where ``sources.yml``
    records ``publisher_copy_checked: false`` (API 2INT-MET), each entry also
    carries ``source_copy``, the text that says so.
    """
    if not isinstance(catalogue, RegionalMetocean):
        raise RegionalMetoceanError("catalogue must come from load_regional_metocean")
    if not isinstance(region_id, str):
        raise RegionalMetoceanError(f"region_id must be text, got {region_id!r}")
    return_period_years = _return_period(return_period_years)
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
    citation = _citation(source)
    copy_note = (NON_PUBLISHER_COPY if source.get("publisher_copy_checked") is False
                 else None)
    values = {}
    for key, series in region["extremes"].items():
        entry = {"value": series[index], "unit": catalogue.units[key],
                 "citation": citation, "locator": region["locator"],
                 "return_period_years": return_period_years,
                 "basis_status": region.get("basis_status", "cited")}
        if copy_note:
            entry["source_copy"] = copy_note
        if series[index] is None:
            entry["value"] = NOT_ESTABLISHED
            entry["reason"] = (f"{region['locator']} gives no {return_period_years}-year "
                               f"value of {key}")
        values[key] = entry
    return values


def _positive_values(name: str, values: Any) -> list[float]:
    """A non-empty one-dimensional sequence of unique finite positive numbers.

    Checked with :func:`digitalmodel.common.validate.finite_values`, which
    refuses booleans, masked entries, NaN, None, time, complex and text
    values; a scalar, a bare string or a nested list is refused here.
    """
    if values is None or isinstance(values, (str, bytes)):
        raise RegionalMetoceanError(f"{name} must be a list of numbers")
    if not isinstance(values, np.ndarray):
        try:
            values = list(values)
        except TypeError:
            raise RegionalMetoceanError(f"{name} must be a list of numbers") from None
    try:
        numbers = validate.finite_values(name, values)
    except ValueError:
        raise RegionalMetoceanError(f"{name} must be finite positive numbers") from None
    if numbers.ndim != 1:
        raise RegionalMetoceanError(f"{name} must be a flat list of numbers")
    if numbers.size == 0:
        raise RegionalMetoceanError(f"{name} must not be empty")
    if (numbers <= 0).any():
        raise RegionalMetoceanError(f"{name} must be finite positive numbers")
    items = [float(x) for x in numbers]
    if len(set(items)) != len(items):
        raise RegionalMetoceanError(f"{name} holds a duplicate value")
    return items


def _depth_label(depth: float) -> str:
    """Shortest text that round-trips to ``depth``: ids never collide."""
    text = repr(depth)
    return text[:-2] if text.endswith(".0") else text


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

    Domain: ``region_ids`` a non-empty list of unique region id strings (a
    bare string is refused); ``return_periods_years`` a non-empty list or
    array of unique finite positive whole numbers that each region lists;
    ``water_depths_m`` a non-empty list or array of unique finite positive
    numbers. Python and NumPy integers and floats are accepted. Booleans,
    masked entries, NaN, None, time, complex and text values are refused
    (:func:`digitalmodel.common.validate.finite_values`). Duplicates are
    refused, so every ``case_id`` is unique: the depth in the id is the
    shortest text that reads back as the same float.

    Returns:
        One dict per case with ``case_id``, ``environment`` (water depth and
        wave, wind and current values with citation), ``load_case``,
        ``method`` and ``not_covered``.
    """
    catalogue = catalogue if catalogue is not None else load_regional_metocean()
    if not isinstance(catalogue, RegionalMetocean):
        raise RegionalMetoceanError("catalogue must come from load_regional_metocean")
    ids = _region_ids(region_ids)
    regions = {rid: _region(catalogue, rid) for rid in ids}
    periods = [_return_period(p, "return_periods_years")
               for p in _positive_values("return_periods_years", return_periods_years)]
    depths = _positive_values("water_depths_m", water_depths_m)
    cases = []
    for rid, period, depth in itertools.product(ids, periods, depths):
        region = regions[rid]
        values = extreme_values(catalogue, rid, period)
        environment: dict[str, Any] = {"water_depth_m": depth,
                                       "water_depth_source": "caller input"}
        for component, keys in COMPONENTS.items():
            minimum = region["applicability"][f"{component}_min_water_depth_m"]
            maximum = region["applicability"].get("max_water_depth_m")
            status = region.get("applicability_status")
            note = f"; {status}" if status else ""
            block = {}
            for key in keys:
                if key not in values:
                    continue
                if depth < minimum:
                    block[key] = {"value": NOT_ESTABLISHED, "unit": values[key]["unit"],
                                  "reason": f"{region['locator']} lists {component} values for "
                                            f"water depth >= {minimum:g} m only{note}"}
                elif maximum is not None and depth > maximum:
                    block[key] = {"value": NOT_ESTABLISHED, "unit": values[key]["unit"],
                                  "reason": f"{region['locator']} gives site values for "
                                            f"water depth {minimum:g} m to {maximum:g} m only"
                                            f"{note}"}
                else:
                    block[key] = values[key]
            environment[component] = block
        cases.append({
            "case_id": f"{rid}-rp{period}-wd{_depth_label(depth)}",
            "environment": environment,
            "load_case": {"region": rid, "return_period_years": period,
                          "combination": "independent extremes"},
            "method": METHOD,
            "not_covered": ("directions, associated values, surge and current profile: "
                            + region["not_established"]
                            + (f"; source status: {catalogue.sources[region['citation_id']]['status']}"
                               if catalogue.sources[region["citation_id"]].get("status") else "")),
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
        series_format = wind.get("series_format", "isd_hourly_csv_gz")
        if series_format == "gtmba_erddap_daily_wind":
            if "monthly" in wind:
                raise RegionalMetoceanError(f"{rid}: monthly wind requires hourly data")
            computed = summarise_daily_wind_file(path, wind["direction_sector_count"])
        elif series_format == "isd_hourly_csv_gz":
            computed = compute_wind_resource(path, wind["direction_sector_count"])
            if "monthly" in wind:
                computed["monthly"] = compute_monthly_wind(path, wind["direction_sector_count"])
        else:
            raise RegionalMetoceanError(f"{rid}: unknown wind series_format")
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
    drifted = check_joint_wind_wave()
    if drifted:
        print("joint wind-wave tables differ from the series: " + ", ".join(drifted))
        return 1
    print("regional metocean: dataset valid; wind statistics and joint tables match their series")
    return 0


if __name__ == "__main__":
    sys.exit(main())
