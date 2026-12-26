# ABOUTME: Standard seawater density and viscosity by temperature from data/seawater_properties (#7314).
# ABOUTME: Looks up ITTC 7.5-02-01-03 (2011) Table 3 and Appendix B rows and expands them into water blocks.
"""Standard seawater properties for analysis inputs (#7314).

``seawater_at`` returns the ITTC 7.5-02-01-03 (2011, rev. 02) row for one
tabulated temperature at absolute salinity 35.16504 g/kg: Table 3 for 1 to
30 degC and the whole-degree rows of Appendix B for 31 to 50 degC, both in
1 degC steps. A temperature that is not a row is ``not established`` here:
the tables are not interpolated, and the other 0.1 degC rows of Appendix B
are not held.

``seawater_at_salinity`` returns the Table 4 row at 15 degC for one tabulated
absolute salinity (10 to 40 g/kg in 1 g/kg steps). Other salinities, and other
salinities at temperatures other than 15 degC, are ``not established``.

``seawater_environment_cases`` expands temperatures and water depths into
solver-neutral case specs with an ``environment.water`` block. The water
properties are uniform over the depth.

For depth-varying water, use ``seawater_profile_at`` or ``seawater_profile_cases``.
These are GSW-Python v3.6.23 reference casts, separate from the ITTC tables.
Site suitability and viscosity for these casts are not established.

``marine_growth_at`` returns the DNV-RP-C205 (2010) Sec. 6.7.4.2 thickness and
density, given there for lack of site-specific data (after NORSOK N-003), for
latitudes 56 to 72 deg N. Other latitudes, elevations above +2 m and the
shared band edge at 59 deg N are ``not established``.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence, Sized
from copy import deepcopy
from itertools import product
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common.validate import finite
from digitalmodel.data_systems.engineering_databases import (
    load_marine_growth,
    load_seawater_properties,
    load_seawater_profiles,
)

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "seawater_properties"
DEFAULT_PROFILES = DEFAULT_CATALOGUE.parent / "seawater_profiles"
DEFAULT_MARINE_GROWTH_CATALOGUE = DEFAULT_CATALOGUE.parent / "marine_growth"
MARINE_GROWTH_SOURCE = "DNV-RP-C205 (2010) Sec. 6.7.4.2"
NOT_ESTABLISHED = "not established"
SOURCE = "ITTC 7.5-02-01-03 (2011) Table 3"
APPENDIX_B_SOURCE = "ITTC 7.5-02-01-03 (2011) Appendix B"
_TEMPERATURE_TABLES = ("Table 3", "Appendix B")
SALINITY_SOURCE = "ITTC 7.5-02-01-03 (2011) Table 4"
_FIELDS = (
    "temperature_c", "absolute_salinity_g_kg", "density_kg_m3",
    "dynamic_viscosity_pa_s", "kinematic_viscosity_m2_s", "vapour_pressure_mpa",
)


def _number(name: str, value: object) -> float:
    try:
        return finite(name, value)
    except TypeError as exc:
        # The catalogue API reports invalid inputs as ValueError.
        raise ValueError(str(exc)) from exc


def _axis(name: str, values: object) -> None:
    # Arrays and Series implement the sequence protocol without registering as Sequence.
    if (
        isinstance(values, (str, bytes, bytearray, Mapping))
        or not isinstance(values, Sized)
        or not hasattr(values, "__getitem__")
        or getattr(values, "ndim", 1) != 1
        or len(values) == 0
    ):
        raise ValueError(f"{name} must be a non-empty one-dimensional sequence")


def _tag(value: float) -> str:
    """Write ``value`` with ``:g`` when that reads back exactly, else with ``repr``."""
    text = f"{float(value):g}"
    return text if float(text) == float(value) else repr(float(value))


def seawater_at(temperature_c: float, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Return the Table 3 or Appendix B row at ``temperature_c`` (degC), with its citation.

    Raises:
        ValueError: The temperature is not a tabulated row (not established).
    """
    temperature_c = _number("temperature_c", temperature_c)
    for table in _TEMPERATURE_TABLES:
        for row in load_seawater_properties(directory, table=table):
            if row["temperature_c"] == temperature_c:
                return row
    raise ValueError(
        f"seawater properties at {temperature_c} degC: {NOT_ESTABLISHED} in "
        f"data/seawater_properties ({SOURCE} rows are 1 to 30 degC and "
        f"{APPENDIX_B_SOURCE} rows 31 to 50 degC, in 1 degC steps)"
    )


def seawater_at_salinity(
    absolute_salinity_g_kg: float, directory: str | Path = DEFAULT_CATALOGUE
) -> dict[str, Any]:
    """Return the Table 4 row (15 degC) at ``absolute_salinity_g_kg`` (g/kg), with its citation.

    Raises:
        ValueError: The salinity is not a tabulated row (not established).
    """
    absolute_salinity_g_kg = _number("absolute_salinity_g_kg", absolute_salinity_g_kg)
    for row in load_seawater_properties(directory, table="Table 4"):
        if row["absolute_salinity_g_kg"] == absolute_salinity_g_kg:
            return row
    raise ValueError(
        f"seawater properties at {absolute_salinity_g_kg} g/kg: {NOT_ESTABLISHED} in "
        f"data/seawater_properties ({SALINITY_SOURCE} rows are 10 to 40 g/kg in 1 g/kg "
        "steps at 15 degC)"
    )


def seawater_environment_cases(
    temperatures_c: Sequence[float] | np.ndarray,
    water_depths_m: Sequence[float] | np.ndarray,
    directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand temperatures x water depths into solver-neutral case specs.

    Each case carries ``environment.water`` with the depth, the Table 3 or
    Appendix B properties at that temperature and the source locator of
    that row's table. Cases run in
    temperature order, then depth order. ``case_id`` is
    ``sw-t<temperature>-d<depth>`` with each number written exactly, so
    distinct depths (for example 100.1 and 100.4 m) give distinct IDs; a
    matrix whose IDs repeat (a repeated input) is refused.
    """
    _axis("temperatures_c", temperatures_c)
    _axis("water_depths_m", water_depths_m)
    depths = [_number("water_depths_m", depth) for depth in water_depths_m]
    if any(depth <= 0 for depth in depths):
        raise ValueError("water depth must be positive")
    cases = []
    for temperature, depth in product(temperatures_c, depths):
        row = seawater_at(temperature, directory)
        source = f"ITTC 7.5-02-01-03 (2011) {row['citation']['table']}"
        water = {"depth_m": depth, **{key: row[key] for key in _FIELDS}, "source": source}
        cases.append({
            "case_id": f"sw-t{_tag(temperature)}-d{_tag(depth)}",
            "environment": {"water": water},
        })
    ids = [case["case_id"] for case in cases]
    if len(set(ids)) != len(ids):
        raise ValueError("temperatures and water depths must not repeat")
    return cases


def marine_growth_at(
    latitude_deg: float,
    elevation_m: float,
    directory: str | Path = DEFAULT_MARINE_GROWTH_CATALOGUE,
) -> dict[str, Any]:
    """Return the marine growth row at a latitude (deg N) and elevation (m, still water level 0).

    A zone holds its top and bottom elevations ("+2 to -40 m" holds -40 m;
    "below -40 m" starts under it). A latitude on an edge shared by two bands
    matches both and is not established.

    Raises:
        ValueError: No single row holds the point (not established).
    """
    latitude_deg = _number("latitude_deg", latitude_deg)
    elevation_m = _number("elevation_m", elevation_m)
    rows = load_marine_growth(directory)
    band_top: dict[tuple[float, float], float] = {}
    for row in rows:
        band = (row["latitude_min_deg"], row["latitude_max_deg"])
        band_top[band] = max(band_top.get(band, row["top_elevation_m"]), row["top_elevation_m"])
    matches = []
    for row in rows:
        band = (row["latitude_min_deg"], row["latitude_max_deg"])
        if not band[0] <= latitude_deg <= band[1]:
            continue
        top, bottom = row["top_elevation_m"], row["bottom_elevation_m"]
        # Only the topmost zone holds its top edge; each zone holds its bottom edge.
        below_top = elevation_m <= top if top == band_top[band] else elevation_m < top
        if below_top and (bottom is None or elevation_m >= bottom):
            matches.append(row)
    if len(matches) != 1:
        raise ValueError(
            f"marine growth at {latitude_deg} deg N, {elevation_m} m: {NOT_ESTABLISHED} in "
            f"data/marine_growth ({MARINE_GROWTH_SOURCE} covers 56-59 and 59-72 deg N, "
            "+2 m down to the seabed)"
        )
    return matches[0]


def _cast(rows: list[dict[str, Any]], region: str) -> dict[str, Any]:
    if isinstance(region, str):
        for row in rows:
            if region == row["id"]:
                return row
    raise ValueError(f"region {NOT_ESTABLISHED} in data/seawater_profiles")


def seawater_profile_at(
    region: str, depth_m: float, directory: str | Path = DEFAULT_PROFILES
) -> dict[str, Any]:
    """Return the cited GSW level at an exact catalogue depth (m below surface).

    Region IDs label reference casts. No interpolation or extrapolation.
    Depth = -z_from_p, density = rho_t_exact (TEOS-10, 2010, Eq. 3.32.3 and §2.8).
    """
    depth_m = _number("depth_m", depth_m)
    cast = _cast(load_seawater_profiles(directory), region)
    for level in cast.pop("levels"):
        if level["depth_m"] == depth_m:
            return {**cast, **level, "site_applicability": NOT_ESTABLISHED}
    raise ValueError(f"depth_m {NOT_ESTABLISHED} for {region}")


def seawater_profile_cases(
    regions: Sequence[str] | np.ndarray,
    end_pressures_dbar: Sequence[float] | np.ndarray,
    directory: str | Path = DEFAULT_PROFILES,
) -> list[dict[str, Any]]:
    """Expand regions × last sea pressures into YAML-ready environment cases.

    Retain all levels from the surface to the specified positive pressure.
    A common pressure gives different depths in different casts. These are
    profile limits. Seabed depth and site suitability are not established.
    """
    _axis("regions", regions)
    _axis("end_pressures_dbar", end_pressures_dbar)
    rows = load_seawater_profiles(directory)
    cases = []
    seen = set()
    for region, pressure in product(regions, end_pressures_dbar):
        cast = _cast(rows, region)
        pressure = _number("end_pressures_dbar", pressure)
        levels = cast["levels"]
        for index, level in enumerate(levels):
            if pressure > 0 and level["sea_pressure_dbar"] == pressure:
                break
        else:
            raise ValueError(f"end_pressures_dbar {NOT_ESTABLISHED} for {region}")
        case_id = f"sw-{region}-p{_tag(pressure)}"
        if case_id in seen:
            raise ValueError("regions and end pressures must not repeat")
        seen.add(case_id)
        water = deepcopy({**cast, "levels": levels[:index + 1]})
        water["profile_end_depth_m"] = level["depth_m"]
        water["site_applicability"] = NOT_ESTABLISHED
        cases.append({"case_id": case_id, "environment": {"water": water}})
    return cases
