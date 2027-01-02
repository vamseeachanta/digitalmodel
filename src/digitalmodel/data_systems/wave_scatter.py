# ABOUTME: Hs-Tp wave scatter diagrams counted from free buoy records, NDBC and WA DoT (#7313).
# ABOUTME: Record length and gaps, Hs and Tp by direction, cited loader, solver-neutral sea-state cases.
"""Wave scatter diagrams computed from free buoy records (#7313).

``count_scatter`` bins hourly significant wave height ``Hs`` and peak period
``Tp`` into a two-dimensional count table. Bins are left-closed,
``[edge_i, edge_i+1)``; a value outside the outer edges is refused, not dropped,
so the table total always equals the number of hours with both values.
Counting basis: NIST/SEMATECH e-Handbook of Statistical Methods (2012),
section 1.3.3.14, histogram:
https://www.itl.nist.gov/div898/handbook/eda/section3/histogra.htm

``count_direction_table`` counts Hs by 30-degree MWD sector, and
``count_tp_direction_table`` counts Tp (DPD) by the same sectors. NDBC defines
MWD as the direction from which the waves at the dominant period come
(Measurement Descriptions and Units, https://www.ndbc.noaa.gov/faq/measdes.shtml),
so a row's ``wave_direction_tp`` pairs the DPD and MWD of one record.

``record_summary`` gives the record length, the hours with both values, and
the gaps: maximal runs of consecutive hours without a valid ``Hs``-``Tp`` pair.

``build_record`` computes one catalogue row from the hourly NDBC file held in
this repository (``src/digitalmodel/wind_energy/data/ndbc_44008_2023_hourly.csv.gz``,
processing described in that folder's ``SOURCES.md``). ``python -m
digitalmodel.data_systems.wave_scatter`` rewrites ``data/wave_scatter/data.json``
from it, so the catalogue is reproducible from the committed record.

NDBC ``DPD`` is the dominant wave period, "the period with the maximum wave
energy" (NDBC, Measurement Descriptions and Units,
https://www.ndbc.noaa.gov/faq/measdes.shtml), that is the spectral peak period
``Tp``. It is reported at the centre of a spectral frequency band, so ``Tp``
takes discrete values (7.14, 7.69, 8.33, 9.09, 10.0 s, ...) and a 1 s ``Tp``
bin may hold no value or two band centres. The table records the bins as
counted; it does not redistribute counts between bins.

``sea_state_cases`` writes each non-empty bin as a solver-neutral case spec
(``digitalmodel.parametrics.case_spec``) with its occurrence probability;
``expand_matrix`` varies caller-chosen axes over those cases.

A multi-year row, ``dotwa-rottnest-island-02-2005-2010``, comes from the WA
Department of Transport Rottnest Island 02 Waverider (48 m water depth,
2005-2010, CC BY 4.0 via the AODN). Its hourly extract is held in
``data/wave_scatter/series`` and was built by
``scripts/data/dotwa_wave_hourly.py`` (good QC flag only, first sample of each
UTC hour). Its period is the spectral peak period ``WPPE``; its Tp edges run
to 23 s because the record holds swell periods above 18 s.
``build_dotwa_rottnest_record`` rebuilds that row.

A second DoT row, ``dotwa-exmouth-2006-2009``, comes from the Exmouth
Waverider off North West Cape (54 m water depth, 2006-10-03 to 2009-08-17,
four delayed-mode files, same extract rules and Tp edges);
``build_dotwa_exmouth_record`` rebuilds it.

A ten-year DoT row, ``dotwa-cape-naturaliste-02-2011-2020``, comes from the
Cape Naturaliste 02 Directional Waverider MK III off south-west Western
Australia (50 m water depth, UTC calendar years 2011 to 2020, eleven
delayed-mode files). Its hourly extract is held in ``data/wave_scatter/series``. The extract
skips samples with a zero peak period (32 in the ten years: WPPE 0.0 carries
flag 1 in the source files). Its Tp edges run from 1 to 30 s because the record
holds two hours at WPPE 1.96 s and two at 25.0 and 28.57 s; the table records
them as counted. ``build_dotwa_cape_naturaliste_record`` rebuilds it.

A five-year row of the same buoy, ``dotwa-cape-naturaliste-02-2005-2009``,
counts the Datawell Waverider FL years (UTC calendar years 2005 to 2009, six
delayed-mode files, same extract rules). Its Tp edges run from 2 to 23 s
because the record holds WPPE from 3.79 to 22.86 s.
``build_dotwa_cape_naturaliste_2005_2009_record`` rebuilds it.

A ten-year DoT row on the south coast of Western Australia,
``dotwa-albany-04-2011-2020``, comes from the Albany 04 Directional Waverider
MK III (60 m water depth, UTC calendar years 2011 to 2020, eleven delayed-mode
files, same extract rules and the same 1 to 30 s Tp edges: the record holds
WPPE 25.0 and 28.57 s). ``build_dotwa_albany_record`` rebuilds it.

A five-year NDBC row, ``ndbc-44008-2019-2023``, comes from the historical
stdmet files of buoy 44008, 2019 to 2023. Its hourly extract is held in
``data/wave_scatter/series`` and was built by
``scripts/data/ndbc_stdmet_wave_hourly.py`` (the record with WVHT and DPD
nearest each top of hour within 30 minutes; this rule reproduces the held 2023
extract hour by hour). ``build_ndbc_44008_multiyear_record`` rebuilds it.

A Gulf of Mexico row, ``ndbc-42002-2019-2023``, comes from the historical
stdmet files of buoy 42002 (West Gulf, 3,208 m water depth), 2019 to 2023,
built by the same script and rule. 42,789 of the 43,824 hours hold both Hs and
Tp; the largest hourly Hs is 10.76 m on 2020-10-09T05 UTC.
``build_ndbc_42002_multiyear_record`` rebuilds it.

A second Gulf of Mexico row, ``ndbc-42001-2019-2023`` (#7308), comes from
the historical stdmet files of buoy 42001 (Mid Gulf, 3,195 m water depth),
2019 to 2023, built by the same script and rule. Only 18,626 of the 43,824
hours hold both Hs and Tp: the files hold no records before 2019-06-01,
between 2020-09-20 20:20 and 2021-04-21 19:10 UTC, or between 2021-07-25
13:50 and 2022-08-17 02:50 UTC, so the hurricane seasons of 2020 to 2022 are
mostly absent. The largest hourly Hs is 5.60 m
on 2023-12-16T02 UTC; one DPD of 23.53 s (2019-07-20T23 UTC) puts the row on
the 1 to 30 s period edges. ``build_ndbc_42001_multiyear_record`` rebuilds it.

A shelf-edge Gulf of Mexico row, ``ndbc-42040-2019-2023`` (#7308), comes from
the historical stdmet files of buoy 42040 (Luke Offshore Test Platform, 63 nm
south of Dauphin Island, AL, 192 m water depth), 2019 to 2023, built by the
same script and rule. 36,567 of the 43,824 hours hold both Hs and Tp. The
files hold no records between 2020-09-15 01:50 and 2021-04-16 15:50 UTC; the
2020 file stops while Hs is 5.67 m, so that storm's peak is not counted. The
largest hourly Hs is 8.27 m on 2021-08-29T13 UTC.
``build_ndbc_42040_multiyear_record`` rebuilds it.

An earlier 44008 row, ``ndbc-44008-2015-2018``, comes from the historical
stdmet files 44008h2015 to 44008h2018, built by the same script and rule. The
station has no 2014 file, so 2015 starts the run of files that joins the
2019-2023 row (the extract ends one hour before it begins). 27,250 of the
35,064 hours hold both Hs and Tp; the largest hourly Hs is 9.04 m on
2016-01-24T05 UTC. ``build_ndbc_44008_2015_2018_record`` rebuilds it.

A further 44008 row, ``ndbc-44008-2008-2013``, comes from the historical
stdmet files 44008h2008 to 44008h2013, built by the same script and rule. The
2013 file ends on 2013-03-26, so the rest of 2013 is held as gaps. 40,452 of
the 52,608 hours hold both Hs and Tp; the largest hourly Hs is 10.97 m on
2012-10-29T21 UTC. ``build_ndbc_44008_2008_2013_record`` rebuilds it.

A further 44008 row, ``ndbc-44008-1999-2007``, comes from the historical
stdmet files 44008h1999 to 44008h2007, built by the same script and rule; the
script reads the column positions from each file's header, since the files
before 2005 have no minute column. 74,650 of the 78,888 hours hold both Hs and
Tp; the largest hourly Hs is 11.46 m on 1999-09-17T05 UTC. MWD is missing in
every line of 1999 to 2006, so the row has no direction table.
``build_ndbc_44008_1999_2007_record`` rebuilds it.

The earliest 44008 row, ``ndbc-44008-1982-1995``, comes from the historical
stdmet files 44008h1982 to 44008h1995, built by the same script and rule; the
script reads their two-digit years as 19YY. The record starts at the first
line of 44008h1982, 1982-08-18T19 UTC. 100,509 of the 117,197 hours hold both
Hs and Tp; the largest hourly Hs is 11.4 m on 1991-08-19T20 UTC. These files
give DPD on a 0.1 s step and the files from 1996 give two decimals, so the row
stops at 1995. MWD is missing in every line, so the row has no direction
table. ``build_ndbc_44008_1982_1995_record`` rebuilds it.

A 44008 row ``ndbc-44008-1996-1998`` comes from the historical stdmet files
44008h1996 to 44008h1998, built by the same script and rule. 17,633 of the
26,304 hours hold both Hs and Tp; the largest hourly Hs is 9.35 m on
1996-09-02T04 UTC. Every held DPD is the reciprocal of a frequency on a
0.01 Hz step, so the three years are not pooled with 1982-1995 or 1999-2007.
One hour holds DPD 25.00 s, so Tp is counted on 1 to 30 s edges. MWD is
missing in every line. ``build_ndbc_44008_1996_1998_record`` rebuilds it.

Not established here (#7313): pooling of the NDBC 44008 period-step eras (0.1 s to 1995, 1/f from 1996), NDBC 42002 years
outside 2019-2023, Gulf of Mexico hurricane extremes,
wave direction distributions other than 44008 2008-2013, 2015-2018 and 2019-2023 and
42002 2019-2023 (their Hs-by-sector MWD tables are counted from the
``*_hourly_mwd.csv`` extracts in ``data/wave_scatter/series``),
tropical cyclone extremes off North West Cape (the 2.9-year Exmouth record
does not establish return-period values),
and the regional metocean schema of #7308-#7312.
"""

from __future__ import annotations

import csv
import gzip
import json
import math
from collections import Counter
from collections.abc import Iterable, Mapping, Sequence
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any

import yaml
from jsonschema import Draft202012Validator, FormatChecker
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.common import validate
from digitalmodel.parametrics.case_spec import full_factorial, validate_case_spec

DATABASE = "wave_scatter"
_ROOT = Path(__file__).resolve().parents[3]
DEFAULT_CATALOGUE = _ROOT / "data" / DATABASE
NDBC_44008_2023 = (
    Path(__file__).resolve().parents[1] / "wind_energy" / "data" / "ndbc_44008_2023_hourly.csv.gz"
)
NDBC_44008_2023_MWD = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2023_hourly_mwd.csv"

DOTWA_ROTTNEST_02 = (
    _ROOT / "data" / DATABASE / "series" / "dotwa_rottnest_island_02_2005_2010_hourly.csv"
)
DOTWA_ROTTNEST_02_COMPONENTS = (
    _ROOT / "data" / DATABASE / "series" / "dotwa_rottnest_island_02_2005_2010_components_hourly.csv"
)
DOTWA_EXMOUTH = _ROOT / "data" / DATABASE / "series" / "dotwa_exmouth_2006_2009_hourly.csv"
DOTWA_EXMOUTH_COMPONENTS = (
    _ROOT / "data" / DATABASE / "series" / "dotwa_exmouth_2006_2009_components_hourly.csv"
)
DOTWA_CAPE_NATURALISTE_02 = (
    _ROOT / "data" / DATABASE / "series" / "dotwa_cape_naturaliste_02_2011_2020_hourly.csv"
)
DOTWA_CAPE_NATURALISTE_02_2005_2009 = (
    _ROOT / "data" / DATABASE / "series" / "dotwa_cape_naturaliste_02_2005_2009_hourly.csv"
)
DOTWA_ALBANY_04 = _ROOT / "data" / DATABASE / "series" / "dotwa_albany_04_2011_2020_hourly.csv"
DOTWA_ALBANY_04_COMPONENTS = (
    _ROOT / "data" / DATABASE / "series" / "dotwa_albany_04_2011_2017_components_hourly.csv"
)
NDBC_44008_2019_2023 = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2019_2023_hourly.csv"
NDBC_44008_2019_2023_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2019_2023_hourly_mwd.csv"
)
NDBC_44008_2015_2018 = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2015_2018_hourly.csv"
NDBC_44008_2015_2018_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2015_2018_hourly_mwd.csv"
)
NDBC_44008_2008_2013 = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2008_2013_hourly.csv"
NDBC_44008_2008_2013_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_44008_2008_2013_hourly_mwd.csv"
)
NDBC_44008_1999_2007 = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_1999_2007_hourly.csv"
NDBC_44008_1982_1995 = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_1982_1995_hourly.csv"
NDBC_44008_1996_1998 = _ROOT / "data" / DATABASE / "series" / "ndbc_44008_1996_1998_hourly.csv"
NDBC_42002_2019_2023 = _ROOT / "data" / DATABASE / "series" / "ndbc_42002_2019_2023_hourly.csv"
NDBC_42002_2019_2023_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_42002_2019_2023_hourly_mwd.csv"
)
NDBC_42001_2019_2023 = _ROOT / "data" / DATABASE / "series" / "ndbc_42001_2019_2023_hourly.csv"
NDBC_42001_2019_2023_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_42001_2019_2023_hourly_mwd.csv"
)
NDBC_42040_2019_2023 = _ROOT / "data" / DATABASE / "series" / "ndbc_42040_2019_2023_hourly.csv"
NDBC_42040_2019_2023_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_42040_2019_2023_hourly_mwd.csv"
)
NDBC_44017_2015_2022 = _ROOT / "data" / DATABASE / "series" / "ndbc_44017_2015_2022_hourly.csv"
NDBC_44017_2015_2022_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_44017_2015_2022_hourly_mwd.csv"
)
NDBC_44025_2015_2022 = _ROOT / "data" / DATABASE / "series" / "ndbc_44025_2015_2022_hourly.csv"
NDBC_44025_2015_2022_MWD = (
    _ROOT / "data" / DATABASE / "series" / "ndbc_44025_2015_2022_hourly_mwd.csv"
)

# Bin widths of the catalogue rows. They are a counting choice of this
# catalogue, not values from a standard: 0.5 m in Hs and 1 s in Tp.
HS_EDGES_M = tuple(0.5 * i for i in range(0, 25))  # 0.0 to 12.0 m
TP_EDGES_S = tuple(float(i) for i in range(2, 19))  # 2 to 18 s
TP_EDGES_SWELL_S = tuple(float(i) for i in range(2, 24))  # 2 to 23 s, for long-period swell
TP_EDGES_WIDE_S = tuple(float(i) for i in range(1, 31))  # 1 to 30 s, Cape Naturaliste 02
_HOUR = timedelta(hours=1)
DIRECTION_SECTOR_WIDTH_DEG = 30.0  # twelve sectors, sector 0 centred on true north


def _strictly_increasing(edges: Sequence[float], label: str) -> list[float]:
    values = [float(edge) for edge in edges]
    if len(values) < 2 or any(not math.isfinite(v) for v in values):
        raise ValueError(f"{label} needs at least two finite edges")
    if any(b <= a for a, b in zip(values, values[1:])):
        raise ValueError(f"{label} must be strictly increasing")
    return values


def _bin(value: float, edges: list[float], label: str) -> int:
    if not math.isfinite(value) or value < edges[0] or value >= edges[-1]:
        raise ValueError(f"{label} {value} lies outside the bin edges [{edges[0]}, {edges[-1]})")
    low, high = 0, len(edges) - 1
    while high - low > 1:
        mid = (low + high) // 2
        if value >= edges[mid]:
            low = mid
        else:
            high = mid
    return low


def count_scatter(
    hs_m: Iterable[float],
    tp_s: Iterable[float],
    hs_edges_m: Sequence[float] = HS_EDGES_M,
    tp_edges_s: Sequence[float] = TP_EDGES_S,
) -> list[list[int]]:
    """Count paired ``(Hs, Tp)`` values into ``counts[hs_bin][tp_bin]``.

    Raises:
        ValueError: unequal lengths, bad edges, or a value outside the edges.
    """
    hs_edges = _strictly_increasing(hs_edges_m, "Hs edges")
    tp_edges = _strictly_increasing(tp_edges_s, "Tp edges")
    hs_values, tp_values = list(hs_m), list(tp_s)
    if len(hs_values) != len(tp_values):
        raise ValueError("Hs and Tp must be paired")
    counts = [[0] * (len(tp_edges) - 1) for _ in range(len(hs_edges) - 1)]
    for hs, tp in zip(hs_values, tp_values):
        counts[_bin(float(hs), hs_edges, "Hs")][_bin(float(tp), tp_edges, "Tp")] += 1
    return counts


def count_direction_table(
    hs_m: Iterable[float],
    direction_deg: Iterable[float],
    hs_edges_m: Sequence[float] = HS_EDGES_M,
    sector_width_deg: float = DIRECTION_SECTOR_WIDTH_DEG,
) -> list[list[int]]:
    """Count paired ``(Hs, direction)`` values into ``counts[hs_bin][sector]``.

    Sector ``k`` is centred on ``k * sector_width_deg`` and holds directions
    from half a width below its centre (inclusive) to half a width above it
    (exclusive); sector 0 therefore holds 345 to 360 and 0 to 15 degrees for
    30-degree sectors. Directions run from 0 to 360 degrees inclusive.

    Raises:
        ValueError: unequal lengths, bad edges or width, or a value outside the range.
    """
    hs_edges = _strictly_increasing(hs_edges_m, "Hs edges")
    width = float(sector_width_deg)
    sectors = round(360.0 / width) if math.isfinite(width) and width > 0 else 0
    if sectors < 1 or not math.isclose(sectors * width, 360.0):
        raise ValueError("sector width must divide 360 degrees")
    hs_values, directions = list(hs_m), list(direction_deg)
    if len(hs_values) != len(directions):
        raise ValueError("Hs and direction must be paired")
    counts = [[0] * sectors for _ in range(len(hs_edges) - 1)]
    for hs, deg in zip(hs_values, directions):
        deg = float(deg)
        if not math.isfinite(deg) or deg < 0.0 or deg > 360.0:
            raise ValueError(f"direction {deg} lies outside 0 to 360 degrees")
        sector = int(((deg + width / 2.0) % 360.0) // width)
        counts[_bin(float(hs), hs_edges, "Hs")][sector] += 1
    return counts


def count_tp_direction_table(
    tp_s: Iterable[float],
    direction_deg: Iterable[float],
    tp_edges_s: Sequence[float] = TP_EDGES_S,
    sector_width_deg: float = DIRECTION_SECTOR_WIDTH_DEG,
) -> list[list[int]]:
    """Count paired ``(Tp, direction)`` values into ``counts[tp_bin][sector]``.

    Sectors are those of :func:`count_direction_table`. Tp bins are
    ``[edge_i, edge_i+1)``; a value outside the outer edges is refused.

    Raises:
        ValueError: unequal lengths, bad edges or width, or a value outside the range.
    """
    tp_edges = _strictly_increasing(tp_edges_s, "Tp edges")
    tp_values, directions = list(tp_s), list(direction_deg)
    if len(tp_values) != len(directions):
        raise ValueError("Tp and direction must be paired")
    # count_direction_table with one [0, 1) Hs bin gives the sector of each
    # direction under its own rules (width check, 0 to 360 range, wrap at north).
    sectors = count_direction_table([0.0] * len(directions), directions, [0.0, 1.0],
                                    sector_width_deg)[0]
    counts = [[0] * len(sectors) for _ in range(len(tp_edges) - 1)]
    width = float(sector_width_deg)
    for tp, deg in zip(tp_values, directions):
        counts[_bin(float(tp), tp_edges, "Tp")][int(((float(deg) + width / 2.0) % 360.0) // width)] += 1
    return counts


def tp_direction_distribution(rows: Sequence[dict[str, Any]],
                              direction_rows: Sequence[dict[str, Any]],
                              tp_edges_s: Sequence[float] = TP_EDGES_S) -> dict[str, Any]:
    """Tp-by-direction-sector table of the hours that hold Hs, Tp and MWD.

    NDBC's MWD is the direction from which the waves at the dominant period
    come, so the DPD and MWD of one record are paired; the hour rules are those
    of :func:`direction_distribution`.
    """
    hs_table = direction_distribution(rows, direction_rows)
    tp, deg = [], []
    for row, direction in zip(rows, direction_rows):
        if row["tp_s"] is not None and direction["mwd_deg"] is not None:
            tp.append(row["tp_s"])
            deg.append(direction["mwd_deg"])
    return {
        "basis": "dominant_period_dpd_by_mwd_from_true_north",
        "sector_width_deg": hs_table["sector_width_deg"],
        "sector_centres_deg": hs_table["sector_centres_deg"],
        "tp_edges_s": [float(edge) for edge in tp_edges_s],
        "valid_hours": len(tp),
        "missing_direction_hours": hs_table["missing_direction_hours"],
        "counts": count_tp_direction_table(tp, deg, tp_edges_s),
    }


def read_hourly_direction(path: str | Path) -> list[dict[str, Any]]:
    """Read an hourly direction file: ``time_utc`` with ``mwd_deg`` or ``None``."""
    with open(path, encoding="utf-8", newline="") as handle:
        return [{"time_utc": _parse_time(row["time_utc"]),
                 "mwd_deg": float(row["mwd_deg"]) if row["mwd_deg"] else None}
                for row in csv.DictReader(handle)]


def paired_direction_hours(rows: Sequence[dict[str, Any]],
                           direction_rows: Sequence[dict[str, Any]]
                           ) -> list[tuple[dict[str, Any], float | None]]:
    """Pair each hour of ``rows`` that holds Hs and Tp with its MWD, or ``None``.

    The source checks shared by the catalogue (:func:`direction_distribution`)
    and the sector fit (``hs_tp_fit.fit_hs_tp_record``). Accepted input: the
    direction file lists exactly the hours of the Hs/Tp file, in order, each
    hour once; an hour holds MWD only when it holds Hs and Tp (both come from
    one record, so MWD in an hour without them means the files are from
    different records). ``hs_m`` is ``None`` (missing) or a finite real at
    or above zero, ``tp_s`` ``None`` or a finite real above zero (the domain of
    :func:`record_summary`); ``mwd_deg`` is ``None`` (missing) or a finite real
    in [0, 360] degrees. Booleans, masked values, NaN, time values, complex
    values and text are refused (``digitalmodel.common.validate``).

    Raises:
        ValueError: hours that differ or repeat, or MWD in an hour without Hs and Tp.
        TypeError or ValueError: a value outside the accepted domain.
    """
    hours = [r["time_utc"] for r in rows]
    if hours != [r["time_utc"] for r in direction_rows]:
        raise ValueError("direction file hours differ from the Hs/Tp file")
    seen: set[Any] = set()
    paired: list[tuple[dict[str, Any], float | None]] = []
    for row, direction in zip(rows, direction_rows):
        hour = row["time_utc"]
        if hour in seen:
            raise ValueError(f"duplicate direction timestamp {hour}")
        seen.add(hour)
        mwd = direction["mwd_deg"]
        if mwd is not None:
            mwd = validate.in_range(f"direction at {hour}", mwd, 0.0, 360.0)
        if row["hs_m"] is None or row["tp_s"] is None:
            if mwd is not None:
                raise ValueError(f"an hour holds MWD without Hs and Tp ({hour}): "
                                 "the direction file is of another record")
            continue
        validate.non_negative(f"hs_m at {hour}", row["hs_m"])
        validate.positive(f"tp_s at {hour}", row["tp_s"])
        paired.append((row, mwd))
    return paired


def direction_distribution(rows: Sequence[dict[str, Any]],
                           direction_rows: Sequence[dict[str, Any]]) -> dict[str, Any]:
    """Hs-by-direction-sector table of the hours that hold Hs, Tp and MWD.

    The direction file must list the same hours as the Hs/Tp file, and an hour
    may hold MWD only when it holds Hs and Tp (both come from one record).
    """
    hs, deg, missing = [], [], 0
    for row, mwd in paired_direction_hours(rows, direction_rows):
        if mwd is None:
            missing += 1
            continue
        hs.append(row["hs_m"])
        deg.append(mwd)
    sectors = round(360.0 / DIRECTION_SECTOR_WIDTH_DEG)
    return {
        "basis": "mean_wave_direction_mwd_from_true_north",
        "sector_width_deg": DIRECTION_SECTOR_WIDTH_DEG,
        "sector_centres_deg": [DIRECTION_SECTOR_WIDTH_DEG * k for k in range(sectors)],
        "hs_edges_m": list(HS_EDGES_M),
        "valid_hours": len(hs),
        "missing_direction_hours": missing,
        "counts": count_direction_table(hs, deg),
    }


def component_direction_distribution(path: str | Path, rows: Sequence[dict[str, Any]],
                                     citation_id: str, *, window: bool = False,
                                     ) -> dict[str, Any]:
    """Swell and wind-sea Hs-by-direction tables of a WA DoT Waverider extract.

    ``path`` holds ``swell_hs_m``, ``swell_dir_deg``, ``wind_sea_hs_m`` and
    ``wind_sea_dir_deg`` per hour (SWSSH, SWPD, WWSSH, WWPD of the FV01 files).
    The directions are the from-direction at each part's spectral peak,
    referenced to magnetic north as the files state; no declination is applied.
    The extract must list the hours of ``rows`` and hold values in exactly the
    hours where ``rows`` holds Hs and Tp.

    With ``window`` the extract may cover a run of consecutive hours inside
    ``rows`` (a component collection that ends before the Hs/Tp files). Only
    hours with both an Hs/Tp pair and component values are counted; hours of
    the window with an Hs/Tp pair and no component values count as missing,
    and hours with component values but no Hs/Tp pair are reported as
    ``component_only_hours`` and not counted. The table then states its
    window and its length.
    """
    with open(path, encoding="utf-8", newline="") as handle:
        parts = list(csv.DictReader(handle))
    times = [_parse_time(p["time_utc"]) for p in parts]
    component_only = 0
    if window:
        index = {r["time_utc"]: k for k, r in enumerate(rows)}
        if not times or times[0] not in index:
            raise ValueError("component window does not start on an hour of the Hs/Tp file")
        start = index[times[0]]
        rows = rows[start:start + len(times)]
        if [r["time_utc"] for r in rows] != times:
            raise ValueError("component window hours are not consecutive hours of the Hs/Tp file")
    elif times != [r["time_utc"] for r in rows]:
        raise ValueError("component file hours differ from the Hs/Tp file")
    swell_hs, swell_deg, wind_hs, wind_deg = [], [], [], []
    for part, row in zip(parts, rows):
        held = row["hs_m"] is not None and row["tp_s"] is not None
        if window and bool(part["swell_hs_m"]) and not held:
            component_only += 1
            continue
        if window and not part["swell_hs_m"]:
            continue
        if bool(part["swell_hs_m"]) != held:
            raise ValueError("component file hours with values differ from the Hs/Tp hours")
        if held:
            swell_hs.append(float(part["swell_hs_m"]))
            swell_deg.append(float(part["swell_dir_deg"]))
            wind_hs.append(float(part["wind_sea_hs_m"]))
            wind_deg.append(float(part["wind_sea_dir_deg"]))
    hours = (rows[-1]["time_utc"] - rows[0]["time_utc"]) // _HOUR + 1 if rows else 0
    sectors = round(360.0 / DIRECTION_SECTOR_WIDTH_DEG)
    extent = {}
    if window:
        extent = {
            "window_start_utc": f"{rows[0]['time_utc']:%Y-%m-%dT%H:%M:%SZ}",
            "window_end_utc": f"{rows[-1]['time_utc']:%Y-%m-%dT%H:%M:%SZ}",
            "window_hours": hours,
            "component_only_hours": component_only,
        }
    return {
        "basis": "spectral_peak_from_direction_swpd_wwpd_magnetic_north",
        "citation_id": citation_id,
        **extent,
        "sector_width_deg": DIRECTION_SECTOR_WIDTH_DEG,
        "sector_centres_deg": [DIRECTION_SECTOR_WIDTH_DEG * k for k in range(sectors)],
        "hs_edges_m": list(HS_EDGES_M),
        "valid_hours": len(swell_hs),
        "missing_hours": hours - len(swell_hs),
        "swell_counts": count_direction_table(swell_hs, swell_deg),
        "wind_sea_counts": count_direction_table(wind_hs, wind_deg),
    }


def _parse_time(text: str) -> datetime:
    return datetime.strptime(text, "%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=timezone.utc)


def read_hourly(path: str | Path = NDBC_44008_2023) -> list[dict[str, Any]]:
    """Read the hourly file: ``time_utc`` with ``hs_m``/``tp_s`` or ``None``.

    The NDBC file names the columns ``wvht_m`` and ``dpd_s``; the WA DoT
    extract names them ``hs_m`` and ``tp_s``.
    """
    opener = gzip.open if str(path).endswith(".gz") else open
    with opener(path, "rt", encoding="utf-8", newline="") as handle:
        reader = csv.DictReader(handle)
        fields = reader.fieldnames or []
        hs_key, tp_key = ("wvht_m", "dpd_s") if "wvht_m" in fields else ("hs_m", "tp_s")
        rows = []
        for row in reader:
            rows.append({
                "time_utc": _parse_time(row["time_utc"]),
                "hs_m": float(row[hs_key]) if row[hs_key] else None,
                "tp_s": float(row[tp_key]) if row[tp_key] else None,
            })
    return rows


def _utc_instant(value: object) -> datetime:
    """A timezone-aware ``datetime`` as the same instant in UTC; anything else is refused."""
    if not isinstance(value, datetime) or value.utcoffset() is None:
        raise TypeError(f"time_utc must be a timezone-aware datetime, got {value!r}")
    return value.astimezone(timezone.utc)


def _wave_value(name: str, value: object, check: Any) -> float | None:
    """``None`` or NaN mean a missing value; anything else must pass ``check``."""
    if value is None:
        return None
    number = validate.real(name, value)
    if math.isnan(number):
        return None
    return check(name, value)


def record_summary(rows: Sequence[dict[str, Any]]) -> dict[str, Any]:
    """Record length, valid pairs and gaps of an hourly record.

    The record runs from the first to the last timestamp. Hours absent from the
    file count as missing, as do hours without both ``Hs`` and ``Tp``.

    Accepted input domain, per row:

    - ``time_utc``: a timezone-aware ``datetime`` on a whole hour from the first
      row. Any offset is converted to UTC before it is compared or written, so
      ``start_utc`` and ``end_utc`` are UTC instants. A naive ``datetime``, a
      ``date`` without a time, a ``time``, ``numpy.datetime64``, text and numbers
      are refused (``TypeError``).
    - ``hs_m`` and ``tp_s``: ``None`` or NaN mark a missing value. Otherwise a
      real scalar (Python or NumPy integer or float, ``Decimal``) checked by
      ``digitalmodel.common.validate``: ``Hs`` finite and at least zero, ``Tp``
      finite and greater than zero. Booleans, NumPy booleans, masked entries,
      infinities, complex numbers, ``timedelta`` and ``numpy.timedelta64``,
      datetimes, text and arrays are refused.
    """
    if not rows:
        raise ValueError("empty record")
    times = [_utc_instant(row["time_utc"]) for row in rows]
    if any(b <= a for a, b in zip(times, times[1:])):
        raise ValueError("timestamps must be strictly increasing")
    if any((t - times[0]) % _HOUR for t in times):
        raise ValueError("timestamps must lie on whole hours from the first")
    pairs = [(_wave_value("hs_m", row["hs_m"], validate.non_negative),
              _wave_value("tp_s", row["tp_s"], validate.positive)) for row in rows]
    valid = {t for t, (hs, tp) in zip(times, pairs) if hs is not None and tp is not None}
    hours = int((times[-1] - times[0]) / _HOUR) + 1
    gaps: list[int] = []
    run = 0
    for i in range(hours):
        if times[0] + i * _HOUR in valid:
            if run:
                gaps.append(run)
            run = 0
        else:
            run += 1
    if run:
        gaps.append(run)
    return {
        "start_utc": times[0].strftime("%Y-%m-%dT%H:%M:%SZ"),
        "end_utc": times[-1].strftime("%Y-%m-%dT%H:%M:%SZ"),
        "record_hours": hours,
        "valid_hours": len(valid),
        "missing_hours": hours - len(valid),
        "gap_count": len(gaps),
        "longest_gap_hours": max(gaps, default=0),
    }


def build_record(path: str | Path = NDBC_44008_2023,
                 direction_path: str | Path = NDBC_44008_2023_MWD) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 2023, from the held hourly file.

    The direction tables count the MWD of the same chosen records: the
    ``--mwd`` extract of ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    44008h2023, whose Hs/Tp extract equals the held file hour by hour.
    """
    rows = read_hourly(path)
    if any(row["time_utc"].year != 2023 for row in rows):
        raise ValueError("the 44008 citation covers only 2023")
    summary = record_summary(rows)
    if not summary["valid_hours"]:
        raise ValueError("44008 needs at least one valid Hs/Tp pair")
    direction_rows = read_hourly_direction(direction_path)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-2023",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-2023",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": summary,
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs]),
        "wave_direction": direction_distribution(rows, direction_rows),
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_S),
        "not_established": [
            "long-term scatter: one year of one buoy only",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def _dotwa_record(path: str | Path, row_id: str, station: dict[str, Any],
                  not_established: list[str],
                  tp_edges_s: Sequence[float] = TP_EDGES_SWELL_S) -> dict[str, Any]:
    """Catalogue row of a WA DoT buoy from its held hourly extract (WPPE period basis)."""
    rows = read_hourly(path)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": row_id,
        "status": "cited",
        "citation_id": row_id,
        "station": station,
        "period_basis": "peak_spectral_period_wppe",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(tp_edges_s),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=tp_edges_s),
        "wave_direction": None,
        "not_established": not_established,
    }


def build_dotwa_rottnest_record(path: str | Path = DOTWA_ROTTNEST_02,
                                components: str | Path = DOTWA_ROTTNEST_02_COMPONENTS,
                                ) -> dict[str, Any]:
    """Catalogue row of the WA DoT Rottnest Island 02 buoy, 2005-2010, from the held file.

    Station position and depth are the global attributes of the source files
    (``geospatial_lat_min``, ``geospatial_lon_min``, ``water_depth``). The
    swell and wind-sea direction tables come from the Waverider FV01 files of
    deployment RDW47 (``components``).
    """
    record = _dotwa_record(
        path, "dotwa-rottnest-island-02-2005-2010",
        {"publisher_id": "ROTTNEST-ISLAND-02", "latitude_deg": -32.0942,
         "longitude_deg": 115.4078, "water_depth_m": 48.0},
        [
            "long-term statistics beyond 2005-2010: later years of the buoy are not counted",
            "total-sea wave direction: the WAVE-PARAMETERS files hold no direction"
            " variable; component_direction counts the swell and wind-sea peak"
            " directions of the Waverider FV01 files, referenced to magnetic north"
            " (the magnetic declination at the buoy is not applied)",
            "deep-water conditions: the buoy lies in 48 m water depth off the south-west"
            " coast of Western Australia, outside the North West Shelf",
        ],
    )
    record["component_direction"] = component_direction_distribution(
        components, read_hourly(path), "dotwa-rottnest-island-02-waverider-fv01-2005-2010")
    return record


def build_dotwa_exmouth_record(path: str | Path = DOTWA_EXMOUTH,
                               components: str | Path = DOTWA_EXMOUTH_COMPONENTS,
                               ) -> dict[str, Any]:
    """Catalogue row of the WA DoT Exmouth buoy, Oct 2006 to Aug 2009, from the held file.

    Station position and depth are the global attributes of the source files
    (``geospatial_lat_min`` -21.699431, ``geospatial_lon_min`` 114.098621,
    ``water_depth`` 54.0).
    """
    rows = read_hourly(path)
    maximum = max((r["hs_m"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None),
                  default=None)
    peak = f"{maximum:g} m" if maximum is not None else "not established (no valid Hs/Tp pairs)"
    record = _dotwa_record(
        path, "dotwa-exmouth-2006-2009",
        {"publisher_id": "EXMOUTH", "latitude_deg": -21.6994,
         "longitude_deg": 114.0986, "water_depth_m": 54.0},
        [
            "long-term statistics: the record covers 2.9 years (Oct 2006 to Aug 2009);"
            " the 2011 file of the buoy is not counted",
            "tropical cyclone extremes: a 2.9-year record does not establish return-period"
            f" values; the largest hourly Hs in the record is {peak}",
            "total-sea wave direction: the WAVE-PARAMETERS files hold no direction"
            " variable; component_direction counts the swell and wind-sea peak"
            " directions of the Waverider FV01 files, referenced to magnetic north"
            " (the magnetic declination at the buoy is not applied)",
            "deep-water conditions: the buoy lies in 54 m water depth off North West Cape,"
            " Western Australia",
        ],
    )
    record["component_direction"] = component_direction_distribution(
        components, rows, "dotwa-exmouth-waverider-fv01-2006-2009")
    return record


def build_dotwa_cape_naturaliste_record(
    path: str | Path = DOTWA_CAPE_NATURALISTE_02,
) -> dict[str, Any]:
    """Catalogue row of the WA DoT Cape Naturaliste 02 buoy, 2011-2020, from the held file.

    Station position and depth are the global attributes of the source files
    (``geospatial_lat_min`` -33.534709, ``geospatial_lon_min`` 114.764455,
    ``water_depth`` 50.0).
    """
    return _dotwa_record(
        path, "dotwa-cape-naturaliste-02-2011-2020",
        {"publisher_id": "CAPE-NATURALISTE-02", "latitude_deg": -33.5347,
         "longitude_deg": 114.7645, "water_depth_m": 50.0},
        [
            "years before 2011 and after 2020 are not counted: the files up to 2010-02-10"
            " name another instrument (Datawell Waverider FL), and the 2010-02-11 to"
            " 2010-12-31 MK III file and 2021 lie outside the ten-year calendar window",
            "wave direction distribution: the source files hold no direction variable",
            "zero-period samples: 32 samples with WPPE 0.0 (flag 1 in the source) are"
            " skipped by the extract; whether they mark calm seas or a processing"
            " fault is not stated in the source files",
            "deep-water conditions: the buoy lies in 50 m water depth off Cape"
            " Naturaliste, south-west Western Australia",
        ],
        tp_edges_s=TP_EDGES_WIDE_S,
    )


def build_dotwa_cape_naturaliste_2005_2009_record(
    path: str | Path = DOTWA_CAPE_NATURALISTE_02_2005_2009,
) -> dict[str, Any]:
    """Catalogue row of the WA DoT Cape Naturaliste 02 buoy, 2005-2009, from the held file.

    Station position and depth are the global attributes of the source files
    (``geospatial_lat_min`` -33.534709, ``geospatial_lon_min`` 114.764455,
    ``water_depth`` 50.0), the same in the later MK III files.
    """
    rows = read_hourly(path)
    valid = [r for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    if valid:
        top = max(valid, key=lambda r: r["hs_m"])
        peak = f"{top['hs_m']:g} m on {top['time_utc']:%Y-%m-%d}"
    else:
        peak = "not established (no valid Hs/Tp pairs)"
    return _dotwa_record(
        path, "dotwa-cape-naturaliste-02-2005-2009",
        {"publisher_id": "CAPE-NATURALISTE-02", "latitude_deg": -33.5347,
         "longitude_deg": 114.7645, "water_depth_m": 50.0},
        [
            "years outside 2005-2009 are not counted: the files from 2004-04-27 to"
            " 2010-02-10 name a Datawell Waverider FL and the files from 2010-02-11 name a"
            " Directional Waverider MK III; 2004 and 2010 are part years, and 2011-2020 is"
            " the separate row dotwa-cape-naturaliste-02-2011-2020 (MK III); whether the"
            " two instruments give the same Hs and Tp statistics is not established",
            "record gap between files: no file covers 2008-12-26 to 2009-01-02; those"
            " hours are counted as missing",
            "wave direction distribution: the source files hold no direction variable",
            f"storm extremes and return-period values: the largest hourly Hs, {peak},"
            " is a measured value, not a design extreme",
            "deep-water conditions: the buoy lies in 50 m water depth off Cape"
            " Naturaliste, south-west Western Australia",
        ],
    )


def build_dotwa_albany_record(path: str | Path = DOTWA_ALBANY_04,
                              components: str | Path = DOTWA_ALBANY_04_COMPONENTS,
                              ) -> dict[str, Any]:
    """Catalogue row of the WA DoT Albany 04 buoy, 2011-2020, from the held file.

    Station position and depth are the global attributes of the source files
    (``geospatial_lat_min`` -35.198043, ``geospatial_lon_min`` 117.721955,
    ``water_depth`` 60.0). The swell and wind-sea direction tables come from
    the Waverider FV01 files of deployment ALB5002 (``components``), which end
    on 2017-12-31, so they cover a window of the row.
    """
    rows = read_hourly(path)
    valid = [r for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    if valid:
        top = max(valid, key=lambda r: r["hs_m"])
        peak = f"{top['hs_m']:g} m on {top['time_utc']:%Y-%m-%d}"
    else:
        peak = "not established (no valid Hs/Tp pairs)"
    record = _dotwa_record(
        path, "dotwa-albany-04-2011-2020",
        {"publisher_id": "ALBANY-04", "latitude_deg": -35.198,
         "longitude_deg": 117.722, "water_depth_m": 60.0},
        [
            "years before 2011 and after 2020 are not counted: the files 2005-07-26 to"
            " 2008-09-02 name another instrument (Datawell Waverider FL); the MK III"
            " files from 2008-09-03 to 2010-12-31 and the 2021 file lie outside the"
            " ten-year calendar window",
            "total-sea wave direction: the WAVE-PARAMETERS files hold no direction"
            " variable; component_direction counts the swell and wind-sea peak"
            " directions of the Waverider FV01 files, referenced to magnetic north"
            " (the magnetic declination at the buoy is not applied), for the window"
            " 2011-01-01 to 2017-12-31 only: the FV01 collection of the buoy ends on"
            " 2017-12-31, so 2018 to 2020 have no direction table",
            "zero-period samples: 14 samples with WPPE 0.0 (flag 1 in the source, files"
            " of 2012 to 2015) are skipped by the extract; whether they mark calm seas"
            " or a processing fault is not stated in the source files",
            f"storm extremes and return-period values: the largest hourly Hs, {peak},"
            " is a measured value, not a design extreme",
            "deep-water conditions: the buoy lies in 60 m water depth off Albany, south"
            " coast of Western Australia",
        ],
        tp_edges_s=TP_EDGES_WIDE_S,
    )
    record["component_direction"] = component_direction_distribution(
        components, rows, "dotwa-albany-04-waverider-fv01-2011-2017", window=True)
    return record


def build_ndbc_44008_multiyear_record(
    path: str | Path = NDBC_44008_2019_2023,
    direction_path: str | Path = NDBC_44008_2019_2023_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 2019-2023, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44008h2019 to 44008h2023 (the used
    record nearest each top of hour within 30 minutes). DPD reaches 19.05 s in
    this record, so the Tp edges run to 23 s. The direction table counts the
    MWD of the same chosen records (``--mwd`` extract of the same script).
    """
    rows = read_hourly(path)
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-2019-2023",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-2019-2023",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_SWELL_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_SWELL_S),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_SWELL_S),
        "not_established": [
            "long-term statistics beyond 2019-2023: 2015-2018, 2008-2013 and 1999-2007"
            " are counted in their own rows, ndbc-44008-2015-2018, ndbc-44008-2008-2013"
            " and ndbc-44008-1999-2007 (no 2014 file), 1982-1995 in ndbc-44008-1982-1995"
            " and 1996-1998 in ndbc-44008-1996-1998",
            "2019 is a partial year: 5,564 of 8,760 hours hold both Hs and Tp",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_44008_2015_2018_record(
    path: str | Path = NDBC_44008_2015_2018,
    direction_path: str | Path = NDBC_44008_2015_2018_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 2015-2018, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44008h2015 to 44008h2018 with the rule
    of the 2019-2023 row. The station has no 2014 file. DPD reaches 19.05 s, so
    the Tp edges run to 23 s as in the 2019-2023 row. The direction table counts
    the MWD of the same chosen records (``--mwd`` extract of the same script).
    """
    rows = read_hourly(path)
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-2015-2018",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-2015-2018",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_SWELL_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_SWELL_S),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_SWELL_S),
        "not_established": [
            "long-term statistics before 2015: no 2014 file is published; 2008-2013"
            " are counted in their own row, ndbc-44008-2008-2013",
            "partial years: 2016, 2017 and 2018 hold 6,755, 6,279 and 5,807 of 8,784,"
            " 8,760 and 8,760 hours with both Hs and Tp; 2015 holds 8,409 of 8,760",
            "deployment positions and hull type during 2015-2018: the stdmet files hold"
            " neither; the station-page position used by the 2019-2023 row is kept",
            "storm extremes and return-period values: the largest hourly Hs, 9.04 m on"
            " 2016-01-24, is a measured value, not a design extreme",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_44008_2008_2013_record(
    path: str | Path = NDBC_44008_2008_2013,
    direction_path: str | Path = NDBC_44008_2008_2013_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 2008-2013, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44008h2008 to 44008h2013 with the rule
    of the 2019-2023 row. 44008h2013 ends on 2013-03-26 and no 2014 file is
    published. DPD reaches 19.05 s, so the Tp edges run to 23 s as in the
    2015-2018 row. The direction table counts the MWD of the same chosen
    records (``--mwd`` extract of the same script).
    """
    rows = read_hourly(path)
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-2008-2013",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-2008-2013",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_SWELL_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_SWELL_S),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_SWELL_S),
        "not_established": [
            "long-term statistics before 2008: 1999-2007 are counted in their own row,"
            " ndbc-44008-1999-2007, 1996-1998 in ndbc-44008-1996-1998 and 1982-1995 in"
            " ndbc-44008-1982-1995",
            "partial years: 2010 holds 6,041 of 8,760 hours with both Hs and Tp and 2013"
            " holds 1,603 (the 44008h2013 file ends on 2013-03-26); 2008, 2009, 2011"
            " and 2012 hold 8,413, 8,105, 8,201 and 8,089 of 8,784, 8,760, 8,760 and"
            " 8,784",
            "deployment positions and hull type during 2008-2013: the stdmet files hold"
            " neither; the station-page position used by the 2019-2023 row is kept",
            "storm extremes and return-period values: the largest hourly Hs, 10.97 m on"
            " 2012-10-29, is a measured value, not a design extreme",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_44008_1999_2007_record(path: str | Path = NDBC_44008_1999_2007) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 1999-2007, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44008h1999 to 44008h2007 with the rule
    of the 2019-2023 row; the script reads the column positions from each
    file's header (no minute column before 2005). Seven lines with DPD 0.00
    (in 1999, 2000, 2001 and 2005) hold no wave period and are held as gaps.
    DPD reaches 17.39 s; the Tp edges run to 23 s as in the 2008-2013 row it
    joins. MWD is 999 in every line of 1999 to 2006, so no direction table is
    counted.
    """
    rows = read_hourly(path)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-1999-2007",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-1999-2007",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_SWELL_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_SWELL_S),
        "wave_direction": None,
        "not_established": [
            "long-term statistics before 1999: 1982-1995 are counted in their own row,"
            " ndbc-44008-1982-1995, and 1996-1998 in ndbc-44008-1996-1998; whether these"
            " rows may be pooled is not established",
            "wave direction distribution: MWD is missing (999) in every line of 44008h1999"
            " to 44008h2006, and 2007 alone does not give a nine-year table",
            "partial years: 2001 holds 6,458 of 8,760 hours with both Hs and Tp and 2003"
            " holds 7,739 of 8,760; 1999, 2000, 2002, 2004, 2005, 2006 and 2007 hold"
            " 8,504, 8,615, 8,719, 8,526, 8,707, 8,687 and 8,695 of 8,760, 8,784, 8,760,"
            " 8,784, 8,760, 8,760 and 8,760",
            "deployment positions and hull type during 1999-2007: the stdmet files hold"
            " neither; the station-page position used by the 2019-2023 row is kept",
            "storm extremes and return-period values: the largest hourly Hs, 11.46 m on"
            " 1999-09-17, is a measured value, not a design extreme",
        ],
    }


def build_ndbc_44008_1982_1995_record(path: str | Path = NDBC_44008_1982_1995) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 1982-1995, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44008h1982 to 44008h1995 with the rule
    of the 2019-2023 row; the script reads their two-digit years (``YY``
    header) as 19YY. The record starts at the first line of 44008h1982,
    1982-08-18T19 UTC. DPD is on a 0.1 s step in these files and reaches
    20.0 s; the Tp edges run to 23 s as in the other 44008 rows. No line has
    DPD 0.00. MWD is 999 in every line, so no direction table is counted.
    """
    rows = read_hourly(path)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-1982-1995",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-1982-1995",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_SWELL_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_SWELL_S),
        "wave_direction": None,
        "not_established": [
            "1996-1998: the 44008 files from 1996 give DPD to two decimals, against a"
            " 0.1 s step in 1982-1995; they are counted in their own row,"
            " ndbc-44008-1996-1998, and whether the two rows may be pooled is not"
            " established",
            "wave direction distribution: MWD is missing (999) in every line of 44008h1982"
            " to 44008h1995",
            "partial years: 1982 starts on 1982-08-18 and holds 3,077 hours with both Hs"
            " and Tp; 1983 to 1995 hold 6,044, 6,979, 6,026, 7,559, 6,522, 7,398, 8,583,"
            " 8,633, 8,476, 8,024, 6,156, 8,566 and 8,466 hours",
            "deployment positions and hull type during 1982-1995: the stdmet files hold"
            " neither; the station-page position used by the 2019-2023 row is kept",
            "storm extremes and return-period values: the largest hourly Hs, 11.4 m on"
            " 1991-08-19, is a measured value, not a design extreme",
        ],
    }


def build_ndbc_44008_1996_1998_record(path: str | Path = NDBC_44008_1996_1998) -> dict[str, Any]:
    """Catalogue row of NDBC station 44008, 1996-1998, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44008h1996 to 44008h1998 with the rule
    of the 2019-2023 row; the script reads their two-digit years (``YY``
    header) as 19YY. These files give DPD to two decimals, and every held DPD
    is the reciprocal of a frequency on a 0.01 Hz step (for example 16.67 s
    and 25.00 s), unlike the 0.1 s step of 1982-1995, so the three years are
    a row of their own. The 14 lines of 44008h1996 with DPD 0.00 are gaps.
    One hour holds DPD 25.00 s (Hs 0.02 m, 1996-07-09T17 UTC), beyond the
    23 s edge of the other 44008 rows, so Tp is counted on the 1 to 30 s
    edges. MWD is 999 in every line, so no direction table is counted.
    """
    rows = read_hourly(path)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-44008-1996-1998",
        "status": "cited",
        "citation_id": "ndbc-44008-stdmet-1996-1998",
        "station": {"publisher_id": "44008", "latitude_deg": 40.5, "longitude_deg": -69.25,
                    "water_depth_m": 73.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_WIDE_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_WIDE_S),
        "wave_direction": None,
        "not_established": [
            "pooling with ndbc-44008-1982-1995 or ndbc-44008-1999-2007: DPD here is the"
            " reciprocal of a 0.01 Hz frequency step, against a 0.1 s step in 1982-1995;"
            " whether the eras may share one row is not established",
            "the hour at DPD 25.00 s with Hs 0.02 m (1996-07-09T17 UTC) is held as"
            " published; whether it is a valid sea state is not established",
            "wave direction distribution: MWD is missing (999) in every line of 44008h1996"
            " to 44008h1998",
            "partial years: 1996, 1997 and 1998 hold 4,674, 6,133 and 6,826 of 8,784,"
            " 8,760 and 8,760 hours with both Hs and Tp",
            "deployment positions and hull type during 1996-1998: the stdmet files hold"
            " neither; the station-page position used by the 2019-2023 row is kept",
            "storm extremes and return-period values: the largest hourly Hs, 9.35 m on"
            " 1996-09-02, is a measured value, not a design extreme",
        ],
    }


def build_ndbc_42002_multiyear_record(
    path: str | Path = NDBC_42002_2019_2023,
    direction_path: str | Path = NDBC_42002_2019_2023_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 42002 (West Gulf), 2019-2023, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 42002h2019 to 42002h2023 (the used
    record nearest each top of hour within 30 minutes). Hs reaches 10.76 m and
    DPD 16.0 s, inside the 12 m and 18 s outer edges of the one-year row.
    Position and water depth are those of the NDBC station page as read on
    25 Dec 2026. The direction table counts the MWD of the same chosen records
    (``--mwd`` extract of the same script).
    """
    rows = read_hourly(path)
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-42002-2019-2023",
        "status": "cited",
        "citation_id": "ndbc-42002-stdmet-2019-2023",
        "station": {"publisher_id": "42002", "latitude_deg": 25.95, "longitude_deg": -93.78,
                    "water_depth_m": 3208.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs]),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_S),
        "not_established": [
            "long-term statistics beyond 2019-2023: other years of the buoy are not counted",
            "hurricane extremes and return-period values: five years of hourly records"
            " do not establish them; the largest hourly Hs, 10.76 m on 2020-10-09"
            " (Hurricane Delta), is a measured value, not a design extreme",
            "deployment positions during 2019-2023: the stdmet files hold no position;"
            " the station-page position of 25 Dec 2026 is used",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_42001_multiyear_record(
    path: str | Path = NDBC_42001_2019_2023,
    direction_path: str | Path = NDBC_42001_2019_2023_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 42001 (Mid Gulf), 2019-2023, from the held hourly extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 42001h2019 to 42001h2023 (the used
    record nearest each top of hour within 30 minutes). Hs reaches 5.60 m and
    DPD 23.53 s, so the row is counted on the 1 to 30 s period edges.
    Position and water depth are those of the NDBC station page as read on
    26 Dec 2026. The direction table counts the MWD of the same chosen records
    (``--mwd`` extract of the same script).
    """
    rows = read_hourly(path)
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-42001-2019-2023",
        "status": "cited",
        "citation_id": "ndbc-42001-stdmet-2019-2023",
        "station": {"publisher_id": "42001", "latitude_deg": 25.922, "longitude_deg": -89.638,
                    "water_depth_m": 3195.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_WIDE_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs],
                                tp_edges_s=TP_EDGES_WIDE_S),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_WIDE_S),
        "not_established": [
            "a five-year long-term scatter: 18,626 of 43,824 hours hold Hs and Tp; the"
            " files hold no records before 2019-06-01, between 2020-09-20 20:20 and"
            " 2021-04-21 19:10 UTC, or between 2021-07-25 13:50 and 2022-08-17"
            " 02:50 UTC",
            "hurricane extremes and return-period values: the hurricane seasons of"
            " 2020 to 2022 are mostly missing from the record, and its largest hourly"
            " Hs, 5.60 m on 2023-12-16, is a measured value, not a design extreme",
            "deployment positions during 2019-2023: the stdmet files hold no position;"
            " the station-page position of 26 Dec 2026 is used",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_42040_multiyear_record(
    path: str | Path = NDBC_42040_2019_2023,
    direction_path: str | Path = NDBC_42040_2019_2023_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 42040 (Luke Offshore Test Platform), 2019-2023.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 42040h2019 to 42040h2023 (the used
    record nearest each top of hour within 30 minutes). Hs reaches 8.27 m and
    DPD 14.81 s, inside the 12 m and 18 s outer edges of the one-year row.
    Position and water depth are those of the NDBC station page as read on
    26 Dec 2026. The direction table counts the MWD of the same chosen records
    (``--mwd`` extract of the same script).
    """
    rows = read_hourly(path)
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    pairs = [(r["hs_m"], r["tp_s"]) for r in rows if r["hs_m"] is not None and r["tp_s"] is not None]
    return {
        "id": "ndbc-42040-2019-2023",
        "status": "cited",
        "citation_id": "ndbc-42040-stdmet-2019-2023",
        "station": {"publisher_id": "42040", "latitude_deg": 29.207, "longitude_deg": -88.237,
                    "water_depth_m": 192.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_S),
        "counts": count_scatter([p[0] for p in pairs], [p[1] for p in pairs]),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_S),
        "not_established": [
            "a gap-free five-year scatter: the files hold no records between"
            " 2020-09-15 01:50 and 2021-04-16 15:50 UTC (5,126 hours without Hs and Tp)",
            "hurricane extremes and return-period values: the 2020 file stops at"
            " 2020-09-15 01:50 UTC while Hs is 5.67 m, so that storm's peak is not"
            " counted; the largest hourly Hs, 8.27 m on 2021-08-29, is a measured"
            " value, not a design extreme",
            "deployment positions during 2019-2023: the stdmet files hold no position;"
            " the station-page position of 26 Dec 2026 is used",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_44017_2015_2022_record(
    path: str | Path = NDBC_44017_2015_2022,
    direction_path: str | Path = NDBC_44017_2015_2022_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 44017 (Montauk Point), 2015-2022, from the held extract.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44017h2015 to 44017h2022 (the used
    record nearest each top of hour within 30 minutes). 2023 is left out: the
    station was recovered on 10 Feb 2023 and 44017h2023 gives 495 hours. Hs
    reaches 6.95 m and DPD 21.05 s, so the Tp edges run to 23 s. Position and
    water depth are those of the NDBC station page as read on 26 Dec 2026. The
    direction table counts the MWD of the same chosen records (``--mwd``
    extract of the same script).
    """
    for name, value in (("path", path), ("direction_path", direction_path)):
        if not isinstance(value, (str, Path)) or not value:
            raise ValueError(f"{name} must be a non-empty file path")
    rows = read_hourly(path)
    if any((r["hs_m"] is None) != (r["tp_s"] is None) for r in rows):
        raise ValueError("Hs and Tp must both be present or both be missing")
    valid = [r for r in rows if r["hs_m"] is not None]
    if not valid:
        raise ValueError("no valid Hs and Tp pairs")
    if (rows[0]["time_utc"] != datetime(2015, 1, 1, tzinfo=timezone.utc)
            or rows[-1]["time_utc"] != datetime(2022, 12, 31, 23, tzinfo=timezone.utc)):
        raise ValueError("expected the 2015-2022 UTC record for station 44017")
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    hours = Counter(r["time_utc"].year for r in valid)
    peak = max(valid, key=lambda r: r["hs_m"])
    return {
        "id": "ndbc-44017-2015-2022",
        "status": "cited",
        "citation_id": "ndbc-44017-stdmet-2015-2022",
        "station": {"publisher_id": "44017", "latitude_deg": 40.693, "longitude_deg": -72.049,
                    "water_depth_m": 48.0},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_SWELL_S),
        "counts": count_scatter([r["hs_m"] for r in valid], [r["tp_s"] for r in valid],
                                tp_edges_s=TP_EDGES_SWELL_S),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction_distribution(rows, direction_rows, TP_EDGES_SWELL_S),
        "not_established": [
            "long-term statistics outside 2015-2022: other years of the buoy are not"
            " counted",
            f"partial years: 2017, 2018, 2019 and 2020 hold {hours[2017]:,}, {hours[2018]:,},"
            f" {hours[2019]:,} and {hours[2020]:,} of 8,760, 8,760, 8,760 and 8,784 hours with"
            f" both Hs and Tp; 2015, 2016, 2021 and 2022 hold {hours[2015]:,}, {hours[2016]:,},"
            f" {hours[2021]:,} and {hours[2022]:,}",
            "deployment positions during 2015-2022: the stdmet files hold no position;"
            " the station-page position of 26 Dec 2026 is used",
            f"storm extremes and return-period values: the largest hourly Hs, {peak['hs_m']:g} m on"
            f" {peak['time_utc']:%Y-%m-%d}, is a measured value, not a design extreme",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
        ],
    }


def build_ndbc_44025_2015_2022_record(
    path: str | Path = NDBC_44025_2015_2022,
    direction_path: str | Path = NDBC_44025_2015_2022_MWD,
) -> dict[str, Any]:
    """Catalogue row of NDBC station 44025 (Long Island, New York Bight), 2015-2022.

    The extract was built by ``scripts/data/ndbc_stdmet_wave_hourly.py`` from
    the yearly historical stdmet files 44025h2015 to 44025h2022 (the used
    record nearest each top of hour within 30 minutes). Hs reaches 7.08 m and
    DPD 17.39 s, so the 2 to 18 s Tp edges hold every hour. Position and water
    depth are those of the NDBC station page as read on 26 Dec 2026. The
    direction table counts the MWD of the same chosen records (``--mwd``
    extract of the same script).
    """
    for name, value in (("path", path), ("direction_path", direction_path)):
        if not isinstance(value, (str, Path)) or not value:
            raise ValueError(f"{name} must be a non-empty file path")
    rows = read_hourly(path)
    if any((r["hs_m"] is None) != (r["tp_s"] is None) for r in rows):
        raise ValueError("Hs and Tp must both be present or both be missing")
    valid = [r for r in rows if r["hs_m"] is not None]
    if not valid:
        raise ValueError("no valid Hs and Tp pairs")
    if (rows[0]["time_utc"] != datetime(2015, 1, 1, tzinfo=timezone.utc)
            or rows[-1]["time_utc"] != datetime(2022, 12, 31, 23, tzinfo=timezone.utc)):
        raise ValueError("expected the 2015-2022 UTC record for station 44025")
    direction_rows = read_hourly_direction(direction_path)
    direction = direction_distribution(rows, direction_rows)
    tp_direction = tp_direction_distribution(rows, direction_rows)
    hours = Counter(r["time_utc"].year for r in valid)
    peak = max(valid, key=lambda r: r["hs_m"])
    years = ", ".join(f"{year}: {hours[year]:,}" for year in range(2015, 2023))
    return {
        "id": "ndbc-44025-2015-2022",
        "status": "cited",
        "citation_id": "ndbc-44025-stdmet-2015-2022",
        "station": {"publisher_id": "44025", "latitude_deg": 40.258, "longitude_deg": -73.175,
                    "water_depth_m": 40.2},
        "period_basis": "dominant_wave_period_dpd",
        "record": record_summary(rows),
        "hs_edges_m": list(HS_EDGES_M),
        "tp_edges_s": list(TP_EDGES_S),
        "counts": count_scatter([r["hs_m"] for r in valid], [r["tp_s"] for r in valid]),
        "wave_direction": direction,
        "wave_direction_tp": tp_direction,
        "not_established": [
            "long-term statistics outside 2015-2022: other years of the buoy are not"
            " counted",
            f"hours with both Hs and Tp by year ({years}); a year holds 8,760 or 8,784 hours",
            "deployment positions during 2015-2022: the stdmet files hold no position;"
            " the station-page position of 26 Dec 2026 is used",
            f"storm extremes and return-period values: the largest hourly Hs, {peak['hs_m']:g} m on"
            f" {peak['time_utc']:%Y-%m-%d}, is a measured value, not a design extreme",
            "wind-sea/swell split and direction at periods other than DPD: MWD is the"
            " direction at DPD only; no spectral directional data are counted",
            "the BOEM wind lease areas themselves: the buoy is a point in the New York"
            " Bight, and no transfer of its 40.2 m waves to lease-area depths is made",
        ],
    }


RECORD_BUILDERS = (build_record, build_dotwa_rottnest_record, build_dotwa_exmouth_record,
                   build_dotwa_cape_naturaliste_record, build_ndbc_44008_multiyear_record,
                   build_ndbc_42002_multiyear_record, build_ndbc_44008_2015_2018_record,
                   build_ndbc_44008_2008_2013_record, build_ndbc_44008_1999_2007_record,
                   build_ndbc_42001_multiyear_record, build_ndbc_42040_multiyear_record,
                   build_ndbc_44008_1982_1995_record, build_ndbc_44017_2015_2022_record,
                   build_ndbc_44008_1996_1998_record,
                   build_ndbc_44025_2015_2022_record, build_dotwa_albany_record,
                   build_dotwa_cape_naturaliste_2005_2009_record)


def load_wave_scatter(directory: str | Path = DEFAULT_CATALOGUE) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation`` mapping.

    Accepted input: a directory holding ``schema.json``, ``data.json`` and
    ``sources.yml``; JSON numbers must be finite. Beyond the schema: the count
    table matches the edges, its total equals ``valid_hours``, valid plus
    missing hours equal the record length, ``record_hours`` equals the hours
    from ``start_utc`` to ``end_utc`` inclusive (both ``YYYY-MM-DDTHH:MM:SSZ``),
    and the gap count and longest gap are possible for the missing and valid
    hours (``_check_gaps``).

    Raises:
        CatalogueValidationError: files, schema, citations or values fail.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != DATABASE:
            raise CatalogueValidationError("schema database does not match request")
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"),
                          object_pairs_hook=_unique_pairs)
        sources = yaml.load((directory / "sources.yml").read_text(encoding="utf-8"),
                            Loader=_UniqueSafeLoader)
        _finite(data)
        Draft202012Validator(schema, format_checker=FormatChecker()).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]},
                             format_checker=FormatChecker()).validate(sources)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (OSError, ValueError, TypeError, KeyError, RecursionError,
            yaml.YAMLError, SchemaError):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None
    citations = sources["citations"]
    seen: set[str] = set()
    used: set[str] = set()
    result = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        _check_row(row)
        _check_components(row)
        components = row.get("component_direction")
        if components is not None:
            # Resolved here; the row's own ``citation`` stays the only one attached.
            if components["citation_id"] not in citations:
                raise CatalogueValidationError("unresolved component direction citation")
            used.add(components["citation_id"])
            _citation_address(citations[components["citation_id"]]["url"])
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _check_row(row: dict[str, Any]) -> None:
    try:
        _strictly_increasing(row["hs_edges_m"], "Hs edges")
        _strictly_increasing(row["tp_edges_s"], "Tp edges")
    except ValueError as exc:
        raise CatalogueValidationError(str(exc)) from None
    counts = row["counts"]
    if len(counts) != len(row["hs_edges_m"]) - 1 or any(
        len(line) != len(row["tp_edges_s"]) - 1 for line in counts
    ):
        raise CatalogueValidationError("count table shape does not match the bin edges")
    record = row["record"]
    if sum(map(sum, counts)) != record["valid_hours"]:
        raise CatalogueValidationError("count table total differs from valid hours")
    if record["valid_hours"] + record["missing_hours"] != record["record_hours"]:
        raise CatalogueValidationError("valid and missing hours do not sum to the record")
    _check_gaps(record)
    direction = row["wave_direction"]
    if direction is not None:
        table = direction["counts"]
        if len(table) != len(direction["hs_edges_m"]) - 1 or any(
            len(line) != len(direction["sector_centres_deg"]) for line in table
        ):
            raise CatalogueValidationError("direction table shape does not match its bins")
        if sum(map(sum, table)) != direction["valid_hours"]:
            raise CatalogueValidationError("direction table total differs from its valid hours")
        if direction["valid_hours"] + direction["missing_direction_hours"] != record["valid_hours"]:
            raise CatalogueValidationError("direction hours do not sum to the valid Hs/Tp hours")
    tp_table = row.get("wave_direction_tp")
    if tp_table is not None:
        if direction is None:
            raise CatalogueValidationError("a Tp-by-direction table needs the Hs-by-direction table")
        if tp_table["tp_edges_s"] != row["tp_edges_s"]:
            raise CatalogueValidationError("Tp-by-direction period edges differ from the scatter")
        for key in ("sector_centres_deg", "sector_width_deg", "missing_direction_hours"):
            if tp_table[key] != direction[key]:
                raise CatalogueValidationError(f"Tp-by-direction {key} differs from the Hs table")
        table = tp_table["counts"]
        if len(table) != len(tp_table["tp_edges_s"]) - 1 or any(
            len(line) != len(tp_table["sector_centres_deg"]) for line in table
        ):
            raise CatalogueValidationError("Tp-by-direction table shape does not match its bins")
        if sum(map(sum, table)) != tp_table["valid_hours"] or (
            tp_table["valid_hours"] != direction["valid_hours"]
        ):
            raise CatalogueValidationError(
                "Tp-by-direction table total differs from the direction table's valid hours")
        if any(sum(tp) != sum(hs) for tp, hs in zip(zip(*table), zip(*direction["counts"]))):
            raise CatalogueValidationError("Tp-by-direction sector totals differ from the Hs table")
        # With full coverage the grand totals agree, so these bounds force equality.
        if any(sum(line) > sum(period) for line, period in zip(table, zip(*counts))):
            raise CatalogueValidationError("Tp-by-direction period total exceeds the scatter")


def _check_gaps(record: dict[str, Any]) -> None:
    """Refuse a record summary that no hourly record can produce.

    With ``n`` record hours, ``v`` valid, ``m`` missing in ``g`` gaps: ``n`` is
    the hour count from ``start_utc`` to ``end_utc`` inclusive; ``g`` is 0
    exactly when ``m`` is 0; each gap holds at least one hour (``g <= m``) and
    two gaps are separated by at least one valid hour (``g <= v + 1``); the
    longest gap is at least the average, ``ceil(m / g)``, and at most what the
    other ``g - 1`` gaps of one hour leave, ``m - g + 1``.
    """
    try:
        start = _parse_time(record["start_utc"])
        end = _parse_time(record["end_utc"])
    except ValueError:
        raise CatalogueValidationError("record start and end must be YYYY-MM-DDTHH:MM:SSZ") from None
    if end < start or (end - start) % _HOUR:
        raise CatalogueValidationError("record end must be a whole number of hours after its start")
    if record["record_hours"] != (end - start) // _HOUR + 1:
        raise CatalogueValidationError("record hours differ from the hours from start to end")
    gaps, missing, longest = (record["gap_count"], record["missing_hours"],
                              record["longest_gap_hours"])
    if (gaps == 0) != (missing == 0) or gaps > missing or gaps > record["valid_hours"] + 1:
        raise CatalogueValidationError("gap count disagrees with missing and valid hours")
    if gaps and not -(-missing // gaps) <= longest <= missing - gaps + 1:
        raise CatalogueValidationError("longest gap disagrees with gap count and missing hours")
    if not gaps and longest != 0:
        raise CatalogueValidationError("longest gap of a record without gaps must be 0")


def _check_components(row: dict[str, Any]) -> None:
    table = row.get("component_direction")
    if table is None:
        return
    if "window_hours" in table:
        if table["valid_hours"] + table["missing_hours"] != table["window_hours"]:
            raise CatalogueValidationError(
                "component direction valid and missing hours do not sum to its window")
        if (table["window_hours"] > row["record"]["record_hours"]
                or table["valid_hours"] > row["record"]["valid_hours"]):
            raise CatalogueValidationError(
                "component direction window exceeds the Hs/Tp record")
        try:
            start = _parse_time(table["window_start_utc"])
            end = _parse_time(table["window_end_utc"])
            first = _parse_time(row["record"]["start_utc"])
            last = _parse_time(row["record"]["end_utc"])
        except (KeyError, ValueError):
            raise CatalogueValidationError("component direction window dates are not readable") from None
        if not first <= start <= end <= last:
            raise CatalogueValidationError(
                "component direction window dates lie outside the record or are reversed")
        if (end - start) // _HOUR + 1 != table["window_hours"]:
            raise CatalogueValidationError(
                "component direction window dates disagree with window_hours")
    elif any(table[key] != row["record"][key] for key in ("valid_hours", "missing_hours")):
        raise CatalogueValidationError("component direction hours differ from the Hs/Tp record")
    try:
        _strictly_increasing(table["hs_edges_m"], "component direction Hs edges")
    except ValueError as exc:
        raise CatalogueValidationError(str(exc)) from None
    width = table["sector_width_deg"]
    centres = table["sector_centres_deg"]
    if not math.isclose(len(centres) * width, 360.0) or any(
        not math.isclose(centre, k * width) for k, centre in enumerate(centres)
    ):
        raise CatalogueValidationError("component direction sectors must cover 360 degrees from north")
    for key in ("swell_counts", "wind_sea_counts"):
        counts = table[key]
        if len(counts) != len(table["hs_edges_m"]) - 1 or any(
            len(line) != len(table["sector_centres_deg"]) for line in counts
        ):
            raise CatalogueValidationError("component direction table shape does not match its bins")
        if sum(map(sum, counts)) != table["valid_hours"]:
            raise CatalogueValidationError("component direction table total differs from its valid hours")


def scatter_row(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Return one validated catalogue row with its citation."""
    rows = {row["id"]: row for row in load_wave_scatter(directory)}
    if row_id not in rows:
        raise ValueError(f"no wave scatter row {row_id!r}; known: {sorted(rows)}")
    return rows[row_id]


def sea_state_cases(
    row_id: str,
    directory: str | Path = DEFAULT_CATALOGUE,
    *,
    min_probability: float = 0.0,
) -> list[dict[str, Any]]:
    """One solver-neutral case spec per non-empty scatter bin.

    The representative ``Hs`` and ``Tp`` are the bin centres, a convention of
    this generator; the bin bounds are kept beside them. ``probability`` is the
    bin count over the valid hours of the record. Bins with a probability below
    ``min_probability`` are left out; their total is not redistributed.
    """
    if not 0.0 <= min_probability < 1.0:
        raise ValueError("min_probability must lie in [0, 1)")
    row = scatter_row(row_id, directory)
    hs_edges, tp_edges = row["hs_edges_m"], row["tp_edges_s"]
    total = row["record"]["valid_hours"]
    citation = row["citation"]
    source = f"{citation['publisher']}, {citation['title']}"
    cases = []
    for i, line in enumerate(row["counts"]):
        for j, count in enumerate(line):
            probability = count / total
            if count == 0 or probability < min_probability:
                continue
            hs_bin = [hs_edges[i], hs_edges[i + 1]]
            tp_bin = [tp_edges[j], tp_edges[j + 1]]
            bins = f"Hs [{hs_bin[0]}, {hs_bin[1]}) m, Tp [{tp_bin[0]}, {tp_bin[1]}) s"
            spec = {
                "case_id": f"seastate-{row['id']}-hs{i:02d}-tp{j:02d}",
                "basis": {"status": "cited", "statement": (
                    f"data/wave_scatter row {row['id']}: {count} of {total} valid hours in "
                    f"{bins}; {source}. Hs and Tp are bin centres")},
                "structure": {"note": "sea-state set only; combine with a structure row"},
                "line_types": [],
                "environment": {
                    "water_depth_m": row["station"]["water_depth_m"],
                    "wave": {
                        "type": "irregular",
                        "hs_m": 0.5 * (hs_bin[0] + hs_bin[1]),
                        "tp_s": 0.5 * (tp_bin[0] + tp_bin[1]),
                        "hs_bin_m": hs_bin,
                        "tp_bin_s": tp_bin,
                        "spectrum": "not established: the record gives Hs and Tp only",
                        "direction_deg": None,
                    },
                    "occurrence": {"hours": count, "probability": probability,
                                   "record_hours_valid": total},
                },
                "soil": {},
                "load_case": {"type": "irregular_wave", "note": "one sea state of the scatter"},
                "analysis": {"note": "solver-neutral; duration and seeds are the solver writer's"},
            }
            validate_case_spec(spec)
            cases.append(spec)
    return cases


def expand_matrix(
    row_id: str,
    axes: dict[str, list[Any]],
    directory: str | Path = DEFAULT_CATALOGUE,
    *,
    min_probability: float = 0.0,
) -> list[dict[str, Any]]:
    """Full-factorial matrix of every sea-state case over the caller's axes.

    Axis values are study inputs, not catalogue values: each case keeps them in
    ``parameters`` and its basis status is ``synthetic``. A varied water depth
    means the station's depth no longer applies to the case. The measured
    Hs/Tp bin, its centres and its occurrence must stay together.
    """
    fixed = ("environment.occurrence", "environment.wave.hs_m", "environment.wave.tp_s",
             "environment.wave.hs_bin_m", "environment.wave.tp_bin_s")
    if isinstance(axes, Mapping):
        for path in axes:
            if isinstance(path, str) and any(
                path == key or path.startswith(key + ".") or key.startswith(path + ".")
                for key in fixed
            ):
                raise ValueError(f"{path} would replace measured scatter data")
    cases = []
    for base in sea_state_cases(row_id, directory, min_probability=min_probability):
        base["basis"] = {"status": "synthetic", "statement": (
            f"parametric variation of cited sea state {base['case_id']}; the values in "
            f"parameters are study axes chosen by the caller. {base['basis']['statement']}")}
        cases.extend(full_factorial(base, axes))
    return cases


def write_catalogue(directory: str | Path = DEFAULT_CATALOGUE,
                    path: str | Path = NDBC_44008_2023) -> Path:
    """Write ``data.json`` in an existing directory using the NDBC 44008 2023 hourly file.

    Both arguments accept strings or paths. The input CSV (optionally gzipped)
    must be a different file from the output, including through links.
    """
    target = Path(directory) / "data.json"
    path = Path(path)
    if target.exists() and target.samefile(path):
        raise ValueError("catalogue output must differ from the NDBC input file")
    document = {
        "schema_version": 1,
        "database": DATABASE,
        "units": {"hs": "m", "tp": "s", "record": "h", "latitude": "deg", "longitude": "deg",
                  "water_depth": "m"},
        "records": [builder(path) if builder is build_record else builder() for builder in RECORD_BUILDERS],
    }
    target.write_text(json.dumps(document, indent=1) + "\n", encoding="utf-8")
    return target


if __name__ == "__main__":  # pragma: no cover - maintenance entry point
    print(write_catalogue())
