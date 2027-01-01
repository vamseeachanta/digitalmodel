# ABOUTME: Deepwater well inventory by first-production year from BSEE OGOR-A rows (#891),
# ABOUTME: filtered by planning area and borehole water depth; feeds project_rig_days.
"""
digitalmodel.well_access.bsee_inventory
=======================================

Count the wells that produced in one OGOR-A year by their first-production
year, for :func:`digitalmodel.well_access.project_rig_days`.

A row is one completion-month of the BSEE OGOR-A delimited file
(https://www.data.bsee.gov/Production/Files/ogora<year>delimit.zip), 19 text
fields. Fields used (0-based): 3 days on production, 5 oil volume, 6 gas
volume, 8 API well number, 10 area and block (the area code is its first two
letters), 16 first-production date YYYYMMDD (blank allowed).

A well (12-digit API, so a wellbore including its sidetrack code) is counted
when at least one of its rows has days, oil or gas above zero and an area in
``areas``; row order does not matter. Its first-production year is the
earliest date over all its rows, in any area. BSEE words FIRST_PROD_DATE as
the date a lease is first placed on production, but in the 2025 file it
differs between wells on the same lease, so it is used as a well date. Water depth (ft)
comes from the BSEE borehole file (``WATER_DEPTH`` by ``API_WELL_NUMBER``).
Scope is GoM federal OCS only.

Run ``python -m digitalmodel.well_access.bsee_inventory <ogora.txt>
<well_data.csv> [min_water_depth_ft]`` to print YAML inventory rows.
"""

from __future__ import annotations

import csv
import datetime
import math
import sys
from typing import Iterable, Mapping, Sequence

from digitalmodel.common.validate import non_negative

# Deepwater planning-area proxy used on #891.
DEEPWATER_AREAS = ("AC", "AT", "DC", "EW", "GB", "GC", "KC", "MC", "VK", "WR")


def _count(name: str, text: object) -> int:
    if not isinstance(text, str) or not text.strip().isdigit():
        raise ValueError(f"{name} must be digits, got {text!r}")
    return int(text.strip())


def inventory_by_first_year(
    ogor_rows: Iterable[Sequence[str]],
    water_depth_ft: Mapping[str, object] | None = None,
    areas: Iterable[str] = DEEPWATER_AREAS,
    min_water_depth_ft: object = 0.0,
) -> dict[int, int]:
    """Return ``{first-production year: active wells}`` for wells in ``areas``.

    Domain: ``ogor_rows`` rows of at least 17 text fields; days and volumes are
    digits, API (field 8) and area (field 10) non-blank text, the date blank
    or a calendar date YYYYMMDD from 1900 on. ``areas`` is an iterable of
    two-letter area codes, matched case-sensitively.
    ``min_water_depth_ft`` finite >= 0. When it is above 0, every active well
    in ``areas`` needs a finite depth >= 0 in ``water_depth_ft`` (by API); a
    well counts when its depth is >= the minimum (within rel 1e-9). An active
    well without a date raises ValueError. Booleans, NaN, None, complex, time
    values, blank API or area and malformed text are refused.
    """
    floor = non_negative("min_water_depth_ft", min_water_depth_ft)
    if isinstance(areas, (str, bytes)):
        raise TypeError("areas must be an iterable of area codes")
    area_codes = tuple(areas)  # A one-shot iterable must work for every row.
    for code in area_codes:
        if not isinstance(code, str):
            raise TypeError("areas must contain text codes")
        if len(code) != 2 or not code.isascii() or not code.isalpha():
            raise ValueError(f"areas must contain two-letter codes, got {code!r}")
    wells: dict[str, list] = {}
    for i, row in enumerate(ogor_rows):
        if isinstance(row, str) or len(row) < 17:
            raise ValueError(f"OGOR row {i} must hold at least 17 fields")
        for k in (8, 10):
            if not isinstance(row[k], str) or not row[k].strip():
                raise ValueError(f"OGOR row {i} field {k} must be non-blank text, got {row[k]!r}")
        api, date = row[8].strip(), row[16]
        state = wells.setdefault(api, [False, None])
        producing = any([_count(f"OGOR row {i} field {k}", row[k]) > 0 for k in (3, 5, 6)])
        if producing and row[10].strip()[:2] in area_codes:
            state[0] = True  # never cleared: one producing row in ``areas`` counts the well
        if isinstance(date, str) and not date.strip():
            continue
        if not isinstance(date, str) or len(date.strip()) != 8 or not date.strip().isdigit():
            raise ValueError(f"OGOR row {i} first-production date must be YYYYMMDD, got {date!r}")
        try:
            year = datetime.date.fromisoformat(date.strip()).year
        except ValueError as exc:
            raise ValueError(f"OGOR row {i} invalid first-production date {date!r}") from exc
        if year < 1900:
            raise ValueError(f"OGOR row {i} first-production date precedes 1900, got {date!r}")
        state[1] = year if state[1] is None else min(state[1], year)
    cohorts: dict[int, int] = {}
    for api, (active_in_area, year) in wells.items():
        if not active_in_area:
            continue
        if year is None:
            raise ValueError(f"active well {api} has no first-production date")
        if floor > 0:
            if water_depth_ft is None or api not in water_depth_ft:
                raise ValueError(f"well {api} has no water depth")
            depth = non_negative(f"water depth of {api}", water_depth_ft[api])
            if depth < floor and not math.isclose(depth, floor, rel_tol=1e-9):
                continue
        cohorts[year] = cohorts.get(year, 0) + 1
    return dict(sorted(cohorts.items()))


def main(argv: Sequence[str]) -> None:  # pragma: no cover - thin file wrapper
    with open(argv[1], newline="", encoding="latin-1") as fh:
        rows = list(csv.reader(fh))
    with open(argv[2], newline="", encoding="utf-8") as fh:
        depth = {
            r["API_WELL_NUMBER"].strip(): float(r["WATER_DEPTH"])
            for r in csv.DictReader(fh)
            if r["WATER_DEPTH"].strip()
        }
    floor = float(argv[3]) if len(argv) > 3 else 0.0
    for year, n in inventory_by_first_year(rows, depth, min_water_depth_ft=floor).items():
        print(f"- {{first_year: {year}, last_year: {year}, wells: {n}}}")


if __name__ == "__main__":  # pragma: no cover
    main(sys.argv)
