"""Build the hourly wind file of the Heidrun platform (Norwegian Sea) from NOAA ISD.

Source: NOAA Integrated Surface Database (ISD), station 011025-99999
("HEIDRUN", Norway, ICAO ENHE, isd-history.csv position 65.333 N 7.317 E),
yearly files
https://noaa-isd-pds.s3.amazonaws.com/data/{YEAR}/011025-99999-{YEAR}.gz
(NOAA Open Data Dissemination, US Government work, public domain).

Usage::

    python scripts/data/wind_isd_011025_hourly.py <dir with 011025-99999-YYYY.gz> <out.csv.gz>

Processing reuses ``wind_isd_868905_hourly.py`` (position within 0.1 degree,
ISD quality codes 1 and 9, calm kept as 0 m/s, a variable wind kept as a speed
without a direction, the valid record nearest each top of hour within 30
minutes, calendar years with at least 70 % of hours) with one added rule: only
report type FM-15 (METAR) is read. Every record in the 2013 to 2025 files is
FM-15; the rule keeps a later file with another report type out of the same
statistic.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

STATION = "011025-99999"
LAT, LON = 65.333, 7.317
REPORT_TYPES = {"FM-15"}


def _base():
    path = Path(__file__).with_name("wind_isd_868905_hourly.py")
    spec = importlib.util.spec_from_file_location("wind_isd_868905_hourly", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def configured():
    """The 868905 builder set to this station, reading FM-15 reports only."""
    mod = _base()
    mod.STATION, mod.LAT, mod.LON = STATION, LAT, LON
    parse = mod.parse_line

    def parse_line(line: str):
        if line[41:46] not in REPORT_TYPES:
            return None
        return parse(line)

    mod.parse_line = parse_line
    return mod


def main(argv=None) -> int:
    return configured().main(sys.argv[1:] if argv is None else argv)


if __name__ == "__main__":
    raise SystemExit(main())
