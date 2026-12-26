"""Build the hourly wind file of the Ekofisk oil platform (North Sea) from NOAA ISD.

Source: NOAA Integrated Surface Database (ISD), station 014033-99999
("EKOFISK OIL PLTFRM", Norway, ICAO ENEK, isd-history.csv position 56.550 N
3.250 E), yearly files
https://noaa-isd-pds.s3.amazonaws.com/data/{YEAR}/014033-99999-{YEAR}.gz
(NOAA Open Data Dissemination, US Government work, public domain).

Usage::

    python scripts/data/wind_isd_014033_hourly.py <dir with 014033-99999-YYYY.gz> <out.csv.gz>

Processing reuses ``wind_isd_868905_hourly.py`` (position within 0.1 degree,
ISD quality codes 1 and 9, calm kept as 0 m/s, a variable wind kept as a speed
without a direction, the valid record nearest each top of hour within 30
minutes, calendar years with at least 70 % of hours) with one added rule: only
report type FM-13 (SYNOP report from a sea station) is read. The station
reported FM-15 (METAR) to 2016 and FM-13 from 2018; mixing the two would put
two report types, whose averaging the record does not state, in one statistic.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

STATION = "014033-99999"
LAT, LON = 56.550, 3.250
REPORT_TYPES = {"FM-13"}


def _base():
    path = Path(__file__).with_name("wind_isd_868905_hourly.py")
    spec = importlib.util.spec_from_file_location("wind_isd_868905_hourly", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def configured():
    """The 868905 builder set to this station, reading FM-13 reports only."""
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
