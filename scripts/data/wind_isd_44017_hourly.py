"""Build the hourly wind file of NDBC buoy 44017 (Montauk Point) from NOAA ISD.

Source: NOAA Integrated Surface Database (ISD), station 996330-99999
("23 NAUTICAL MILES SOUTHWEST OF MONTAUK P", the WMO number of buoy 44017;
isd-history.csv position 40.700 N 72.000 W), yearly files
https://noaa-isd-pds.s3.amazonaws.com/data/{YEAR}/996330-99999-{YEAR}.gz
(NOAA Open Data Dissemination, US Government work, public domain).

Usage::

    python scripts/data/wind_isd_44017_hourly.py <dir with 996330-99999-YYYY.gz> <out.csv.gz>

The rules are those of ``wind_isd_44008_hourly.py`` (quality codes 1 and 9,
calm kept as 0 m/s, nearest valid record to each hour within 30 minutes,
calendar years with at least 70 % of hours); only the station and position
change. The position tolerance is 0.15 degree: the 2002 to 2004 records give
40.700 N 72.000 W and the 2008 records 40.567 N 72.000 W (0.133 degree south);
both are kept as one station. A few garbled positions (for example 41.1 N
66.6 W in 2002) are dropped.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path


def _base():
    path = Path(__file__).with_name("wind_isd_44008_hourly.py")
    spec = importlib.util.spec_from_file_location("wind_isd_44008_hourly", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    mod.STATION = "996330-99999"
    mod.LAT, mod.LON, mod.POS_TOL = 40.70, -72.00, 0.15
    return mod



def main(argv=None) -> int:
    return _base().main(sys.argv[1:] if argv is None else argv)


if __name__ == "__main__":
    raise SystemExit(main())
