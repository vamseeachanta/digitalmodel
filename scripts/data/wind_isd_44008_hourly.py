"""Build the multi-year hourly wind file of NDBC buoy 44008 from NOAA ISD.

Source: NOAA Integrated Surface Database (ISD), station 992790-99999
("NANTUCKET 54NM SOUTHEAST OF NANTUCKET", the WMO number of buoy 44008),
yearly files https://noaa-isd-pds.s3.amazonaws.com/data/{YEAR}/992790-99999-{YEAR}.gz
(NOAA Open Data Dissemination, US Government work, public domain).

Usage::

    python scripts/data/wind_isd_44008_hourly.py <dir with 992790-99999-YYYY.gz> <out.csv.gz>

Processing (mandatory data section of the ISD fixed-width record):

* Position: records whose reported position is more than 0.1 degree from
  40.50 N, 69.43 W are dropped (a few garbled positions in 2001 to 2003).
* Quality: wind direction and speed are kept with ISD quality codes 1
  ("passed all quality control checks") and 9 ("passed gross limits check
  if element is present"); the file contains no other codes for wind.
* Calm (type code C, speed 0): kept as 0 m/s with an empty direction.
  Missing speed (9999) or a non-calm record without a direction (999) is
  dropped.
* One record per hour: the valid record nearest the top of the hour within
  30 minutes.
* Year selection: a calendar year is written only when at least
  ``MIN_COMPLETENESS`` of its hours carry a valid wind record.

Output columns match the packaged 2023 NDBC file
(``time_utc, wspd_ms, wdir_deg, wvht_m, dpd_s``); the wave columns are empty,
since the ISD record holds no wave data.
"""

from __future__ import annotations

import calendar
import csv
import gzip
import io
import sys
from datetime import datetime, timedelta
from pathlib import Path

STATION = "992790-99999"
LAT, LON, POS_TOL = 40.50, -69.43, 0.1
QC_KEEP = {"1", "9"}
MIN_COMPLETENESS = 0.70


def parse_line(line: str):
    """(time, speed m/s, direction deg or None) or None if the wind is unusable."""
    t = datetime.strptime(line[15:27], "%Y%m%d%H%M")
    lat, lon = int(line[28:34]) / 1000.0, int(line[34:41]) / 1000.0
    if abs(lat - LAT) > POS_TOL or abs(lon - LON) > POS_TOL:
        return None
    d, dq, typ, s, sq = line[60:63], line[63], line[64], line[65:69], line[69]
    if s == "9999" or sq not in QC_KEEP:
        return None
    speed = int(s) / 10.0
    if typ == "C" and speed == 0.0:
        return t, 0.0, None
    if d == "999" or dq not in QC_KEEP:
        return None
    return t, speed, float(int(d))


def hourly(records):
    """Nearest valid record to each top of hour, within 30 minutes."""
    best: dict[datetime, tuple[float, tuple]] = {}
    for t, u, d in records:
        h = (t + timedelta(minutes=30)).replace(minute=0, second=0, microsecond=0)
        lag = abs((t - h).total_seconds())
        if lag <= 1800 and (h not in best or lag < best[h][0]):
            best[h] = (lag, (u, d))
    return {h: v for h, (_, v) in best.items()}


def build(src_dir: Path):
    rows, summary = [], []
    for f in sorted(src_dir.glob(f"{STATION}-*.gz")):
        year = int(f.name[-7:-3])
        recs = []
        with gzip.open(f, "rt") as fh:
            for line in fh:
                p = parse_line(line)
                if p is not None and p[0].year in (year, year - 1, year + 1):
                    recs.append(p)
        hrs = {h: v for h, v in hourly(recs).items() if h.year == year}
        n_hours = (366 if calendar.isleap(year) else 365) * 24
        frac = len(hrs) / n_hours
        summary.append((year, len(hrs), n_hours, frac, sum(1 for v in hrs.values() if v[1] is None)))
        if frac < MIN_COMPLETENESS:
            continue
        for h in sorted(hrs):
            u, d = hrs[h]
            rows.append((h.strftime("%Y-%m-%dT%H:%M:%SZ"), f"{u:.1f}", "" if d is None else f"{d:.0f}", "", ""))
    return rows, summary


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    src, out = Path(argv[0]), Path(argv[1])
    rows, summary = build(src)
    with open(out, "wb") as raw, gzip.GzipFile(filename="", mode="wb", fileobj=raw, mtime=0) as gz:
        text = io.TextIOWrapper(gz, encoding="utf-8", newline="")
        w = csv.writer(text, lineterminator="\n")
        w.writerow(["time_utc", "wspd_ms", "wdir_deg", "wvht_m", "dpd_s"])
        w.writerows(rows)
        text.flush()
        text.detach()
    print("year,valid_hours,hours,completeness,calm_hours,used")
    for y, n, tot, frac, calm in summary:
        print(f"{y},{n},{tot},{frac:.3f},{calm},{'yes' if frac >= MIN_COMPLETENESS else 'no'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
