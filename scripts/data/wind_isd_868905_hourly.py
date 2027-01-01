"""Build the hourly wind file of the Albacora P-25 platform (Campos Basin) from NOAA ISD.

Source: NOAA Integrated Surface Database (ISD), station 868905-99999
("ALBACORA P25 OIL PLATFORM", Brazil, isd-history.csv position 22.100 S
39.917 W; METAR identifier SBLB in the record remarks), yearly files
https://noaa-isd-pds.s3.amazonaws.com/data/{YEAR}/868905-99999-{YEAR}.gz
(NOAA Open Data Dissemination, US Government work, public domain).

Usage::

    python scripts/data/wind_isd_868905_hourly.py <dir with 868905-99999-YYYY.gz> <out.csv.gz>

Processing differs from ``wind_isd_44008_hourly.py`` in one rule only: the
record is a METAR station, so a variable wind (type code V with direction 999,
METAR ``VRB``) is kept as a speed without a direction. The other rules are the
same and reuse that script: position within 0.1 degree, ISD quality codes 1
and 9, calm (type C, speed 0) kept as 0 m/s, the valid record nearest each top
of hour within 30 minutes, calendar years with at least 70 % of hours.
"""

from __future__ import annotations

import calendar
import csv
import gzip
import importlib.util
import io
import sys
from datetime import datetime, timedelta
from pathlib import Path

STATION = "868905-99999"
LAT, LON, POS_TOL = -22.100, -39.917, 0.1
QC_KEEP = {"1", "9"}
MIN_COMPLETENESS = 0.70
CROSS_YEAR = False


def _base():
    path = Path(__file__).with_name("wind_isd_44008_hourly.py")
    spec = importlib.util.spec_from_file_location("wind_isd_44008_hourly", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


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
    if typ == "V" and d == "999":
        return t, speed, None
    if d == "999" or dq not in QC_KEEP:
        return None
    return t, speed, float(int(d))


def build(src_dir: Path):
    hourly = _base().hourly
    rows, summary = [], []
    files = sorted(src_dir.glob(f"{STATION}-*.gz"))
    by_year = {int(f.name[-7:-3]): [] for f in files}
    for f in files:
        year = int(f.name[-7:-3])
        with gzip.open(f, "rt") as fh:
            for line in fh:
                p = parse_line(line)
                if p is not None and p[0].year in (year, year - 1, year + 1):
                    target = (p[0] + timedelta(minutes=30)).year if CROSS_YEAR else year
                    if target in by_year:
                        by_year[target].append(p)
    for year, recs in by_year.items():
        hrs = {h: v for h, v in hourly(recs).items() if h.year == year}
        n_hours = (366 if calendar.isleap(year) else 365) * 24
        frac = len(hrs) / n_hours
        calm = sum(1 for v in hrs.values() if v[0] == 0.0)
        variable = sum(1 for v in hrs.values() if v[1] is None and v[0] > 0.0)
        summary.append((year, len(hrs), n_hours, frac, calm, variable))
        if frac < MIN_COMPLETENESS:
            continue
        for h in sorted(hrs):
            u, d = hrs[h]
            rows.append((h.strftime("%Y-%m-%dT%H:%M:%SZ"), f"{u:.1f}",
                         "" if d is None else f"{d:.0f}", "", ""))
    return rows, summary


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    src, out = Path(argv[0]), Path(argv[1])
    rows, summary = build(src)
    if not rows:
        print(f"No qualifying wind hours for {STATION}", file=sys.stderr)
        return 1
    with open(out, "wb") as raw, gzip.GzipFile(filename="", mode="wb", fileobj=raw, mtime=0) as gz:
        text = io.TextIOWrapper(gz, encoding="utf-8", newline="")
        w = csv.writer(text, lineterminator="\n")
        w.writerow(["time_utc", "wspd_ms", "wdir_deg", "wvht_m", "dpd_s"])
        w.writerows(rows)
        text.flush()
        text.detach()
    print("year,valid_hours,hours,completeness,calm_hours,variable_hours,used")
    for y, n, tot, frac, calm, var in summary:
        print(f"{y},{n},{tot},{frac:.3f},{calm},{var},{'yes' if frac >= MIN_COMPLETENESS else 'no'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
