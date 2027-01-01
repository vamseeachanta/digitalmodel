#!/usr/bin/env python
"""Hourly Hs and Tp series from an NDBC standard meteorological file.

Usage:
    python scripts/lookup/prepare_weather_data.py RAW_TXT [--out docs/lookup/weather/ndbc_46042_2019_hourly.csv]

The raw file is the NDBC historical standard meteorological record of station
46042 (Monterey) for 2019, from

    https://www.ndbc.noaa.gov/view_text_file.php?filename=46042h2019.txt.gz&dir=data/historical/stdmet/

NDBC data are US Government work. Wave values (WVHT, DPD) are reported once an
hour, at minute 50 until 10 November 2019 and at minute 40 after it. Each
output row is one UTC hour HH:00 of 2019 and holds the one wave reading taken
within that hour, so the series has exactly 8760 rows. An hour with no
wave reading (99.00) is written as an empty field and read back as NaN.
DPD, the dominant wave period, is the period of the spectral peak, used here
as Tp.
"""

from __future__ import annotations

import argparse
import datetime as dt
import math
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_OUT = ROOT / "docs" / "lookup" / "weather" / "ndbc_46042_2019_hourly.csv"
MISSING = "99.00"


def read_raw(path: Path) -> dict:
    """Map ``datetime`` of the hour to (Hs, Tp) strings from the hourly wave rows."""
    readings = {}
    for line in path.read_text(encoding="ascii").splitlines():
        if line.startswith("#") or not line.strip():
            continue
        f = line.split()
        yy, mm, dd, hh, _mn = (int(x) for x in f[:5])
        if yy != 2019 or not 0 <= _mn < 60 or len(f) < 10:
            raise ValueError("expected a 2019 NDBC observation")
        hs, tp = f[8], f[9]
        if hs == MISSING:
            continue  # rows between the hourly wave readings
        stamp = dt.datetime(yy, mm, dd, hh)
        if tp == MISSING:
            raise ValueError(f"{stamp}: Hs without a dominant period")
        for name, raw in (("WVHT", hs), ("DPD", tp)):
            value = float(raw)
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{stamp}: invalid {name}")
        if stamp in readings:
            raise ValueError(f"{stamp}: two wave readings in one hour")
        readings[stamp] = (hs, tp)
    if not readings:
        raise ValueError("no wave readings for 2019")
    return readings


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("raw", type=Path)
    ap.add_argument("--out", type=Path, default=DEFAULT_OUT)
    args = ap.parse_args(argv)
    readings = read_raw(args.raw)
    start = dt.datetime(2019, 1, 1)
    rows = ["time_utc,hs_m,tp_s"]
    valid = 0
    for k in range(8760):
        t = start + dt.timedelta(hours=k)
        hs, tp = readings.get(t, ("", ""))
        valid += bool(hs)
        rows.append(f"{t:%Y-%m-%dT%H:%M},{hs},{tp}")
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text("\n".join(rows) + "\n", encoding="ascii", newline="\n")
    print(f"{args.out}: 8760 hours, {valid} with Hs and Tp")


if __name__ == "__main__":
    main()
