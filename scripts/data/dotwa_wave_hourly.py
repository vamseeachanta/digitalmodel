# ABOUTME: Build the hourly Hs/Tp extract of a WA Department of Transport wave buoy from its yearly netCDF files (#7313).
# ABOUTME: Reads with netCDF4 (not a package dependency); writes time_utc,hs_m,tp_s as CSV (gzip if .gz).
"""Hourly Hs and Tp extract of a WA Department of Transport (DoT) wave buoy.

The yearly delayed-mode files are public on the AODN/IMOS bucket, for example::

    https://imos-data.s3-ap-southeast-2.amazonaws.com/Department_of_Transport-Western_Australia/\
WAVE-BUOYS/DELAYED/WAVE-PARAMETERS/ROTTNEST-ISLAND-02/

Rules: a sample is used only when its ``WAVE_quality_control`` flag is 1
(good), WSSH and WPPE are present and WPPE is above zero; times are floored
to the UTC hour and the first good sample of each hour is kept (the buoy
reports every 30 or 60 minutes). A zero peak period is not a measured period:
the Cape Naturaliste 02 files carry WPPE 0.0 with flag 1, so the sample is
skipped and counted in the printed summary. Hours from ``--start`` to
``--end`` without a good sample are written with empty values, so the record
keeps its gaps. An output name ending in ``.gz`` is written as gzip with a
zero header time, so a rebuild gives the same bytes.

Usage::

    python scripts/data/dotwa_wave_hourly.py OUT.csv --start 2005-01-01T00:00:00Z \
        --end 2010-12-31T15:00:00Z FILE.nc [FILE.nc ...]
"""

from __future__ import annotations

import argparse
import gzip
import sys
from datetime import datetime, timedelta, timezone
from pathlib import Path

EPOCH = datetime(1950, 1, 1, tzinfo=timezone.utc)
FORMAT = "%Y-%m-%dT%H:%M:%SZ"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path)
    parser.add_argument("--start", required=True, help="first hour, UTC, e.g. 2005-01-01T00:00:00Z")
    parser.add_argument("--end", required=True, help="last hour, UTC")
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args(argv)

    import netCDF4
    import numpy as np

    start = datetime.strptime(args.start, FORMAT).replace(tzinfo=timezone.utc)
    end = datetime.strptime(args.end, FORMAT).replace(tzinfo=timezone.utc)
    hourly: dict[datetime, tuple[float, float]] = {}
    zero_period = 0
    for path in sorted(args.files):
        with netCDF4.Dataset(path) as ds:
            days = np.asarray(ds["TIME"][:], dtype=float)
            hs = np.ma.filled(ds["WSSH"][:].astype(float), np.nan)
            tp = np.ma.filled(ds["WPPE"][:].astype(float), np.nan)
            flag = np.ma.filled(ds["WAVE_quality_control"][:], -127)
        for d, h, t, f in zip(days, hs, tp, flag):
            if f != 1 or not (np.isfinite(h) and np.isfinite(t)):
                continue
            if t <= 0.0:
                zero_period += 1
                continue
            moment = EPOCH + timedelta(days=float(d))
            hour = moment.replace(minute=0, second=0, microsecond=0)
            if moment - hour >= timedelta(minutes=59, seconds=59.5):
                hour += timedelta(hours=1)  # float time just short of the next hour
            if start <= hour <= end and hour not in hourly:
                hourly[hour] = (round(float(h), 3), round(float(t), 3))
    lines = ["time_utc,hs_m,tp_s"]
    moment = start
    while moment <= end:
        value = hourly.get(moment)
        lines.append(f"{moment.strftime(FORMAT)},"
                     + (f"{value[0]:g},{value[1]:g}" if value else ","))
        moment += timedelta(hours=1)
    text = ("\n".join(lines) + "\n").encode("utf-8")
    if args.out.suffix == ".gz":
        # mtime=0 and no file name in the header: the same input gives the same bytes.
        with open(args.out, "wb") as raw, gzip.GzipFile(
                filename="", mode="wb", fileobj=raw, mtime=0, compresslevel=9) as handle:
            handle.write(text)
    else:
        # Plain text, so the repository's identifier scan can read it.
        args.out.write_bytes(text)
    print(f"{args.out}: {len(lines) - 1} hours, {len(hourly)} with a good Hs/Tp pair, "
          f"{zero_period} zero-period samples skipped")
    return 0


if __name__ == "__main__":
    sys.exit(main())
