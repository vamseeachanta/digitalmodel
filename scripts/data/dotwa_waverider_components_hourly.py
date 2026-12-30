# ABOUTME: Build the hourly swell and wind-sea extract of a WA DoT Waverider buoy from its FV01 netCDF files (#7313).
# ABOUTME: Reads with netCDF4 (not a package dependency); writes swell and wind-sea Hs and peak direction as plain CSV.
"""Hourly swell and wind-sea Hs and peak direction of a WA DoT Waverider buoy.

The delayed-mode WAVE-PARAMETERS files of the DoT WA buoys hold no direction
variable. The older Waverider FV01 collection of the same buoys does, for the
swell and wind-sea parts only, for example::

    https://imos-data.s3-ap-southeast-2.amazonaws.com/Department_of_Transport-Western_Australia/\
Waverider_Buoys/DELAYED/Exmouth/EXM52/

Variables read: SWSSH and WWSSH (swell and wind-sea significant height, m),
SWPD and WWPD (from-direction at the spectral peak of each part, degree,
``reference_datum`` magnetic north, clockwise). The files carry no quality
flag variable. Times are floored to the UTC hour and the first sample of each
hour is kept, the rule of ``dotwa_wave_hourly.py``; hours from ``--start`` to
``--end`` without a sample are written with empty values.

Usage::

    python scripts/data/dotwa_waverider_components_hourly.py OUT.csv \
        --start 2006-10-03T16:00:00Z --end 2009-08-17T03:00:00Z FILE.nc [FILE.nc ...]
"""

from __future__ import annotations

import argparse
import math
import sys
from datetime import datetime, timedelta, timezone
from pathlib import Path

EPOCH = datetime(1950, 1, 1, tzinfo=timezone.utc)
FORMAT = "%Y-%m-%dT%H:%M:%SZ"
COLUMNS = ("SWSSH", "SWPD", "WWSSH", "WWPD")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("out", type=Path)
    parser.add_argument("--start", required=True, help="first hour, UTC, e.g. 2006-10-03T16:00:00Z")
    parser.add_argument("--end", required=True, help="last hour, UTC")
    parser.add_argument("files", nargs="+", type=Path)
    args = parser.parse_args(argv)

    start = datetime.strptime(args.start, FORMAT).replace(tzinfo=timezone.utc)
    end = datetime.strptime(args.end, FORMAT).replace(tzinfo=timezone.utc)
    if start.minute or start.second or end.minute or end.second:
        parser.error("--start and --end must be whole UTC hours")
    if start > end:
        parser.error("--start must not be after --end")
    if args.out.exists() and any(args.out.samefile(path) for path in args.files):
        parser.error("output must differ from every input file")

    import netCDF4
    import numpy as np

    hourly: dict[datetime, tuple[float, ...]] = {}
    for path in sorted(args.files):
        with netCDF4.Dataset(path) as ds:
            for name in ("SWPD", "WWPD"):
                if ds[name].getncattr("reference_datum") != "magnetic north":
                    raise SystemExit(f"{path}: {name} is not referenced to magnetic north")
            days = np.asarray(ds["TIME"][:], dtype=float)
            values = [np.ma.filled(ds[name][:].astype(float), np.nan) for name in COLUMNS]
        for i, d in enumerate(days):
            sample = tuple(float(column[i]) for column in values)
            if not all(math.isfinite(v) for v in sample):
                continue
            moment = EPOCH + timedelta(days=float(d))
            hour = moment.replace(minute=0, second=0, microsecond=0)
            if moment - hour >= timedelta(minutes=59, seconds=59.5):
                hour += timedelta(hours=1)  # float time just short of the next hour
            if start <= hour <= end and hour not in hourly:
                hourly[hour] = tuple(round(v, 3) for v in sample)
    lines = ["time_utc,swell_hs_m,swell_dir_deg,wind_sea_hs_m,wind_sea_dir_deg"]
    moment = start
    while moment <= end:
        value = hourly.get(moment)
        lines.append(f"{moment.strftime(FORMAT)},"
                     + (",".join(f"{v:g}" for v in value) if value else ",,,"))
        moment += timedelta(hours=1)
    # Plain text, so the repository's identifier scan can read it.
    args.out.write_text("\n".join(lines) + "\n", encoding="utf-8")
    print(f"{args.out}: {len(lines) - 1} hours, {len(hourly)} with swell and wind-sea values")
    return 0


if __name__ == "__main__":
    sys.exit(main())
