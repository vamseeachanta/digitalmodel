# ABOUTME: Rebuild a measured current profile of data/regional_metocean from an IMOS ANMN hourly velocity file (#7311).
# ABOUTME: Reads the netCDF with netCDF4 (not a package dependency) and prints the profile JSON block.
"""Current speed statistics by depth bin from an IMOS ANMN hourly velocity product.

Usage (the source file is about 20 MB and is not held in the repository)::

    curl -O https://imos-data.s3-ap-southeast-2.amazonaws.com/IMOS/ANMN/QLD/PIL200/hourly_timeseries/\
IMOS_ANMN-QLD_VZ_20120220_PIL200_FV02_velocity-hourly-timeseries_END-20140817_C-20220622.nc
    python scripts/data/imos_current_profile.py <file.nc> --bin-size 10 --top 200

PIL100 (ADCP cells 8 m apart, so 8 m bins from 6 m hold one cell each)::

    python scripts/data/imos_current_profile.py <PIL100 file.nc> --bin-size 8 --first-edge 6 --top 86

KIM200 (ADCP cells 10 m apart; the five deployments put the deepest cell between
176.5 m and 179.6 m, so 10 m bins from 3 m hold one cell each)::

    python scripts/data/imos_current_profile.py <KIM200 file.nc> --bin-size 10 --first-edge 3 --top 183

The printed ``bins``, ``record_hours`` and ``source_file_sha256`` must equal
the stored profile in ``data/regional_metocean/data.json``. The statistics
come from :func:`digitalmodel.data_systems.regional_metocean.summarise_current_profile`.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import sys
from pathlib import Path

from digitalmodel.data_systems.regional_metocean import summarise_current_profile


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("path", type=Path, help="IMOS ANMN velocity-hourly-timeseries netCDF file")
    parser.add_argument("--bin-size", type=float, default=10.0, help="depth bin size (m)")
    parser.add_argument("--top", type=float, default=200.0, help="deepest bin edge (m)")
    parser.add_argument("--first-edge", type=float, default=0.0,
                        help="shallowest bin edge (m); set it so each bin holds one ADCP cell")
    parser.add_argument("--min-coverage", type=float, default=0.9,
                        help="fraction of the fullest bin's sample count a bin must hold")
    args = parser.parse_args(argv)

    import netCDF4
    import numpy as np

    digest = hashlib.sha256(args.path.read_bytes()).hexdigest()
    with netCDF4.Dataset(args.path) as ds:
        edges = np.arange(args.first_edge, args.top + args.bin_size / 2, args.bin_size)
        bins, hours = summarise_current_profile(
            ds["TIME"][:], ds["DEPTH"][:], ds["UCUR"][:], ds["VCUR"][:],
            bin_edges_m=edges, min_coverage=args.min_coverage)
        out = {"source_file_sha256": digest, "site_code": ds.site_code,
               "time_coverage": [ds.time_coverage_start, ds.time_coverage_end],
               "latitude_deg": round(float(np.mean(ds["LATITUDE"][:])), 4),
               "longitude_deg": round(float(np.mean(ds["LONGITUDE"][:])), 4),
               "record_hours": hours, "bins": bins}
    json.dump(out, sys.stdout, indent=1)
    print()
    return 0


if __name__ == "__main__":
    sys.exit(main())
