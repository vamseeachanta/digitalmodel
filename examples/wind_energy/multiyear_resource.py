"""Multi-year wind resource basis of the reference farm and its checks.

Runs the reference case with the ``isd_44008_1984_2008`` resource basis
(buoy 44008, NOAA Integrated Surface Database, 18 calendar years) and
writes the full result plus the checks below.

* Consistency of the record mean with the NDBC climatic summary 1982-2008
  (6.48 m/s, cited by the reference case).
* Gap bias: per-year mean speed over the hours recorded against the mean of
  the monthly means.
* Sensitivities: shear exponent 0.14, anemometer height 5.0 m, only years
  with at least 90% of hours recorded.
* Resolution: the ISD record carries whole m/s and 10 degree directions; the
  2023 case year is rerun with its wind rounded the same way.

    python examples/wind_energy/multiyear_resource.py [result.json] [checks.json]
"""

from __future__ import annotations

import copy
import csv
import gzip
import json
import sys
import tempfile
from pathlib import Path

import numpy as np

from digitalmodel.wind_energy.power_curve import DATA_DIR
from digitalmodel.wind_energy.workflow import load_config, load_metocean, run

BASIS = "isd_44008_1984_2008"
NDBC_SUMMARY_MEAN_MS = 6.48  # NDBC climatic summary 1982-2008, as cited in the reference case


def _key(r: dict) -> dict:
    e, rb = r["energy"], r.get("resource_basis")
    out = {"hub_mean_ms": r["resource"]["mean_speed_hub_ms"], "net_cf": e["net_cf"],
           "wake_loss_pct": e["wakes"][e["main_wake_model"]]["wake_loss_pct"],
           "lcoe_fcr_usd_per_mwh": r["lcoe"]["fcr_usd_per_mwh"]}
    if rb:
        out["net_cf_std"] = rb["net_cf_spread"]["std"]
        out["lcoe_std_usd_per_mwh"] = rb["lcoe_fcr_spread_usd_per_mwh"]["std"]
    return out


def _gap_bias(met: dict) -> list[dict]:
    ok = np.isfinite(met["wspd"])
    t, u = met["time"][ok], met["wspd"][ok]
    years = np.array([int(x[:4]) for x in t])
    months = np.array([int(x[5:7]) for x in t])
    rows = []
    for y in np.unique(years):
        m = years == y
        mm = [u[m & (months == k)].mean() for k in range(1, 13) if np.any(m & (months == k))]
        rows.append({"year": int(y), "months_with_data": len(mm), "mean_ms": round(float(u[m].mean()), 3),
                     "mean_of_monthly_means_ms": round(float(np.mean(mm)), 3)})
    return rows


def _rounded_2023(tmp: Path) -> Path:
    src = DATA_DIR / "ndbc_44008_2023_hourly.csv.gz"
    dst = tmp / "ndbc_44008_2023_rounded.csv.gz"
    with gzip.open(src, "rt") as fi, gzip.open(dst, "wt", newline="") as fo:
        rd, wr = csv.DictReader(fi), None
        for row in rd:
            if wr is None:
                wr = csv.DictWriter(fo, fieldnames=rd.fieldnames, lineterminator="\n")
                wr.writeheader()
            if row["wspd_ms"]:
                row["wspd_ms"] = f"{round(float(row['wspd_ms'])):.1f}"
            if row["wdir_deg"]:
                row["wdir_deg"] = f"{(round(float(row['wdir_deg']) / 10.0) * 10) % 360:.0f}"
            wr.writerow(row)
    return dst


def main(out: str | None = None, checks_out: str | None = None) -> tuple[dict, dict]:
    cfg = load_config()
    res = run(cfg, resource_basis=BASIS)
    rb = res["resource_basis"]
    met = load_metocean(cfg["resource_bases"][BASIS]["metocean_file"])
    checks: dict = {"basis": BASIS}
    checks["record_mean_measured_ms"] = res["resource"]["mean_speed_measured_ms"]
    checks["ndbc_summary_1982_2008_ms"] = NDBC_SUMMARY_MEAN_MS
    checks["record_over_summary"] = round(res["resource"]["mean_speed_measured_ms"] / NDBC_SUMMARY_MEAN_MS, 4)
    checks["gap_bias"] = _gap_bias(met)

    sens = {"Multi-year base": _key(res)}
    for label, path, value in [("Shear exponent 0.14", ("site", "shear", "alpha"), 0.14),
                               ("Anemometer height 5.0 m", ("resource_bases", BASIS, "anemometer_height_m"), 5.0)]:
        c = copy.deepcopy(cfg)
        node = c
        for k in path[:-1]:
            node = node[k]
        node[path[-1]] = value
        sens[label] = _key(run(c, resource_basis=BASIS))
    full = [y for y in rb["years"] if y["hours"] >= 0.9 * 8760]
    sens["Years with at least 90% of hours (mean of years)"] = {
        "years": [y["year"] for y in full],
        "net_cf": round(float(np.mean([y["net_cf"] for y in full])), 4),
        "net_cf_std": round(float(np.std([y["net_cf"] for y in full], ddof=1)), 4),
        "lcoe_fcr_usd_per_mwh": round(float(np.mean([y["lcoe_fcr_usd_per_mwh"] for y in full])), 1)}
    checks["sensitivities"] = sens

    ref = run(cfg)
    with tempfile.TemporaryDirectory() as tmp:
        c = copy.deepcopy(cfg)
        c["site"]["metocean_file"] = str(_rounded_2023(Path(tmp)))
        rounded = run(c)
    checks["resolution_2023"] = {"as_recorded": _key(ref), "rounded_1ms_10deg": _key(rounded)}

    for path, obj in ((out, res), (checks_out, checks)):
        if path:
            Path(path).write_text(json.dumps(obj, indent=1, default=float), encoding="utf-8")
    return res, checks


if __name__ == "__main__":
    main(*(sys.argv[1:3]))
