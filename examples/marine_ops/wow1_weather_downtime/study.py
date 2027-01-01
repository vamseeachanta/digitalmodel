"""Replay daily UTC starts against hash-pinned NDBC standard meteorological files.

The baseline limits Hs only. A second replay adds the ASSUMED dominant period
(DPD) and wind speed (WSPD) limits of campaign.yaml (#9479 slice 4).
"""
import argparse
import calendar
from dataclasses import replace
import gzip
import hashlib
import json
import math
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

from digitalmodel.marine_ops.installation.models import OperabilityResult
from digitalmodel.marine_ops.installation.operability import weather_window_operability
from digitalmodel.marine_ops.installation.weather_downtime import (
    Activity, HourlyCampaign, downtime_by_start_month,
)

HERE = Path(__file__).resolve().parent


# NDBC stdmet columns read by the study and the series names HourlyCampaign takes.
CHANNELS = {"DPD": "tp_s", "WSPD": "wind_m_s"}


def read_file(path, column="WVHT"):
    """Maximum valid value of one column by UTC clock hour, including year boundary reports.

    WVHT (m), DPD (s) and WSPD (m/s) all mark a missing report with 99 or 999.
    """
    with gzip.open(path, "rt", encoding="ascii") as stream:
        names = stream.readline().lstrip("#").split()
        frame = pd.read_csv(stream, sep=r"\s+", names=names, comment="#",
                            usecols=["YY", "MM", "DD", "hh", "mm", column])
    stamps = pd.to_datetime(frame[["YY", "MM", "DD", "hh", "mm"]].set_axis(
        ["year", "month", "day", "hour", "minute"], axis=1), utc=True)
    values = frame[column].mask(frame[column].isin([99.0, 999.0]))
    if (values < 0).any() or np.isinf(values).any():
        raise ValueError(f"unexpected {column} in {path.name}")
    return values.groupby(stamps.dt.floor("h")).max()


def calendar_record(records, first_year, last_year):
    """Merge by actual timestamp before filling the complete calendar grid."""
    hours = pd.date_range(f"{first_year}-01-01", f"{last_year + 1}-01-01",
                          inclusive="left", freq="h", tz="UTC")
    return pd.concat(records).groupby(level=0).max().reindex(hours)


def load_record(raw_dir, column="WVHT"):
    records, sources = [], []
    for line in (HERE / "sources.sha256").read_text(encoding="ascii").splitlines():
        expected, name = line.split()
        path = raw_dir / name
        digest = hashlib.sha256(path.read_bytes()).hexdigest()
        if digest != expected:
            raise ValueError(f"source hash mismatch for {name}")
        year = int(name[6:10])
        records.append(read_file(path, column))
        sources.append({"year": year, "file": name, "sha256": digest})
    hs = calendar_record(records, sources[0]["year"], sources[-1]["year"])
    for source in sources:
        year = hs.loc[str(source["year"])]
        source.update(calendar_hours=len(year), valid_hours=int(year.count()))
    return hs, sources


def met_activities(activities, limits):
    """Copy the activities, adding the period and wind limits listed by name."""
    by_name = {a.name: a for a in activities}
    unknown = set(limits) - set(by_name)
    if unknown:
        raise ValueError(f"unknown activity in met_limits: {sorted(unknown)}")
    for row in limits.values():
        if set(row) - {"tp_limit_s", "wind_limit_m_s"}:
            raise ValueError("met_limits take only tp_limit_s and wind_limit_m_s")
    return [replace(a, **limits.get(a.name, {})) for a in activities]


def replay(hs, activities, starts, **series):
    campaign = HourlyCampaign(hs, activities, **series)
    rows = []
    for start in starts:
        result = campaign.simulate(start)
        rows.append(result.wait_hours if result else {})
    waits = pd.DataFrame(rows, index=starts, columns=[a.name for a in activities])
    return waits, waits.sum(axis=1, skipna=False)


def simple_operability(hs, activities):
    # Collapse observed Hs into exact-value bins; the fixed Hs limit is independent
    # of period. The dummy column is a count axis, not a measured wave period.
    heights, counts = np.unique(hs.dropna().to_numpy(), return_counts=True)
    percentages = {}
    standby = 0.0
    for activity in activities:
        # The scatter helper includes equality to 1e-9 relative; the predecessor
        # implements strict <, so the limit is lowered by more than that tolerance.
        limit = OperabilityResult(activity.hs_limit_m * (1 - 1e-8),
                                  np.array([]), "assumed", 0.0, {})
        valid_pct = weather_window_operability(limit, heights, np.array([0]), counts[:, None])
        pct = valid_pct * counts.sum() / len(hs)  # include all gaps in denominator
        percentages[activity.name] = float(pct)
        if pct == 0:
            standby = math.inf
        else:
            standby += activity.hours * (100 / pct - 1)
    return {"percent_calendar_hours_below": percentages,
            "estimated_wait_days": standby / 24 if math.isfinite(standby) else None}


def sensitivity(hs, activities, starts, monthly, base_p80, percentages):
    cases = []
    for i, activity in enumerate(activities):
        fields = ["hs_limit_m"] if activity.interruptible else ["hs_limit_m", "hours"]
        for field in fields:
            for percent in percentages:
                value = getattr(activity, field) * (100 + percent) / 100
                if field == "hours":
                    value = math.ceil(value)
                variant = list(activities)
                variant[i] = replace(activity, **{field: value})
                _, total = replay(hs, variant, starts)
                stats = downtime_by_start_month(total)
                p80 = float(total.quantile(0.8) / 24)
                cases.append({"activity": activity.name, "field": field, "change_pct": percent,
                              "effective_value": value, "completed": int(total.count()),
                              "p80_days": p80, "delta_p80_days": p80 - base_p80,
                              "by_start_month": {
                                  m: {"p80_days": v["p80_days"], "completed": v["completed"],
                                      "delta_days": v["p80_days"] - monthly[m]["p80_days"]}
                                  for m, v in stats.items()}})
    return cases


def study(raw_dir):
    config = yaml.safe_load((HERE / "campaign.yaml").read_text(encoding="utf-8"))
    for field in ("handover_hours", "additional_contingency_hours"):
        if config[field] != 0:
            raise ValueError(f"{field} must be zero for this replay")
    activities = [Activity(**row) for row in config["activities"]]
    hs, sources = load_record(raw_dir)
    starts = hs.index[::24]
    waits, total = replay(hs, activities, starts)
    monthly = downtime_by_start_month(total)
    pooled_p80 = float(total.quantile(0.8) / 24)
    simple = simple_operability(hs, activities)
    for month, entry in monthly.items():
        estimate = simple_operability(hs[hs.index.month == month], activities)
        entry["simple"] = estimate
        entry["mean_minus_simple_days"] = entry["mean_days"] - estimate["estimated_wait_days"]
        entry["p80_minus_simple_days"] = entry["p80_days"] - estimate["estimated_wait_days"]
    scores = {month: row["p80_days"] for month, row in monthly.items()}
    def pareto(frame):
        standby = frame.sum().sort_values(ascending=False)
        return [{"activity": name, "wait_hours": int(value),
                 "share_pct": float(100 * value / standby.sum())}
                for name, value in standby.items()]

    met = period_and_wind(raw_dir, hs, activities, config, starts, monthly)
    later = total[starts.year != 2010]
    later_simple = simple_operability(hs[hs.index.year != 2010], activities)
    return {
        "source_id": "noaa-ndbc", "station": "42055", "annual_sources": sources,
        "assumptions": config, "productive_hours": sum(a.hours for a in activities),
        "start_month": monthly,
        "best_p80_months": [m for m, score in scores.items() if score == min(scores.values())],
        "worst_p80_months": [m for m, score in scores.items() if score == max(scores.values())],
        "pooled": {"attempted": len(total), "completed": int(total.count()),
                   "mean_wait_days": float(total.mean() / 24), "p80_days": pooled_p80,
                   "simple": simple, "mean_minus_simple_days": float(total.mean() / 24)
                   - simple["estimated_wait_days"]},
        "pareto": pareto(waits),
        "without_2010_starts": {"start_month": downtime_by_start_month(later),
                                "pareto": pareto(waits.loc[later.index]),
                                "mean_wait_days": float(later.mean() / 24),
                                "simple": later_simple,
                                "mean_minus_simple_days": float(later.mean() / 24)
                                - later_simple["estimated_wait_days"]},
        "sensitivity": sensitivity(hs, activities, starts, monthly, pooled_p80,
                                   config["sensitivity_percent"]),
        "with_period_and_wind": met,
    }


def period_and_wind(raw_dir, hs, activities, config, starts, baseline):
    """Second replay with the ASSUMED DPD and WSPD limits added to the Hs limits."""
    series, coverage = {}, {}
    for column, name in CHANNELS.items():
        values, sources = load_record(raw_dir, column)
        series[name] = values
        coverage[column] = {s["year"]: s["valid_hours"] for s in sources}
    variant = met_activities(activities, config["met_limits"])
    waits, total = replay(hs, variant, starts, **series)
    monthly = downtime_by_start_month(total)
    for month, row in monthly.items():
        base = baseline[month]
        row["p80_minus_hs_only_days"] = row["p80_days"] - base["p80_days"]
        row["mean_minus_hs_only_days"] = row["mean_days"] - base["mean_days"]
    standby = waits.sum().sort_values(ascending=False)
    attribution = HourlyCampaign(hs, variant, **series).analyze(starts, resamples=1)
    scores = {month: row["p80_days"] for month, row in monthly.items()}
    # Bracket for the gap policy: a missing DPD or WSPD hour counted as within its
    # limit. Hs gaps stay blocked, as in the baseline.
    grid = hs.index
    filled = {name: values.reindex(grid).fillna(0.0) for name, values in series.items()}
    _, open_total = replay(hs, variant, starts, **filled)
    open_monthly = downtime_by_start_month(open_total)
    open_by_limit = HourlyCampaign(hs, variant, **filled).analyze(
        starts, resamples=1)["wait_hours_by_limit"]
    return {
        "assumptions": {"basis": config["met_basis"], "met_limits": config["met_limits"],
                        "hourly_met": config["hourly_met"]},
        "valid_hours_by_year": coverage,
        "start_month": monthly,
        "best_p80_months": [m for m, v in scores.items() if v == min(scores.values())],
        "worst_p80_months": [m for m, v in scores.items() if v == max(scores.values())],
        "pooled": {"attempted": len(total), "completed": int(total.count()),
                   "mean_wait_days": float(total.mean() / 24),
                   "p80_days": float(total.quantile(0.8) / 24)},
        "pareto": [{"activity": n, "wait_hours": int(v), "share_pct": float(100 * v / standby.sum())}
                   for n, v in standby.items()],
        "wait_hours_by_limit": attribution["wait_hours_by_limit"],
        "missing_met_as_workable": {
            "start_month": {m: {k: r[k] for k in ("completed", "p50_days", "p80_days",
                                                   "p90_days", "mean_days")}
                            for m, r in open_monthly.items()},
            "pooled": {"completed": int(open_total.count()),
                       "mean_wait_days": float(open_total.mean() / 24),
                       "p80_days": float(open_total.quantile(0.8) / 24)},
            "wait_hours_by_limit": open_by_limit,
        },
        "attribution": attribution["attribution"],
        "notice": attribution["notice"],
    }


def chart(monthly):
    """Editable vector chart; every labelled value is a monthly P80 in days."""
    rows = []
    peak = max(row["p80_days"] for row in monthly.values())
    for month, row in monthly.items():
        y = 56 + (month - 1) * 23
        width = 245 * row["p80_days"] / peak if peak else 0
        rows.extend([
            f'<text x="18" y="{y+5}">{calendar.month_abbr[month]}</text>',
            f'<rect x="65" y="{y-6}" width="{width:.2f}" height="11" fill="#146b72"/>',
            f'<text x="{73+width:.2f}" y="{y+5}">{row["p80_days"]:.1f}</text>',
        ])
    return ('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 370 330" role="img" '
            'aria-label="P80 downtime in days by start month">'
            '<title>P80 downtime by start month, days</title>'
            '<g font-family="Arial, sans-serif" font-size="14" fill="#172c37">'
            '<text x="18" y="25" font-weight="bold">P80 downtime by start month (days)</text>'
            + "".join(rows) + '</g></svg>\n')


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("raw_dir", type=Path, help="directory containing the annual .txt.gz files")
    parser.add_argument("--out", type=Path, default=HERE)
    args = parser.parse_args()
    results = study(args.raw_dir)
    args.out.mkdir(parents=True, exist_ok=True)
    # The committed outputs use CRLF line ends on every platform.
    (args.out / "results.json").write_bytes(
        (json.dumps(results, indent=2, allow_nan=False) + "\n").replace("\n", "\r\n").encode("utf-8"))
    (args.out / "monthly.svg").write_bytes(chart(results["start_month"]).replace("\n", "\r\n").encode("utf-8"))
