"""Synthetic hourly wave observations and catalogue consistency."""

import math
from datetime import datetime, timedelta, timezone

import pytest

from digitalmodel.data_systems import wave_scatter as wave


def hours(periods):
    start = datetime(2023, 1, 1, tzinfo=timezone(timedelta(hours=8)))
    return [dict(time_utc=start + timedelta(hours=i), hs_m=1, tp_s=tp, mwd_deg=0)
            for i, tp in enumerate(periods)]


def test_half_sector_boundary():
    # 25 sectors. Sector 13 starts at (13 - 0.5) * 14.4 = 180 degrees.
    for count in (wave.count_direction_table, wave.count_tp_direction_table):
        bins = count([8, 8], [179.999, 180], [0, 10], 14.4)
        assert bins[0][12:14] == [1, 1]


@pytest.mark.parametrize("bad", [float("nan"), -1, 0, True, "8"])
def test_missing_period(bad):
    rows = hours([8, bad, 8])
    if isinstance(bad, float) and math.isnan(bad):  # NaN denotes a missing observation.
        record = wave.record_summary(rows)
        assert (record["valid_hours"], record["gap_count"], record["longest_gap_hours"]) == (2, 1, 1)
    else:
        with pytest.raises((TypeError, ValueError)):
            wave.record_summary(rows)
    assert wave.direction_distribution(rows, rows)["valid_hours"] == 2
    assert wave.tp_direction_distribution(rows, rows)["valid_hours"] == 2


def test_duplicate_direction_hour():
    rows = hours([8, 8])
    rows.insert(0, rows[0])
    with pytest.raises(ValueError):
        wave.direction_distribution(rows, rows)


def test_utc_span():
    record = wave.record_summary(hours([8, 8]))
    assert record["start_utc"] == "2022-12-31T16:00:00Z"
    assert record["end_utc"] == "2022-12-31T17:00:00Z"


@pytest.mark.parametrize("hs,tp", [(True, 8), (-1, 8), (1, 0), (1, False)])
def test_physical_pairs(hs, tp):
    with pytest.raises((ValueError, TypeError)):
        wave.count_scatter([hs], [tp], [-2, 2], [0, 10])


def test_boolean_direction():
    with pytest.raises((ValueError, TypeError)):
        wave.count_direction_table([1], [True])


@pytest.mark.parametrize("key,value", [("longest_gap_hours", 1), ("longest_gap_hours", 59),
                                        ("end_utc", "2023-01-01T23:00:00Z")])
def test_impossible_record(key, value):
    row = wave.build_record()
    row["record"][key] = value
    with pytest.raises(wave.CatalogueValidationError):
        wave._check_row(row)


@pytest.mark.parametrize("reverse", [True, False])
def test_direction_height_subset(reverse):
    row = wave.build_record()
    rows = wave.read_hourly()
    directions = [dict(time_utc=r["time_utc"], mwd_deg=90 if r["tp_s"] is not None else None)
                  for r in rows]
    table = row["wave_direction"] = wave.direction_distribution(rows, directions)
    if reverse:
        table["counts"].reverse()
    else:
        table["hs_edges_m"][1] = 0.4
    with pytest.raises(wave.CatalogueValidationError):
        wave._check_row(row)


def test_direction_coverage_lists_gulf_stations():
    coverage = wave.__doc__.split("wave direction distributions other than")[-1]
    for station in ("42001", "42040"):
        assert station in coverage
