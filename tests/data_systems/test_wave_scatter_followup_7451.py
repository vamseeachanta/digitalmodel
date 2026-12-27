"""Follow-up to #7451: the after-merge read of ``record_summary`` and the loader.

Comparators: hand counts of constructed hourly records (each case states its
hours), and the gap arithmetic of a record of ``n`` hours with ``m`` missing
hours in ``g`` runs: ``g <= m``, ``g <= n - m + 1``, and the longest run lies
in ``[ceil(m / g), m - g + 1]``.
"""

from __future__ import annotations

import json
import math
import shutil
from datetime import date, datetime, time, timedelta, timezone
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.data_systems.wave_scatter import (
    DEFAULT_CATALOGUE,
    load_wave_scatter,
    record_summary,
)

T0 = datetime(2023, 1, 1, tzinfo=timezone.utc)
H = timedelta(hours=1)


def _rows(*pairs, start=T0):
    return [{"time_utc": start + i * H, "hs_m": hs, "tp_s": tp} for i, (hs, tp) in enumerate(pairs)]


# --- CHANGES 1: a NaN Hs or Tp is a missing hour -------------------------------

@pytest.mark.parametrize("nan", [math.nan, np.float64("nan"), np.float32("nan"), Decimal("NaN")])
def test_nan_hs_is_a_missing_hour(nan):
    # 3 h: valid, missing (Hs NaN), valid -> 2 valid, 1 missing, 1 gap of 1 h.
    summary = record_summary(_rows((1.0, 8.0), (nan, 8.0), (1.0, 8.0)))
    assert (summary["valid_hours"], summary["missing_hours"]) == (2, 1)
    assert (summary["gap_count"], summary["longest_gap_hours"]) == (1, 1)


def test_nan_tp_is_a_missing_hour():
    # 2 h: valid, missing (Tp NaN) -> 1 valid, 1 missing, 1 gap of 1 h at the end.
    summary = record_summary(_rows((1.0, 8.0), (1.0, math.nan)))
    assert (summary["record_hours"], summary["valid_hours"], summary["missing_hours"]) == (2, 1, 1)
    assert (summary["gap_count"], summary["longest_gap_hours"]) == (1, 1)


def test_numpy_numbers_are_valid_values():
    summary = record_summary(_rows((np.int64(1), np.float32(8.0)), (np.float64(0.0), np.int32(9))))
    assert (summary["valid_hours"], summary["missing_hours"]) == (2, 0)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, 1 + 0j, timedelta(hours=1), np.timedelta64(1, "h"),
    np.datetime64("2023-01-01"), T0, "1.0", "nan", math.inf, -math.inf, [1.0], np.array([1.0]),
])
@pytest.mark.parametrize("key", ["hs_m", "tp_s"])
def test_wave_values_outside_the_domain_are_refused(key, bad):
    rows = _rows((1.0, 8.0))
    rows[0][key] = bad
    with pytest.raises((TypeError, ValueError)):
        record_summary(rows)


@pytest.mark.parametrize("key,value", [("hs_m", -0.01), ("tp_s", 0.0), ("tp_s", -1.0)])
def test_negative_hs_and_non_positive_tp_are_refused(key, value):
    rows = _rows((1.0, 8.0))
    rows[0][key] = value
    with pytest.raises(ValueError):
        record_summary(rows)


# --- CHANGES 2: time_utc is a timezone-aware datetime, written in UTC ----------

def test_dates_without_a_time_are_refused():
    rows = [{"time_utc": date(2023, 1, 1), "hs_m": 1.0, "tp_s": 8.0},
            {"time_utc": date(2023, 1, 3), "hs_m": 1.0, "tp_s": 8.0}]
    with pytest.raises(TypeError, match="timezone-aware datetime"):
        record_summary(rows)


@pytest.mark.parametrize("bad", [
    datetime(2023, 1, 1), time(0, 0), np.datetime64("2023-01-01T00"), "2023-01-01T00:00:00Z",
    None, 0, np.int64(0), True, timedelta(0), np.timedelta64(0, "h"), math.nan,
])
def test_time_outside_the_domain_is_refused(bad):
    with pytest.raises(TypeError):
        record_summary([{"time_utc": bad, "hs_m": 1.0, "tp_s": 8.0}])


def test_other_offsets_are_converted_to_utc():
    est = timezone(timedelta(hours=-5))
    summary = record_summary(_rows((1.0, 8.0), (1.0, 8.0), start=datetime(2023, 1, 1, tzinfo=est)))
    # 00:00 at UTC-5 is 05:00Z; the second hour is 06:00Z.
    assert summary["start_utc"] == "2023-01-01T05:00:00Z"
    assert summary["end_utc"] == "2023-01-01T06:00:00Z"
    assert summary["record_hours"] == 2


def test_mixed_offsets_of_consecutive_instants_form_one_record():
    ist = timezone(timedelta(hours=5, minutes=30))
    rows = [{"time_utc": T0, "hs_m": 1.0, "tp_s": 8.0},
            {"time_utc": (T0 + H).astimezone(ist), "hs_m": 1.0, "tp_s": 8.0}]
    summary = record_summary(rows)
    assert (summary["record_hours"], summary["end_utc"]) == (2, "2023-01-01T01:00:00Z")


# --- CHANGES 3: the loader refuses gap summaries that cannot be true -----------

def _set(**values):
    return lambda d: d["records"][0]["record"].update(values)


@pytest.mark.parametrize("mutate", [
    # ndbc-44008-2023: 8,760 h, 8,701 valid, 59 missing in 6 gaps, longest 28 h.
    _set(gap_count=60),                       # 60 gaps > 59 missing hours
    _set(longest_gap_hours=0),                # 6 gaps cannot have a longest of 0 h
    _set(longest_gap_hours=9),                # < ceil(59 / 6) = 10
    _set(longest_gap_hours=55),               # > 59 - 6 + 1 = 54
    _set(start_utc="2024-01-01T00:00:00Z"),   # start after end
    _set(start_utc="2023-01-01T00:30:00Z"),   # not on a whole hour from the end
    _set(start_utc="2023-01-01T00:00:00+00:00"),  # not the catalogue's Z form
    _set(record_hours=8761, missing_hours=60),    # 2023-01-01T00Z..2023-12-31T23Z is 8,760 h
])
def test_loader_refuses_impossible_gap_summaries(tmp_path, mutate):
    for name in ("schema.json", "sources.yml"):
        shutil.copy(DEFAULT_CATALOGUE / name, tmp_path / name)
    document = json.loads((DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    mutate(document)
    (tmp_path / "data.json").write_text(json.dumps(document), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_wave_scatter(tmp_path)


def test_loader_refuses_more_gaps_than_valid_hours_can_separate(tmp_path):
    # 5 h with 1 valid hour: at most 2 gaps (before and after it), so 3 is impossible.
    for name in ("schema.json", "sources.yml"):
        shutil.copy(DEFAULT_CATALOGUE / name, tmp_path / name)
    document = json.loads((DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    row = document["records"][0]
    counts = [[0] * len(line) for line in row["counts"]]
    counts[0][0] = 1
    row["counts"] = counts
    row["record"].update(start_utc="2023-01-01T00:00:00Z", end_utc="2023-01-01T04:00:00Z",
                         record_hours=5, valid_hours=1, missing_hours=4,
                         gap_count=3, longest_gap_hours=2)
    (tmp_path / "data.json").write_text(json.dumps(document), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="gap"):
        load_wave_scatter(tmp_path)


def test_every_held_row_meets_the_gap_rules():
    for row in load_wave_scatter():
        r = row["record"]
        span = datetime.strptime(r["end_utc"], "%Y-%m-%dT%H:%M:%SZ") - datetime.strptime(
            r["start_utc"], "%Y-%m-%dT%H:%M:%SZ")
        assert r["record_hours"] == span // H + 1, row["id"]
        g, m = r["gap_count"], r["missing_hours"]
        assert g <= m and g <= r["valid_hours"] + 1, row["id"]
        if g:
            assert math.ceil(m / g) <= r["longest_gap_hours"] <= m - g + 1, row["id"]


@pytest.mark.parametrize("key,other", [("hs_m", "tp_s"), ("tp_s", "hs_m")])
def test_a_bad_value_is_refused_even_when_the_other_is_missing(key, other):
    rows = _rows((1.0, 8.0))
    rows[0][key], rows[0][other] = True, None
    with pytest.raises(TypeError):
        record_summary(rows)
