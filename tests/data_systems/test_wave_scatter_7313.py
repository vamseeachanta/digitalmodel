"""Wave scatter from the NDBC 44008 2023 record (#7313).

Comparators, strongest first:
- conservation: the table total equals the hours with both Hs and Tp, and
  valid plus missing hours equal the 8,760 hours of 2023;
- cited figure: SOURCES.md of the wind_energy data folder states Hs
  completeness 99.3 % for 2023;
- independent implementation: numpy.histogram2d over the CSV read with the
  standard csv module, not through the module's reader;
- archived-run: data.json equals a rebuild from the held file (regression
  guard only).
"""

from __future__ import annotations

import copy
import csv
import gzip
import json
import shutil
from datetime import datetime, timedelta, timezone

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.data_systems.wave_scatter import (
    DEFAULT_CATALOGUE,
    HS_EDGES_M,
    NDBC_44008_2023,
    TP_EDGES_S,
    build_record,
    count_scatter,
    expand_matrix,
    load_wave_scatter,
    record_summary,
    sea_state_cases,
)

ROW = "ndbc-44008-2023"


def _raw_pairs():
    with gzip.open(NDBC_44008_2023, "rt", encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    return rows, [(float(r["wvht_m"]), float(r["dpd_s"])) for r in rows
                  if r["wvht_m"] and r["dpd_s"]]


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in load_wave_scatter()}[ROW]


@pytest.mark.parametrize("year, pair, reason", [
    (2024, "1,8", "2023"),
    (2023, ",8", "valid"),
    (2023, "1,", "valid"),
])
def test_cited_record_requires_2023_wave_pairs(tmp_path, year, pair, reason):
    # Both extracts agree on the hour, even when the year is wrong.
    stamp = f"{year}-01-01T00:00:00Z"
    waves, direction = tmp_path / "waves.csv", tmp_path / "direction.csv"
    waves.write_text(f"time_utc,wvht_m,dpd_s\n{stamp},{pair}\n")
    direction.write_text(f"time_utc,mwd_deg\n{stamp},\n")
    with pytest.raises(ValueError, match=reason):
        build_record(waves, direction)


@pytest.mark.parametrize("axis", [
    "wave.hs_m", "wave.tp_s", "wave.hs_bin_m.0", "wave.tp_bin_s.1",
    "occurrence.hours", "occurrence.probability", "occurrence.record_hours_valid",
    "wave", "occurrence",
])
def test_matrix_preserves_measured_bin_and_occurrence(axis):
    # The 544/8701 modal bin represents Hs 1.25 m and Tp 7.5 s only.
    with pytest.raises(ValueError, match="measured"):
        expand_matrix(ROW, {f"environment.{axis}": [5.0]}, min_probability=544 / 8701)


def test_record_length_and_conservation(row):
    record = row["record"]
    assert record["record_hours"] == 8760  # 365 days x 24 h, 2023
    assert record["valid_hours"] + record["missing_hours"] == 8760
    assert sum(map(sum, row["counts"])) == record["valid_hours"]
    raw, pairs = _raw_pairs()
    assert len(raw) == 8760
    assert record["valid_hours"] == len(pairs) == 8701
    assert record["start_utc"] == "2023-01-01T00:00:00Z"
    assert record["end_utc"] == "2023-12-31T23:00:00Z"


def test_completeness_matches_cited_figure(row):
    # src/digitalmodel/wind_energy/data/SOURCES.md: "Hs 99.3%" for 2023.
    assert round(100 * row["record"]["valid_hours"] / 8760, 1) == 99.3


def test_counts_match_independent_histogram(row):
    _, pairs = _raw_pairs()
    hs, tp = np.array(pairs).T
    expected, _, _ = np.histogram2d(hs, tp, bins=[HS_EDGES_M, TP_EDGES_S])
    # histogram2d closes the last bin on the right; no value sits on an outer edge.
    assert hs.max() < HS_EDGES_M[-1] and tp.max() < TP_EDGES_S[-1]
    assert row["counts"] == expected.astype(int).tolist()


def test_spot_values(row):
    _, pairs = _raw_pairs()
    hs_max, tp_at_max = max(pairs)
    assert hs_max == 11.57
    # Largest Hs of 2023 falls in the top Hs bin [11.5, 12.0).
    j = int(tp_at_max) - 2
    assert row["counts"][23][j] >= 1
    # Hours with Hs >= 4.0 m: rows 8 and up of the table against a direct count.
    assert sum(map(sum, row["counts"][8:])) == sum(1 for h, _ in pairs if h >= 4.0)
    # Tp = 10.0 s exactly (band centre 0.100 Hz) is counted in [10, 11), not [9, 10).
    tens = sum(1 for _, t in pairs if t == 10.0)
    assert tens == 711
    assert sum(line[8] for line in row["counts"]) == sum(1 for _, t in pairs if 10.0 <= t < 11.0)


def test_gaps(row):
    record = row["record"]
    assert record["missing_hours"] == 59
    assert record["gap_count"] == 6
    assert record["longest_gap_hours"] == 28


def test_data_json_rebuilds_from_held_record(row):
    rebuilt = build_record()
    stored = {k: v for k, v in row.items() if k != "citation"}
    assert json.loads(json.dumps(rebuilt)) == stored


def test_record_summary_on_constructed_gaps():
    t0 = datetime(2023, 1, 1, tzinfo=timezone.utc)
    h = timedelta(hours=1)
    rows = [
        {"time_utc": t0, "hs_m": 1.0, "tp_s": 8.0},
        {"time_utc": t0 + h, "hs_m": None, "tp_s": 8.0},
        {"time_utc": t0 + 2 * h, "hs_m": 1.0, "tp_s": None},
        # hours 3 and 4 absent from the file
        {"time_utc": t0 + 5 * h, "hs_m": 1.2, "tp_s": 9.0},
        {"time_utc": t0 + 6 * h, "hs_m": None, "tp_s": None},
    ]
    summary = record_summary(rows)
    assert summary["record_hours"] == 7
    assert summary["valid_hours"] == 2
    assert summary["missing_hours"] == 5
    assert summary["gap_count"] == 2
    assert summary["longest_gap_hours"] == 4


def test_count_scatter_bins_left_closed_and_refuses_outside():
    counts = count_scatter([0.5, 0.49, 1.0], [3.0, 2.0, 3.99], [0.0, 0.5, 1.5], [2.0, 3.0, 4.0])
    assert counts == [[1, 0], [0, 2]]
    with pytest.raises(ValueError, match="outside"):
        count_scatter([1.5], [3.0], [0.0, 0.5, 1.5], [2.0, 3.0, 4.0])
    with pytest.raises(ValueError, match="paired"):
        count_scatter([1.0], [], [0.0, 2.0], [2.0, 4.0])
    with pytest.raises(ValueError, match="increasing"):
        count_scatter([1.0], [3.0], [0.0, 0.0, 2.0], [2.0, 4.0])
    with pytest.raises(ValueError):
        record_summary([])


@pytest.mark.parametrize("mutate", [
    lambda d: d["records"][0]["counts"][0].__setitem__(0, d["records"][0]["counts"][0][0] + 1),
    lambda d: d["records"][0]["counts"].pop(),
    lambda d: d["records"][0]["record"].__setitem__("missing_hours", 58),
    lambda d: d["records"][0]["record"].__setitem__("longest_gap_hours", 60),
    lambda d: d["records"][0].__setitem__("citation_id", "unknown-source"),
])
def test_loader_refuses_tampered_rows(tmp_path, mutate):
    for name in ("schema.json", "sources.yml"):
        shutil.copy(DEFAULT_CATALOGUE / name, tmp_path / name)
    document = json.loads((DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    mutate(document)
    (tmp_path / "data.json").write_text(json.dumps(document), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_wave_scatter(tmp_path)


def test_sea_state_cases_carry_probabilities(row):
    cases = sea_state_cases(ROW)
    nonempty = sum(1 for line in row["counts"] for c in line if c)
    assert len(cases) == nonempty == 133
    assert sum(c["environment"]["occurrence"]["probability"] for c in cases) == pytest.approx(1.0)
    top = max(cases, key=lambda c: c["environment"]["occurrence"]["hours"])
    assert top["environment"]["occurrence"]["hours"] == 544
    assert top["environment"]["wave"]["hs_bin_m"] == [1.0, 1.5]
    assert top["environment"]["wave"]["tp_bin_s"] == [7.0, 8.0]
    assert top["environment"]["wave"]["hs_m"] == 1.25 and top["environment"]["wave"]["tp_s"] == 7.5
    assert top["environment"]["water_depth_m"] == 73.0
    assert len({c["case_id"] for c in cases}) == len(cases)
    with pytest.raises(ValueError):
        sea_state_cases(ROW, min_probability=1.0)


def test_worked_parametric_matrix():
    sea_states = sea_state_cases(ROW, min_probability=0.01)
    assert len(sea_states) == 33  # bins holding at least 1 % of valid hours
    covered = sum(c["environment"]["occurrence"]["probability"] for c in sea_states)
    assert 0.0 < covered < 1.0  # the left-out bins are not redistributed
    depths = [50.0, 73.0, 100.0]
    matrix = expand_matrix(ROW, {"environment.water_depth_m": depths}, min_probability=0.01)
    assert len(matrix) == 3 * 33 == 99
    assert {c["environment"]["water_depth_m"] for c in matrix} == set(depths)
    assert all(c["basis"]["status"] == "synthetic" for c in matrix)
    assert len({c["case_id"] for c in matrix}) == 99
    original = copy.deepcopy(sea_states[0])
    assert sea_state_cases(ROW, min_probability=0.01)[0] == original
