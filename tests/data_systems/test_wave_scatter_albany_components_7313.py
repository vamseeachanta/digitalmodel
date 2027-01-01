"""Swell and wind-sea Hs-by-direction tables, WA DoT Albany 04 buoy, 2011-2017 window (#7313).

The WAVE-PARAMETERS files of the 2011-2020 row hold no direction; the
Waverider FV01 files of the same buoy (deployment ALB5002) give SWPD and WWPD,
the from-direction at the spectral peak of the swell and wind-sea parts,
referenced to magnetic north. The AODN FV01 collection of the buoy ends at
2017-12-31T15:08Z, so the tables cover a window of the row, not all of it.

Comparators:
- conservation: each table's total equals its valid hours, and valid plus
  missing hours equal the window length;
- independent implementation: numpy.histogram2d over the held CSVs read with
  the standard csv module (sector edges shifted by half a width);
- archived-run: data.json equals a rebuild from the held files;
- cross-file: inside the window the Hs/Tp extract holds a value in no hour
  where the component extract does not; the extract holds three hours with no
  Hs/Tp pair, and sqrt(Hs_swell^2 + Hs_wind^2) is within 5 % of the total Hs
  in every hour with total Hs above zero except two, named below;
- spot value: the first hour, 2011-01-01T00 UTC, holds swell 3.05 m from
  219 deg and wind sea 1.14 m from 170 deg (first ALB5002 sample of that hour).
"""

from __future__ import annotations

import csv
import json
import math

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import wave_scatter as ws

ROW = "dotwa-albany-04-2011-2020"
WINDOW_HOURS = 61360  # 2011-01-01T00:00Z to 2017-12-31T15:00Z inclusive


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in ws.load_wave_scatter()}[ROW]


def _read(path):
    with open(path, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def _paired():
    """Component rows that have an Hs/Tp pair in the row extract, in window order."""
    total = {r["time_utc"]: r for r in _read(ws.DOTWA_ALBANY_04)}
    return [(p, total[p["time_utc"]]) for p in _read(ws.DOTWA_ALBANY_04_COMPONENTS)]


def test_window_table_present_with_magnetic_datum(row):
    table = row["component_direction"]
    assert table["basis"] == "spectral_peak_from_direction_swpd_wwpd_magnetic_north"
    assert table["citation_id"] == "dotwa-albany-04-waverider-fv01-2011-2017"
    sources = yaml.safe_load((ws.DEFAULT_CATALOGUE / "sources.yml").read_text(encoding="utf-8"))
    citation = sources["citations"][table["citation_id"]]
    assert citation["reuse_terms"].startswith("Creative Commons Attribution 4.0")
    assert "magnetic north" in citation["page"] and citation["page"].count("sha256") == 1
    assert table["window_start_utc"] == "2011-01-01T00:00:00Z"
    assert table["window_end_utc"] == "2017-12-31T15:00:00Z"
    assert table["window_hours"] == WINDOW_HOURS
    assert table["valid_hours"] == 55124
    assert table["missing_hours"] == WINDOW_HOURS - 55124
    assert table["component_only_hours"] == 3
    assert sum(map(sum, table["swell_counts"])) == 55124
    assert sum(map(sum, table["wind_sea_counts"])) == 55124
    assert table["valid_hours"] < row["record"]["valid_hours"]


def _histogram(hs, deg, table):
    width = table["sector_width_deg"]
    shifted = [(d + width / 2.0) % 360.0 for d in deg]
    edges = [width * k for k in range(len(table["sector_centres_deg"]) + 1)]
    counts, _, _ = np.histogram2d(hs, shifted, bins=[table["hs_edges_m"], edges])
    return counts.astype(int).tolist()


def test_counts_match_independent_histogram(row):
    table = row["component_direction"]
    held = [p for p, t in _paired() if p["swell_hs_m"] and t["hs_m"] and t["tp_s"]]
    assert len(held) == 55124
    assert table["swell_counts"] == _histogram(
        [float(r["swell_hs_m"]) for r in held], [float(r["swell_dir_deg"]) for r in held], table)
    assert table["wind_sea_counts"] == _histogram(
        [float(r["wind_sea_hs_m"]) for r in held], [float(r["wind_sea_dir_deg"]) for r in held],
        table)


def test_extract_hours_and_heights_agree_with_row_extract():
    pairs = _paired()
    assert len(pairs) == WINDOW_HOURS
    only_component = [p["time_utc"] for p, t in pairs
                      if p["swell_hs_m"] and not (t["hs_m"] and t["tp_s"])]
    only_total = [p["time_utc"] for p, t in pairs
                  if not p["swell_hs_m"] and t["hs_m"] and t["tp_s"]]
    assert only_component == ["2012-02-12T02:00:00Z", "2012-08-21T15:00:00Z",
                              "2012-10-13T03:00:00Z"]
    assert only_total == []
    outside = []
    for p, t in pairs:
        if p["swell_hs_m"] and t["hs_m"] and t["tp_s"] and float(t["hs_m"]) > 0:
            combined = math.hypot(float(p["swell_hs_m"]), float(p["wind_sea_hs_m"]))
            if abs(combined - float(t["hs_m"])) > 0.05 * float(t["hs_m"]):
                outside.append(t["time_utc"])
    assert outside == ["2012-02-28T03:00:00Z", "2014-03-07T08:00:00Z"]


def test_archived_row_equals_rebuild():
    data = json.loads((ws.DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    archived = next(r for r in data["records"] if r["id"] == ROW)
    assert archived == json.loads(json.dumps(ws.build_dotwa_albany_record()))


def _catalogue_copy(tmp_path, change):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((ws.DEFAULT_CATALOGUE / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    bad = json.loads((ws.DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    change(next(r for r in bad["records"] if r["id"] == ROW)["component_direction"])
    (tmp_path / "data.json").write_text(json.dumps(bad), encoding="utf-8")
    return tmp_path


def test_loader_refuses_window_hours_that_do_not_sum(tmp_path):
    def change(table):
        table["missing_hours"] += 1
    with pytest.raises(ws.CatalogueValidationError, match="component direction"):
        ws.load_wave_scatter(_catalogue_copy(tmp_path, change))


def test_loader_refuses_a_window_longer_than_the_record(tmp_path):
    def change(table):
        table["window_hours"] = 87673
        table["missing_hours"] = 87673 - table["valid_hours"]
    with pytest.raises(ws.CatalogueValidationError, match="component direction"):
        ws.load_wave_scatter(_catalogue_copy(tmp_path, change))


def test_loader_refuses_a_table_total_that_differs(tmp_path):
    def change(table):
        table["swell_counts"][0][0] += 1
    with pytest.raises(ws.CatalogueValidationError, match="component direction"):
        ws.load_wave_scatter(_catalogue_copy(tmp_path, change))


def test_whole_record_mode_still_refuses_a_partial_extract():
    with pytest.raises(ValueError, match="hours differ"):
        ws.component_direction_distribution(
            ws.DOTWA_ALBANY_04_COMPONENTS, ws.read_hourly(ws.DOTWA_ALBANY_04), "x")


def test_window_mode_refuses_hours_outside_the_row(tmp_path):
    rows = ws.read_hourly(ws.DOTWA_ALBANY_04)
    with pytest.raises(ValueError, match="window"):
        ws.component_direction_distribution(
            ws.DOTWA_ALBANY_04_COMPONENTS, rows[100:], "x", window=True)


def test_first_hour_spot_value(row):
    first = _read(ws.DOTWA_ALBANY_04_COMPONENTS)[0]
    assert first == {"time_utc": "2011-01-01T00:00:00Z", "swell_hs_m": "3.05",
                     "swell_dir_deg": "219", "wind_sea_hs_m": "1.14", "wind_sea_dir_deg": "170"}
    table = row["component_direction"]
    # 219 deg falls in the 210-degree sector (205-235 for 30-degree sectors), 170 deg in 180.
    hs = table["hs_edges_m"]
    centres = table["sector_centres_deg"]
    width = table["sector_width_deg"]
    swell_sector = round(219 / width) % len(centres)
    wind_sector = round(170 / width) % len(centres)
    assert table["swell_counts"][hs.index(3.0)][swell_sector] >= 1
    assert table["wind_sea_counts"][hs.index(1.0)][wind_sector] >= 1


def test_direction_gap_names_the_window(row):
    gaps = " ".join(row["not_established"])
    assert "component_direction" in gaps and "magnetic north" in gaps
    assert "2017-12-31" in gaps
    assert "wave direction distribution:" not in gaps  # the old gap, now partly held


@pytest.mark.parametrize(
    "start, end",
    [
        ("2031-01-01T00:00:00Z", "2037-12-31T15:00:00Z"),  # outside the record, same length
        ("2017-12-31T15:00:00Z", "2011-01-01T00:00:00Z"),  # reversed
        ("2011-01-01T00:00:00Z", "2011-01-01T00:00:00Z"),  # one hour, not window_hours
        ("2011-01-01T01:00:00Z", "2017-12-31T15:00:00Z"),  # one hour short
    ],
)
def test_loader_refuses_window_dates_that_disagree(tmp_path, start, end):
    def change(table):
        table["window_start_utc"] = start
        table["window_end_utc"] = end
    with pytest.raises(ws.CatalogueValidationError, match="component direction window"):
        ws.load_wave_scatter(_catalogue_copy(tmp_path, change))
