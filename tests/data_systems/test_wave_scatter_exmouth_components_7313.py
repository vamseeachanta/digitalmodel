"""Swell and wind-sea Hs-by-direction tables, WA DoT Exmouth buoy, 2006-2009 (#7313).

The WAVE-PARAMETERS files of the row hold no direction; the Waverider FV01
files of the same buoy give SWPD and WWPD, the from-direction at the spectral
peak of the swell and wind-sea parts, referenced to magnetic north.

Comparators:
- conservation: each table's total equals its valid hours, and valid plus
  missing hours equal the record length of the row;
- independent implementation: numpy.histogram2d over the held CSV read with
  the standard csv module (sector edges shifted by half a width);
- archived-run: data.json equals a rebuild from the held files;
- cross-file: the extract holds a value in exactly the hours where the
  row's Hs/Tp extract does, and sqrt(Hs_swell^2 + Hs_wind^2) is within 5 %
  of the row's total Hs in every such hour.
"""

from __future__ import annotations

import copy
import csv
import json
import math

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import wave_scatter as ws

ROW = "dotwa-exmouth-2006-2009"


@pytest.fixture(scope="module")
def row():
    return {r["id"]: r for r in ws.load_wave_scatter()}[ROW]


def _components():
    with open(ws.DOTWA_EXMOUTH_COMPONENTS, encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_tables_present_with_magnetic_datum(row):
    table = row["component_direction"]
    assert table["basis"] == "spectral_peak_from_direction_swpd_wwpd_magnetic_north"
    assert table["citation_id"] == "dotwa-exmouth-waverider-fv01-2006-2009"
    sources = yaml.safe_load((ws.DEFAULT_CATALOGUE / "sources.yml").read_text(encoding="utf-8"))
    citation = sources["citations"][table["citation_id"]]
    assert citation["reuse_terms"].startswith("Creative Commons Attribution 4.0")
    assert "magnetic north" in citation["page"]
    assert table["valid_hours"] == 21555
    assert table["valid_hours"] + table["missing_hours"] == row["record"]["record_hours"]
    assert sum(map(sum, table["swell_counts"])) == 21555
    assert sum(map(sum, table["wind_sea_counts"])) == 21555


def _histogram(hs, deg, table):
    width = table["sector_width_deg"]
    shifted = [(d + width / 2.0) % 360.0 for d in deg]
    edges = [width * k for k in range(len(table["sector_centres_deg"]) + 1)]
    counts, _, _ = np.histogram2d(hs, shifted, bins=[table["hs_edges_m"], edges])
    return counts.astype(int).tolist()


def test_counts_match_independent_histogram(row):
    table = row["component_direction"]
    rows = [r for r in _components() if r["swell_hs_m"]]
    swell = _histogram([float(r["swell_hs_m"]) for r in rows],
                       [float(r["swell_dir_deg"]) for r in rows], table)
    wind = _histogram([float(r["wind_sea_hs_m"]) for r in rows],
                      [float(r["wind_sea_dir_deg"]) for r in rows], table)
    assert table["swell_counts"] == swell
    assert table["wind_sea_counts"] == wind


def test_extract_hours_and_heights_agree_with_row_extract():
    with open(ws.DOTWA_EXMOUTH, encoding="utf-8", newline="") as handle:
        total = list(csv.DictReader(handle))
    parts = _components()
    assert [r["time_utc"] for r in total] == [r["time_utc"] for r in parts]
    for t, p in zip(total, parts):
        assert bool(t["hs_m"]) == bool(p["swell_hs_m"])
        if t["hs_m"]:
            combined = math.hypot(float(p["swell_hs_m"]), float(p["wind_sea_hs_m"]))
            assert combined == pytest.approx(float(t["hs_m"]), rel=0.05)


def test_archived_row_equals_rebuild():
    data = json.loads((ws.DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    archived = next(r for r in data["records"] if r["id"] == ROW)
    assert archived == ws.build_dotwa_exmouth_record()


def test_loader_refuses_a_table_total_that_differs(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((ws.DEFAULT_CATALOGUE / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    data = json.loads((ws.DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    bad = copy.deepcopy(data)
    target = next(r for r in bad["records"] if r["id"] == ROW)
    target["component_direction"]["wind_sea_counts"][0][0] += 1
    (tmp_path / "data.json").write_text(json.dumps(bad), encoding="utf-8")
    with pytest.raises(ws.CatalogueValidationError, match="component direction"):
        ws.load_wave_scatter(tmp_path)


def test_loader_refuses_an_unresolved_table_citation(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((ws.DEFAULT_CATALOGUE / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    bad = json.loads((ws.DEFAULT_CATALOGUE / "data.json").read_text(encoding="utf-8"))
    target = next(r for r in bad["records"] if r["id"] == ROW)
    target["component_direction"]["citation_id"] = "no-such-citation"
    (tmp_path / "data.json").write_text(json.dumps(bad), encoding="utf-8")
    with pytest.raises(ws.CatalogueValidationError, match="citation"):
        ws.load_wave_scatter(tmp_path)
