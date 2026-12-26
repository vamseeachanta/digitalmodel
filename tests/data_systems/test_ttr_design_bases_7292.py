"""Published top-tensioned riser (TTR) design bases (#7292).

Source: Wirakusuma, Yolanda, Isyah, Al Ramadhani and Muis Alie, "Static Strength
Analysis of a Top-Tensioned Riser in the Gendalo-Gehem Oil and Gas Field",
Zona Laut 7(2) (July 2026), pp. 134-142, CC BY 4.0 (printed on each page),
read on 26 Dec 2026 from the journal PDF (doi:10.62012/bgh27283). Table 1 is on
page 135, Table 2 on page 136, and Table 5 and the hydrostatic pressure of
section 3.1 on page 139. Values are SI as printed.
"""
from __future__ import annotations

import copy
import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_ttr_design_bases,
)

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "ttr_design_bases"
ROW = "wirakusuma-2026-gendalo-gehem-1823m-ttr"
G_N = 9.80665  # standard gravity, m/s2 (3rd CGPM, 1901)


def rows():
    return {r["id"]: r for r in load_ttr_design_bases(DATA)}


def test_gendalo_gehem_row_holds_the_printed_tables():
    row = rows()[ROW]
    assert row["host_type"] is None  # the paper names no host
    assert row["water_depth_m"] == 1823.0  # Table 1
    assert row["riser_length_m"] == 1823.0  # Table 2
    pipe = row["pipe"]  # Table 2
    assert pipe["material"] == "API 5L Grade X65"
    assert (pipe["od_m"], pipe["wall_thickness_m"]) == (0.45, 0.03)
    assert pipe["steel_density_kg_m3"] == 7850.0
    assert (pipe["yield_strength_mpa"], pipe["ultimate_tensile_strength_mpa"]) == (450.0, 535.0)
    env = row["environment"]  # Table 1
    assert env == {
        "current_speed_m_s": 0.5,
        "peak_wave_period_s": 4.8,
        "significant_wave_height_m": 2.5,
        "wind_speed_m_s": 2.4,
    }
    assert row["external_pressure_mpa"] == 18.3245  # section 3.1
    assert row["current_speed_range_m_s"] == [0.27, 1.0]  # Table 5
    assert row["internal_pressure_range_mpa"] == [5.0, 25.0]  # Table 5
    assert row["top_tension_kn"] is None
    assert row["citation"]["source_class"] == "public_paper"


def test_printed_pressure_implies_a_seawater_density_near_1025():
    """Cross-check only: the paper prints neither density nor g."""
    row = rows()[ROW]
    rho = row["external_pressure_mpa"] * 1e6 / (G_N * row["water_depth_m"])
    assert rho == pytest.approx(1025.0, abs=0.1)


def test_gaps_name_what_the_paper_does_not_establish():
    text = " ".join(rows()[ROW]["gaps"])
    for phrase in ("top tension", "host", "448.2 MPa", "seawater density", "drag",
                   "equivalent strain", "tensioner"):
        assert phrase in text, phrase


def _copy(tmp_path, mutate):
    target = tmp_path / "ttr_design_bases"
    shutil.copytree(DATA, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    mutate(data)
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return target


@pytest.mark.parametrize("mutate, message", [
    (lambda d: d["records"][0]["pipe"].update(wall_thickness_m=0.3), "wall thickness"),
    (lambda d: d["records"][0]["pipe"].update(yield_strength_mpa=600.0), "yield strength"),
    (lambda d: d["records"][0].update(internal_pressure_range_mpa=[25.0, 5.0]), "range"),
    (lambda d: d["records"][0].update(riser_length_m=100.0), "riser length"),
    (lambda d: d["records"][0].update(host_type="fpso"), "validation failed"),
    (lambda d: d["records"][0].pop("gaps"), "validation failed"),
])
def test_refuses_inconsistent_rows(tmp_path, mutate, message):
    with pytest.raises(CatalogueValidationError, match=message):
        load_ttr_design_bases(_copy(tmp_path, mutate))


def test_original_is_not_changed_by_a_copy(tmp_path):
    before = copy.deepcopy(rows())
    _copy(tmp_path, lambda d: d["records"][0].update(water_depth_m=1.0))
    assert rows() == before
