"""Seabed roughness catalogue, DNV-RP-F109 (October 2010) Table 3-1 (#7297, slice 3).

Spot values were read from Table 3-1 (Sec. 3.4.2, page 10) of the free
DNV-RP-F109 October 2010 PDF; the standard marks each z0 as approximate.
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_seabed_roughness,
)
from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    DEFAULT_ROUGHNESS_CATALOGUE,
    evaluate_case,
    expand_cases,
    seabed_roughness_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "seabed_roughness"
# Seabed: (grain size d50 in mm, roughness z0 in m), Table 3-1.
TABLE_3_1 = {
    "silt_and_clay": (0.0625, 5e-6),
    "fine_sand": (0.25, 1e-5),
    "medium_sand": (0.5, 4e-5),
    "coarse_sand": (1.0, 1e-4),
    "gravel": (4.0, 3e-4),
    "pebble": (25.0, 2e-3),
    "cobble": (125.0, 1e-2),
    "boulder": (500.0, 4e-2),
}
CASE_INPUTS = dict(
    pipes=[{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}],
    coating_thicknesses_m=[0.04], soils=["sand_rock"],
    peak_load_sets=[{"name": "l1", "peak_horizontal_n_per_m": 500.0,
                     "peak_lift_n_per_m": 200.0}],
    friction_coefficients={"sand_rock": 0.6}, table="3-6",
    steel_density_kgm3=7850.0, coating_density_kgm3=3040.0,
    content_density_kgm3=0.0, water_density_kgm3=1025.0,
)


def test_catalogue_is_the_default_and_holds_all_eight_classes():
    assert DEFAULT_ROUGHNESS_CATALOGUE == CATALOGUE
    rows = load_seabed_roughness(CATALOGUE)
    assert [row["seabed"] for row in rows] == list(TABLE_3_1)
    assert all(row["citation"]["table"] == "Table 3-1" for row in rows)
    assert all(row["approximate"] is True for row in rows)


@pytest.mark.parametrize("seabed", sorted(TABLE_3_1))
def test_spot_values_match_table_3_1(seabed):
    d50, z0 = TABLE_3_1[seabed]
    row = next(r for r in load_seabed_roughness(CATALOGUE) if r["seabed"] == seabed)
    assert row["grain_size_d50_mm"] == pytest.approx(d50, rel=0, abs=1e-12)
    assert row["roughness_z0_m"] == pytest.approx(z0, rel=1e-12)
    found = seabed_roughness_from_catalogue(seabed)
    assert found["value_m"] == pytest.approx(z0, rel=1e-12)
    assert found["source"] == "DNV-RP-F109 (2010) Table 3-1"


def test_unknown_seabed_names_the_gap():
    with pytest.raises(ValueError, match="not established"):
        seabed_roughness_from_catalogue("chalk")


def test_case_spec_carries_the_catalogue_roughness():
    case = expand_cases(seabed="medium_sand", **CASE_INPUTS)[0]
    roughness = case["environment"]["seabed_roughness"]
    assert roughness == {"seabed": "medium_sand", "z0_m": 4e-5,
                         "source": "DNV-RP-F109 (2010) Table 3-1"}
    result = evaluate_case(case)
    assert "not established: Table 3-1" not in result["gaps"]
    assert len(result["gaps"]) == 2
    assert result["status"] == "incomplete"


def test_case_spec_without_seabed_keeps_the_gap():
    case = expand_cases(**CASE_INPUTS)[0]
    assert case["environment"]["seabed_roughness"] == "not established: Table 3-1"
    assert "not established: Table 3-1" in evaluate_case(case)["gaps"]


def test_loader_rejects_a_row_whose_table_disagrees(tmp_path):
    copy = tmp_path / "seabed_roughness"
    shutil.copytree(CATALOGUE, copy)
    sources = (copy / "sources.yml").read_text(encoding="utf-8")
    (copy / "sources.yml").write_text(sources.replace('table: "Table 3-1"', 'table: "Table 3-2"'),
                                      encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="table"):
        load_seabed_roughness(copy)


def test_loader_rejects_roughness_out_of_order(tmp_path):
    copy = tmp_path / "seabed_roughness"
    shutil.copytree(CATALOGUE, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    data["records"][1]["roughness_z0_m"] = 1e-6
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="increase"):
        load_seabed_roughness(copy)
