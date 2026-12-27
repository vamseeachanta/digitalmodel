"""Pile axial capacity dataset, case generator and worked matrix (#7316, slice 1)."""
import json
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.geotechnical import piles
from digitalmodel.geotechnical.pile_axial_cases import (
    CASE_SCHEMA,
    evaluate_case,
    expand_cases,
    sand_parameters_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pile_axial_capacity"


def test_catalogue_loads_and_shares_citation_contract():
    rows = catalogues.load_pile_axial_capacity(DIRECTORY)
    assert len(rows) == 6
    assert {row["status"] for row in rows} == {"cited"}
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    reference = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    assert schema["$defs"]["sources"] == reference["$defs"]["sources"]
    sources = yaml.safe_load((DIRECTORY / "sources.yml").read_text(encoding="utf-8"))
    for citation in sources["citations"].values():
        assert citation["table"] == "Table 1" and "8.1.4" in citation["page"]


def test_spot_values_match_api_rp_2geo_table_1():
    # API RP 2GEO (2011) Sec. 8.1.4, Table 1: dense sand beta 0.46, f_lim 96 kPa,
    # Nq 40, q_lim 10 MPa; very dense sand beta 0.56, f_lim 115 kPa, Nq 50, q_lim 12 MPa.
    rows = {row["id"]: row for row in catalogues.load_pile_axial_capacity(DIRECTORY)}
    dense = rows["api-2geo-t1-dense-sand"]
    assert (dense["beta"], dense["limiting_friction_kpa"], dense["nq"],
            dense["limiting_bearing_kpa"]) == (0.46, 96.0, 40.0, 10000.0)
    very_dense = rows["api-2geo-t1-very-dense-sand"]
    assert (very_dense["beta"], very_dense["limiting_friction_kpa"], very_dense["nq"],
            very_dense["limiting_bearing_kpa"]) == (0.56, 115.0, 50.0, 12000.0)


def test_catalogue_equals_engine_table():
    rows = catalogues.load_pile_axial_capacity(DIRECTORY)
    table = {(r["relative_density"], r["soil"]): (r["beta"], r["limiting_friction_kpa"],
             r["nq"], r["limiting_bearing_kpa"]) for r in rows}
    assert table == piles.SAND_TABLE_1


def test_limit_inconsistency_is_rejected(tmp_path):
    import shutil
    directory = tmp_path / "cat"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["beta"] = -0.1
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_pile_axial_capacity(directory)


def test_sand_parameters_from_catalogue_carry_locator():
    parameters = sand_parameters_from_catalogue("dense", "sand", DIRECTORY)
    assert parameters.beta == 0.46
    assert "Table 1" in parameters.source and "8.1.4" in parameters.source


SAND = {"name": "uniform-dense-sand", "status": "synthetic",
        "basis": "generic example, not a site", "submerged_unit_weight_kn_m3": 10.0,
        "type": "sand", "relative_density": "dense", "soil": "sand"}
CLAY = {"name": "nc-clay", "status": "synthetic", "basis": "generic example, not a site",
        "submerged_unit_weight_kn_m3": 6.0, "type": "clay",
        "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}


def test_worked_matrix_case_count_and_neutral_spec():
    cases = expand_cases(water_depths_m=[100.0, 500.0, 1500.0], diameters_m=[0.914, 1.829],
                         penetrations_m=[30.0, 60.0, 90.0], soil_profiles=[SAND, CLAY],
                         wall_thickness_ratio=1 / 40.0)
    assert len(cases) == 3 * 2 * 3 * 2 == 36
    assert len({case["case_id"] for case in cases}) == 36
    for case in cases:
        assert set(case) >= set(CASE_SCHEMA)
        assert case["soil"]["status"] == "synthetic"
        assert case["load_case"]["type"] == "static_axial_compression"


def test_capacity_hand_check_dense_sand():
    case = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[SAND], tip_condition="plugged", slice_m=1.0)[0]
    result = evaluate_case(case, catalogue_directory=DIRECTORY)
    # f = min(0.46 * 10 z, 96) on 1 m slices at mid-depth z, every slice (#7332
    # read); q = min(40 * 200, 10000) at the tip (z = 20 m) on the full area.
    depths = [i + 0.5 for i in range(20)]
    shaft = math.fsum(min(0.46 * 10.0 * z, 96.0) * math.pi * 1.0 for z in depths)
    tip = min(40.0 * 200.0, 10000.0) * math.pi / 4.0
    assert result["skin_friction_kn"] == pytest.approx(shaft, rel=1e-12)
    assert result["end_bearing_kn"] == pytest.approx(tip, rel=1e-12)
    assert result["total_capacity_kn"] == pytest.approx(shaft + tip, rel=1e-12)
    assert "Table 1" in result["sources"][0]


def test_capacity_hand_check_clay_tip():
    case = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[10.0],
                        soil_profiles=[CLAY], tip_condition="closed", slice_m=1.0)[0]
    result = evaluate_case(case, catalogue_directory=DIRECTORY)
    # Tip: 9 Su at the tip (z = 10 m) on the full area, API RP 2GEO Sec. 8.1.3, Eq. 20.
    su_tip = 5.0 + 1.5 * 10.0
    assert result["end_bearing_kn"] == pytest.approx(9.0 * su_tip * math.pi / 4.0, rel=1e-12)


def test_water_depth_does_not_change_capacity():
    cases = expand_cases(water_depths_m=[100.0, 1500.0], diameters_m=[1.0], penetrations_m=[30.0],
                         soil_profiles=[SAND], wall_thickness_ratio=1 / 40.0)
    a, b = (evaluate_case(c, catalogue_directory=DIRECTORY)["total_capacity_kn"] for c in cases)
    assert a == b


@pytest.mark.parametrize("bad", [[], [0.0], [-1.0], [float("nan")]])
def test_expand_rejects_bad_ranges(bad):
    with pytest.raises(ValueError):
        expand_cases(water_depths_m=[100.0], diameters_m=bad, penetrations_m=[30.0],
                     soil_profiles=[SAND], tip_condition="plugged")


def test_expand_requires_one_tip_basis():
    with pytest.raises(ValueError):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[30.0],
                     soil_profiles=[SAND])
